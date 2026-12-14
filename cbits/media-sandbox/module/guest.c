#include <math.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"

typedef struct {
  uint32_t message;
  uint32_t format;
  uint32_t width;
  uint32_t height;
  uint32_t frames;
  uint32_t loops;
  uint32_t orientation;
} Header;

typedef struct {
  uint32_t message;
  uint32_t width;
  uint32_t height;
  uint32_t layout;
  uint32_t pixels;
  uint32_t icc;
  uint32_t icc_size;
  uint32_t exif;
  uint32_t exif_size;
} Output;

typedef struct {
  uint32_t message;
  uint32_t alpha;
  uint32_t profile;
  uint32_t width;
  uint32_t height;
} Start;

typedef struct {
  uint32_t message;
  uint32_t width;
  uint32_t height;
  uint32_t pixels;
  uint32_t duration;
} Frame;

typedef struct {
  uint32_t message;
  uint32_t format;
  uint32_t bytes;
  uint32_t size;
} PreparedOutput;

typedef struct {
  uint32_t message;
  uint32_t count;
  PreparedOutput outputs[SANDBOX_MAX_PREPARED];
} Prepared;

static Header header;

static DecodeMemory memory;

static Prepared prepared;

static Output output;

static Start start;

static Frame frame;

static char message[256];

static volatile uint32_t sink;

static uint8_t *whole;

#define ADDRESS(p) ((uint32_t)(uintptr_t)(p))
#define MAX_DECODED_PIXELS ((1u << 30) - 1)

__attribute__((import_module("env"), import_name("read"))) void host_read(uint64_t offset, uint8_t *bytes, uint32_t size);

void input_read(uint64_t offset, uint8_t *bytes, uint32_t size)
{
  host_read(offset, bytes, size);
}

const char guest_too_large[] = "image is too large";

const char *guest_message(const char *text)
{
  strncpy(message, text, sizeof(message) - 1);
  return message;
}

static uint32_t image_format(const uint8_t *data, size_t size)
{
  if (size >= 2 && !memcmp(data, "\xFF\xD8", 2))
    return FORMAT_JPEG;
  if (size >= 8 && !memcmp(data, "\x89PNG\r\n\x1a\n", 8))
    return FORMAT_PNG;
  if (size >= 12 && !memcmp(data, "RIFF", 4) && !memcmp(data + 8, "WEBP", 4))
    return FORMAT_WEBP;
  if (size >= 6 && (!memcmp(data, "GIF87a", 6) || !memcmp(data, "GIF89a", 6)))
    return FORMAT_GIF;
  if (size >= 2 && !memcmp(data, "BM", 2))
    return FORMAT_BMP;
  if (size >= 4 && (!memcmp(data, "II*\0", 4) || !memcmp(data, "MM\0*", 4)))
    return FORMAT_TIFF;
  return 0;
}

static DecodeMemory canvas_memory(void)
{
  const DecodeMemory canvas = {(uint64_t)header.width * header.height * 4, LAYOUT_RGBA8};

  return canvas;
}

static const char *read_whole(size_t size)
{
  if (!(whole = malloc(size ? size : 1)))
    return "image is too large";
  if (size)
    input_read(0, whole, (uint32_t)size);
  return NULL;
}

__attribute__((export_name("probe"))) uint32_t guest_probe(uint32_t size)
{
  uint8_t signature[12] = {0};
  const uint32_t length = size < sizeof(signature) ? size : sizeof(signature);
  const char *error = NULL;

  header.format = 0;
  header.width = header.height = 0;
  header.frames = header.loops = header.orientation = 1;
  if (length)
    input_read(0, signature, length);
  header.format = image_format(signature, length);
  if (header.format == FORMAT_TIFF && tiff_camera_raw(size))
    header.format = 0;
  if (header.format == FORMAT_WEBP || header.format == FORMAT_GIF || header.format == FORMAT_BMP)
    error = read_whole(size);
  if (!error) {
    switch (header.format) {
    case FORMAT_JPEG:
      error = jpeg_header(size, &header.width, &header.height, &header.orientation, &memory);
      break;
    case FORMAT_PNG:
      error = png_header(size, &header.width, &header.height, &memory);
      break;
    case FORMAT_WEBP:
      error = webp_header(whole, size, &header.width, &header.height, &header.frames, &header.loops, &header.orientation, &memory);
      break;
    case FORMAT_GIF:
      error = gif_header(whole, size, &header.width, &header.height, &header.frames, &header.loops);
      memory = canvas_memory();
      break;
    case FORMAT_BMP:
      error = bmp_header(whole, size, &header.width, &header.height);
      memory = canvas_memory();
      break;
    case FORMAT_TIFF:
      error = tiff_header(size, &header.width, &header.height, &header.orientation, &memory);
      break;
    default:
      error = "unsupported image format";
    }
  }
  header.message = ADDRESS(error);
  return ADDRESS(&header);
}

static const char *decode_image(size_t size, uint32_t width, uint32_t height, uint32_t memory_mb, int four_channels, Image *image)
{
  switch (header.format) {
  case FORMAT_JPEG:
    return jpeg_decode(size, width, height, memory_mb, four_channels, image);
  case FORMAT_PNG:
    return png_decode(size, width, height, four_channels, image);
  case FORMAT_WEBP:
    return webp_decode(whole, size, width, height, four_channels, image);
  case FORMAT_GIF:
    return gif_decode(whole, size, width, height, four_channels, image);
  case FORMAT_BMP:
    return bmp_decode(whole, size, width, height, four_channels, image);
  case FORMAT_TIFF:
    return tiff_decode(size, width, height, four_channels, image);
  default:
    return "unsupported image format";
  }
}

static uint32_t ceil_div(uint32_t side, uint32_t divisor)
{
  return (side + divisor - 1) / divisor;
}

static uint32_t maximum(uint32_t a, uint32_t b)
{
  return a > b ? a : b;
}

static void fit_within(uint32_t box_width, uint32_t box_height, uint32_t *width, uint32_t *height)
{
  const double scale = fmin(1, fmin((double)box_width / header.width, (double)box_height / header.height));

  *width = (uint32_t)fmax(1, round(header.width * scale));
  *height = (uint32_t)fmax(1, round(header.height * scale));
}

static const char *decode_size(uint32_t box_width, uint32_t box_height, uint32_t playback, uint32_t *width, uint32_t *height)
{
  const int swapped = header.orientation >= 5;
  uint32_t other_width, other_height, scale;

  fit_within(swapped ? box_height : box_width, swapped ? box_width : box_height, width, height);
  if (playback == PLAYBACK_STILL && header.format == FORMAT_JPEG) {
    for (scale = 8; scale > 1 && (ceil_div(header.width, scale) < *width || ceil_div(header.height, scale) < *height); scale /= 2)
      ;
    *width = ceil_div(header.width, scale);
    *height = ceil_div(header.height, scale);
  } else if (playback == PLAYBACK_STILL && header.format == FORMAT_WEBP) {
    fit_within(swapped ? box_width : box_height, swapped ? box_height : box_width, &other_width, &other_height);
    *width = maximum(maximum(*width, other_width), ceil_div(header.width, 256));
    *height = maximum(maximum(*height, other_height), ceil_div(header.height, 256));
  }
  return (uint64_t)*width * *height > MAX_DECODED_PIXELS ? guest_too_large : NULL;
}

__attribute__((export_name("decode"))) uint32_t guest_decode(uint32_t size, uint32_t box_width, uint32_t box_height, uint32_t memory_mb)
{
  Image image = {0};
  uint32_t width, height;
  const char *error = decode_size(box_width, box_height, PLAYBACK_STILL, &width, &height);

  if (!error)
    error = decode_image(size, width, height, memory_mb, 0, &image);
  output.message = ADDRESS(error);
  output.width = width;
  output.height = height;
  output.layout = image.layout;
  output.pixels = ADDRESS(image.pixels);
  output.icc = ADDRESS(image.icc);
  output.icc_size = (uint32_t)image.icc_size;
  output.exif = ADDRESS(image.exif);
  output.exif_size = (uint32_t)image.exif_size;
  return ADDRESS(&output);
}

__attribute__((export_name("start"))) uint32_t guest_start(uint32_t size, uint32_t box_width, uint32_t box_height, uint32_t memory_mb, uint32_t playback)
{
  Image image = {0};
  uint32_t width, height;
  const char *error = decode_size(box_width, box_height, playback, &width, &height);

  if (!error && playback == PLAYBACK_STILL) {
    error = decode_image(size, width, height, memory_mb, 1, &image);
    if (!error)
      error = frames_still(&image, width, height, header.orientation);
  } else if (!error) {
    error = frames_animate(whole, size, header.format, width, height, header.frames, header.orientation, &image);
  }
  start.message = ADDRESS(error);
  start.alpha = playback == PLAYBACK_ANIMATION || image.layout == LAYOUT_RGBA8 || image.layout == LAYOUT_RGBA8_PREMULTIPLIED;
  start.profile = (uint32_t)display_p3(image.icc, image.icc_size);
  frame.width = header.orientation >= 5 ? height : width;
  frame.height = header.orientation >= 5 ? width : height;
  start.width = frame.width;
  start.height = frame.height;
  return ADDRESS(&start);
}

__attribute__((export_name("prepare"))) uint32_t guest_prepare(uint32_t size, uint32_t max_side, uint32_t options, uint32_t memory_mb, uint32_t count,
                                                               uint32_t request0, uint32_t max_size0, uint32_t request1, uint32_t max_size1)
{
  const uint32_t requests[SANDBOX_MAX_PREPARED] = {request0, request1}, max_sizes[SANDBOX_MAX_PREPARED] = {max_size0, max_size1};
  const DecodeMemory decode_memory = {memory.held, memory.layout, (uint64_t)__builtin_wasm_memory_size(0) << 16};
  PreparedImage images[SANDBOX_MAX_PREPARED] = {{0}};
  const char *errors[SANDBOX_MAX_PREPARED] = {NULL};
  uint32_t decode_width, decode_height, display_width, display_height, i;
  Image image = {0};
  const char *error;

  memset(&prepared, 0, sizeof(prepared));
  if (count < 1 || count > SANDBOX_MAX_PREPARED)
    error = "invalid prepare options";
  else if (!(error = prepare_size(header.format, header.width, header.height, &decode_memory, max_side, (options & PREPARE_FITTED) != 0, memory_mb,
                                  &decode_width, &decode_height, &display_width, &display_height)) &&
           !(error = decode_image(size, decode_width, decode_height, memory_mb, 0, &image)))
    error = prepare_image(&image, decode_width, decode_height, display_width, display_height, (options & PREPARE_SQUARE) != 0,
                          (options & PREPARE_FITTED) != 0, count, requests, max_sizes, images, errors);
  prepared.message = ADDRESS(error);
  prepared.count = count;
  for (i = 0; !error && i < count; i++) {
    prepared.outputs[i].message = ADDRESS(errors[i]);
    prepared.outputs[i].format = images[i].format;
    prepared.outputs[i].bytes = ADDRESS(images[i].bytes);
    prepared.outputs[i].size = (uint32_t)images[i].size;
  }
  return ADDRESS(&prepared);
}

__attribute__((export_name("next"))) uint32_t guest_next(uint32_t restart)
{
  const uint8_t *pixels;

  frame.message = ADDRESS(frames_next(restart, &pixels, &frame.duration));
  frame.pixels = ADDRESS(pixels);
  return ADDRESS(&frame);
}

__attribute__((export_name("error"))) uint32_t guest_error(void)
{
  return ADDRESS(message);
}

__attribute__((export_name("too_large"))) uint32_t guest_too_large_error(void)
{
  return ADDRESS(guest_too_large);
}

__attribute__((export_name("load"))) uint32_t guest_load(uint32_t address)
{
  guest_message("a message before the load");
  return *(volatile const uint8_t *)(uintptr_t)address;
}

__attribute__((export_name("spin"))) void guest_spin(void)
{
  for (;;)
    sink++;
}

static uint32_t tree(uint32_t depth);

static uint32_t (*volatile branch)(uint32_t) = tree;

static uint32_t tree(uint32_t depth)
{
  uint32_t left, right;

  sink++;
  if (depth == 0)
    return 1;
  left = branch(depth - 1);
  right = branch(depth - 1);
  return left - right + 1;
}

__attribute__((export_name("tree"))) uint32_t guest_tree(uint32_t depth)
{
  return branch(depth);
}

__attribute__((export_name("grow"))) uint32_t guest_grow(uint32_t iterations)
{
  uint32_t pages = 0;

  while (iterations--)
    sink++;
  while (__builtin_wasm_memory_grow(0, 1) != SIZE_MAX)
    pages++;
  return pages;
}

char *getenv(const char *name)
{
  (void)name;
  return NULL;
}

_Noreturn void __assert_fail(const char *expr, const char *file, int line, const char *func)
{
  (void)expr;
  (void)file;
  (void)line;
  (void)func;
  __builtin_trap();
}
