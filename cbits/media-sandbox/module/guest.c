#include <math.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"

static sandbox_header header;

static sandbox_module_header probed;

static DecodeMemory memory;

static sandbox_module_prepared prepared;

static sandbox_module_start start;

static sandbox_module_frame frame;

static char message[256];

static volatile uint32_t sink;

static uint8_t *whole;

static size_t whole_size;

static struct {
  uint32_t size;
  uint32_t memory_mb;
  uint32_t decode_width;
  uint32_t decode_height;
  uint32_t width;
  uint32_t height;
} still;

#define ADDRESS(p) ((uint32_t)(uintptr_t)(p))

#define BMP_FILE_HEADER_SIZE 14

__attribute__((import_module("env"), import_name("read"))) void host_read(uint64_t offset, uint8_t *bytes, uint32_t size);

__attribute__((import_module("env"), import_name("rows"))) void host_rows(const uint8_t *pixels, uint32_t y, uint32_t count);

__attribute__((import_module("env"), import_name("format"))) void host_format(uint32_t format);

void input_read(uint64_t offset, uint8_t *bytes, uint32_t size)
{
  host_read(offset, bytes, size);
}

void emit_rows(const uint8_t *pixels, uint32_t y, uint32_t count)
{
  host_rows(pixels, y, count);
}

const char guest_too_large[] = "image is too large";

const char *guest_message(const char *text)
{
  strncpy(message, text, sizeof(message) - 1);
  return message;
}

static int heif_or_camera_raw(const uint8_t *data, size_t size)
{
  static const char brands[][5] = {"heic", "heix", "hevc", "hevx", "heim", "heis", "mif1", "msf1", "crx "};
  size_t i;

  if (size >= 12 && !memcmp(data + 4, "ftyp", 4))
    for (i = 0; i < sizeof(brands) / sizeof(brands[0]); i++)
      if (!memcmp(data + 8, brands[i], 4))
        return 1;
  if (size >= 8 && !memcmp(data, "FUJIFILM", 8))
    return 1;
  if (size >= 4 && (!memcmp(data, "IIRO", 4) || !memcmp(data, "IIRS", 4) || !memcmp(data, "MMOR", 4) || !memcmp(data, "MMSR", 4)))
    return 1;
  return size >= 4 && (!memcmp(data, "IIU\0", 4) || !memcmp(data, "MM\0U", 4));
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
  return heif_or_camera_raw(data, size) ? FORMAT_UNSUPPORTED : FORMAT_UNKNOWN;
}

static DecodeMemory canvas_memory(void)
{
  const DecodeMemory canvas = {(uint64_t)header.width * header.height * 4, LAYOUT_RGBA8};

  return canvas;
}

static const char *read_whole(size_t size)
{
  whole_size = size;
  if (!(whole = malloc(size ? size : 1)))
    return "image is too large";
  if (size)
    input_read(0, whole, (uint32_t)size);
  return NULL;
}

static uint32_t dib_field(const uint8_t *dib, size_t size, uint32_t info_size, uint32_t offset, uint32_t length)
{
  uint32_t value = 0;

  if (offset + length > info_size || offset + length > size)
    return 0;
  while (length--)
    value = value << 8 | dib[offset + length];
  return value;
}

static void write_le32(uint8_t *bytes, uint64_t value)
{
  int i;

  if (value > UINT32_MAX)
    value = UINT32_MAX;
  for (i = 0; i < 4; i++)
    bytes[i] = (uint8_t)(value >> (8 * i));
}

static const char *read_dib(size_t size)
{
  const uint8_t *dib;
  uint32_t info_size, core, bit_count, compression, colours, masks, entries;

  if (size > UINT32_MAX - BMP_FILE_HEADER_SIZE)
    return guest_too_large;
  whole_size = size + BMP_FILE_HEADER_SIZE;
  if (!(whole = calloc(whole_size, 1)))
    return "image is too large";
  dib = whole + BMP_FILE_HEADER_SIZE;
  if (size)
    input_read(0, whole + BMP_FILE_HEADER_SIZE, (uint32_t)size);
  info_size = dib_field(dib, size, UINT32_MAX, 0, 4);
  core = info_size == 12;
  bit_count = core ? dib_field(dib, size, info_size, 10, 2) : dib_field(dib, size, info_size, 14, 2);
  compression = dib_field(dib, size, info_size, 16, 4);
  colours = dib_field(dib, size, info_size, 32, 4);
  masks = info_size == 40 && compression == 3 ? 12 : info_size == 40 && compression == 6 ? 16 : 0;
  entries = colours == 0 && (bit_count == 1 || bit_count == 2 || bit_count == 4 || bit_count == 8) ? 1u << bit_count : colours;
  memcpy(whole, "BM", 2);
  write_le32(whole + 2, whole_size);
  write_le32(whole + 10, (uint64_t)BMP_FILE_HEADER_SIZE + info_size + masks + (uint64_t)entries * (core ? 3 : 4));
  return NULL;
}

__attribute__((export_name("probe"))) uint32_t guest_probe(uint32_t size, uint32_t input)
{
  uint8_t signature[12] = {0};
  const uint32_t length = size < sizeof(signature) ? size : sizeof(signature);
  const char *error = NULL;

  header.width = header.height = 0;
  header.frames = header.loops = header.orientation = 1;
  if (input == INPUT_DIB) {
    header.format = FORMAT_BMP;
    error = read_dib(size);
  } else {
    if (length)
      input_read(0, signature, length);
    header.format = image_format(signature, length);
    if (header.format == FORMAT_TIFF && tiff_camera_raw(size))
      header.format = FORMAT_UNSUPPORTED;
    if (header.format == FORMAT_WEBP || header.format == FORMAT_GIF || header.format == FORMAT_BMP)
      error = read_whole(size);
  }
  host_format(header.format);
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
      error = bmp_header(whole, whole_size, &header.width, &header.height);
      memory = canvas_memory();
      break;
    case FORMAT_TIFF:
      error = tiff_header(size, &header.width, &header.height, &header.orientation, &memory);
      break;
    default:
      error = "unsupported image format";
    }
  }
  probed.message = ADDRESS(error);
  probed.header = header;
  return ADDRESS(&probed);
}

static const char *decode_image(size_t size, uint32_t width, uint32_t height, uint32_t memory_mb, int four_channels, Image *image, int streamed)
{
  const char *error;

  switch (header.format) {
  case FORMAT_JPEG:
    return jpeg_decode(size, width, height, memory_mb, four_channels, image, streamed);
  case FORMAT_PNG:
    return png_decode(size, width, height, four_channels, image, streamed);
  case FORMAT_WEBP:
    return webp_decode(whole, size, width, height, four_channels, image, streamed);
  case FORMAT_GIF:
    error = gif_decode(whole, size, width, height, four_channels, image);
    break;
  case FORMAT_BMP:
    error = bmp_decode(whole, whole_size, width, height, four_channels, image);
    break;
  case FORMAT_TIFF:
    return tiff_decode(size, width, height, four_channels, image, streamed);
  default:
    return "unsupported image format";
  }
  if (!error && streamed)
    still_rows(image->pixels, height, image->layout);
  return error;
}

static const char *still_colour(size_t size, Image *image)
{
  switch (header.format) {
  case FORMAT_JPEG:
    return jpeg_colour(size, image);
  case FORMAT_PNG:
    return png_colour(size, image);
  case FORMAT_WEBP:
    return webp_colour(whole, size, image);
  case FORMAT_TIFF:
    return tiff_colour(size, image);
  default:
    image->layout = LAYOUT_RGBA8_PREMULTIPLIED;
    return NULL;
  }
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

static const char *decode_size(uint32_t box_width, uint32_t box_height, uint32_t playback, uint32_t *width, uint32_t *height, uint32_t *decode_width,
                               uint32_t *decode_height)
{
  const int swapped = header.orientation >= 5;
  uint32_t scale;

  fit_within(swapped ? box_height : box_width, swapped ? box_width : box_height, width, height);
  *decode_width = *width;
  *decode_height = *height;
  if (playback == PLAYBACK_STILL && header.format == FORMAT_JPEG) {
    scale = (uint32_t)covering_scale(header.width, header.height, *width, *height);
    *decode_width = (uint32_t)ceil_div(header.width, scale);
    *decode_height = (uint32_t)ceil_div(header.height, scale);
  } else if (playback == PLAYBACK_STILL && header.format == FORMAT_WEBP) {
    *width = *decode_width = maximum(*width, (uint32_t)ceil_div(header.width, 256));
    *height = *decode_height = maximum(*height, (uint32_t)ceil_div(header.height, 256));
  }
  return (uint64_t)*decode_width * *decode_height > SANDBOX_MAX_PIXELS ? guest_too_large : NULL;
}

__attribute__((export_name("start"))) uint32_t guest_start(uint32_t size, uint32_t box_width, uint32_t box_height, uint32_t memory_mb, uint32_t playback)
{
  Image image = {0};
  uint32_t width, height, decode_width, decode_height;
  const char *error = decode_size(box_width, box_height, playback, &width, &height, &decode_width, &decode_height);

  memset(&still, 0, sizeof(still));
  if (!error && playback == PLAYBACK_STILL) {
    error = still_colour(size, &image);
    colour_close();
    if (!error) {
      still.size = size;
      still.memory_mb = memory_mb;
      still.decode_width = decode_width;
      still.decode_height = decode_height;
      still.width = width;
      still.height = height;
    }
  } else if (!error) {
    error = frames_animate(whole, size, header.format, width, height, header.frames, header.orientation, &image);
  }
  start.message = ADDRESS(error);
  start.frames.alpha = playback == PLAYBACK_ANIMATION || image.layout == LAYOUT_RGBA8 || image.layout == LAYOUT_RGBA8_PREMULTIPLIED;
  start.frames.profile = (uint32_t)display_p3(image.icc, image.icc_size);
  colour_free_copy(&image);
  frame.width = header.orientation >= 5 ? height : width;
  frame.height = header.orientation >= 5 ? width : height;
  start.frames.width = frame.width;
  start.frames.height = frame.height;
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
  if (!(error = prepare_size(header.format, header.width, header.height, &decode_memory, max_side, (options & PREPARE_FITTED) != 0, memory_mb,
                             &decode_width, &decode_height, &display_width, &display_height)) &&
      !(error = decode_image(size, decode_width, decode_height, memory_mb, 0, &image, 0))) {
    colour_close();
    error = prepare_image(&image, decode_width, decode_height, display_width, display_height, header.orientation, (options & PREPARE_SQUARE) != 0,
                          (options & PREPARE_FITTED) != 0,
                          header.format == FORMAT_PNG && !(options & PREPARE_FITTED) && (display_width != header.width || display_height != header.height),
                          count, requests, max_sizes, images, errors);
  }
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

static const char *decode_still(void)
{
  Image image = {0};
  const char *error;

  still_begin(still.width, still.height);
  error = decode_image(still.size, still.decode_width, still.decode_height, still.memory_mb, 1, &image, 1);
  colour_close();
  return error;
}

__attribute__((export_name("next"))) uint32_t guest_next(void)
{
  const uint8_t *pixels = NULL;

  frame.duration = 0;
  frame.message = ADDRESS(still.width ? decode_still() : frames_next(&pixels, &frame.duration));
  frame.pixels = ADDRESS(pixels);
  return ADDRESS(&frame);
}

__attribute__((export_name("error"))) uint32_t guest_error(void)
{
  return ADDRESS(message);
}

__attribute__((export_name("oversize"))) uint32_t guest_oversize(void)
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

__attribute__((export_name("colour_error"))) uint32_t guest_colour_error(uint32_t size)
{
  uint8_t *icc = malloc(size ? size : 1);
  Image image = {0};
  uint32_t error;

  if (!icc)
    return UINT32_MAX;
  input_read(0, icc, size);
  image.icc = icc;
  image.icc_size = size;
  error = colour_prepare(&image, LAYOUT_RGBX8) ? colour_table_error() : UINT32_MAX;
  colour_close();
  free(icc);
  return error;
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
