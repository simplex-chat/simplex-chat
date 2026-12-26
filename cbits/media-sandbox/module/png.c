#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "png.h"
#include "png_rows.h"
#include "zlib.h"

#define MAX_CHUNK_SIZE 8000000
#define INPUT_CHUNK 65536
#define FIRST_IMAGE_DATA 64
#define PULLED_BYTES (1u << 20)
#define INFLATE_RATIO 1032
#define SIGNATURE_SIZE 8
#define CHUNK_HEADER_SIZE 8
#define CHUNK_OVERHEAD 12
#define IHDR_END 33

static const char truncated[] = "PNG image is truncated";

typedef struct {
  png_structp png;
  png_infop info;
  uint64_t offset, size, chunk_end;
  uint8_t *block;
  uint64_t block_start, block_end, at;
  uint32_t slice;
  int skipping, image_data;
  uint8_t empty_chunk[CHUNK_OVERHEAD];
  int stopped, paused, pulling, ended;
  uint32_t width, height;
  int four_channels, streamed, converted, done, scaled;
  size_t row_size;
  uint8_t *whole;
  struct scaler *scaler;
  uint8_t *queue;
  uint32_t first, count, capacity;
  Image *image;
} Png;

typedef struct {
  uint8_t *bytes;
  size_t size, capacity;
} Written;

static _Noreturn void failed(png_structp png, png_const_charp message)
{
  (void)png;
  guest_message(message);
  __builtin_trap();
}

static void stop(png_structp png, png_infop info)
{
  (void)info;
  ((Png *)png_get_progressive_ptr(png))->stopped = 1;
}

static const char *open_png(Png *p, png_progressive_info_ptr info, png_progressive_row_ptr row)
{
  if (!(p->png = png_create_read_struct(PNG_LIBPNG_VER_STRING, NULL, failed, NULL)) || !(p->info = png_create_info_struct(p->png)))
    return "out of memory";
  png_set_chunk_malloc_max(p->png, MAX_CHUNK_SIZE);
  png_set_progressive_read_fn(p->png, p, info, row, stop);
  p->slice = INPUT_CHUNK;
  return NULL;
}

static void close_png(Png *p)
{
  png_destroy_read_struct(&p->png, &p->info, NULL);
  free(p->block);
}

static uint32_t big_endian(const uint8_t *bytes)
{
  return (uint32_t)bytes[0] << 24 | (uint32_t)bytes[1] << 16 | (uint32_t)bytes[2] << 8 | bytes[3];
}

static void empty_chunk(Png *p, const uint8_t *type)
{
  const uLong crc = crc32(crc32(0, Z_NULL, 0), type, 4);
  int i;

  memset(p->empty_chunk, 0, 4);
  memcpy(p->empty_chunk + 4, type, 4);
  for (i = 0; i < 4; i++)
    p->empty_chunk[8 + i] = (uint8_t)(crc >> (24 - 8 * i));
}

static int chunk_type(const uint8_t *type)
{
  int i;

  for (i = 0; i < 4; i++)
    if (!((type[i] >= 'A' && type[i] <= 'Z') || (type[i] >= 'a' && type[i] <= 'z')))
      return 0;
  return 1;
}

static const char *next_chunk(Png *p)
{
  const uint64_t at = p->at;
  uint8_t header[CHUNK_HEADER_SIZE];
  uint32_t length;

  p->skipping = p->image_data = 0;
  if (at < SIGNATURE_SIZE || p->size - at < CHUNK_HEADER_SIZE) {
    p->chunk_end = at < SIGNATURE_SIZE ? SIGNATURE_SIZE : p->size;
    return NULL;
  }
  if (p->block_end - at >= CHUNK_HEADER_SIZE)
    memcpy(header, p->block + (at - p->block_start), CHUNK_HEADER_SIZE);
  else
    input_read(at, header, CHUNK_HEADER_SIZE);
  length = big_endian(header);
  p->chunk_end = at + CHUNK_OVERHEAD + length;
  if (length > PNG_UINT_31_MAX || !chunk_type(header + 4))
    return NULL;
  p->image_data = !memcmp(header + 4, "IDAT", 4);
  if (at > SIGNATURE_SIZE && (header[4] & 0x20))
    p->skipping = length > MAX_CHUNK_SIZE || (memcmp(header + 4, "tRNS", 4) && memcmp(header + 4, "iCCP", 4));
  else if (length > MAX_CHUNK_SIZE && !p->image_data)
    return "PNG chunk is too large";
  if (p->skipping)
    empty_chunk(p, header + 4);
  return NULL;
}

static int next_block(Png *p)
{
  const uint32_t capacity = p->size < INPUT_CHUNK ? (uint32_t)p->size : INPUT_CHUNK;
  uint32_t n;

  if (p->offset >= p->size)
    return 0;
  n = p->size - p->offset < capacity ? (uint32_t)(p->size - p->offset) : capacity;
  input_read(p->offset, p->block, n);
  p->block_start = p->at = p->offset;
  p->block_end = p->offset += n;
  return 1;
}

static const char *feed(Png *p)
{
  uint64_t until;
  const char *error;

  if (!p->block && !(p->block = malloc(p->size < INPUT_CHUNK ? (size_t)p->size : INPUT_CHUNK)))
    return "out of memory";
  p->paused = 0;
  while (!p->paused && !p->stopped) {
    if (p->at == p->block_end && !next_block(p)) {
      p->ended = 1;
      return NULL;
    }
    if (p->at == p->chunk_end) {
      if ((error = next_chunk(p)))
        return error;
      if (p->skipping)
        png_process_data(p->png, p->info, p->empty_chunk, CHUNK_OVERHEAD);
    }
    if (p->skipping && p->chunk_end > p->block_end) {
      p->offset = p->chunk_end;
      p->at = p->block_end;
    } else if (p->skipping) {
      p->at = p->chunk_end;
    } else {
      until = p->chunk_end < p->block_end ? p->chunk_end : p->block_end;
      if (p->image_data && until - p->at > p->slice)
        until = p->at + p->slice;
      png_process_data(p->png, p->info, p->block + (p->at - p->block_start), (size_t)(until - p->at));
      p->at = until;
      if (p->pulling)
        return NULL;
    }
  }
  return NULL;
}

static int has_alpha(const Png *p)
{
  return (png_get_color_type(p->png, p->info) & PNG_COLOR_MASK_ALPHA) || png_get_valid(p->png, p->info, PNG_INFO_tRNS);
}

static void read_icc_profile(const Png *p, Image *image)
{
  png_charp name;
  png_bytep profile;
  png_uint_32 length;
  uint8_t *copy;

  if (!png_get_iCCP(p->png, p->info, &name, NULL, &profile, &length) || !(copy = malloc(length)))
    return;
  memcpy(copy, profile, length);
  image->icc = image->icc_copy = copy;
  image->icc_size = length;
}

const char *png_header(size_t size, uint32_t *width, uint32_t *height, DecodeMemory *memory)
{
  Png p = {.size = size < IHDR_END ? size : IHDR_END};
  const char *error = open_png(&p, NULL, NULL);
  uint32_t w = 0, h = 0;

  if (!error && !(error = feed(&p))) {
    w = png_get_image_width(p.png, p.info);
    h = png_get_image_height(p.png, p.info);
    error = !w ? truncated : w > SANDBOX_MAX_SIDE || h > SANDBOX_MAX_SIDE ? guest_too_large : NULL;
  }
  if (!error) {
    *width = w;
    *height = h;
    memory->held = png_get_interlace_type(p.png, p.info) != PNG_INTERLACE_NONE ? (uint64_t)w * h * 4 : 0;
    memory->layout = LAYOUT_RGBA8;
  }
  close_png(&p);
  return error;
}

static void colour_info(png_structp png, png_infop info)
{
  (void)info;
  ((Png *)png_get_progressive_ptr(png))->stopped = 1;
  png_process_data_pause(png, 0);
}

const char *png_colour(size_t size, Image *image)
{
  Png p = {.size = size};
  const char *error = open_png(&p, colour_info, NULL);

  if (!error && !(error = feed(&p)) && !p.stopped)
    error = truncated;
  if (!error) {
    image->layout = has_alpha(&p) ? LAYOUT_RGBA8 : LAYOUT_RGBX8;
    read_icc_profile(&p, image);
    colour_prepare(image, image->layout);
  }
  close_png(&p);
  return error;
}

static void emit_strip(void *context, unsigned char *rows, uint32_t count)
{
  const Png *p = context;

  if (p->converted)
    colour_apply(rows, (size_t)p->width * count);
  still_rows(rows, count, p->image->layout);
}

static void output_row(Png *p, const uint8_t *row, uint32_t y)
{
  const uint32_t strip_rows = y % STRIP_ROWS + 1;
  uint8_t *pixels;

  if (p->scaler) {
    png_scaler_row(p->scaler, row, y);
    return;
  }
  pixels = p->image->pixels + (size_t)(p->streamed ? strip_rows - 1 : y) * p->row_size;
  if (pixels != row)
    memcpy(pixels, row, p->row_size);
  if (p->streamed && (strip_rows == STRIP_ROWS || y + 1 == p->height))
    emit_strip(p, p->image->pixels, strip_rows);
}

static void queue_row(Png *p, const uint8_t *row)
{
  uint8_t *queue;
  uint32_t capacity;

  if (p->count == p->capacity) {
    capacity = p->capacity ? p->capacity * 2 : 1;
    if (!(queue = realloc(p->queue, (size_t)capacity * p->row_size)))
      png_error(p->png, guest_too_large);
    p->queue = queue;
    p->capacity = capacity;
  }
  queue = p->queue + (size_t)p->count++ * p->row_size;
  memcpy(queue, row, p->row_size);
  if (p->converted)
    colour_apply(queue, p->row_size / (p->image->layout == LAYOUT_RGB8 ? 3 : 4));
}

static uint32_t pulled_slice(uint64_t bits, int channels)
{
  const uint64_t slice = (uint64_t)PULLED_BYTES * bits / ((uint64_t)INFLATE_RATIO * 8 * (uint64_t)channels);

  return slice < 1 ? 1 : slice > INPUT_CHUNK ? INPUT_CHUNK : (uint32_t)slice;
}

static void decode_info(png_structp png, png_infop info)
{
  Png *p = png_get_progressive_ptr(png);
  const uint32_t width = png_get_image_width(png, info), height = png_get_image_height(png, info);
  const uint64_t bits = (uint64_t)png_get_bit_depth(png, info) * png_get_channels(png, info);
  const int alpha = has_alpha(p), unscaled = p->width == width && p->height == height;
  const int interlaced = png_get_interlace_type(png, info) != PNG_INTERLACE_NONE;
  int channels;

  if (p->width < 1 || p->width > width || p->height < 1 || p->height > height)
    png_error(png, "invalid decode options");
  p->scaled = !unscaled && !p->streamed;
  p->image->layout = alpha ? LAYOUT_RGBA8 : p->four_channels ? LAYOUT_RGBX8 : LAYOUT_RGB8;
  channels = p->image->layout == LAYOUT_RGB8 ? 3 : 4;
  read_icc_profile(p, p->image);
  if (p->streamed || p->scaled)
    p->converted = colour_prepare(p->image, p->image->layout);
  if (p->streamed)
    colour_free_copy(p->image);
  png_set_expand(png);
  png_set_strip_16(png);
  png_set_gray_to_rgb(png);
  if (!alpha && channels == 4)
    png_set_filler(png, 0xff, PNG_FILLER_AFTER);
  png_set_interlace_handling(png);
  png_read_update_info(png, info);
  p->row_size = (size_t)width * channels;
  p->slice = INPUT_CHUNK;
  if (p->scaled) {
    if (!(p->image->pixels = malloc((size_t)p->width * p->height * channels)) || (interlaced && !(p->whole = malloc(p->row_size * height))))
      png_error(png, guest_too_large);
    p->pulling = !interlaced;
    if (p->pulling)
      p->slice = pulled_slice(bits, channels);
    p->paused = 1;
    png_process_data_pause(png, 1);
  } else if (!(p->image->pixels = malloc((size_t)p->width * (p->streamed ? STRIP_ROWS : p->height) * channels)) ||
             (!unscaled && !(p->scaler = png_scaler(width, height, p->width, p->height, p->image->pixels, emit_strip, p))) ||
             (interlaced && !(p->whole = unscaled && !p->streamed ? p->image->pixels : malloc(p->row_size * height)))) {
    png_error(png, guest_too_large);
  }
}

static void decode_row(png_structp png, png_bytep row, png_uint_32 y, int pass)
{
  Png *p = png_get_progressive_ptr(png);
  const uint32_t height = png_get_image_height(png, p->info);
  uint32_t i;

  if (p->whole) {
    png_progressive_combine_row(png, p->whole + (size_t)y * p->row_size, row);
    if (pass == 6 && y + 1 == height && !p->scaled)
      for (i = 0; i < height; i++)
        output_row(p, p->whole + (size_t)i * p->row_size, i);
  } else if (p->scaled) {
    queue_row(p, row);
  } else {
    output_row(p, row, y);
  }
  p->done = y + 1 == height && (!p->whole || pass == 6);
}

static const uint8_t *next_row(void *context, uint32_t y, uint32_t *count)
{
  Png *p = context;
  const char *error;

  *count = 1;
  if (p->whole) {
    if (!p->done && (error = feed(p)))
      failed(p->png, error);
    if (!p->done)
      failed(p->png, truncated);
    p->first = y;
    p->count = 0;
    queue_row(p, p->whole + (size_t)y * p->row_size);
    return p->queue;
  }
  if (y < p->first)
    failed(p->png, "invalid row request");
  while (y >= p->first + p->count) {
    p->first += p->count;
    p->count = 0;
    if (p->ended || p->stopped)
      failed(p->png, truncated);
    if ((error = feed(p)))
      failed(p->png, error);
  }
  return p->queue + (size_t)(y - p->first) * p->row_size;
}

const char *png_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed)
{
  Png p = {.size = size, .width = width, .height = height, .four_channels = four_channels, .streamed = streamed, .image = image};
  const char *error = open_png(&p, decode_info, decode_row);
  uint32_t full_width, full_height;

  p.slice = FIRST_IMAGE_DATA;
  if (!error && !(error = feed(&p)) && p.scaled) {
    full_width = png_get_image_width(p.png, p.info);
    full_height = png_get_image_height(p.png, p.info);
    error = resize_rows(full_width, full_height, width, height, image->layout, image->pixels, next_row, &p);
  }
  if (!error && !p.done)
    error = truncated;
  if (!error && p.scaler)
    png_scaler_finish(p.scaler);
  png_scaler_free(p.scaler);
  free(p.queue);
  if (p.whole != image->pixels)
    free(p.whole);
  close_png(&p);
  if (!error && !streamed && !p.scaled)
    colour_convert(image, (size_t)width * height);
  return error;
}

static void append_bytes(png_structp png, png_bytep data, size_t length)
{
  Written *written = png_get_io_ptr(png);
  size_t capacity = written->capacity;
  uint8_t *bytes;

  while (capacity - written->size < length)
    capacity = capacity ? capacity * 2 : length;
  if (capacity != written->capacity) {
    if (!(bytes = realloc(written->bytes, capacity)))
      png_error(png, "out of memory");
    written->bytes = bytes;
    written->capacity = capacity;
  }
  memcpy(written->bytes + written->size, data, length);
  written->size += length;
}

const char *png_encode(const uint8_t *rgba, uint32_t width, uint32_t height, int filtering, const uint8_t *icc, size_t icc_size, uint8_t **bytes,
                       size_t *size)
{
  Written written = {0};
  png_structp png = png_create_write_struct(PNG_LIBPNG_VER_STRING, NULL, failed, NULL);
  png_infop info = png ? png_create_info_struct(png) : NULL;
  uint32_t y;

  if (!info) {
    png_destroy_write_struct(&png, NULL);
    return "out of memory";
  }
  png_set_write_fn(png, &written, append_bytes, NULL);
  png_set_compression_level(png, 8);
  png_set_compression_mem_level(png, 9);
  png_set_filter(png, PNG_FILTER_TYPE_BASE, filtering ? PNG_ALL_FILTERS : PNG_FILTER_NONE);
  png_set_IHDR(png, info, width, height, 8, PNG_COLOR_TYPE_RGB_ALPHA, PNG_INTERLACE_NONE, PNG_COMPRESSION_TYPE_BASE, PNG_FILTER_TYPE_BASE);
  if (icc)
    png_set_iCCP(png, info, "ICC Profile", PNG_COMPRESSION_TYPE_BASE, icc, (png_uint_32)icc_size);
  png_write_info(png, info);
  for (y = 0; y < height; y++)
    png_write_row(png, rgba + (size_t)y * width * 4);
  png_write_end(png, NULL);
  png_destroy_write_struct(&png, &info);
  *bytes = written.bytes;
  *size = written.size;
  return NULL;
}
