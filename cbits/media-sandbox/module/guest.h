#ifndef SANDBOX_GUEST_H
#define SANDBOX_GUEST_H

#include <stddef.h>
#include <stdint.h>
#include "../sandbox.h"

#define SANDBOX_MAX_SIDE 16384

#define STRIP_ROWS 16

enum { LAYOUT_RGBX8 = 5, LAYOUT_RGBA8_PREMULTIPLIED = 6 };

typedef struct {
  uint8_t *pixels;
  uint32_t layout;
  const uint8_t *icc;
  size_t icc_size;
  uint8_t *icc_copy;
} Image;

typedef struct {
  uint32_t format;
  uint8_t *bytes;
  size_t size;
} PreparedImage;

typedef struct {
  uint64_t held;
  uint32_t layout;
  uint64_t in_use;
} DecodeMemory;

typedef struct {
  void *state;
  uint32_t width;
  uint32_t height;
  const char *(*next)(void *state, const uint8_t **canvas, uint32_t *duration);
  void (*rewind)(void *state);
  void (*close)(void *state);
} Animation;

typedef struct Tiff Tiff;

typedef const uint8_t *(*RowSource)(void *context, uint32_t y, uint32_t *count);

void input_read(uint64_t offset, uint8_t *bytes, uint32_t size);

void emit_rows(const uint8_t *pixels, uint32_t y, uint32_t count);

const char *jpeg_header(size_t size, uint32_t *width, uint32_t *height, uint32_t *orientation, DecodeMemory *memory);

const char *jpeg_colour(size_t size, Image *image);

const char *jpeg_decode(size_t size, uint32_t width, uint32_t height, uint32_t memory_mb, int four_channels, Image *image, int streamed);

const char *png_header(size_t size, uint32_t *width, uint32_t *height, DecodeMemory *memory);

const char *png_colour(size_t size, Image *image);

const char *png_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed);

const char *png_encode(const uint8_t *rgba, uint32_t width, uint32_t height, int filtering, const uint8_t *icc, size_t icc_size, uint8_t **bytes,
                       size_t *size);

const char *webp_header(const uint8_t *data, size_t size, uint32_t *width, uint32_t *height, uint32_t *frames, uint32_t *loops, uint32_t *orientation,
                        DecodeMemory *memory);

const char *webp_colour(const uint8_t *data, size_t size, Image *image);

const char *webp_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed);

const char *webp_animation(const uint8_t *data, size_t size, Animation *animation, Image *metadata);

const char *gif_header(const uint8_t *data, size_t size, uint32_t *width, uint32_t *height, uint32_t *frames, uint32_t *loops);

const char *gif_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image);

const char *gif_first_frame(const uint8_t *data, size_t size, uint8_t **canvas, uint32_t *width, uint32_t *height);

const char *gif_animation(const uint8_t *data, size_t size, Animation *animation);

const char *bmp_header(const uint8_t *data, size_t size, uint32_t *width, uint32_t *height);

const char *bmp_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image);

const char *bmp_pixels(const uint8_t *data, size_t size, uint8_t **pixels, uint32_t *width, uint32_t *height);

int tiff_camera_raw(size_t size);

const char *tiff_header(size_t size, uint32_t *width, uint32_t *height, uint32_t *orientation, DecodeMemory *memory);

const char *tiff_colour(size_t size, Image *image);

const char *tiff_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed);

const char *tiff_open(size_t size, Tiff **tiff, uint32_t *width, uint32_t *height, uint32_t *rows, Image *image);

int tiff_prepare_colour(Tiff *tiff, Image *image, uint32_t layout);

const char *tiff_rows(Tiff *tiff, uint8_t *pixels, uint32_t y, uint32_t count);

void tiff_metadata(const Tiff *tiff, Image *image);

void tiff_close(Tiff *tiff);

int colour_prepare(Image *image, uint32_t layout);

void colour_close(void);

void colour_free_copy(Image *image);

void colour_apply(uint8_t *pixels, size_t count);

void colour_convert(Image *image, size_t count);

uint32_t colour_table_error(void);

int colour_prepare_floats(Image *image, const uint8_t *icc, size_t icc_size, int half, int alpha, int premultiplied);

void colour_apply_floats(const void *floats, uint8_t *rgba, size_t count);

const uint8_t *colour_display_p3(size_t *size);

static inline uint8_t premultiplied(uint32_t value, uint32_t alpha)
{
  return (uint8_t)((value * alpha + 127) / 255);
}

static inline uint8_t cmyk_channel(uint32_t inverse_ink, uint32_t inverse_key)
{
  return (uint8_t)(inverse_ink * inverse_key / 255);
}

static inline int64_t ceil_div(int64_t side, int64_t divisor)
{
  return (side + divisor - 1) / divisor;
}

static inline uint64_t unsigned_at(const uint8_t *bytes, int n, int little_endian)
{
  uint64_t value = 0;
  int i;

  for (i = 0; i < n; i++)
    value = value << 8 | bytes[little_endian ? n - 1 - i : i];
  return value;
}

void unpremultiply(uint8_t *pixels, size_t count);

void premultiply(uint8_t *p, uint32_t layout, size_t count);

int exif_orientation(const uint8_t *tiff, size_t size);

uint8_t *orient(const uint8_t *pixels, uint32_t *width, uint32_t *height, size_t n, int orientation);

int display_p3(const uint8_t *icc, size_t icc_size);

int64_t covering_scale(int64_t width, int64_t height, int64_t covered_width, int64_t covered_height);

const char *prepare_size(uint32_t format, uint32_t width, uint32_t height, const DecodeMemory *memory, uint32_t max_side, int fitted, uint32_t memory_mb,
                         uint32_t *decode_width, uint32_t *decode_height, uint32_t *display_width, uint32_t *display_height);

const char *prepare_image(Image *image, uint32_t width, uint32_t height, uint32_t display_width, uint32_t display_height, uint32_t orientation, int square,
                          int fitted, int resized, uint32_t count, const uint32_t *requests, const uint32_t *max_sizes, PreparedImage *prepared,
                          const char **errors);

const char *resize_rows(uint32_t width, uint32_t height, uint32_t resized_width, uint32_t resized_height, uint32_t layout, uint8_t *output,
                        RowSource source, void *context);

void resize_whole_rows(int whole);

void still_begin(uint32_t width, uint32_t height);

void still_rows(uint8_t *rows, uint32_t count, uint32_t layout);

uint8_t *still_row(void);

int still_reduced(uint32_t width, uint32_t height);

const char *still_source(uint32_t width, uint32_t height, RowSource source, void *context, int converted);

const char *frames_animate(const uint8_t *data, size_t size, uint32_t format, uint32_t width, uint32_t height, uint32_t length, uint32_t orientation,
                           Image *metadata);

const char *frames_next(const uint8_t **pixels, uint32_t *duration);

const char *guest_message(const char *message);

extern const char guest_too_large[];

#endif
