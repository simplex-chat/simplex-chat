#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "jpeglib.h"
#include "spng.h"
#include "stb_image_resize2.h"
#include "turbojpeg.h"
#ifdef __wasm_simd128__
#include <wasm_simd128.h>
#endif

int jpeg_turbo_encode(const unsigned char *pixels, int width, int height, int pixelFormat, int quality, const unsigned char *icc,
                      unsigned int iccSize, unsigned char **jpeg, size_t *jpegSize, char *error);

#define MIN_FILL 0.97
#define DATA_URI_PREFIX 22
#define SHARPEN_TAPS 5
#define SHARPEN_RADIUS 2
#define SHARPEN_AMOUNT 0.5
#define DECODE_RESERVE (3u << 20)
#define PHASE_RESERVE (2u << 20)
#define FIT_BYTES 9

static const char *const does_not_fit = "image does not fit";

static const double sharpen_kernel[SHARPEN_TAPS] = {0x1.505dafd617359p-9, 0x1.52fe8b43e1330p-3, 0x1.53dffefe63382p-1, 0x1.52fe8b43e1330p-3,
                                                    0x1.505dafd617359p-9};

typedef struct {
  int64_t width, height;
} Size;

typedef struct {
  uint8_t *bytes;
  size_t size;
  int64_t length;
} Encoded;

typedef struct {
  int uri;
  const uint8_t *icc;
  size_t icc_size;
  int quality;
  const uint8_t *rgb;
  Size size;
  const uint8_t *largest;
  Size largest_size;
  const uint8_t *rgba;
  uint8_t *premultiplied;
} Fit;

static size_t channels(uint32_t layout)
{
  switch (layout) {
  case LAYOUT_Y8:
    return 1;
  case LAYOUT_RGB8:
    return 3;
  case LAYOUT_RGBA8:
  case LAYOUT_CMYK8:
    return 4;
  default:
    return 0;
  }
}

static int64_t scaled_side(int64_t side)
{
  return (int64_t)rintf((float)side / 2.0f);
}

static int display_size(int64_t width, int64_t height, int64_t max_side, int *halvings, Size *size)
{
  int n = 0;

  while (width > max_side || height > max_side) {
    if (width < 2 || height < 2)
      return 0;
    width = scaled_side(width);
    height = scaled_side(height);
    n++;
  }
  *halvings = n;
  size->width = width;
  size->height = height;
  return 1;
}

static Size fitted_size(int64_t width, int64_t height, int64_t max_side)
{
  Size size = {width, height};

  if (width > max_side || height > max_side) {
    const int64_t shorter = (int64_t)floor((double)((width < height ? width : height) * max_side) / (double)(width < height ? height : width) + 0.5);

    size.width = width >= height ? max_side : shorter < 1 ? 1 : shorter;
    size.height = width >= height ? (shorter < 1 ? 1 : shorter) : max_side;
  }
  return size;
}

static int64_t covering_scale(int64_t width, int64_t height, Size size)
{
  int64_t scale = 1;

  while (scale < 8 && ceil_div(width, scale * 2) >= size.width && ceil_div(height, scale * 2) >= size.height)
    scale *= 2;
  return scale;
}

static int64_t eighths_scaled(int64_t side, int64_t eighths)
{
  return (side * eighths + 7) / 8;
}

static int near_box(int64_t width, int64_t height, Size size)
{
  return width * 4 < size.width * 5 && height * 4 < size.height * 5;
}

static uint64_t pixel_bytes(uint32_t layout)
{
  return channels(layout) + (layout == LAYOUT_RGB8 || layout == LAYOUT_RGBA8 ? 0 : 3);
}

static int decodes_within(int64_t width, int64_t height, Size size, const DecodeMemory *memory, uint32_t memory_mb)
{
  const uint64_t bytes = pixel_bytes(memory->layout), decoded = (uint64_t)width * height * bytes, resized = (uint64_t)size.width * size.height,
                 fit = resized * FIT_BYTES;

  return memory->in_use + memory->held + resized * bytes + (decoded > fit ? decoded : fit) + DECODE_RESERVE <= (uint64_t)memory_mb << 20;
}

static int decode_phases_within(int64_t width, int64_t height, Size size, const DecodeMemory *memory, uint32_t memory_mb)
{
  const uint64_t bytes = pixel_bytes(memory->layout), decoded = (uint64_t)width * height * bytes, resized = (uint64_t)size.width * size.height,
                 fit = resized * FIT_BYTES, decoding = memory->held + decoded, fitting = resized * bytes + (decoded > fit ? decoded : fit);

  return memory->in_use + (decoding > fitting ? decoding : fitting) + PHASE_RESERVE <= (uint64_t)memory_mb << 20;
}

const char *prepare_size(uint32_t format, uint32_t width, uint32_t height, const DecodeMemory *memory, uint32_t max_side, int fitted, uint32_t memory_mb,
                         uint32_t *decode_width, uint32_t *decode_height, uint32_t *display_width, uint32_t *display_height)
{
  int halvings;
  Size size, decoded;
  int64_t scale = 1, eighths = 8;

  if (fitted) {
    size = fitted_size(width, height, max_side);
    decoded = fitted_size(width, height, 2 * (int64_t)max_side);
    if (format == FORMAT_JPEG) {
      scale = covering_scale(width, height, decoded);
      while (scale < covering_scale(width, height, size) && !decodes_within(ceil_div(width, scale), ceil_div(height, scale), size, memory, memory_mb))
        scale *= 2;
      eighths = 8 / scale;
      if (scale > covering_scale(width, height, decoded) && near_box(ceil_div(width, scale), ceil_div(height, scale), size))
        for (eighths = 16 / scale;
             eighths > 8 / scale && !decode_phases_within(eighths_scaled(width, eighths), eighths_scaled(height, eighths), size, memory, memory_mb);
             eighths--)
          ;
    } else if (!decodes_within(decoded.width, decoded.height, size, memory, memory_mb)) {
      decoded = size;
    }
  } else if (format == FORMAT_PNG && (uint64_t)width * height * 16 <= (uint64_t)memory_mb << 20) {
    size.width = width;
    size.height = height;
    decoded = size;
  } else if (!display_size(width, height, max_side, &halvings, &size)) {
    return does_not_fit;
  } else {
    eighths = 8 >> (halvings < 3 ? halvings : 3);
    decoded = size;
  }
  *display_width = (uint32_t)size.width;
  *display_height = (uint32_t)size.height;
  if (format == FORMAT_JPEG) {
    *decode_width = (uint32_t)eighths_scaled(width, eighths);
    *decode_height = (uint32_t)eighths_scaled(height, eighths);
  } else {
    *decode_width = (uint32_t)decoded.width;
    *decode_height = (uint32_t)decoded.height;
  }
  return NULL;
}

static uint8_t *to_rgb(const Image *image, uint32_t width, uint32_t height)
{
  const size_t count = (size_t)width * height;
  const uint8_t *p = image->pixels;
  uint8_t *rgb = malloc(count * 3 + 1), *q = rgb;
  size_t i;

  if (!rgb)
    return NULL;
  for (i = 0; i < count; i++, q += 3) {
    switch (image->layout) {
    case LAYOUT_Y8:
      q[0] = q[1] = q[2] = p[i];
      break;
    case LAYOUT_RGB8:
      memcpy(q, p + i * 3, 3);
      break;
    case LAYOUT_RGBA8:
      memcpy(q, p + i * 4, 3);
      break;
    case LAYOUT_CMYK8:
      q[0] = cmyk_channel(p[i * 4], p[i * 4 + 3]);
      q[1] = cmyk_channel(p[i * 4 + 1], p[i * 4 + 3]);
      q[2] = cmyk_channel(p[i * 4 + 2], p[i * 4 + 3]);
      break;
    default:
      free(rgb);
      return NULL;
    }
  }
  return rgb;
}

static uint8_t *to_rgba(const Image *image, uint32_t width, uint32_t height)
{
  const size_t count = (size_t)width * height;
  uint8_t *rgba, *rgb;
  size_t i;

  if (!(rgb = to_rgb(image, width, height)) || !(rgba = malloc(count * 4 + 1))) {
    free(rgb);
    return NULL;
  }
  for (i = 0; i < count; i++) {
    memcpy(rgba + i * 4, rgb + i * 3, 3);
    rgba[i * 4 + 3] = 255;
  }
  free(rgb);
  return rgba;
}

static int resize(const uint8_t *input, Size from, uint8_t *output, Size to, stbir_pixel_layout layout, stbir_filter filter)
{
  return stbir_resize(input, (int)from.width, (int)from.height, 0, output, (int)to.width, (int)to.height, 0, layout, STBIR_TYPE_UINT8, STBIR_EDGE_CLAMP,
                      filter) != NULL;
}

static const char *resize_to_size(Image *image, uint32_t *width, uint32_t *height, uint32_t display_width, uint32_t display_height, stbir_filter filter)
{
  const Size from = {*width, *height}, to = {display_width, display_height};
  const int alpha = image->layout == LAYOUT_RGBA8, n = alpha ? 4 : 3;
  uint8_t *pixels, *output;
  int resized;

  if (*width == display_width && *height == display_height)
    return NULL;
  if (!(pixels = image->layout == LAYOUT_RGB8 || alpha ? image->pixels : to_rgb(image, *width, *height)))
    return "out of memory";
  if (!(output = malloc((size_t)display_width * display_height * n + 1))) {
    if (pixels != image->pixels)
      free(pixels);
    return "out of memory";
  }
  resized = resize(pixels, from, output, to, alpha ? STBIR_RGBA : STBIR_RGB, filter);
  if (pixels != image->pixels)
    free(pixels);
  if (!resized) {
    free(output);
    return "Codec.Picture.STBIR.resize returned an error";
  }
  free(image->pixels);
  image->pixels = output;
  image->layout = alpha ? LAYOUT_RGBA8 : LAYOUT_RGB8;
  *width = display_width;
  *height = display_height;
  return NULL;
}

typedef struct {
  RowSource source;
  void *context;
  int y;
  uint8_t *row;
} Resized;

static const void *resized_input(void *optional_output, const void *input_ptr, int num_pixels, int x, int y, void *context)
{
  Resized *resized = context;
  uint32_t count;

  (void)optional_output;
  (void)input_ptr;
  (void)num_pixels;
  return resized->source(resized->context, (uint32_t)y, &count) + (size_t)x * 4;
}

static void resized_output(const void *output_ptr, int num_pixels, int x, int y, void *context)
{
  Resized *resized = context;

  if (y != resized->y) {
    resized->row = still_row();
    resized->y = y;
  }
  memcpy(resized->row + (size_t)x * 4, output_ptr, (size_t)num_pixels * 4);
}

const char *resize_rows(uint32_t width, uint32_t height, uint32_t resized_width, uint32_t resized_height, RowSource source, void *context)
{
  Resized resized = {source, context, -1, NULL};
  STBIR_RESIZE request;
  int done;

  stbir_resize_init(&request, NULL, (int)width, (int)height, 0, NULL, (int)resized_width, (int)resized_height, 0, STBIR_RGBA_PM, STBIR_TYPE_UINT8);
  stbir_set_edgemodes(&request, STBIR_EDGE_CLAMP, STBIR_EDGE_CLAMP);
  stbir_set_filters(&request, STBIR_FILTER_DEFAULT, STBIR_FILTER_DEFAULT);
  stbir_set_pixel_callbacks(&request, resized_input, resized_output);
  stbir_set_user_data(&request, &resized);
  resize_whole_rows(1);
  done = stbir_resize_extended(&request);
  resize_whole_rows(0);
  return done ? NULL : "Codec.Picture.STBIR.resize returned an error";
}

static int field(const uint8_t *tiff, size_t size, int little_endian, uint64_t at, int n, uint64_t *value)
{
  int i;

  if (at > size || size - at < (uint64_t)n)
    return 0;
  *value = 0;
  for (i = 0; i < n; i++)
    *value = *value * 256 + tiff[at + (little_endian ? n - 1 - i : i)];
  return 1;
}

int exif_orientation(const uint8_t *tiff, size_t size)
{
  int little_endian;
  uint64_t ifd, entries, k, e, tag, kind, v;

  if (!tiff || size < 2)
    return 1;
  if (!memcmp(tiff, "II", 2))
    little_endian = 1;
  else if (!memcmp(tiff, "MM", 2))
    little_endian = 0;
  else
    return 1;
  if (!field(tiff, size, little_endian, 4, 4, &ifd) || !field(tiff, size, little_endian, ifd, 2, &entries))
    return 1;
  for (k = 0; k < entries; k++) {
    e = ifd + 2 + 12 * k;
    if (field(tiff, size, little_endian, e, 2, &tag) && field(tiff, size, little_endian, e + 2, 2, &kind) && tag == 0x0112 && kind == 3 &&
        field(tiff, size, little_endian, e + 8, 2, &v) && v >= 1 && v <= 8)
      return (int)v;
  }
  return 1;
}

uint8_t *orient(const uint8_t *pixels, uint32_t *width, uint32_t *height, size_t n, int orientation)
{
  const int64_t w = *width, h = *height;
  const int swap = orientation >= 5;
  const int64_t ow = swap ? h : w, oh = swap ? w : h;
  uint8_t *output = malloc((size_t)ow * oh * n + 1);
  int64_t x, y, sx = 0, sy = 0;

  if (!output)
    return NULL;
  for (y = 0; y < oh; y++)
    for (x = 0; x < ow; x++) {
      switch (orientation) {
      case 2:
        sx = w - 1 - x, sy = y;
        break;
      case 3:
        sx = w - 1 - x, sy = h - 1 - y;
        break;
      case 4:
        sx = x, sy = h - 1 - y;
        break;
      case 5:
        sx = y, sy = x;
        break;
      case 6:
        sx = y, sy = h - 1 - x;
        break;
      case 7:
        sx = w - 1 - y, sy = h - 1 - x;
        break;
      case 8:
        sx = w - 1 - y, sy = x;
        break;
      }
      memcpy(output + ((size_t)y * ow + x) * n, pixels + ((size_t)sy * w + sx) * n, n);
    }
  *width = (uint32_t)ow;
  *height = (uint32_t)oh;
  return output;
}

static uint8_t *crop_square(const uint8_t *pixels, uint32_t *width, uint32_t *height, size_t n)
{
  const uint32_t w = *width, h = *height, side = w < h ? w : h, x0 = (w - side) / 2, y0 = (h - side) / 2;
  uint8_t *output = malloc((size_t)side * side * n + 1);
  uint32_t y;

  if (!output)
    return NULL;
  for (y = 0; y < side; y++)
    memcpy(output + (size_t)y * side * n, pixels + ((size_t)(y0 + y) * w + x0) * n, (size_t)side * n);
  *width = *height = side;
  return output;
}

static uint64_t unsigned_be(const uint8_t *p, size_t n)
{
  uint64_t value = 0;
  size_t i;

  for (i = 0; i < n; i++)
    value = value * 256 + p[i];
  return value;
}

static int icc_primaries(const uint8_t *profile, size_t size, int64_t primaries[9])
{
  static const char *const tags[3] = {"rXYZ", "gXYZ", "bXYZ"};
  uint64_t table_size, offset, tag_size, at;
  const uint8_t *table;
  int t, i;

  if (size < 132 || memcmp(profile + 16, "RGB ", 4) || memcmp(profile + 20, "XYZ ", 4))
    return 0;
  table_size = 12 * unsigned_be(profile + 128, 4);
  if (132 + table_size > size)
    return 0;
  table = profile + 132;
  for (t = 0; t < 3; t++) {
    for (at = 0; at < table_size && memcmp(table + at, tags[t], 4); at += 12)
      ;
    if (at >= table_size)
      return 0;
    offset = unsigned_be(table + at + 4, 4);
    tag_size = unsigned_be(table + at + 8, 4);
    if (tag_size < 20 || offset + tag_size > size || memcmp(profile + offset, "XYZ ", 4))
      return 0;
    for (i = 0; i < 3; i++)
      primaries[t * 3 + i] = (int32_t)(uint32_t)unsigned_be(profile + offset + 8 + 4 * i, 4);
  }
  return 1;
}

int display_p3(const uint8_t *icc, size_t icc_size)
{
  int64_t primaries[9], p3[9];
  size_t p3_size;
  const uint8_t *p3_profile = colour_display_p3(&p3_size);
  int i;

  if (!icc || !icc_primaries(icc, icc_size, primaries) || !icc_primaries(p3_profile, p3_size, p3))
    return 0;
  for (i = 0; i < 9; i++)
    if (llabs(primaries[i] - p3[i]) > 2)
      return 0;
  return 1;
}

static int64_t clamp_index(int64_t n, int64_t i)
{
  return i < 0 ? 0 : i > n - 1 ? n - 1 : i;
}

static double convolve(double a, double b, double c, double d, double e)
{
  return sharpen_kernel[0] * a + sharpen_kernel[1] * b + sharpen_kernel[2] * c + sharpen_kernel[3] * d + sharpen_kernel[4] * e;
}

static uint8_t unsharp(uint8_t v, float b)
{
  const int n = v;
  const double s = floor((double)n + SHARPEN_AMOUNT * (double)((float)n - b) + 0.5);

  return (uint8_t)(s < 0 ? 0 : s > 255 ? 255 : s);
}

static void blur_pixels(const uint8_t *row, float *blurred, int64_t w, int64_t channels, int64_t from, int64_t to)
{
  int64_t p, c, t, tap[SHARPEN_TAPS];

  for (p = from; p < to; p++) {
    for (t = 0; t < SHARPEN_TAPS; t++)
      tap[t] = clamp_index(w, p + t - SHARPEN_RADIUS) * channels;
    for (c = 0; c < channels; c++)
      blurred[p * channels + c] = (float)convolve(row[tap[0] + c], row[tap[1] + c], row[tap[2] + c], row[tap[3] + c], row[tap[4] + c]);
  }
}

static void sharpen_samples(uint8_t *samples, const float *const rows[SHARPEN_TAPS], int64_t from, int64_t to)
{
  int64_t x;

  for (x = from; x < to; x++)
    samples[x] = unsharp(samples[x], (float)convolve(rows[0][x], rows[1][x], rows[2][x], rows[3][x], rows[4][x]));
}

#ifdef __wasm_simd128__
static v128_t weighted(v128_t sum, int tap, v128_t value)
{
  return wasm_f64x2_add(sum, wasm_f64x2_mul(wasm_f64x2_splat(sharpen_kernel[tap]), value));
}

static v128_t high_pair(v128_t x)
{
  return wasm_i32x4_shuffle(x, x, 2, 3, 2, 3);
}

static v128_t floats(v128_t low, v128_t high)
{
  return wasm_i32x4_shuffle(wasm_f32x4_demote_f64x2_zero(low), wasm_f32x4_demote_f64x2_zero(high), 0, 1, 4, 5);
}

static void blur8(const uint8_t *row, float *blurred, int64_t channels)
{
  v128_t s0 = wasm_f64x2_splat(0), s1 = s0, s2 = s0, s3 = s0;
  int t;

  for (t = 0; t < SHARPEN_TAPS; t++) {
    const v128_t words = wasm_u16x8_load8x8(row + (t - SHARPEN_RADIUS) * channels);
    const v128_t low = wasm_u32x4_extend_low_u16x8(words), high = wasm_u32x4_extend_high_u16x8(words);

    s0 = weighted(s0, t, wasm_f64x2_convert_low_i32x4(low));
    s1 = weighted(s1, t, wasm_f64x2_convert_low_i32x4(high_pair(low)));
    s2 = weighted(s2, t, wasm_f64x2_convert_low_i32x4(high));
    s3 = weighted(s3, t, wasm_f64x2_convert_low_i32x4(high_pair(high)));
  }
  wasm_v128_store(blurred, floats(s0, s1));
  wasm_v128_store(blurred + 4, floats(s2, s3));
}

static v128_t floored(v128_t x)
{
  const v128_t shift = wasm_f64x2_splat(0x1.8p52);
  const v128_t nearest = wasm_f64x2_sub(wasm_f64x2_add(x, shift), shift);

  return wasm_f64x2_sub(nearest, wasm_v128_and(wasm_f64x2_lt(x, nearest), wasm_f64x2_splat(1)));
}

static v128_t unsharpened(v128_t n, v128_t d)
{
  const v128_t s = floored(wasm_f64x2_add(
      wasm_f64x2_add(wasm_f64x2_convert_low_i32x4(n), wasm_f64x2_mul(wasm_f64x2_splat(SHARPEN_AMOUNT), wasm_f64x2_promote_low_f32x4(d))),
      wasm_f64x2_splat(0.5)));

  return wasm_f64x2_add(wasm_f64x2_pmin(wasm_f64x2_pmax(s, wasm_f64x2_splat(0)), wasm_f64x2_splat(255)), wasm_f64x2_splat(0x1.8p52));
}

static void sharpen4(uint8_t *samples, const float *const rows[SHARPEN_TAPS], int64_t x)
{
  const v128_t n = wasm_u32x4_extend_low_u16x8(wasm_u16x8_extend_low_u8x16(wasm_v128_load32_zero(samples + x)));
  v128_t low = wasm_f64x2_splat(0), high = low, d, s;
  int t;

  for (t = 0; t < SHARPEN_TAPS; t++) {
    const v128_t blurred = wasm_v128_load(rows[t] + x);

    low = weighted(low, t, wasm_f64x2_promote_low_f32x4(blurred));
    high = weighted(high, t, wasm_f64x2_promote_low_f32x4(high_pair(blurred)));
  }
  d = wasm_f32x4_sub(wasm_f32x4_convert_i32x4(n), floats(low, high));
  s = wasm_i32x4_shuffle(unsharpened(n, d), unsharpened(high_pair(n), high_pair(d)), 0, 2, 4, 6);
  wasm_v128_store32_lane(samples + x, wasm_u8x16_narrow_i16x8(wasm_i16x8_narrow_i32x4(s, s), wasm_i16x8_splat(0)), 0);
}
#endif

static void blur_row(const uint8_t *row, float *blurred, int64_t w, int64_t channels)
{
  int64_t from = 0;
#ifdef __wasm_simd128__
  const int64_t first = SHARPEN_RADIUS * channels, last = (w - SHARPEN_RADIUS) * channels;
  int64_t x;

  if (last - first >= 8) {
    blur_pixels(row, blurred, w, channels, 0, SHARPEN_RADIUS);
    for (x = first; x < last - 8; x += 8)
      blur8(row + x, blurred + x, channels);
    blur8(row + last - 8, blurred + last - 8, channels);
    from = w - SHARPEN_RADIUS;
  }
#endif
  blur_pixels(row, blurred, w, channels, from, w);
}

static void sharpen_row(uint8_t *samples, const float *const rows[SHARPEN_TAPS], int64_t stride)
{
  int64_t from = 0;
#ifdef __wasm_simd128__
  for (; from + 4 <= stride; from += 4)
    sharpen4(samples, rows, from);
#endif
  sharpen_samples(samples, rows, from, stride);
}

static int sharpen(uint8_t *samples, Size size, size_t channels)
{
  const int64_t w = size.width, h = size.height, stride = (int64_t)channels * w;
  float *rows = malloc(sizeof(float) * SHARPEN_TAPS * (size_t)stride + 1);
  const float *row[SHARPEN_TAPS];
  int64_t r, y, t;

  if (!rows)
    return 0;
#define ROW_START(r) (((r) % SHARPEN_TAPS) * stride)
  for (r = 0; r < (h < SHARPEN_RADIUS ? h : SHARPEN_RADIUS); r++)
    blur_row(samples + r * stride, rows + ROW_START(r), w, (int64_t)channels);
  for (y = 0; y < h; y++) {
    if (y + SHARPEN_RADIUS < h) {
      r = y + SHARPEN_RADIUS;
      blur_row(samples + r * stride, rows + ROW_START(r), w, (int64_t)channels);
    }
    for (t = 0; t < SHARPEN_TAPS; t++)
      row[t] = rows + ROW_START(clamp_index(h, y + t - SHARPEN_RADIUS));
    sharpen_row(samples + y * stride, row, stride);
  }
#undef ROW_START
  free(rows);
  return 1;
}

static int same_size(Size a, Size b)
{
  return a.width == b.width && a.height == b.height;
}

static uint8_t *scale_rgb8(const uint8_t *rgb, Size from, Size to)
{
  uint8_t *output = malloc((size_t)to.width * to.height * 3 + 1);

  if (!output)
    return NULL;
  if (!resize(rgb, from, output, to, STBIR_RGB, STBIR_FILTER_CATMULLROM) || !sharpen(output, to, 3)) {
    free(output);
    return NULL;
  }
  return output;
}

static uint8_t *scale_rgba8(Fit *fit, Size to)
{
  const size_t count = (size_t)fit->size.width * fit->size.height;
  uint8_t *output;
  size_t i, j;
  uint8_t a;

  if (!fit->premultiplied) {
    if (!(fit->premultiplied = malloc(count * 4 + 1)))
      return NULL;
    for (i = 0; i < count; i++) {
      a = fit->rgba[i * 4 + 3];
      for (j = 0; j < 3; j++)
        fit->premultiplied[i * 4 + j] = premultiplied(fit->rgba[i * 4 + j], a);
      fit->premultiplied[i * 4 + 3] = a;
    }
  }
  if (!(output = malloc((size_t)to.width * to.height * 4 + 1)))
    return NULL;
  if (!resize(fit->premultiplied, fit->size, output, to, STBIR_RGBA_PM, STBIR_FILTER_CATMULLROM) || !sharpen(output, to, 4)) {
    free(output);
    return NULL;
  }
  unpremultiply(output, (size_t)to.width * to.height);
  return output;
}

static int64_t encoded_length(const Fit *fit, size_t size)
{
  return fit->uri ? 4 * (((int64_t)size + 2) / 3) : (int64_t)size;
}

static int64_t output_length(const Fit *fit, size_t size)
{
  return (fit->uri ? DATA_URI_PREFIX : 0) + encoded_length(fit, size);
}

static const char *encode_jpeg(Fit *fit, const uint8_t *rgb, Size size, int quality, Encoded *encoded)
{
  static char error[JMSG_LENGTH_MAX];
  unsigned char *jpeg = NULL;
  size_t jpeg_size = 0;

  if (jpeg_turbo_encode(rgb, (int)size.width, (int)size.height, TJPF_RGB, quality, fit->icc, (unsigned int)fit->icc_size, &jpeg, &jpeg_size, error)) {
    free(jpeg);
    return error;
  }
  encoded->bytes = jpeg;
  encoded->size = jpeg_size;
  encoded->length = output_length(fit, jpeg_size);
  return NULL;
}

static const char *encode_png(const Fit *fit, const uint8_t *rgba, Size size, int filtering, Encoded *encoded)
{
  spng_ctx *ctx = spng_ctx_new(SPNG_CTX_ENCODER);
  struct spng_ihdr ihdr;
  struct spng_iccp iccp;
  void *png;
  size_t png_size;
  int rc;

  if (!ctx)
    return "out of memory";
  memset(&ihdr, 0, sizeof(ihdr));
  ihdr.width = (uint32_t)size.width;
  ihdr.height = (uint32_t)size.height;
  ihdr.bit_depth = 8;
  ihdr.color_type = SPNG_COLOR_TYPE_TRUECOLOR_ALPHA;
  if (!(rc = spng_set_option(ctx, SPNG_ENCODE_TO_BUFFER, 1)) && !(rc = spng_set_option(ctx, SPNG_IMG_COMPRESSION_LEVEL, 9)) &&
      (filtering || !(rc = spng_set_option(ctx, SPNG_FILTER_CHOICE, SPNG_DISABLE_FILTERING))) && !(rc = spng_set_ihdr(ctx, &ihdr))) {
    if (fit->icc) {
      memset(&iccp, 0, sizeof(iccp));
      memcpy(iccp.profile_name, "ICC Profile", 11);
      iccp.profile_len = fit->icc_size;
      iccp.profile = (char *)fit->icc;
      rc = spng_set_iccp(ctx, &iccp);
    }
    if (!rc)
      rc = spng_encode_image(ctx, rgba, (size_t)size.width * size.height * 4, SPNG_FMT_PNG, SPNG_ENCODE_FINALIZE);
  }
  if (rc || !(png = spng_get_png_buffer(ctx, &png_size, &rc))) {
    spng_ctx_free(ctx);
    return spng_strerror(rc);
  }
  spng_ctx_free(ctx);
  encoded->bytes = png;
  encoded->size = png_size;
  encoded->length = output_length(fit, png_size);
  return NULL;
}

static void forget(Encoded *encoded)
{
  free(encoded->bytes);
  encoded->bytes = NULL;
}

static const uint8_t *largest_rgb(Fit *fit)
{
  if (!fit->largest)
    fit->largest = same_size(fit->largest_size, fit->size) ? fit->rgb : scale_rgb8(fit->rgb, fit->size, fit->largest_size);
  return fit->largest;
}

static const char *encode_at(Fit *fit, uint32_t format, Size size, Encoded *encoded)
{
  Encoded unfiltered = {0}, filtered = {0};
  const char *error;
  const uint8_t *largest;
  uint8_t *pixels;

  if (format == FORMAT_JPEG) {
    if (same_size(size, fit->largest_size))
      return (largest = largest_rgb(fit)) ? encode_jpeg(fit, largest, size, fit->quality, encoded) : "out of memory";
    if (same_size(size, fit->size))
      return encode_jpeg(fit, fit->rgb, size, fit->quality, encoded);
    if (!(pixels = scale_rgb8(fit->rgb, fit->size, size)))
      return "out of memory";
    error = encode_jpeg(fit, pixels, size, fit->quality, encoded);
    free(pixels);
    return error;
  }
  if (same_size(size, fit->size))
    pixels = NULL;
  else if (!(pixels = scale_rgba8(fit, size)))
    return "out of memory";
  if ((error = encode_png(fit, pixels ? pixels : fit->rgba, size, 0, &unfiltered)) ||
      (error = encode_png(fit, pixels ? pixels : fit->rgba, size, 1, &filtered))) {
    forget(&unfiltered);
    free(pixels);
    return error;
  }
  free(pixels);
  if (filtered.size < unfiltered.size) {
    forget(&unfiltered);
    *encoded = filtered;
  } else {
    forget(&filtered);
    *encoded = unfiltered;
  }
  return NULL;
}

typedef struct {
  int64_t width, length;
} Tried;

typedef struct {
  Fit *fit;
  uint32_t format;
  int64_t max_size, lw, lh;
  double limit, target;
  Tried tried[8];
  int count;
} Search;

static Size size_of(const Search *search, int64_t w)
{
  const double h = floor((double)(w * search->lh) / (double)search->lw + 0.5);
  const Size size = {w, h < 1 ? 1 : (int64_t)h};

  return size;
}

static double pixels_of(const Search *search, int64_t w)
{
  const Size size = size_of(search, w);

  return (double)(size.width * size.height);
}

static int64_t width_for(const Search *search, double p)
{
  const int64_t w = (int64_t)rint(sqrt(p * (double)search->lw / (double)search->lh));

  return w > search->lw ? search->lw : w < 1 ? 1 : w;
}

static int fits(const Search *search, int64_t length)
{
  return length <= search->max_size;
}

static double slope(const Search *search)
{
  const Tried *t2, *t1;
  double a;

  if (search->count < 2)
    return 0.85;
  t2 = &search->tried[search->count - 1];
  t1 = &search->tried[search->count - 2];
  if (t1->width == t2->width || t1->length == t2->length)
    return 0.85;
  a = log((double)t2->length / (double)t1->length) / log(pixels_of(search, t2->width) / pixels_of(search, t1->width));
  return a >= 0.4 && a <= 1.3 ? a : 0.85;
}

static int next_width(const Search *search, int64_t w, int64_t length, int64_t *next)
{
  const int64_t predicted = width_for(search, pixels_of(search, w) * pow(search->target / (double)length, 1 / slope(search)));
  int64_t lo = 0, hi = search->lw + 1;
  int i, known = 0;

  if (search->count >= 8)
    return 0;
  for (i = 0; i < search->count; i++)
    known |= search->tried[i].width == predicted;
  if (!known) {
    *next = predicted;
    return 1;
  }
  for (i = 0; i < search->count; i++)
    if (fits(search, search->tried[i].length) && search->tried[i].width > lo)
      lo = search->tried[i].width;
  for (i = 0; i < search->count; i++)
    if (!fits(search, search->tried[i].length) && search->tried[i].width > lo && search->tried[i].width < hi)
      hi = search->tried[i].width;
  if (hi - lo > 1) {
    *next = (lo + hi) / 2;
    return 1;
  }
  return 0;
}

static const char *fit_size(Search *search, int first, double first_pixels, Size *size, Encoded *result)
{
  Encoded encoded, best = {0};
  int64_t w = first ? width_for(search, first_pixels) : search->lw, best_width = 0, next;
  const char *error;
  int i;

  for (;;) {
    if ((error = encode_at(search->fit, search->format, size_of(search, w), &encoded))) {
      forget(&best);
      return error;
    }
    search->tried[search->count].width = w;
    search->tried[search->count].length = encoded.length;
    search->count++;
    if (fits(search, encoded.length) && ((double)encoded.length >= MIN_FILL * search->limit || w == search->lw)) {
      forget(&best);
      *size = size_of(search, w);
      *result = encoded;
      return NULL;
    }
    if (fits(search, encoded.length) && w > best_width) {
      forget(&best);
      best = encoded;
      best_width = w;
    } else {
      forget(&encoded);
    }
    if (!next_width(search, w, encoded.length, &next))
      break;
    w = next;
  }
  if (best.bytes) {
    *size = size_of(search, best_width);
    *result = best;
    return NULL;
  }
  w = search->tried[0].width;
  for (i = 1; i < search->count; i++)
    if (search->tried[i].width < w)
      w = search->tried[i].width;
  while (w >= 2) {
    w /= 2;
    if ((error = encode_at(search->fit, search->format, size_of(search, w), &encoded)))
      return error;
    if (fits(search, encoded.length)) {
      *size = size_of(search, w);
      *result = encoded;
      return NULL;
    }
    forget(&encoded);
  }
  return does_not_fit;
}

static const char *bisect(Fit *fit, int64_t max_size, Encoded *result, int bad)
{
  int good = fit->quality, m;
  Encoded encoded;
  const char *error;
  const uint8_t *largest = largest_rgb(fit);

  if (!largest)
    return "out of memory";
  while (bad - good > 1) {
    m = (good + bad) / 2;
    if ((error = encode_jpeg(fit, largest, fit->largest_size, m, &encoded)))
      return error;
    if (encoded.length < max_size) {
      forget(result);
      *result = encoded;
      good = m;
    } else if (encoded.length == max_size) {
      forget(result);
      *result = encoded;
      return NULL;
    } else {
      forget(&encoded);
      bad = m;
    }
  }
  return NULL;
}

static double data_bytes(const Fit *fit, double target)
{
  return fit->uri ? 0.75 * (target - DATA_URI_PREFIX > 0 ? target - DATA_URI_PREFIX : 0) : target;
}

static double pixels_for(const Fit *fit, double bits_per_pixel, double target)
{
  return 8 * data_bytes(fit, target) / bits_per_pixel;
}

static int alpha_format(const Image *image, uint32_t width, uint32_t height)
{
  size_t i;

  if (image->layout != LAYOUT_RGBA8)
    return 0;
  for (i = 3; i < (size_t)width * height * 4; i += 4)
    if (image->pixels[i] != 255)
      return 1;
  return 0;
}

static const char *fit_image(const Image *image, uint32_t width, uint32_t height, int p3, uint32_t request, int64_t max_size, PreparedImage *prepared)
{
  Fit fit = {0};
  Search search = {0};
  Size largest, size;
  Encoded encoded = {0};
  const char *error = NULL;
  size_t icc_size;
  const uint8_t *icc = colour_display_p3(&icc_size);
  int halvings;

  if (width > SANDBOX_MAX_SIDE || height > SANDBOX_MAX_SIDE || !display_size(width, height, SANDBOX_DISPLAY_SIDE, &halvings, &largest))
    return does_not_fit;
  fit.uri = (request & PREPARE_DATA_URI) != 0;
  switch (request & ~PREPARE_DATA_URI) {
  case PREPARE_JPEG:
    prepared->format = FORMAT_JPEG;
    break;
  case PREPARE_PNG:
    prepared->format = FORMAT_PNG;
    break;
  default:
    prepared->format = alpha_format(image, width, height) ? FORMAT_PNG : FORMAT_JPEG;
  }
  if (p3 && encoded_length(&fit, icc_size) <= max_size / 10) {
    fit.icc = icc;
    fit.icc_size = icc_size;
  }
  fit.quality = fit.uri ? 20 : 65;
  fit.size.width = width;
  fit.size.height = height;
  fit.largest_size = largest;
  search.fit = &fit;
  search.format = prepared->format;
  search.max_size = max_size;
  search.lw = largest.width;
  search.lh = largest.height;
  search.limit = (double)max_size;
  search.target = sqrt(MIN_FILL) * search.limit;
  if (prepared->format == FORMAT_JPEG) {
    if (!(fit.rgb = image->layout == LAYOUT_RGB8 ? image->pixels : to_rgb(image, width, height)))
      return "out of memory";
    error = fit_size(&search, 1, pixels_for(&fit, fit.uri ? 0.35 : 0.9, search.target), &size, &encoded);
    if (!error && same_size(size, largest) && (double)encoded.length < MIN_FILL * (double)max_size)
      error = bisect(&fit, max_size, &encoded, 96);
    if (fit.largest != fit.rgb)
      free((uint8_t *)fit.largest);
    if (fit.rgb != image->pixels)
      free((uint8_t *)fit.rgb);
  } else {
    if (!(fit.rgba = image->layout == LAYOUT_RGBA8 ? image->pixels : to_rgba(image, width, height)))
      return "out of memory";
    error = fit_size(&search, fit.uri, fit.uri ? pixels_for(&fit, 8, search.target) : 0, &size, &encoded);
    free(fit.premultiplied);
    if (fit.rgba != image->pixels)
      free((uint8_t *)fit.rgba);
  }
  if (error) {
    forget(&encoded);
    return error;
  }
  prepared->bytes = encoded.bytes;
  prepared->size = encoded.size;
  return NULL;
}

const char *prepare_image(Image *image, uint32_t width, uint32_t height, uint32_t display_width, uint32_t display_height, uint32_t orientation, int square,
                          int fitted, uint32_t count, const uint32_t *requests, const uint32_t *max_sizes, PreparedImage *prepared, const char **errors)
{
  size_t n;
  int p3;
  uint8_t *pixels;
  const char *error;
  uint32_t i;

  if (!channels(image->layout))
    return "unsupported pixel layout";
  if ((error = resize_to_size(image, &width, &height, display_width, display_height, fitted ? STBIR_FILTER_CATMULLROM : STBIR_FILTER_DEFAULT)))
    return error;
  n = channels(image->layout);
  if (orientation >= 2 && orientation <= 8) {
    if (!(pixels = orient(image->pixels, &width, &height, n, (int)orientation)))
      return "out of memory";
    free(image->pixels);
    image->pixels = pixels;
  }
  p3 = display_p3(image->icc, image->icc_size);
  if (square && width != height) {
    if (!(pixels = crop_square(image->pixels, &width, &height, n)))
      return "out of memory";
    free(image->pixels);
    image->pixels = pixels;
  }
  for (i = 0; i < count; i++)
    errors[i] = fit_image(image, width, height, p3, requests[i], (int64_t)max_sizes[i], &prepared[i]);
  return NULL;
}
