#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "jpeg_turbo_encode.h"
#include "spng.h"
#include "stb_image_resize.h"
#include "turbojpeg.h"

#define MIN_FILL 0.97
#define SHARPEN_TAPS 5
#define SHARPEN_RADIUS 2
#define SHARPEN_AMOUNT 0.5
#define SHARPEN_SIGMA 0.6
#define RESIZE_LIMIT ((int64_t)1 << 31)
#define MAX_TRIED 8

static const char *const does_not_fit = "image does not fit";
static const char *const out_of_memory = "out of memory";
static const char *const resize_failed = "image resize failed";

typedef struct {
  int64_t width, height;
} Size;

typedef struct {
  uint8_t *bytes;
  size_t size;
  int64_t length;
} Encoded;

typedef struct {
  const uint8_t *pixels;
  uint8_t *rgb;
  Size size;
  int png;
  int channels;
  int uri;
  int64_t uri_prefix;
  const uint8_t *icc;
  size_t icc_size;
  int quality;
  const uint8_t *largest;
  uint8_t *largest_scaled;
  Size largest_size;
  uint8_t *premultiplied;
  char *error;
  size_t error_size;
} Fit;

typedef struct {
  int64_t width, length;
} Tried;

typedef struct {
  Fit *fit;
  int64_t max_size, lw, lh;
  double limit, target;
  Tried tried[MAX_TRIED];
  int count;
} Search;

static int same_size(Size a, Size b)
{
  return a.width == b.width && a.height == b.height;
}

static int64_t clamp_index(int64_t n, int64_t i)
{
  return i < 0 ? 0 : i > n - 1 ? n - 1 : i;
}

static double convolve(const double *k, double a, double b, double c, double d, double e)
{
  return k[0] * a + k[1] * b + k[2] * c + k[3] * d + k[4] * e;
}

static uint8_t unsharp(uint8_t v, float b)
{
  const int n = v;
  const double s = floor((double)n + SHARPEN_AMOUNT * (double)((float)n - b) + 0.5);

  return (uint8_t)(s < 0 ? 0 : s > 255 ? 255 : s);
}

static void blur_row(const uint8_t *row, float *blurred, int64_t w, int64_t channels, const double *k)
{
  int64_t p, c, t, tap[SHARPEN_TAPS];

  for (p = 0; p < w; p++) {
    for (t = 0; t < SHARPEN_TAPS; t++)
      tap[t] = clamp_index(w, p + t - SHARPEN_RADIUS) * channels;
    for (c = 0; c < channels; c++)
      blurred[p * channels + c] = (float)convolve(k, row[tap[0] + c], row[tap[1] + c], row[tap[2] + c], row[tap[3] + c], row[tap[4] + c]);
  }
}

static void sharpen_row(uint8_t *samples, const float *const rows[SHARPEN_TAPS], int64_t stride, const double *k)
{
  int64_t x;

  for (x = 0; x < stride; x++)
    samples[x] = unsharp(samples[x], (float)convolve(k, rows[0][x], rows[1][x], rows[2][x], rows[3][x], rows[4][x]));
}

static float *row_start(float *rows, int64_t r, int64_t stride)
{
  return rows + (r % SHARPEN_TAPS) * stride;
}

static void sharpen_kernel(double k[SHARPEN_TAPS])
{
  double d, sum = 0;
  int t;

  for (t = 0; t < SHARPEN_TAPS; t++) {
    d = t - SHARPEN_RADIUS;
    k[t] = exp(-d * d / (2 * SHARPEN_SIGMA * SHARPEN_SIGMA));
    sum += k[t];
  }
  for (t = 0; t < SHARPEN_TAPS; t++)
    k[t] /= sum;
}

static int sharpen(uint8_t *samples, Size size, int64_t channels)
{
  const int64_t w = size.width, h = size.height, stride = channels * w;
  float *rows = malloc(sizeof(float) * SHARPEN_TAPS * (size_t)stride + 1);
  const float *row[SHARPEN_TAPS];
  double k[SHARPEN_TAPS];
  int64_t r, y, t;

  if (!rows)
    return 0;
  sharpen_kernel(k);
  for (r = 0; r < (h < SHARPEN_RADIUS ? h : SHARPEN_RADIUS); r++)
    blur_row(samples + r * stride, row_start(rows, r, stride), w, channels, k);
  for (y = 0; y < h; y++) {
    if (y + SHARPEN_RADIUS < h)
      blur_row(samples + (y + SHARPEN_RADIUS) * stride, row_start(rows, y + SHARPEN_RADIUS, stride), w, channels, k);
    for (t = 0; t < SHARPEN_TAPS; t++)
      row[t] = row_start(rows, clamp_index(h, y + t - SHARPEN_RADIUS), stride);
    sharpen_row(samples + y * stride, row, stride, k);
  }
  free(rows);
  return 1;
}

static uint8_t premultiplied(uint32_t value, uint32_t alpha)
{
  return (uint8_t)((value * alpha + 127) / 255);
}

static void premultiply(const uint8_t *rgba, uint8_t *output, size_t count)
{
  size_t i;

  for (i = 0; i < count; i++, rgba += 4, output += 4) {
    output[0] = premultiplied(rgba[0], rgba[3]);
    output[1] = premultiplied(rgba[1], rgba[3]);
    output[2] = premultiplied(rgba[2], rgba[3]);
    output[3] = rgba[3];
  }
}

static void drop_alpha(const uint8_t *rgba, uint8_t *rgb, size_t count)
{
  size_t i;

  for (i = 0; i < count; i++, rgba += 4, rgb += 3) {
    rgb[0] = rgba[0];
    rgb[1] = rgba[1];
    rgb[2] = rgba[2];
  }
}

static void unpremultiply(uint8_t *pixels, size_t count)
{
  size_t i;
  int c;

  for (i = 0; i < count; i++, pixels += 4)
    for (c = 0; c < 3; c++)
      pixels[c] = pixels[3] ? (uint8_t)(pixels[c] >= pixels[3] ? 255 : (pixels[c] * 255u + pixels[3] / 2u) / pixels[3]) : 0;
}

static int64_t filter_width(double scale)
{
  return (int64_t)ceil(4 / scale) + 4;
}

static int resize(const uint8_t *input, Size from, uint8_t *output, Size to, int64_t channels)
{
  const int64_t w = from.width, h = from.height, w2 = to.width, h2 = to.height;
  const int alpha = channels == 4;
  int64_t fw, fh;

  if (w <= 0 || h <= 0 || w2 <= 0 || h2 <= 0)
    return 0;
  fw = filter_width((double)w2 / (double)w);
  fh = filter_width((double)h2 / (double)h);
  if (24 * (w + w2 + fw) + 24 * (h + h2 + fh) + 4 * channels * (w + fw) + 4 * channels * w2 * (fh + 3) >= RESIZE_LIMIT ||
      channels * w2 * h2 >= RESIZE_LIMIT)
    return 0;
  return stbir_resize_region(input, (int)w, (int)h, 0, output, (int)w2, (int)h2, 0, STBIR_TYPE_UINT8, (int)channels,
                             alpha ? 3 : STBIR_ALPHA_CHANNEL_NONE, alpha ? STBIR_FLAG_ALPHA_PREMULTIPLIED : 0, STBIR_EDGE_CLAMP,
                             STBIR_EDGE_CLAMP, STBIR_FILTER_CATMULLROM, STBIR_FILTER_CATMULLROM, STBIR_COLORSPACE_LINEAR, NULL, 0, 0, 1,
                             1);
}

static const char *scale(const uint8_t *input, Size from, uint8_t *output, Size to, int64_t channels)
{
  if (!resize(input, from, output, to, channels))
    return resize_failed;
  if (!sharpen(output, to, channels))
    return out_of_memory;
  if (channels == 4)
    unpremultiply(output, (size_t)to.width * to.height);
  return NULL;
}

const char *image_scale(const uint8_t *pixels, int64_t width, int64_t height, int64_t channels, uint8_t **premultiplied_copy,
                        int64_t scaled_width, int64_t scaled_height, uint8_t *output)
{
  const Size from = {width, height}, to = {scaled_width, scaled_height};
  const size_t count = (size_t)width * height;

  if (same_size(from, to)) {
    memcpy(output, pixels, count * (size_t)channels);
    return NULL;
  }
  if (channels == 4 && !*premultiplied_copy) {
    if (!(*premultiplied_copy = malloc(count * 4 + 1)))
      return out_of_memory;
    premultiply(pixels, *premultiplied_copy, count);
  }
  return scale(channels == 4 ? *premultiplied_copy : pixels, from, output, to, channels);
}

static const char *scaled(Fit *fit, Size to, uint8_t **output)
{
  uint8_t *pixels;
  const char *error;

  if (!(pixels = malloc((size_t)to.width * to.height * fit->channels + 1)))
    return out_of_memory;
  if ((error = image_scale(fit->pixels, fit->size.width, fit->size.height, fit->channels, &fit->premultiplied, to.width, to.height,
                           pixels))) {
    free(pixels);
    return error;
  }
  *output = pixels;
  return NULL;
}

static int64_t output_length(const Fit *fit, size_t size)
{
  return fit->uri ? fit->uri_prefix + 4 * (((int64_t)size + 2) / 3) : (int64_t)size;
}

static void forget(Encoded *encoded)
{
  free(encoded->bytes);
  encoded->bytes = NULL;
}

static const char *encode_jpeg(Fit *fit, const uint8_t *rgb, Size size, int quality, Encoded *encoded)
{
  char error[JPEG_TURBO_ENCODE_ERROR_LENGTH];
  unsigned char *jpeg = NULL;
  size_t jpeg_size = 0;

  if (jpeg_turbo_encode(rgb, (int)size.width, (int)size.height, TJPF_RGB, quality, fit->icc, (unsigned int)fit->icc_size, &jpeg, &jpeg_size,
                        error)) {
    snprintf(fit->error, fit->error_size, "%s", error);
    return fit->error;
  }
  encoded->bytes = jpeg;
  encoded->size = jpeg_size;
  encoded->length = output_length(fit, jpeg_size);
  return NULL;
}

static const char *encode_png(const Fit *fit, const uint8_t *rgba, Size size, int filtering, Encoded *encoded)
{
  spng_ctx *ctx = spng_ctx_new(SPNG_CTX_ENCODER);
  struct spng_ihdr ihdr = {0};
  struct spng_iccp iccp = {0};
  size_t length = 0;
  void *png = NULL;
  int rc;

  if (!ctx)
    return out_of_memory;
  ihdr.width = (uint32_t)size.width;
  ihdr.height = (uint32_t)size.height;
  ihdr.bit_depth = 8;
  ihdr.color_type = SPNG_COLOR_TYPE_TRUECOLOR_ALPHA;
  strcpy(iccp.profile_name, "ICC Profile");
  iccp.profile_len = fit->icc_size;
  iccp.profile = (char *)fit->icc;
  if ((rc = spng_set_option(ctx, SPNG_ENCODE_TO_BUFFER, 1)) || (rc = spng_set_option(ctx, SPNG_IMG_COMPRESSION_LEVEL, 9)) ||
      (!filtering && (rc = spng_set_option(ctx, SPNG_FILTER_CHOICE, SPNG_DISABLE_FILTERING))) || (rc = spng_set_ihdr(ctx, &ihdr)) ||
      (fit->icc && (rc = spng_set_iccp(ctx, &iccp))) ||
      (rc = spng_encode_image(ctx, rgba, (size_t)size.width * size.height * 4, SPNG_FMT_PNG, SPNG_ENCODE_FINALIZE)) ||
      !(png = spng_get_png_buffer(ctx, &length, &rc))) {
    spng_ctx_free(ctx);
    return spng_strerror(rc);
  }
  spng_ctx_free(ctx);
  encoded->bytes = png;
  encoded->size = length;
  encoded->length = output_length(fit, length);
  return NULL;
}

static const char *encode_smaller_png(const Fit *fit, const uint8_t *rgba, Size size, Encoded *encoded)
{
  Encoded unfiltered = {0}, filtered = {0};
  const char *error;

  if ((error = encode_png(fit, rgba, size, 0, &unfiltered)))
    return error;
  if ((error = encode_png(fit, rgba, size, 1, &filtered))) {
    forget(&unfiltered);
    return error;
  }
  if (filtered.size < unfiltered.size) {
    forget(&unfiltered);
    *encoded = filtered;
  } else {
    forget(&filtered);
    *encoded = unfiltered;
  }
  return NULL;
}

static const char *largest_rgb(Fit *fit)
{
  const char *error;

  if (fit->largest)
    return NULL;
  if (same_size(fit->largest_size, fit->size)) {
    fit->largest = fit->pixels;
    return NULL;
  }
  if ((error = scaled(fit, fit->largest_size, &fit->largest_scaled)))
    return error;
  fit->largest = fit->largest_scaled;
  return NULL;
}

static const char *encode_at(Fit *fit, Size size, Encoded *encoded)
{
  uint8_t *pixels = NULL;
  const char *error;

  if (!fit->png && same_size(size, fit->largest_size))
    return (error = largest_rgb(fit)) ? error : encode_jpeg(fit, fit->largest, size, fit->quality, encoded);
  if (!same_size(size, fit->size) && (error = scaled(fit, size, &pixels)))
    return error;
  error = fit->png ? encode_smaller_png(fit, pixels ? pixels : fit->pixels, size, encoded)
                   : encode_jpeg(fit, pixels ? pixels : fit->pixels, size, fit->quality, encoded);
  free(pixels);
  return error;
}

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
  const double w = rint(sqrt(p * (double)search->lw / (double)search->lh));

  return w > (double)search->lw ? search->lw : w < 1 ? 1 : (int64_t)w;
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

  if (search->count >= MAX_TRIED)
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
    if ((error = encode_at(search->fit, size_of(search, w), &encoded))) {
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
    if ((error = encode_at(search->fit, size_of(search, w), &encoded)))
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

  if ((error = largest_rgb(fit)))
    return error;
  while (bad - good > 1) {
    m = (good + bad) / 2;
    if ((error = encode_jpeg(fit, fit->largest, fit->largest_size, m, &encoded)))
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

static double pixels_for(const Fit *fit, double bits_per_pixel, double target)
{
  const double data = fit->uri ? 0.75 * (target - (double)fit->uri_prefix > 0 ? target - (double)fit->uri_prefix : 0) : target;

  return 8 * data / bits_per_pixel;
}

const char *image_fit(const uint8_t *pixels, int64_t width, int64_t height, int64_t channels, int png, int quality, double first_bits_per_pixel,
                      int uri, int64_t uri_prefix, int64_t largest_width, int64_t largest_height, const uint8_t *icc, size_t icc_size,
                      int64_t max_size, uint8_t **bytes, size_t *size, char *error, size_t error_size)
{
  Fit fit = {0};
  Search search = {0};
  Size fitted;
  Encoded encoded = {0};
  const char *e;

  fit.pixels = pixels;
  fit.size.width = width;
  fit.size.height = height;
  fit.png = png;
  fit.channels = png ? 4 : 3;
  if (channels > fit.channels) {
    if (!(fit.rgb = malloc((size_t)width * height * 3 + 1)))
      return out_of_memory;
    drop_alpha(pixels, fit.rgb, (size_t)width * height);
    fit.pixels = fit.rgb;
  }
  fit.uri = uri;
  fit.uri_prefix = uri_prefix;
  fit.icc = icc;
  fit.icc_size = icc_size;
  fit.quality = quality;
  fit.largest_size.width = largest_width;
  fit.largest_size.height = largest_height;
  fit.error = error;
  fit.error_size = error_size;
  search.fit = &fit;
  search.max_size = max_size;
  search.lw = largest_width;
  search.lh = largest_height;
  search.limit = (double)max_size;
  search.target = sqrt(MIN_FILL) * search.limit;
  e = fit_size(&search, first_bits_per_pixel > 0, first_bits_per_pixel > 0 ? pixels_for(&fit, first_bits_per_pixel, search.target) : 0, &fitted,
               &encoded);
  if (!png && !e && same_size(fitted, fit.largest_size) && (double)encoded.length < MIN_FILL * (double)max_size)
    e = bisect(&fit, max_size, &encoded, 96);
  free(fit.rgb);
  free(fit.largest_scaled);
  free(fit.premultiplied);
  if (e) {
    forget(&encoded);
    return e;
  }
  *bytes = encoded.bytes;
  *size = encoded.size;
  return NULL;
}

static int64_t source_pixel(int orientation, int64_t w, int64_t h, int64_t x, int64_t y)
{
  switch (orientation) {
  case 2:
    return y * w + w - 1 - x;
  case 3:
    return (h - 1 - y) * w + w - 1 - x;
  case 4:
    return (h - 1 - y) * w + x;
  case 5:
    return x * w + y;
  case 6:
    return (h - 1 - x) * w + y;
  case 7:
    return (h - 1 - x) * w + w - 1 - y;
  case 8:
    return x * w + w - 1 - y;
  default:
    return y * w + x;
  }
}

void image_orient(const uint8_t *pixels, int64_t width, int64_t height, int64_t pixel_size, int orientation, uint8_t *oriented)
{
  const int64_t w = orientation >= 5 ? height : width, h = orientation >= 5 ? width : height;
  const uint8_t *source;
  int64_t x, y, b;

  for (y = 0; y < h; y++)
    for (x = 0; x < w; x++, oriented += pixel_size) {
      source = pixels + source_pixel(orientation, width, height, x, y) * pixel_size;
      for (b = 0; b < pixel_size; b++)
        oriented[b] = source[b];
    }
}

int image_opaque(const uint8_t *samples, size_t size, size_t pixel_size, size_t alpha_size)
{
  size_t i;

  for (i = pixel_size - alpha_size; i < size; i += pixel_size)
    if ((samples[i] & samples[i + alpha_size - 1]) != 0xFF)
      return 0;
  return 1;
}
