#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <wasm_simd128.h>
#include "png_rows.h"

_Static_assert(SANDBOX_MAX_SIDE <= UINT16_MAX, "a scaled width fits the 16-bit weights of add_pixels4");

struct span {
  uint32_t first;
  uint32_t weight;
};

struct scaler {
  uint32_t width;
  uint32_t height;
  uint32_t scaled_width;
  uint32_t scaled_height;
  int channels;
  struct span *columns;
  uint32_t *row_sums;
  uint64_t *sums;
  uint64_t *next_sums;
  uint32_t row;
  unsigned char *out;
  PngRows rows;
  void *context;
};

static struct span span_of(uint32_t i, uint32_t side, uint32_t scaled)
{
  uint64_t start = (uint64_t)i * scaled, end = start + scaled;
  uint32_t first = (uint32_t)(start / side);
  uint64_t boundary = ((uint64_t)first + 1) * side;
  struct span span = {first, (uint32_t)((end < boundary ? end : boundary) - start)};

  return span;
}

static void write_row(struct scaler *s)
{
  size_t samples = (size_t)s->scaled_width * s->channels, i;
  unsigned char *pixel = s->out + (size_t)(s->rows ? s->row % STRIP_ROWS : s->row) * samples;
  uint64_t area = (uint64_t)s->width * s->height;
  uint64_t *sums;
  int c;

  for (i = 0; i < samples; i += s->channels, pixel += s->channels) {
    const uint64_t *sum = s->sums + i;
    uint64_t total = s->channels == 4 ? sum[3] : area;

    for (c = 0; c < 3; c++)
      pixel[c] = total ? (unsigned char)((sum[c] + total / 2) / total) : 0;
    if (s->channels == 4)
      pixel[3] = (unsigned char)((sum[3] + area / 2) / area);
  }
  memset(s->sums, 0, samples * sizeof(uint64_t));
  sums = s->sums;
  s->sums = s->next_sums;
  s->next_sums = sums;
  s->row++;
  if (s->rows && (s->row % STRIP_ROWS == 0 || s->row == s->scaled_height))
    s->rows(s->context, s->out, (s->row - 1) % STRIP_ROWS + 1);
}

static void add_pixels4(struct scaler *s, const unsigned char *row)
{
  const unsigned char *pixel = row;
  uint32_t x;

  for (x = 0; x < s->width; x++, pixel += 4) {
    uint32_t *sum = s->row_sums + (size_t)s->columns[x].first * 4;
    uint32_t weight = s->columns[x].weight, rest = s->scaled_width - weight;
    v128_t value = wasm_i16x8_mul(wasm_u16x8_extend_low_u8x16(wasm_v128_load32_zero(pixel)), wasm_i16x8_replace_lane(wasm_i16x8_splat(pixel[3]), 3, 1));

    wasm_v128_store(sum, wasm_i32x4_add(wasm_v128_load(sum), wasm_u32x4_extmul_low_u16x8(value, wasm_i16x8_splat((int16_t)weight))));
    if (rest)
      wasm_v128_store(sum + 4, wasm_i32x4_add(wasm_v128_load(sum + 4), wasm_u32x4_extmul_low_u16x8(value, wasm_i16x8_splat((int16_t)rest))));
  }
}

static void add_weighted(uint64_t *sums, const uint32_t *row_sums, size_t samples, uint32_t weight)
{
  const v128_t w = wasm_i32x4_splat((int32_t)weight);
  size_t i;

  for (i = 0; i + 4 <= samples; i += 4) {
    v128_t r = wasm_v128_load(row_sums + i);

    wasm_v128_store(sums + i, wasm_i64x2_add(wasm_v128_load(sums + i), wasm_u64x2_extmul_low_u32x4(r, w)));
    wasm_v128_store(sums + i + 2, wasm_i64x2_add(wasm_v128_load(sums + i + 2), wasm_u64x2_extmul_high_u32x4(r, w)));
  }
  for (; i < samples; i++)
    sums[i] += (uint64_t)weight * row_sums[i];
}

void png_scaler_row(struct scaler *s, const unsigned char *row, uint32_t y)
{
  size_t samples = (size_t)s->scaled_width * s->channels;
  struct span rows = span_of(y, s->height, s->scaled_height);
  uint32_t x;
  int c;

  memset(s->row_sums, 0, samples * sizeof(uint32_t));
  if (s->channels == 4)
    add_pixels4(s, row);
  for (x = 0; s->channels != 4 && x < s->width; x++) {
    const unsigned char *pixel = row + (size_t)x * s->channels;
    uint32_t *sum = s->row_sums + (size_t)s->columns[x].first * s->channels;
    uint32_t weight = s->columns[x].weight, rest = s->scaled_width - weight;
    uint32_t alpha = s->channels == 4 ? pixel[3] : 1;
    uint32_t value[4] = {pixel[0] * alpha, pixel[1] * alpha, pixel[2] * alpha, alpha};

    for (c = 0; c < s->channels; c++)
      sum[c] += weight * value[c];
    if (rest)
      for (c = 0; c < s->channels; c++)
        sum[s->channels + c] += rest * value[c];
  }
  if (rows.first > s->row)
    write_row(s);
  add_weighted(s->sums, s->row_sums, samples, rows.weight);
  if (rows.weight < s->scaled_height)
    add_weighted(s->next_sums, s->row_sums, samples, s->scaled_height - rows.weight);
}

void png_scaler_finish(struct scaler *s)
{
  write_row(s);
}

void png_scaler_free(struct scaler *s)
{
  if (!s)
    return;
  free(s->next_sums);
  free(s->sums);
  free(s->row_sums);
  free(s->columns);
  free(s);
}

struct scaler *png_scaler(uint32_t width, uint32_t height, int channels, uint32_t scaled_width, uint32_t scaled_height, unsigned char *out, PngRows rows,
                          void *context)
{
  struct scaler *s;
  uint32_t x;

  if (scaled_width > SANDBOX_MAX_SIDE || (uint64_t)width * 255 * 255 > UINT32_MAX || !(s = calloc(1, sizeof(*s))))
    return NULL;
  s->width = width;
  s->height = height;
  s->scaled_width = scaled_width;
  s->scaled_height = scaled_height;
  s->channels = channels;
  s->out = out;
  s->rows = rows;
  s->context = context;
  s->columns = malloc((size_t)width * sizeof(struct span));
  s->row_sums = malloc((size_t)scaled_width * channels * sizeof(uint32_t));
  s->sums = calloc((size_t)scaled_width * channels, sizeof(uint64_t));
  s->next_sums = calloc((size_t)scaled_width * channels, sizeof(uint64_t));
  if (!s->columns || !s->row_sums || !s->sums || !s->next_sums) {
    png_scaler_free(s);
    return NULL;
  }
  for (x = 0; x < width; x++)
    s->columns[x] = span_of(x, width, scaled_width);
  return s;
}
