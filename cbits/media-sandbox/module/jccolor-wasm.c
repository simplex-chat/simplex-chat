#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

#define F_0_299  19595
#define F_0_587  38470
#define F_0_114  7471
#define F_0_168  11059
#define F_0_331  21709
#define F_0_500  32768
#define F_0_418  27439
#define F_0_081  5329
#define Y_BIAS  32768
#define C_BIAS  ((128 << 16) + 32767)

typedef struct {
  v128_t r, g, b;
} Channels;

static inline v128_t low_half_up(v128_t x)
{
  return wasm_i64x2_shuffle(wasm_i64x2_splat(0), x, 0, 2);
}

static inline v128_t high_half_down(v128_t x)
{
  return wasm_i64x2_shuffle(x, wasm_i64x2_splat(0), 1, 2);
}

static inline v128_t interleave_low(v128_t a, v128_t b)
{
  return wasm_i8x16_shuffle(a, b, 0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23);
}

static inline v128_t interleave_high(v128_t a, v128_t b)
{
  return wasm_i8x16_shuffle(a, b, 8, 24, 9, 25, 10, 26, 11, 27, 12, 28, 13, 29, 14, 30, 15, 31);
}

static inline v128_t product(v128_t x, uint16_t c, int low)
{
  return low ? wasm_u32x4_extmul_low_u16x8(x, wasm_u16x8_splat(c)) : wasm_u32x4_extmul_high_u16x8(x, wasm_u16x8_splat(c));
}

static inline v128_t luma_half(Channels c, int low)
{
  return wasm_u32x4_shr(wasm_i32x4_add(wasm_i32x4_add(product(c.r, F_0_299, low), product(c.g, F_0_587, low)),
                                       wasm_i32x4_add(product(c.b, F_0_114, low), wasm_i32x4_splat(Y_BIAS))),
                        16);
}

static inline v128_t blue_chroma_half(Channels c, int low)
{
  return wasm_u32x4_shr(wasm_i32x4_sub(wasm_i32x4_add(product(c.b, F_0_500, low), wasm_i32x4_splat(C_BIAS)),
                                       wasm_i32x4_add(product(c.r, F_0_168, low), product(c.g, F_0_331, low))),
                        16);
}

static inline v128_t red_chroma_half(Channels c, int low)
{
  return wasm_u32x4_shr(wasm_i32x4_sub(wasm_i32x4_add(product(c.r, F_0_500, low), wasm_i32x4_splat(C_BIAS)),
                                       wasm_i32x4_add(product(c.g, F_0_418, low), product(c.b, F_0_081, low))),
                        16);
}

static inline v128_t luma(Channels c)
{
  return wasm_i16x8_narrow_i32x4(luma_half(c, 1), luma_half(c, 0));
}

static inline v128_t blue_chroma(Channels c)
{
  return wasm_i16x8_narrow_i32x4(blue_chroma_half(c, 1), blue_chroma_half(c, 0));
}

static inline v128_t red_chroma(Channels c)
{
  return wasm_i16x8_narrow_i32x4(red_chroma_half(c, 1), red_chroma_half(c, 0));
}

static inline v128_t interleaved(v128_t even, v128_t odd)
{
  return wasm_v128_or(even, wasm_i16x8_shl(odd, 8));
}

static __attribute__((always_inline)) inline void convert16(const JSAMPLE *inptr, JSAMPLE *outptr0, JSAMPLE *outptr1, JSAMPLE *outptr2,
                                                            int pixel_size, int red, int green, int blue)
{
  v128_t one[4], two[4];
  Channels c1, c2;

  if (pixel_size == 3) {
    v128_t a = wasm_v128_load(inptr), f = wasm_v128_load(inptr + 16), b = wasm_v128_load(inptr + 32), d, e, g;

    g = high_half_down(a);
    a = interleave_high(low_half_up(a), f);
    f = low_half_up(f);
    g = interleave_low(g, b);
    f = interleave_high(f, b);
    d = high_half_down(a);
    a = interleave_high(low_half_up(a), g);
    g = low_half_up(g);
    d = interleave_low(d, f);
    g = interleave_high(g, f);
    e = high_half_down(a);
    a = interleave_high(low_half_up(a), d);
    d = low_half_up(d);
    e = interleave_low(e, g);
    d = interleave_high(d, g);
    one[0] = wasm_u16x8_extend_low_u8x16(a);
    one[1] = wasm_u16x8_extend_high_u8x16(a);
    one[2] = wasm_u16x8_extend_low_u8x16(e);
    two[0] = wasm_u16x8_extend_high_u8x16(e);
    two[1] = wasm_u16x8_extend_low_u8x16(d);
    two[2] = wasm_u16x8_extend_high_u8x16(d);
  } else {
    const v128_t mask = wasm_i32x4_splat(0xFF);
    int i;

    for (i = 0; i < 4; i++) {
      one[i] = wasm_i16x8_narrow_i32x4(wasm_v128_and(wasm_u32x4_shr(wasm_v128_load(inptr), 8 * i), mask),
                                       wasm_v128_and(wasm_u32x4_shr(wasm_v128_load(inptr + 16), 8 * i), mask));
      two[i] = wasm_i16x8_narrow_i32x4(wasm_v128_and(wasm_u32x4_shr(wasm_v128_load(inptr + 32), 8 * i), mask),
                                       wasm_v128_and(wasm_u32x4_shr(wasm_v128_load(inptr + 48), 8 * i), mask));
    }
  }
  c1.r = one[red];
  c1.g = one[green];
  c1.b = one[blue];
  c2.r = two[red];
  c2.g = two[green];
  c2.b = two[blue];
  if (pixel_size == 3) {
    wasm_v128_store(outptr0, interleaved(luma(c1), luma(c2)));
    wasm_v128_store(outptr1, interleaved(blue_chroma(c1), blue_chroma(c2)));
    wasm_v128_store(outptr2, interleaved(red_chroma(c1), red_chroma(c2)));
  } else {
    wasm_v128_store(outptr0, wasm_u8x16_narrow_i16x8(luma(c1), luma(c2)));
    wasm_v128_store(outptr1, wasm_u8x16_narrow_i16x8(blue_chroma(c1), blue_chroma(c2)));
    wasm_v128_store(outptr2, wasm_u8x16_narrow_i16x8(red_chroma(c1), red_chroma(c2)));
  }
}

static __attribute__((always_inline)) inline void convert(JDIMENSION width, JSAMPARRAY input_buf, JSAMPIMAGE output_buf, JDIMENSION output_row,
                                                          int num_rows, int pixel_size, int red, int green, int blue)
{
  JSAMPLE tail_in[16 * 4], tail_out[3][16];
  JSAMPROW inptr, outptr0, outptr1, outptr2;
  JDIMENSION col;

  while (--num_rows >= 0) {
    inptr = *input_buf++;
    outptr0 = output_buf[0][output_row];
    outptr1 = output_buf[1][output_row];
    outptr2 = output_buf[2][output_row];
    output_row++;
    for (col = 0; width - col >= 16; col += 16)
      convert16(inptr + col * pixel_size, outptr0 + col, outptr1 + col, outptr2 + col, pixel_size, red, green, blue);
    if (col < width) {
      memset(tail_in, 0, sizeof(tail_in));
      memcpy(tail_in, inptr + col * pixel_size, (width - col) * pixel_size);
      convert16(tail_in, tail_out[0], tail_out[1], tail_out[2], pixel_size, red, green, blue);
      memcpy(outptr0 + col, tail_out[0], width - col);
      memcpy(outptr1 + col, tail_out[1], width - col);
      memcpy(outptr2 + col, tail_out[2], width - col);
    }
  }
}

GLOBAL(void)
jsimd_rgb_ycc_convert(j_compress_ptr cinfo, JSAMPARRAY input_buf, JSAMPIMAGE output_buf, JDIMENSION output_row, int num_rows)
{
  const JDIMENSION width = cinfo->image_width;

  switch (cinfo->in_color_space) {
  case JCS_EXT_RGB:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_RGB_PIXELSIZE, EXT_RGB_RED, EXT_RGB_GREEN, EXT_RGB_BLUE);
    break;
  case JCS_EXT_RGBX:
  case JCS_EXT_RGBA:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_RGBX_PIXELSIZE, EXT_RGBX_RED, EXT_RGBX_GREEN, EXT_RGBX_BLUE);
    break;
  case JCS_EXT_BGR:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_BGR_PIXELSIZE, EXT_BGR_RED, EXT_BGR_GREEN, EXT_BGR_BLUE);
    break;
  case JCS_EXT_BGRX:
  case JCS_EXT_BGRA:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_BGRX_PIXELSIZE, EXT_BGRX_RED, EXT_BGRX_GREEN, EXT_BGRX_BLUE);
    break;
  case JCS_EXT_XBGR:
  case JCS_EXT_ABGR:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_XBGR_PIXELSIZE, EXT_XBGR_RED, EXT_XBGR_GREEN, EXT_XBGR_BLUE);
    break;
  case JCS_EXT_XRGB:
  case JCS_EXT_ARGB:
    convert(width, input_buf, output_buf, output_row, num_rows, EXT_XRGB_PIXELSIZE, EXT_XRGB_RED, EXT_XRGB_GREEN, EXT_XRGB_BLUE);
    break;
  default:
    convert(width, input_buf, output_buf, output_row, num_rows, RGB_PIXELSIZE, RGB_RED, RGB_GREEN, RGB_BLUE);
    break;
  }
}
#endif
