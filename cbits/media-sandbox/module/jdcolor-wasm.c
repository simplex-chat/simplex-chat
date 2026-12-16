#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

#define SCALEBITS  16
#define ONE_HALF  (1 << (SCALEBITS - 1))
#define F_1_402  91881
#define F_1_772  116130
#define F_0_714  46802
#define F_0_344  22554

static inline v128_t quarter(v128_t x, int i)
{
  const v128_t half = i < 2 ? wasm_u16x8_extend_low_u8x16(x) : wasm_u16x8_extend_high_u8x16(x);

  return i % 2 ? wasm_u32x4_extend_high_u16x8(half) : wasm_u32x4_extend_low_u16x8(half);
}

static inline v128_t descaled(v128_t x)
{
  return wasm_i32x4_shr(wasm_i32x4_add(x, wasm_i32x4_splat(ONE_HALF)), SCALEBITS);
}

static inline v128_t placed(v128_t luma, v128_t chroma, int position)
{
  const v128_t sample = wasm_i32x4_min(wasm_i32x4_max(wasm_i32x4_add(luma, chroma), wasm_i32x4_splat(0)), wasm_i32x4_splat(MAXJSAMPLE));

  return wasm_i32x4_shl(sample, 8 * position);
}

static __attribute__((always_inline)) inline v128_t pixels(v128_t y, v128_t cb, v128_t cr, int red, int green, int blue)
{
  const v128_t b = wasm_i32x4_sub(cb, wasm_i32x4_splat(CENTERJSAMPLE)), r = wasm_i32x4_sub(cr, wasm_i32x4_splat(CENTERJSAMPLE));
  const v128_t g = wasm_i32x4_add(wasm_i32x4_mul(b, wasm_i32x4_splat(-F_0_344)), wasm_i32x4_mul(r, wasm_i32x4_splat(-F_0_714)));

  return wasm_v128_or(wasm_v128_or(placed(y, descaled(wasm_i32x4_mul(r, wasm_i32x4_splat(F_1_402))), red), placed(y, descaled(g), green)),
                      wasm_v128_or(placed(y, descaled(wasm_i32x4_mul(b, wasm_i32x4_splat(F_1_772))), blue),
                                   wasm_u32x4_splat((uint32_t)MAXJSAMPLE << 8 * (6 - red - green - blue))));
}

static __attribute__((always_inline)) inline void convert16(const JSAMPLE *inptr0, const JSAMPLE *inptr1, const JSAMPLE *inptr2, JSAMPLE *outptr,
                                                            int pixel_size, int red, int green, int blue)
{
  const v128_t y = wasm_v128_load(inptr0), cb = wasm_v128_load(inptr1), cr = wasm_v128_load(inptr2);
  v128_t quarters[4];
  int i;

  for (i = 0; i < 4; i++)
    quarters[i] = pixels(quarter(y, i), quarter(cb, i), quarter(cr, i), red, green, blue);
  if (pixel_size == 4) {
    for (i = 0; i < 4; i++)
      wasm_v128_store(outptr + 16 * i, quarters[i]);
  } else {
    wasm_v128_store(outptr, wasm_i8x16_shuffle(quarters[0], quarters[1], 0, 1, 2, 4, 5, 6, 8, 9, 10, 12, 13, 14, 16, 17, 18, 20));
    wasm_v128_store(outptr + 16, wasm_i8x16_shuffle(quarters[1], quarters[2], 5, 6, 8, 9, 10, 12, 13, 14, 16, 17, 18, 20, 21, 22, 24, 25));
    wasm_v128_store(outptr + 32, wasm_i8x16_shuffle(quarters[2], quarters[3], 10, 12, 13, 14, 16, 17, 18, 20, 21, 22, 24, 25, 26, 28, 29, 30));
  }
}

static __attribute__((always_inline)) inline void convert(JDIMENSION width, JSAMPIMAGE input_buf, JDIMENSION input_row, JSAMPARRAY output_buf, int num_rows,
                                                          int pixel_size, int red, int green, int blue)
{
  JSAMPLE tail[16 * 4];
  JSAMPROW inptr0, inptr1, inptr2, outptr;
  JDIMENSION col;

  while (--num_rows >= 0) {
    inptr0 = input_buf[0][input_row];
    inptr1 = input_buf[1][input_row];
    inptr2 = input_buf[2][input_row];
    input_row++;
    outptr = *output_buf++;
    for (col = 0; width - col >= 16; col += 16)
      convert16(inptr0 + col, inptr1 + col, inptr2 + col, outptr + col * pixel_size, pixel_size, red, green, blue);
    if (col < width) {
      convert16(inptr0 + col, inptr1 + col, inptr2 + col, tail, pixel_size, red, green, blue);
      memcpy(outptr + col * pixel_size, tail, (width - col) * pixel_size);
    }
  }
}

GLOBAL(void)
jsimd_ycc_rgb_convert(j_decompress_ptr cinfo, JSAMPIMAGE input_buf, JDIMENSION input_row, JSAMPARRAY output_buf, int num_rows)
{
  const JDIMENSION width = cinfo->output_width;

  switch (cinfo->out_color_space) {
  case JCS_EXT_RGB:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_RGB_PIXELSIZE, EXT_RGB_RED, EXT_RGB_GREEN, EXT_RGB_BLUE);
    break;
  case JCS_EXT_RGBX:
  case JCS_EXT_RGBA:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_RGBX_PIXELSIZE, EXT_RGBX_RED, EXT_RGBX_GREEN, EXT_RGBX_BLUE);
    break;
  case JCS_EXT_BGR:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_BGR_PIXELSIZE, EXT_BGR_RED, EXT_BGR_GREEN, EXT_BGR_BLUE);
    break;
  case JCS_EXT_BGRX:
  case JCS_EXT_BGRA:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_BGRX_PIXELSIZE, EXT_BGRX_RED, EXT_BGRX_GREEN, EXT_BGRX_BLUE);
    break;
  case JCS_EXT_XBGR:
  case JCS_EXT_ABGR:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_XBGR_PIXELSIZE, EXT_XBGR_RED, EXT_XBGR_GREEN, EXT_XBGR_BLUE);
    break;
  case JCS_EXT_XRGB:
  case JCS_EXT_ARGB:
    convert(width, input_buf, input_row, output_buf, num_rows, EXT_XRGB_PIXELSIZE, EXT_XRGB_RED, EXT_XRGB_GREEN, EXT_XRGB_BLUE);
    break;
  default:
    convert(width, input_buf, input_row, output_buf, num_rows, RGB_PIXELSIZE, RGB_RED, RGB_GREEN, RGB_BLUE);
    break;
  }
}
#endif
