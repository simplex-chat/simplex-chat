#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

#define SCALEBITS  16
#define ONE_HALF  (1 << (SCALEBITS - 1))
#define F_0_228  14942
#define F_0_285  18734
#define F_0_344  22554
#define F_0_402  26345

typedef struct {
  v128_t low, high;
} Wide;

static inline Wide widened(const JSAMPLE *samples, int center)
{
  const v128_t x = wasm_v128_load(samples), c = wasm_i16x8_splat(center);
  Wide w = { wasm_i16x8_sub(wasm_u16x8_extend_low_u8x16(x), c), wasm_i16x8_sub(wasm_u16x8_extend_high_u8x16(x), c) };

  return w;
}

static inline v128_t scaled(Wide chroma_pairs, int16_t cb_factor, int16_t cr_factor)
{
  const v128_t factors = wasm_i16x8_make(cb_factor, cr_factor, cb_factor, cr_factor, cb_factor, cr_factor, cb_factor, cr_factor);
  const v128_t half = wasm_i32x4_splat(ONE_HALF);

  return wasm_i16x8_narrow_i32x4(wasm_i32x4_shr(wasm_i32x4_add(wasm_i32x4_dot_i16x8(chroma_pairs.low, factors), half), SCALEBITS),
                                 wasm_i32x4_shr(wasm_i32x4_add(wasm_i32x4_dot_i16x8(chroma_pairs.high, factors), half), SCALEBITS));
}

static __attribute__((always_inline)) inline void colours(v128_t y, v128_t cb, v128_t cr, v128_t rgb[3])
{
  const Wide pairs = { wasm_i16x8_shuffle(cb, cr, 0, 8, 1, 9, 2, 10, 3, 11), wasm_i16x8_shuffle(cb, cr, 4, 12, 5, 13, 6, 14, 7, 15) };

  rgb[0] = wasm_i16x8_add(wasm_i16x8_add(y, cr), scaled(pairs, 0, F_0_402));
  rgb[1] = wasm_i16x8_add(wasm_i16x8_sub(y, cr), scaled(pairs, -F_0_344, F_0_285));
  rgb[2] = wasm_i16x8_add(wasm_i16x8_add(y, wasm_i16x8_add(cb, cb)), scaled(pairs, -F_0_228, 0));
}

static __attribute__((always_inline)) inline void convert16(const JSAMPLE *inptr0, const JSAMPLE *inptr1, const JSAMPLE *inptr2, JSAMPLE *outptr,
                                                            int pixel_size, int red, int green, int blue)
{
  const Wide y = widened(inptr0, 0), cb = widened(inptr1, CENTERJSAMPLE), cr = widened(inptr2, CENTERJSAMPLE);
  v128_t low[3], high[3], channels[4], first, second, third, fourth, quarters[4];
  int i;

  colours(y.low, cb.low, cr.low, low);
  colours(y.high, cb.high, cr.high, high);
  channels[red] = wasm_u8x16_narrow_i16x8(low[0], high[0]);
  channels[green] = wasm_u8x16_narrow_i16x8(low[1], high[1]);
  channels[blue] = wasm_u8x16_narrow_i16x8(low[2], high[2]);
  channels[6 - red - green - blue] = wasm_u8x16_splat(MAXJSAMPLE);
  first = wasm_i8x16_shuffle(channels[0], channels[1], 0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23);
  second = wasm_i8x16_shuffle(channels[0], channels[1], 8, 24, 9, 25, 10, 26, 11, 27, 12, 28, 13, 29, 14, 30, 15, 31);
  third = wasm_i8x16_shuffle(channels[2], channels[3], 0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23);
  fourth = wasm_i8x16_shuffle(channels[2], channels[3], 8, 24, 9, 25, 10, 26, 11, 27, 12, 28, 13, 29, 14, 30, 15, 31);
  quarters[0] = wasm_i16x8_shuffle(first, third, 0, 8, 1, 9, 2, 10, 3, 11);
  quarters[1] = wasm_i16x8_shuffle(first, third, 4, 12, 5, 13, 6, 14, 7, 15);
  quarters[2] = wasm_i16x8_shuffle(second, fourth, 0, 8, 1, 9, 2, 10, 3, 11);
  quarters[3] = wasm_i16x8_shuffle(second, fourth, 4, 12, 5, 13, 6, 14, 7, 15);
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
