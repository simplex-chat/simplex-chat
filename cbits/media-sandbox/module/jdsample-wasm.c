#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

typedef struct {
  v128_t low, high;
} Wide;

static inline Wide widened(const JSAMPLE *samples)
{
  const v128_t x = wasm_v128_load(samples);
  Wide w = { wasm_u16x8_extend_low_u8x16(x), wasm_u16x8_extend_high_u8x16(x) };

  return w;
}

static inline v128_t tripled_plus(v128_t nearer, v128_t further)
{
  return wasm_i16x8_add(wasm_i16x8_mul(nearer, wasm_i16x8_splat(3)), further);
}

static inline Wide column_sums(const JSAMPLE *nearer, const JSAMPLE *further)
{
  const Wide a = widened(nearer), b = widened(further);
  Wide w = { tripled_plus(a.low, b.low), tripled_plus(a.high, b.high) };

  return w;
}

static inline v128_t blended(v128_t nearer, v128_t further, int bias, int bits)
{
  return wasm_u16x8_shr(wasm_i16x8_add(tripled_plus(nearer, further), wasm_i16x8_splat(bias)), bits);
}

static inline v128_t interleaved(v128_t first, v128_t second)
{
  return wasm_v128_or(first, wasm_i16x8_shl(second, 8));
}

static inline void store_pairs(JSAMPLE *outptr, Wide left, Wide right, int left_bias, int right_bias, int bits)
{
  wasm_v128_store(outptr, interleaved(blended(left.low, right.low, left_bias, bits), blended(right.low, left.low, right_bias, bits)));
  wasm_v128_store(outptr + 16, interleaved(blended(left.high, right.high, left_bias, bits), blended(right.high, left.high, right_bias, bits)));
}

GLOBAL(void)
jsimd_h2v1_fancy_upsample(j_decompress_ptr cinfo, jpeg_component_info *compptr, JSAMPARRAY input_data, JSAMPARRAY *output_data_ptr)
{
  const JDIMENSION width = compptr->downsampled_width;
  JDIMENSION col, first;
  int row;

  for (row = 0; row < cinfo->max_v_samp_factor; row++) {
    const JSAMPROW inptr = input_data[row], outptr = (*output_data_ptr)[row];

    for (col = 0; col < width; col += 16) {
      first = col ? col - 1 : 0;
      store_pairs(outptr + 2 * first + 1, widened(inptr + first), widened(inptr + first + 1), 2, 1, 2);
    }
    outptr[0] = inptr[0];
    outptr[2 * width - 1] = inptr[width - 1];
  }
}

GLOBAL(void)
jsimd_h2v2_fancy_upsample(j_decompress_ptr cinfo, jpeg_component_info *compptr, JSAMPARRAY input_data, JSAMPARRAY *output_data_ptr)
{
  const JDIMENSION width = compptr->downsampled_width;
  JDIMENSION col, first;
  int inrow, outrow, v;

  for (inrow = 0, outrow = 0; outrow < cinfo->max_v_samp_factor; inrow++)
    for (v = 0; v < 2; v++, outrow++) {
      const JSAMPROW inptr0 = input_data[inrow], inptr1 = input_data[v ? inrow + 1 : inrow - 1], outptr = (*output_data_ptr)[outrow];

      for (col = 0; col < width; col += 16) {
        first = col ? col - 1 : 0;
        store_pairs(outptr + 2 * first + 1, column_sums(inptr0 + first, inptr1 + first), column_sums(inptr0 + first + 1, inptr1 + first + 1), 7, 8, 4);
      }
      outptr[0] = (JSAMPLE)(((inptr0[0] * 3 + inptr1[0]) * 4 + 8) >> 4);
      outptr[2 * width - 1] = (JSAMPLE)(((inptr0[width - 1] * 3 + inptr1[width - 1]) * 4 + 7) >> 4);
    }
}
#endif
