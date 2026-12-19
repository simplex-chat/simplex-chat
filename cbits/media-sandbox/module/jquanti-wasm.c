#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"
#include "jdct.h"
#include "jsimddct.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

GLOBAL(void)
jsimd_convsamp(JSAMPARRAY sample_data, JDIMENSION start_col, DCTELEM *workspace)
{
  const v128_t center = wasm_i16x8_splat(CENTERJSAMPLE);
  int row;

  for (row = 0; row < DCTSIZE; row++)
    wasm_v128_store(workspace + row * DCTSIZE, wasm_i16x8_sub(wasm_u16x8_load8x8(sample_data[row] + start_col), center));
}

static inline v128_t high_halves(v128_t x, v128_t y)
{
  return wasm_i16x8_shuffle(wasm_u32x4_extmul_low_u16x8(x, y), wasm_u32x4_extmul_high_u16x8(x, y), 1, 3, 5, 7, 9, 11, 13, 15);
}

GLOBAL(void)
jsimd_quantize(JCOEFPTR coef_block, DCTELEM *divisors, DCTELEM *workspace)
{
  const DCTELEM *reciprocal = divisors, *correction = divisors + DCTSIZE2, *scale = divisors + 2 * DCTSIZE2;
  int i;

  for (i = 0; i < DCTSIZE2; i += DCTSIZE) {
    const v128_t coefs = wasm_v128_load(workspace + i), sign = wasm_i16x8_shr(coefs, 15);
    const v128_t magnitude = wasm_i16x8_add(wasm_i16x8_abs(coefs), wasm_v128_load(correction + i));
    const v128_t quotient = high_halves(high_halves(magnitude, wasm_v128_load(reciprocal + i)), wasm_v128_load(scale + i));

    wasm_v128_store(coef_block + i, wasm_i16x8_sub(wasm_v128_xor(quotient, sign), sign));
  }
}
#endif
