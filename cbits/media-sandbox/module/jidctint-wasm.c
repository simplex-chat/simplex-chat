#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"
#include "jdct.h"
#include "jsimddct.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

#define CONST_BITS  13
#define PASS1_BITS  2
#define RANGE_SHIFT  (32 - BITS_IN_JSAMPLE - 2)

#define F_0_298  2446
#define F_0_390  3196
#define F_0_541  4433
#define F_0_765  6270
#define F_0_899  7373
#define F_1_175  9633
#define F_1_501  12299
#define F_1_847  15137
#define F_1_961  16069
#define F_2_053  16819
#define F_2_562  20995
#define F_3_072  25172

static inline v128_t times(v128_t x, int32_t c)
{
  return wasm_i32x4_mul(x, wasm_i32x4_splat(c));
}

static inline v128_t plus(v128_t a, v128_t b, v128_t c)
{
  return wasm_i32x4_add(wasm_i32x4_add(a, b), c);
}

static inline v128_t descaled(v128_t x, int n)
{
  return wasm_i32x4_shr(wasm_i32x4_add(x, wasm_i32x4_splat(1 << (n - 1))), n);
}

static __attribute__((always_inline)) inline void transform(v128_t v[DCTSIZE], int bits)
{
  const v128_t even = times(wasm_i32x4_add(v[2], v[6]), F_0_541);
  const v128_t tmp0 = wasm_i32x4_shl(wasm_i32x4_add(v[0], v[4]), CONST_BITS), tmp1 = wasm_i32x4_shl(wasm_i32x4_sub(v[0], v[4]), CONST_BITS);
  const v128_t tmp2 = wasm_i32x4_add(even, times(v[6], -F_1_847)), tmp3 = wasm_i32x4_add(even, times(v[2], F_0_765));
  const v128_t tmp10 = wasm_i32x4_add(tmp0, tmp3), tmp13 = wasm_i32x4_sub(tmp0, tmp3);
  const v128_t tmp11 = wasm_i32x4_add(tmp1, tmp2), tmp12 = wasm_i32x4_sub(tmp1, tmp2);
  const v128_t z5 = times(plus(v[7], v[3], wasm_i32x4_add(v[5], v[1])), F_1_175);
  const v128_t z1 = times(wasm_i32x4_add(v[7], v[1]), -F_0_899), z2 = times(wasm_i32x4_add(v[5], v[3]), -F_2_562);
  const v128_t z3 = wasm_i32x4_add(times(wasm_i32x4_add(v[7], v[3]), -F_1_961), z5), z4 = wasm_i32x4_add(times(wasm_i32x4_add(v[5], v[1]), -F_0_390), z5);
  const v128_t odd0 = plus(times(v[7], F_0_298), z1, z3), odd1 = plus(times(v[5], F_2_053), z2, z4);
  const v128_t odd2 = plus(times(v[3], F_3_072), z2, z3), odd3 = plus(times(v[1], F_1_501), z1, z4);

  v[0] = descaled(wasm_i32x4_add(tmp10, odd3), bits);
  v[7] = descaled(wasm_i32x4_sub(tmp10, odd3), bits);
  v[1] = descaled(wasm_i32x4_add(tmp11, odd2), bits);
  v[6] = descaled(wasm_i32x4_sub(tmp11, odd2), bits);
  v[2] = descaled(wasm_i32x4_add(tmp12, odd1), bits);
  v[5] = descaled(wasm_i32x4_sub(tmp12, odd1), bits);
  v[3] = descaled(wasm_i32x4_add(tmp13, odd0), bits);
  v[4] = descaled(wasm_i32x4_sub(tmp13, odd0), bits);
}

static inline void transpose_quarter(v128_t v[4])
{
  const v128_t a = wasm_i32x4_shuffle(v[0], v[1], 0, 4, 1, 5), b = wasm_i32x4_shuffle(v[0], v[1], 2, 6, 3, 7);
  const v128_t c = wasm_i32x4_shuffle(v[2], v[3], 0, 4, 1, 5), d = wasm_i32x4_shuffle(v[2], v[3], 2, 6, 3, 7);

  v[0] = wasm_i64x2_shuffle(a, c, 0, 2);
  v[1] = wasm_i64x2_shuffle(a, c, 1, 3);
  v[2] = wasm_i64x2_shuffle(b, d, 0, 2);
  v[3] = wasm_i64x2_shuffle(b, d, 1, 3);
}

static inline void transpose(v128_t left[DCTSIZE], v128_t right[DCTSIZE])
{
  v128_t swapped;
  int i;

  transpose_quarter(left);
  transpose_quarter(left + 4);
  transpose_quarter(right);
  transpose_quarter(right + 4);
  for (i = 0; i < 4; i++) {
    swapped = left[4 + i];
    left[4 + i] = right[i];
    right[i] = swapped;
  }
}

static inline v128_t range_limited(v128_t x)
{
  return wasm_i32x4_add(wasm_i32x4_shr(wasm_i32x4_shl(x, RANGE_SHIFT), RANGE_SHIFT), wasm_i32x4_splat(CENTERJSAMPLE));
}

GLOBAL(void)
jsimd_idct_islow(j_decompress_ptr cinfo, jpeg_component_info *compptr, JCOEFPTR coef_block, JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const ISLOW_MULT_TYPE *quantptr = (ISLOW_MULT_TYPE *)compptr->dct_table;
  v128_t left[DCTSIZE], right[DCTSIZE];
  int i;

  for (i = 0; i < DCTSIZE; i++) {
    const v128_t coefs = wasm_v128_load(coef_block + i * DCTSIZE), quants = wasm_v128_load(quantptr + i * DCTSIZE);

    left[i] = wasm_i32x4_extmul_low_i16x8(coefs, quants);
    right[i] = wasm_i32x4_extmul_high_i16x8(coefs, quants);
  }
  transform(left, CONST_BITS - PASS1_BITS);
  transform(right, CONST_BITS - PASS1_BITS);
  transpose(left, right);
  transform(left, CONST_BITS + PASS1_BITS + 3);
  transform(right, CONST_BITS + PASS1_BITS + 3);
  transpose(left, right);
  for (i = 0; i < DCTSIZE; i++) {
    const v128_t samples = wasm_i16x8_narrow_i32x4(range_limited(left[i]), range_limited(right[i]));

    wasm_v128_store64_lane(output_buf[i] + output_col, wasm_u8x16_narrow_i16x8(samples, samples), 0);
  }
}
#endif
