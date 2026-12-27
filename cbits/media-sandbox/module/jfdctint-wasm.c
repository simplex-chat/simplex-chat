#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"
#include "jdct.h"
#include "jsimddct.h"

#include <wasm_simd128.h>
#include "jsimd-wasm.h"

#ifdef WITH_SIMD

static inline Wide widened(v128_t x)
{
  Wide w = { wasm_i32x4_extend_low_i16x8(x), wasm_i32x4_extend_high_i16x8(x) };

  return w;
}

static inline v128_t descaled(Wide w, int n)
{
  const v128_t round = wasm_i32x4_splat(1 << (n - 1));

  return wasm_i16x8_narrow_i32x4(wasm_i32x4_shr(wasm_i32x4_add(w.low, round), n), wasm_i32x4_shr(wasm_i32x4_add(w.high, round), n));
}

static __attribute__((always_inline)) inline void transform(v128_t v[DCTSIZE], int rows)
{
  const int bits = rows ? CONST_BITS - PASS1_BITS : CONST_BITS + PASS1_BITS;
  const v128_t tmp0 = wasm_i16x8_add(v[0], v[7]), tmp7 = wasm_i16x8_sub(v[0], v[7]);
  const v128_t tmp1 = wasm_i16x8_add(v[1], v[6]), tmp6 = wasm_i16x8_sub(v[1], v[6]);
  const v128_t tmp2 = wasm_i16x8_add(v[2], v[5]), tmp5 = wasm_i16x8_sub(v[2], v[5]);
  const v128_t tmp3 = wasm_i16x8_add(v[3], v[4]), tmp4 = wasm_i16x8_sub(v[3], v[4]);
  const v128_t tmp10 = wasm_i16x8_add(tmp0, tmp3), tmp13 = wasm_i16x8_sub(tmp0, tmp3);
  const v128_t tmp11 = wasm_i16x8_add(tmp1, tmp2), tmp12 = wasm_i16x8_sub(tmp1, tmp2);
  const Wide z1 = plus(times(tmp12, F_0_541), times(tmp13, F_0_541));
  const v128_t z3 = wasm_i16x8_add(tmp4, tmp6), z4 = wasm_i16x8_add(tmp5, tmp7);
  const Wide z5 = plus(times(z3, F_1_175), times(z4, F_1_175));
  const Wide odd1 = times(wasm_i16x8_add(tmp4, tmp7), -F_0_899), odd2 = times(wasm_i16x8_add(tmp5, tmp6), -F_2_562);
  const Wide odd3 = plus(times(z3, -F_1_961), z5), odd4 = plus(times(z4, -F_0_390), z5);

  if (rows) {
    v[0] = wasm_i16x8_shl(wasm_i16x8_add(tmp10, tmp11), PASS1_BITS);
    v[4] = wasm_i16x8_shl(wasm_i16x8_sub(tmp10, tmp11), PASS1_BITS);
  } else {
    v[0] = descaled(plus(widened(tmp10), widened(tmp11)), PASS1_BITS);
    v[4] = descaled(minus(widened(tmp10), widened(tmp11)), PASS1_BITS);
  }
  v[2] = descaled(plus(z1, times(tmp13, F_0_765)), bits);
  v[6] = descaled(plus(z1, times(tmp12, -F_1_847)), bits);
  v[7] = descaled(plus(plus(times(tmp4, F_0_298), odd1), odd3), bits);
  v[5] = descaled(plus(plus(times(tmp5, F_2_053), odd2), odd4), bits);
  v[3] = descaled(plus(plus(times(tmp6, F_3_072), odd2), odd3), bits);
  v[1] = descaled(plus(plus(times(tmp7, F_1_501), odd1), odd4), bits);
}

GLOBAL(void)
jsimd_fdct_islow(DCTELEM *data)
{
  v128_t v[DCTSIZE];
  int i;

  for (i = 0; i < DCTSIZE; i++)
    v[i] = wasm_v128_load(data + i * DCTSIZE);
  transpose(v);
  transform(v, 1);
  transpose(v);
  transform(v, 0);
  for (i = 0; i < DCTSIZE; i++)
    wasm_v128_store(data + i * DCTSIZE, v[i]);
}
#endif
