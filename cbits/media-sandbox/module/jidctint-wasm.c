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
#define DESCALE_P1  (CONST_BITS - PASS1_BITS)
#define DESCALE_P2  (CONST_BITS + PASS1_BITS + 3)

#define F_0_211  1730
#define F_0_298  2446
#define F_0_390  3196
#define F_0_509  4176
#define F_0_541  4433
#define F_0_601  4926
#define F_0_720  5906
#define F_0_765  6270
#define F_0_850  6967
#define F_0_899  7373
#define F_1_061  8697
#define F_1_175  9633
#define F_1_272  10426
#define F_1_451  11893
#define F_1_501  12299
#define F_1_847  15137
#define F_1_961  16069
#define F_2_053  16819
#define F_2_172  17799
#define F_2_562  20995
#define F_3_072  25172
#define F_3_624  29692

typedef struct {
  v128_t low, high;
} Wide;

static inline Wide times(v128_t x, int16_t c)
{
  const v128_t splat = wasm_i16x8_splat(c);
  Wide w = { wasm_i32x4_extmul_low_i16x8(x, splat), wasm_i32x4_extmul_high_i16x8(x, splat) };

  return w;
}

static inline Wide plus(Wide a, Wide b)
{
  Wide w = { wasm_i32x4_add(a.low, b.low), wasm_i32x4_add(a.high, b.high) };

  return w;
}

static inline Wide minus(Wide a, Wide b)
{
  Wide w = { wasm_i32x4_sub(a.low, b.low), wasm_i32x4_sub(a.high, b.high) };

  return w;
}

static inline Wide scaled(v128_t x, int bits, int32_t bias)
{
  const v128_t b = wasm_i32x4_splat(bias);
  Wide w = { wasm_i32x4_add(wasm_i32x4_shl(wasm_i32x4_extend_low_i16x8(x), bits), b), wasm_i32x4_add(wasm_i32x4_shl(wasm_i32x4_extend_high_i16x8(x), bits), b) };

  return w;
}

static inline int32_t rounding(int bits)
{
  return 1 << (bits - 1);
}

static inline int32_t centred_rounding(int bits)
{
  return rounding(bits) + (CENTERJSAMPLE << bits);
}

static inline v128_t narrowed(Wide w, int bits)
{
  return wasm_i16x8_narrow_i32x4(wasm_i32x4_shr(w.low, bits), wasm_i32x4_shr(w.high, bits));
}

static inline v128_t samples(Wide w, int bits)
{
  return wasm_i16x8_shr(wasm_i16x8_shuffle(w.low, w.high, 1, 3, 5, 7, 9, 11, 13, 15), bits - 16);
}

static inline v128_t interleaved_samples(v128_t a, v128_t b, int bits)
{
  return wasm_i16x8_shr(wasm_i16x8_shuffle(a, b, 1, 9, 3, 11, 5, 13, 7, 15), bits - 16);
}

static inline v128_t dequantized(JCOEFPTR coef_block, const ISLOW_MULT_TYPE *quantptr, int row)
{
  return wasm_i16x8_mul(wasm_v128_load(coef_block + row * DCTSIZE), wasm_v128_load(quantptr + row * DCTSIZE));
}

static inline int only_dc(v128_t ac_rows, v128_t row0, v128_t ac_columns)
{
  return !wasm_v128_any_true(wasm_v128_or(ac_rows, wasm_v128_and(row0, ac_columns)));
}

static inline v128_t dc_samples(j_decompress_ptr cinfo, const ISLOW_MULT_TYPE *quantptr, JCOEFPTR coef_block)
{
  const int dcval = LEFT_SHIFT(coef_block[0] * quantptr[0], PASS1_BITS);

  return wasm_i8x16_splat(IDCT_range_limit(cinfo)[(int)DESCALE((JLONG)dcval, PASS1_BITS + 3) & RANGE_MASK]);
}

static inline void transpose(v128_t v[DCTSIZE])
{
  const v128_t a0 = wasm_i16x8_shuffle(v[0], v[1], 0, 8, 1, 9, 2, 10, 3, 11), a1 = wasm_i16x8_shuffle(v[0], v[1], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t a2 = wasm_i16x8_shuffle(v[2], v[3], 0, 8, 1, 9, 2, 10, 3, 11), a3 = wasm_i16x8_shuffle(v[2], v[3], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t a4 = wasm_i16x8_shuffle(v[4], v[5], 0, 8, 1, 9, 2, 10, 3, 11), a5 = wasm_i16x8_shuffle(v[4], v[5], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t a6 = wasm_i16x8_shuffle(v[6], v[7], 0, 8, 1, 9, 2, 10, 3, 11), a7 = wasm_i16x8_shuffle(v[6], v[7], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t b0 = wasm_i32x4_shuffle(a0, a2, 0, 4, 1, 5), b1 = wasm_i32x4_shuffle(a0, a2, 2, 6, 3, 7);
  const v128_t b2 = wasm_i32x4_shuffle(a1, a3, 0, 4, 1, 5), b3 = wasm_i32x4_shuffle(a1, a3, 2, 6, 3, 7);
  const v128_t b4 = wasm_i32x4_shuffle(a4, a6, 0, 4, 1, 5), b5 = wasm_i32x4_shuffle(a4, a6, 2, 6, 3, 7);
  const v128_t b6 = wasm_i32x4_shuffle(a5, a7, 0, 4, 1, 5), b7 = wasm_i32x4_shuffle(a5, a7, 2, 6, 3, 7);

  v[0] = wasm_i64x2_shuffle(b0, b4, 0, 2);
  v[1] = wasm_i64x2_shuffle(b0, b4, 1, 3);
  v[2] = wasm_i64x2_shuffle(b1, b5, 0, 2);
  v[3] = wasm_i64x2_shuffle(b1, b5, 1, 3);
  v[4] = wasm_i64x2_shuffle(b2, b6, 0, 2);
  v[5] = wasm_i64x2_shuffle(b2, b6, 1, 3);
  v[6] = wasm_i64x2_shuffle(b3, b7, 0, 2);
  v[7] = wasm_i64x2_shuffle(b3, b7, 1, 3);
}

static __attribute__((always_inline)) inline void transform(const v128_t v[DCTSIZE], int32_t bias, Wide out[DCTSIZE])
{
  const Wide tmp2 = plus(times(v[2], F_0_541), times(v[6], F_0_541 - F_1_847));
  const Wide tmp3 = plus(times(v[2], F_0_541 + F_0_765), times(v[6], F_0_541));
  const Wide tmp0 = scaled(wasm_i16x8_add(v[0], v[4]), CONST_BITS, bias), tmp1 = scaled(wasm_i16x8_sub(v[0], v[4]), CONST_BITS, bias);
  const Wide tmp10 = plus(tmp0, tmp3), tmp13 = minus(tmp0, tmp3), tmp11 = plus(tmp1, tmp2), tmp12 = minus(tmp1, tmp2);
  const v128_t z3 = wasm_i16x8_add(v[7], v[3]), z4 = wasm_i16x8_add(v[5], v[1]);
  const Wide z3_terms = plus(times(z3, F_1_175 - F_1_961), times(z4, F_1_175)), z4_terms = plus(times(z3, F_1_175), times(z4, F_1_175 - F_0_390));
  const Wide odd0 = plus(plus(times(v[7], F_0_298 - F_0_899), times(v[1], -F_0_899)), z3_terms);
  const Wide odd1 = plus(plus(times(v[5], F_2_053 - F_2_562), times(v[3], -F_2_562)), z4_terms);
  const Wide odd2 = plus(plus(times(v[3], F_3_072 - F_2_562), times(v[5], -F_2_562)), z3_terms);
  const Wide odd3 = plus(plus(times(v[1], F_1_501 - F_0_899), times(v[7], -F_0_899)), z4_terms);

  out[0] = plus(tmp10, odd3);
  out[7] = minus(tmp10, odd3);
  out[1] = plus(tmp11, odd2);
  out[6] = minus(tmp11, odd2);
  out[2] = plus(tmp12, odd1);
  out[5] = minus(tmp12, odd1);
  out[3] = plus(tmp13, odd0);
  out[4] = minus(tmp13, odd0);
}

static __attribute__((always_inline)) inline void transform_low(const v128_t v[DCTSIZE], int32_t bias, Wide out[DCTSIZE])
{
  const v128_t zero = wasm_i16x8_const_splat(0), low[DCTSIZE] = { v[0], v[1], v[2], v[3], zero, zero, zero, zero };

  transform(low, bias, out);
}

static inline void store_rows(const Wide columns[DCTSIZE], JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const v128_t n04 = wasm_u8x16_narrow_i16x8(samples(columns[0], DESCALE_P2), samples(columns[4], DESCALE_P2));
  const v128_t n15 = wasm_u8x16_narrow_i16x8(samples(columns[1], DESCALE_P2), samples(columns[5], DESCALE_P2));
  const v128_t n26 = wasm_u8x16_narrow_i16x8(samples(columns[2], DESCALE_P2), samples(columns[6], DESCALE_P2));
  const v128_t n37 = wasm_u8x16_narrow_i16x8(samples(columns[3], DESCALE_P2), samples(columns[7], DESCALE_P2));
  const v128_t p01 = wasm_i8x16_shuffle(n04, n15, 0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23);
  const v128_t p45 = wasm_i8x16_shuffle(n04, n15, 8, 24, 9, 25, 10, 26, 11, 27, 12, 28, 13, 29, 14, 30, 15, 31);
  const v128_t p23 = wasm_i8x16_shuffle(n26, n37, 0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23);
  const v128_t p67 = wasm_i8x16_shuffle(n26, n37, 8, 24, 9, 25, 10, 26, 11, 27, 12, 28, 13, 29, 14, 30, 15, 31);
  const v128_t q0 = wasm_i16x8_shuffle(p01, p23, 0, 8, 1, 9, 2, 10, 3, 11), q1 = wasm_i16x8_shuffle(p01, p23, 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t q2 = wasm_i16x8_shuffle(p45, p67, 0, 8, 1, 9, 2, 10, 3, 11), q3 = wasm_i16x8_shuffle(p45, p67, 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t rows[4] = { wasm_i32x4_shuffle(q0, q2, 0, 4, 1, 5), wasm_i32x4_shuffle(q0, q2, 2, 6, 3, 7), wasm_i32x4_shuffle(q1, q3, 0, 4, 1, 5),
                           wasm_i32x4_shuffle(q1, q3, 2, 6, 3, 7) };
  int i;

  for (i = 0; i < 4; i++) {
    wasm_v128_store64_lane(output_buf[2 * i] + output_col, rows[i], 0);
    wasm_v128_store64_lane(output_buf[2 * i + 1] + output_col, rows[i], 1);
  }
}

static inline void second_pass_4x4(const v128_t rows[4], JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const v128_t a0 = wasm_i16x8_shuffle(rows[0], rows[1], 0, 8, 1, 9, 2, 10, 3, 11), a1 = wasm_i16x8_shuffle(rows[0], rows[1], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t a2 = wasm_i16x8_shuffle(rows[2], rows[3], 0, 8, 1, 9, 2, 10, 3, 11), a3 = wasm_i16x8_shuffle(rows[2], rows[3], 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t columns01 = wasm_i32x4_shuffle(a0, a2, 0, 4, 1, 5), columns23 = wasm_i32x4_shuffle(a0, a2, 2, 6, 3, 7);
  const v128_t columns45 = wasm_i32x4_shuffle(a1, a3, 0, 4, 1, 5), columns67 = wasm_i32x4_shuffle(a1, a3, 2, 6, 3, 7);
  const v128_t tmp0 = scaled(columns01, CONST_BITS + 1, centred_rounding(DESCALE_P2 + 1)).low;
  const v128_t tmp2 = plus(times(columns23, F_1_847), times(columns67, -F_0_765)).low;
  const v128_t tmp10 = wasm_i32x4_add(tmp0, tmp2), tmp12 = wasm_i32x4_sub(tmp0, tmp2);
  const v128_t odd0 = plus(plus(times(columns67, -F_0_211), times(columns45, F_1_451)), plus(times(columns23, -F_2_172), times(columns01, F_1_061))).high;
  const v128_t odd2 = plus(plus(times(columns67, -F_0_509), times(columns45, -F_0_601)), plus(times(columns23, F_0_899), times(columns01, F_2_562))).high;
  const v128_t pairs = wasm_u8x16_narrow_i16x8(interleaved_samples(wasm_i32x4_add(tmp10, odd2), wasm_i32x4_add(tmp12, odd0), DESCALE_P2 + 1),
                                               interleaved_samples(wasm_i32x4_sub(tmp12, odd0), wasm_i32x4_sub(tmp10, odd2), DESCALE_P2 + 1));
  const v128_t samples4x4 = wasm_i16x8_shuffle(pairs, pairs, 0, 4, 1, 5, 2, 6, 3, 7);

  wasm_v128_store32_lane(output_buf[0] + output_col, samples4x4, 0);
  wasm_v128_store32_lane(output_buf[1] + output_col, samples4x4, 1);
  wasm_v128_store32_lane(output_buf[2] + output_col, samples4x4, 2);
  wasm_v128_store32_lane(output_buf[3] + output_col, samples4x4, 3);
}

static inline void second_pass_2x2(v128_t row0, v128_t row1, JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const v128_t columns0123 = wasm_i16x8_shuffle(row0, row1, 0, 8, 1, 9, 2, 10, 3, 11), columns4567 = wasm_i16x8_shuffle(row0, row1, 4, 12, 5, 13, 6, 14, 7, 15);
  const v128_t odd_columns = wasm_i32x4_shuffle(columns0123, columns4567, 1, 5, 3, 7);
  const v128_t factors = wasm_i16x8_const(F_3_624, F_3_624, F_0_850, F_0_850, -F_1_272, -F_1_272, -F_0_720, -F_0_720);
  const v128_t halves = wasm_i32x4_add(wasm_i32x4_extmul_low_i16x8(odd_columns, factors), wasm_i32x4_extmul_high_i16x8(odd_columns, factors));
  const v128_t tmp0 = wasm_i32x4_add(halves, wasm_i32x4_shuffle(halves, halves, 2, 3, 0, 1));
  const v128_t tmp10 = scaled(columns0123, CONST_BITS + 2, centred_rounding(DESCALE_P2 + 2)).low;
  const v128_t columns = interleaved_samples(wasm_i32x4_add(tmp10, tmp0), wasm_i32x4_sub(tmp10, tmp0), DESCALE_P2 + 2);
  const v128_t samples2x2 = wasm_u8x16_narrow_i16x8(columns, columns);

  wasm_v128_store16_lane(output_buf[0] + output_col, samples2x2, 0);
  wasm_v128_store16_lane(output_buf[1] + output_col, samples2x2, 1);
}

GLOBAL(void)
jsimd_idct_islow(j_decompress_ptr cinfo, jpeg_component_info *compptr, JCOEFPTR coef_block, JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const ISLOW_MULT_TYPE *quantptr = (ISLOW_MULT_TYPE *)compptr->dct_table;
  v128_t v[DCTSIZE], high_rows, ac_rows;
  Wide sums[DCTSIZE];
  int right_columns, i;

  for (i = 0; i < DCTSIZE; i++)
    v[i] = wasm_v128_load(coef_block + i * DCTSIZE);
  high_rows = wasm_v128_or(wasm_v128_or(v[4], v[5]), wasm_v128_or(v[6], v[7]));
  ac_rows = wasm_v128_or(wasm_v128_or(high_rows, v[1]), wasm_v128_or(v[2], v[3]));
  if (only_dc(ac_rows, v[0], wasm_i16x8_const(0, -1, -1, -1, -1, -1, -1, -1))) {
    const v128_t dc = dc_samples(cinfo, quantptr, coef_block);

    for (i = 0; i < DCTSIZE; i++)
      wasm_v128_store64_lane(output_buf[i] + output_col, dc, 0);
    return;
  }
  right_columns = wasm_i64x2_extract_lane(wasm_v128_or(ac_rows, v[0]), 1) != 0;
  if (!wasm_v128_any_true(ac_rows)) {
    const v128_t dc = wasm_i16x8_shl(dequantized(coef_block, quantptr, 0), PASS1_BITS);

    for (i = 0; i < DCTSIZE; i++)
      v[i] = dc;
  } else {
    for (i = 0; i < DCTSIZE; i++)
      v[i] = dequantized(coef_block, quantptr, i);
    if (wasm_v128_any_true(high_rows))
      transform(v, rounding(DESCALE_P1), sums);
    else
      transform_low(v, rounding(DESCALE_P1), sums);
    for (i = 0; i < DCTSIZE; i++)
      v[i] = narrowed(sums[i], DESCALE_P1);
  }
  transpose(v);
  if (right_columns)
    transform(v, centred_rounding(DESCALE_P2), sums);
  else
    transform_low(v, centred_rounding(DESCALE_P2), sums);
  store_rows(sums, output_buf, output_col);
}

GLOBAL(void)
jsimd_idct_4x4(j_decompress_ptr cinfo, jpeg_component_info *compptr, JCOEFPTR coef_block, JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const ISLOW_MULT_TYPE *quantptr = (ISLOW_MULT_TYPE *)compptr->dct_table;
  const v128_t ac_rows = wasm_v128_or(wasm_v128_or(wasm_v128_load(coef_block + 1 * DCTSIZE), wasm_v128_load(coef_block + 2 * DCTSIZE)),
                                      wasm_v128_or(wasm_v128_or(wasm_v128_load(coef_block + 3 * DCTSIZE), wasm_v128_load(coef_block + 5 * DCTSIZE)),
                                                   wasm_v128_or(wasm_v128_load(coef_block + 6 * DCTSIZE), wasm_v128_load(coef_block + 7 * DCTSIZE))));
  v128_t rows[4];
  int i;

  if (only_dc(ac_rows, wasm_v128_load(coef_block), wasm_i16x8_const(0, -1, -1, -1, 0, -1, -1, -1))) {
    const v128_t dc = dc_samples(cinfo, quantptr, coef_block);

    for (i = 0; i < 4; i++)
      wasm_v128_store32_lane(output_buf[i] + output_col, dc, 0);
    return;
  }
  if (!wasm_v128_any_true(ac_rows)) {
    rows[0] = rows[1] = rows[2] = rows[3] = wasm_i16x8_shl(dequantized(coef_block, quantptr, 0), PASS1_BITS);
  } else {
    const v128_t z1 = dequantized(coef_block, quantptr, 7), z2 = dequantized(coef_block, quantptr, 5);
    const v128_t z3 = dequantized(coef_block, quantptr, 3), z4 = dequantized(coef_block, quantptr, 1);
    const Wide tmp0 = scaled(dequantized(coef_block, quantptr, 0), CONST_BITS + 1, rounding(DESCALE_P1 + 1));
    const Wide tmp2 = plus(times(dequantized(coef_block, quantptr, 2), F_1_847), times(dequantized(coef_block, quantptr, 6), -F_0_765));
    const Wide tmp10 = plus(tmp0, tmp2), tmp12 = minus(tmp0, tmp2);
    const Wide odd0 = plus(plus(times(z1, -F_0_211), times(z2, F_1_451)), plus(times(z3, -F_2_172), times(z4, F_1_061)));
    const Wide odd2 = plus(plus(times(z1, -F_0_509), times(z2, -F_0_601)), plus(times(z3, F_0_899), times(z4, F_2_562)));

    rows[0] = narrowed(plus(tmp10, odd2), DESCALE_P1 + 1);
    rows[3] = narrowed(minus(tmp10, odd2), DESCALE_P1 + 1);
    rows[1] = narrowed(plus(tmp12, odd0), DESCALE_P1 + 1);
    rows[2] = narrowed(minus(tmp12, odd0), DESCALE_P1 + 1);
  }
  second_pass_4x4(rows, output_buf, output_col);
}

GLOBAL(void)
jsimd_idct_2x2(j_decompress_ptr cinfo, jpeg_component_info *compptr, JCOEFPTR coef_block, JSAMPARRAY output_buf, JDIMENSION output_col)
{
  const ISLOW_MULT_TYPE *quantptr = (ISLOW_MULT_TYPE *)compptr->dct_table;
  const v128_t ac_rows = wasm_v128_or(wasm_v128_or(wasm_v128_load(coef_block + 1 * DCTSIZE), wasm_v128_load(coef_block + 3 * DCTSIZE)),
                                      wasm_v128_or(wasm_v128_load(coef_block + 5 * DCTSIZE), wasm_v128_load(coef_block + 7 * DCTSIZE)));

  if (only_dc(ac_rows, wasm_v128_load(coef_block), wasm_i16x8_const(0, -1, 0, -1, 0, -1, 0, -1))) {
    const v128_t dc = dc_samples(cinfo, quantptr, coef_block);

    wasm_v128_store16_lane(output_buf[0] + output_col, dc, 0);
    wasm_v128_store16_lane(output_buf[1] + output_col, dc, 0);
  } else if (!wasm_v128_any_true(ac_rows)) {
    const v128_t dc = wasm_i16x8_shl(dequantized(coef_block, quantptr, 0), PASS1_BITS);

    second_pass_2x2(dc, dc, output_buf, output_col);
  } else {
    const Wide tmp10 = scaled(dequantized(coef_block, quantptr, 0), CONST_BITS + 2, rounding(DESCALE_P1 + 2));
    const Wide tmp0 = plus(plus(times(dequantized(coef_block, quantptr, 7), -F_0_720), times(dequantized(coef_block, quantptr, 5), F_0_850)),
                           plus(times(dequantized(coef_block, quantptr, 3), -F_1_272), times(dequantized(coef_block, quantptr, 1), F_3_624)));

    second_pass_2x2(narrowed(plus(tmp10, tmp0), DESCALE_P1 + 2), narrowed(minus(tmp10, tmp0), DESCALE_P1 + 2), output_buf, output_col);
  }
}
#endif
