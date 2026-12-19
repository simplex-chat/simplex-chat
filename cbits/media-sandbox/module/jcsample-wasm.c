#define JPEG_INTERNALS
#include "jinclude.h"
#include "jpeglib.h"
#include "jsimd.h"

#include <wasm_simd128.h>

#ifdef WITH_SIMD

static void expand_right_edge(JSAMPARRAY image_data, int num_rows, JDIMENSION input_cols, JDIMENSION output_cols)
{
  const int numcols = (int)(output_cols - input_cols);
  JSAMPROW ptr;
  JSAMPLE pixval;
  int row, count;

  if (numcols > 0) {
    for (row = 0; row < num_rows; row++) {
      ptr = image_data[row] + input_cols;
      pixval = ptr[-1];
      for (count = numcols; count > 0; count--)
        *ptr++ = pixval;
    }
  }
}

static inline void store_half(JSAMPLE *outptr, v128_t sums, int bits)
{
  wasm_v128_store64_lane(outptr, wasm_u8x16_narrow_i16x8(wasm_u16x8_shr(sums, bits), sums), 0);
}

GLOBAL(void)
jsimd_h2v1_downsample(j_compress_ptr cinfo, jpeg_component_info *compptr, JSAMPARRAY input_data, JSAMPARRAY output_data)
{
  const JDIMENSION output_cols = compptr->width_in_blocks * DCTSIZE;
  const v128_t bias = wasm_i32x4_splat(0x00010000);
  JDIMENSION outcol;
  int outrow;

  expand_right_edge(input_data, cinfo->max_v_samp_factor, cinfo->image_width, output_cols * 2);
  for (outrow = 0; outrow < compptr->v_samp_factor; outrow++) {
    const JSAMPROW inptr = input_data[outrow], outptr = output_data[outrow];

    for (outcol = 0; outcol < output_cols; outcol += DCTSIZE)
      store_half(outptr + outcol, wasm_i16x8_add(wasm_u16x8_extadd_pairwise_u8x16(wasm_v128_load(inptr + 2 * outcol)), bias), 1);
  }
}

GLOBAL(void)
jsimd_h2v2_downsample(j_compress_ptr cinfo, jpeg_component_info *compptr, JSAMPARRAY input_data, JSAMPARRAY output_data)
{
  const JDIMENSION output_cols = compptr->width_in_blocks * DCTSIZE;
  const v128_t bias = wasm_i32x4_splat(0x00020001);
  JDIMENSION outcol;
  int outrow;

  expand_right_edge(input_data, cinfo->max_v_samp_factor, cinfo->image_width, output_cols * 2);
  for (outrow = 0; outrow < compptr->v_samp_factor; outrow++) {
    const JSAMPROW inptr0 = input_data[2 * outrow], inptr1 = input_data[2 * outrow + 1], outptr = output_data[outrow];

    for (outcol = 0; outcol < output_cols; outcol += DCTSIZE)
      store_half(outptr + outcol,
                 wasm_i16x8_add(wasm_i16x8_add(wasm_u16x8_extadd_pairwise_u8x16(wasm_v128_load(inptr0 + 2 * outcol)),
                                               wasm_u16x8_extadd_pairwise_u8x16(wasm_v128_load(inptr1 + 2 * outcol))),
                                bias),
                 2);
  }
}
#endif
