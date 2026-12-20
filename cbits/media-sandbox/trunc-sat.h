#ifndef SANDBOX_TRUNC_SAT_H
#define SANDBOX_TRUNC_SAT_H

#include <stdint.h>
#include <string.h>
#include <simde/wasm/simd128.h>

static inline simde_v128_t sandbox_u32x4_trunc_sat_f32x4(simde_v128_t a)
{
  float lanes[4];
  uint32_t truncated[4];
  simde_v128_t result;
  int i;

  memcpy(lanes, &a, sizeof(lanes));
  for (i = 0; i < 4; i++)
    truncated[i] = !(lanes[i] > 0.0f) ? 0 : lanes[i] >= 4294967296.0f ? UINT32_MAX : (uint32_t)lanes[i];
  memcpy(&result, truncated, sizeof(result));
  return result;
}

#endif
