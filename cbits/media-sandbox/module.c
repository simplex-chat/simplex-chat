#include "env.h"
#include "trunc-sat.h"

#if !WASM_RT_STACK_DEPTH_COUNT
#error "the sandbox requires WASM_RT_STACK_DEPTH_COUNT=1"
#endif

#define wasm_rt_call_stack_depth (instance->w2c_env_instance->depth)
#define wasm_rt_grow_memory sandbox_grow_memory
#if defined(SIMDE_X86_SSE2_NATIVE) && !defined(SIMDE_X86_AVX512VL_NATIVE)
#define simde_wasm_u32x4_trunc_sat_f32x4 sandbox_u32x4_trunc_sat_f32x4
#endif

#include "image-wasm.c"
