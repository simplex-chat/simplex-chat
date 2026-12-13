#include "env.h"

#if !WASM_RT_STACK_DEPTH_COUNT
#error "the sandbox requires WASM_RT_STACK_DEPTH_COUNT=1"
#endif

#define wasm_rt_call_stack_depth (instance->w2c_env_instance->depth)
#define wasm_rt_grow_memory sandbox_grow_memory

uint64_t sandbox_grow_memory(wasm_rt_memory_t *memory, uint64_t delta);

#include "image-wasm.c"
