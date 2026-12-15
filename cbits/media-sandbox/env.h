#ifndef SANDBOX_ENV_H
#define SANDBOX_ENV_H

#include <stdint.h>
#include "sandbox.h"
#include "wasm-rt.h"

SANDBOX_HIDDEN uint64_t sandbox_grow_memory(wasm_rt_memory_t *memory, uint64_t delta);

struct w2c_env {
  wasm_rt_memory_t memory;
  uint64_t deadline_ns;
  int stopped;
  uint32_t depth;
};

struct w2c_wasi__snapshot__preview1 {
  int unused;
};

#include "image-wasm.h"

#endif
