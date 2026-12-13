#ifndef SANDBOX_ENV_H
#define SANDBOX_ENV_H

#include <stdint.h>
#include "wasm-rt.h"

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
