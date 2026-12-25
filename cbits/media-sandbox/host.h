#ifndef HOST_H
#define HOST_H

#include <setjmp.h>
#include <signal.h>
#include "env.h"
#include "sandbox.h"

#ifdef __APPLE__
#define DEADLINE_SIGNAL SIGUSR1
#elif !defined(_WIN32)
#define DEADLINE_SIGNAL (SIGRTMAX - 4)
#endif

#ifdef _WIN32
typedef jmp_buf Jump;
#define SET_JUMP(jump) setjmp(jump)
#define JUMP(jump) longjmp(jump, 1)
#elif defined(__ANDROID__) && defined(__arm__)
typedef void *Jump[5];
#define SET_JUMP(jump) __builtin_setjmp(jump)
#define JUMP(jump) __builtin_longjmp(jump, 1)
#else
typedef sigjmp_buf Jump;
#define SET_JUMP(jump) sigsetjmp(jump, 0)
#define JUMP(jump) siglongjmp(jump, 1)
#endif

typedef struct worker worker;

struct sandbox {
  struct w2c_env env;
  struct w2c_wasi__snapshot__preview1 wasi;
  w2c_image instance;
  Jump jump;
  int memory_allocated;
  int instantiated;
  int grow_failed;
  uint32_t trap;
  uint32_t message_address;
  uint32_t too_large_address;
  int probed;
  int format_reported;
  uint32_t reported_format;
  sandbox_reader reader;
  void *context;
  uint32_t size;
  uint32_t memory_mb;
  uint32_t call;
  uint32_t input;
  sandbox_header header;
  uint32_t frame_width;
  uint32_t frame_height;
  int still;
  uint8_t *rows_target;
  size_t rows_bytes;
  uint32_t rows_order;
  uint32_t rows_written;
  int frame_read;
  int frames_failure;
  char message[SANDBOX_MESSAGE_SIZE];
  volatile sig_atomic_t in_module;
  volatile sig_atomic_t expired;
  uint64_t timeout_ns;
  uint64_t header_cpu_ns;
  uint64_t interrupt_ns;
  uint64_t module_cpu_deadline_ns;
  uint64_t paused_cpu_ns;
  sandbox *next_armed;
  worker *worker;
};

typedef void (*Call)(sandbox *session, void *argument);

typedef struct {
  uint32_t header;
} Probe;

SANDBOX_HIDDEN uint64_t sandbox_grow_memory(wasm_rt_memory_t *memory, uint64_t delta);

SANDBOX_HIDDEN void host_leave_module(sandbox *session);

SANDBOX_HIDDEN void host_enter_module(sandbox *session);

SANDBOX_HIDDEN int host_in_memory(const sandbox *session, uint64_t address, uint64_t length);

SANDBOX_HIDDEN int host_run_watchdog(void);

SANDBOX_HIDDEN int host_handle_faults(void);

SANDBOX_HIDDEN void host_fail_next_worker_set(void);

SANDBOX_HIDDEN int host_guarded(sandbox *session, Call call, void *argument);

SANDBOX_HIDDEN int host_start(const sandbox_limits *limits, size_t size, sandbox_reader reader, void *context, Call call, void *argument,
                              sandbox **result);

SANDBOX_HIDDEN void host_probe(sandbox *session, void *argument);

SANDBOX_HIDDEN int host_read_header(sandbox *session, uint32_t address, sandbox_header *header);

SANDBOX_HIDDEN int host_read_memory(void *context, uint64_t offset, uint8_t *bytes, uint32_t size);

SANDBOX_HIDDEN int host_read_start(sandbox *session, uint32_t address, uint32_t box_width, uint32_t box_height, uint32_t playback, sandbox_frames *frames);

SANDBOX_HIDDEN int host_read_frame(sandbox *session, uint32_t address, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t *duration);

SANDBOX_HIDDEN int host_read_prepared(sandbox *session, uint32_t address, uint32_t count, const sandbox_prepare_request *requests,
                                      sandbox_prepared *prepared);

#endif
