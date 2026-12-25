#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "host.h"
#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#endif
#ifdef __linux__
#include <sys/resource.h>
#include <sys/syscall.h>
#endif
#ifdef __ANDROID__
#include <linux/sched.h>
#endif
#ifdef __APPLE__
#include <mach/mach.h>
#include <sys/event.h>
#endif

#if defined(_WIN32) && !defined(_M_X64) && !defined(__x86_64__)
#error "the sandbox stops calls at the deadline on Windows only on x86-64"
#endif

#if !defined(__BYTE_ORDER__) || __BYTE_ORDER__ != __ORDER_LITTLE_ENDIAN__
#error "the host copies the module's little-endian records as they are"
#endif

#if WASM_RT_USE_MMAP && !WASM_RT_MEMCHECK_GUARD_PAGES
#error "the host maps the module's memory only with guard pages"
#endif

_Static_assert(sizeof(sandbox_module_header) == 28, "the module's header record");
_Static_assert(sizeof(sandbox_module_start) == 20, "the module's start record");
_Static_assert(sizeof(sandbox_module_frame) == 20, "the module's frame record");
_Static_assert(sizeof(sandbox_module_prepared) == 8 + 16 * SANDBOX_MAX_PREPARED, "the module's prepared record");

#define MAX_SIDE 65535
#define WEBP_MAX_SCALE_DOWN 256
#define MAX_LOOPS (1u << 16)
#define MAX_DURATION_MS ((1u << 24) - 1)
#define INTERRUPT_INTERVAL_NS 50000000u
#define WORKER_STACK ((size_t)8 << 20)
#define MAX_WORKERS 5
#define MAX_DECODING 4
#define MAX_PREPARING 2
#define MAX_LARGE_INPUTS 3
#define LARGE_INPUT ((uint32_t)64 << 10)
#define HEADER_GROWTH_PAGES 5
#define MODULE_CHECK_NS 1000000u
#if WASM_RT_MEMCHECK_GUARD_PAGES
#define GUARDED_BYTES (((size_t)1 << 32) + ((size_t)2 << 20))
#endif

struct worker {
  sandbox *volatile session;
  Call call;
  void *argument;
  int status;
  int running;
  int started;
  worker *next_idle;
#ifdef _WIN32
  HANDLE thread;
  SRWLOCK lock;
  CONDITION_VARIABLE changed;
  volatile sig_atomic_t stepping;
#else
  pthread_t thread;
  pthread_mutex_t lock;
  pthread_cond_t changed;
#endif
#ifdef __APPLE__
  qos_class_t qos;
  atomic_uint sent;
  atomic_int sending;
#elif defined(__linux__)
  pid_t tid;
  clockid_t clock;
  int nice;
#endif
};

#ifdef _WIN32
static INIT_ONCE key_once = INIT_ONCE_STATIC_INIT;
static DWORD key = TLS_OUT_OF_INDEXES;

static BOOL CALLBACK create_key(PINIT_ONCE once, PVOID parameter, PVOID *context)
{
  (void)once;
  (void)parameter;
  (void)context;
  key = TlsAlloc();
  return key != TLS_OUT_OF_INDEXES;
}

static int init_key(void)
{
  return InitOnceExecuteOnce(&key_once, create_key, NULL, NULL) && key != TLS_OUT_OF_INDEXES;
}

static worker *this_worker(void)
{
  const DWORD error = GetLastError();
  worker *w = TlsGetValue(key);

  SetLastError(error);
  return w;
}

static int set_worker(worker *w)
{
  return TlsSetValue(key, w) != 0;
}
#else
static pthread_once_t key_once = PTHREAD_ONCE_INIT;
static pthread_key_t key;
static int key_created;

static void create_key(void)
{
  key_created = pthread_key_create(&key, NULL) == 0;
}

static int init_key(void)
{
  return pthread_once(&key_once, create_key) == 0 && key_created;
}

static worker *this_worker(void)
{
  return pthread_getspecific(key);
}

static int set_worker(worker *w)
{
  return pthread_setspecific(key, w) == 0;
}
#endif

static sandbox *current(void)
{
  worker *w = this_worker();

  return w ? w->session : NULL;
}

void host_leave_module(sandbox *session)
{
  session->in_module = 0;
  atomic_signal_fence(memory_order_seq_cst);
}

void wasm_rt_trap(wasm_rt_trap_t code)
{
  sandbox *session = current();

  if (!session)
    abort();
  host_leave_module(session);
  session->trap = (uint32_t)code;
  JUMP(session->jump);
}

bool wasm_rt_is_initialized(void)
{
  return true;
}

wasm_rt_memory_t *w2c_env_memory(struct w2c_env *env)
{
  return &env->memory;
}

static void stop(struct w2c_env *env, int reason)
{
  env->stopped = reason;
  wasm_rt_trap(WASM_RT_TRAP_UNREACHABLE);
}

void host_enter_module(sandbox *session)
{
  session->in_module = 1;
  atomic_signal_fence(memory_order_seq_cst);
  if (session->expired)
    stop(&session->env, SANDBOX_DEADLINE);
}

void wasm_rt_allocate_funcref_table(wasm_rt_funcref_table_t *table, uint32_t elements, uint32_t max_elements)
{
  sandbox *session = current();

  host_leave_module(session);
  table->size = elements;
  table->max_size = max_elements;
  if (!(table->data = calloc(elements, sizeof(*table->data))))
    stop(&session->env, SANDBOX_OUT_OF_MEMORY);
  host_enter_module(session);
}

void wasm_rt_free_funcref_table(wasm_rt_funcref_table_t *table)
{
  free(table->data);
}

uint64_t sandbox_grow_memory(wasm_rt_memory_t *memory, uint64_t delta)
{
  sandbox *session = current();
  const int beyond_limit = delta > memory->max_pages - memory->pages;
  uint64_t pages;

  host_leave_module(session);
  pages = wasm_rt_grow_memory(memory, delta);
  if (pages == (uint64_t)-1)
    session->grow_failed = beyond_limit ? SANDBOX_MEMORY_LIMIT : SANDBOX_OUT_OF_MEMORY;
  host_enter_module(session);
  return pages;
}

static void pause_module_clock(sandbox *session);

static void resume_module_clock(sandbox *session);

void w2c_env_read(struct w2c_env *env, u64 offset, u32 destination, u32 length)
{
  sandbox *session = (sandbox *)env;
  int failed;

  host_leave_module(session);
  if ((uint64_t)destination + length > env->memory.size || offset > session->size || length > session->size - offset)
    wasm_rt_trap(WASM_RT_TRAP_OOB);
  if (session->module_cpu_deadline_ns)
    pause_module_clock(session);
  failed = length && (!session->reader || session->reader(session->context, offset, env->memory.data + destination, length));
  if (session->module_cpu_deadline_ns)
    resume_module_clock(session);
  if (failed)
    stop(env, SANDBOX_INPUT);
  host_enter_module(session);
}

static void copy_row(uint8_t *destination, const uint8_t *source, uint32_t width, uint32_t order);

static void write_rows(sandbox *session, const uint8_t *source, uint32_t y, uint32_t count)
{
  const uint32_t orientation = session->header.orientation;
  const int swapped = orientation >= 5, mirrored = orientation == 2 || orientation == 3 || orientation == 7 || orientation == 8,
            flipped = orientation == 3 || orientation == 4 || orientation == 6 || orientation == 7;
  const size_t width = swapped ? session->frame_height : session->frame_width, height = swapped ? session->frame_width : session->frame_height;
  const size_t row_bytes = session->rows_bytes;
  uint8_t *const target = session->rows_target;
  size_t i, x, row, column;

  if (swapped) {
    for (x = 0; x < width; x++) {
      column = mirrored ? width - 1 - x : x;
      for (i = 0; i < count; i++) {
        row = flipped ? height - 1 - (y + i) : y + i;
        copy_row(target + column * row_bytes + row * 4, source + (i * width + x) * 4, 1, session->rows_order);
      }
    }
    return;
  }
  for (i = 0; i < count; i++) {
    row = flipped ? height - 1 - (y + i) : y + i;
    if (!mirrored)
      copy_row(target + row * row_bytes, source + i * width * 4, (uint32_t)width, session->rows_order);
    else
      for (x = 0; x < width; x++)
        copy_row(target + row * row_bytes + (width - 1 - x) * 4, source + (i * width + x) * 4, 1, session->rows_order);
  }
}

void w2c_env_rows(struct w2c_env *env, u32 address, u32 y, u32 count)
{
  sandbox *session = (sandbox *)env;
  const int swapped = session->header.orientation >= 5;
  const uint32_t width = swapped ? session->frame_height : session->frame_width, height = swapped ? session->frame_width : session->frame_height;

  host_leave_module(session);
  if (!session->rows_target || y != session->rows_written || count == 0 || count > height - y ||
      !host_in_memory(session, address, (uint64_t)count * width * 4))
    stop(env, SANDBOX_INVALID_OUTPUT);
  write_rows(session, env->memory.data + address, y, count);
  session->rows_written += count;
  host_enter_module(session);
}

void w2c_env_format(struct w2c_env *env, u32 format)
{
  sandbox *session = (sandbox *)env;

  if (!session->format_reported) {
    session->format_reported = 1;
    session->reported_format = format;
  }
}

#define WASI_EBADF 8
#define WASI_ENOSYS 52

u32 w2c_wasi__snapshot__preview1_clock_time_get(struct w2c_wasi__snapshot__preview1 *wasi, u32 id, u64 precision, u32 time)
{
  (void)wasi;
  (void)id;
  (void)precision;
  (void)time;
  return WASI_ENOSYS;
}

u32 w2c_wasi__snapshot__preview1_fd_close(struct w2c_wasi__snapshot__preview1 *wasi, u32 fd)
{
  (void)wasi;
  (void)fd;
  return WASI_EBADF;
}

u32 w2c_wasi__snapshot__preview1_fd_seek(struct w2c_wasi__snapshot__preview1 *wasi, u32 fd, u64 offset, u32 whence, u32 position)
{
  (void)wasi;
  (void)fd;
  (void)offset;
  (void)whence;
  (void)position;
  return WASI_EBADF;
}

u32 w2c_wasi__snapshot__preview1_fd_write(struct w2c_wasi__snapshot__preview1 *wasi, u32 fd, u32 iovs, u32 count, u32 written)
{
  (void)wasi;
  (void)fd;
  (void)iovs;
  (void)count;
  (void)written;
  return WASI_EBADF;
}

void w2c_wasi__snapshot__preview1_proc_exit(struct w2c_wasi__snapshot__preview1 *wasi, u32 code)
{
  (void)wasi;
  (void)code;
  wasm_rt_trap(WASM_RT_TRAP_UNREACHABLE);
}

static int allocate_memory(wasm_rt_memory_t *memory, uint64_t initial_pages, uint64_t max_pages)
{
  const size_t initial = (size_t)initial_pages * WASM_DEFAULT_PAGE_SIZE;
#if !WASM_RT_USE_MMAP
  const size_t reserved = initial;
  uint8_t *data = calloc(initial, 1);

  if (!data)
    return 0;
#else
  const size_t reserved = GUARDED_BYTES;
  uint8_t *data;

#ifdef _WIN32
  if (!(data = VirtualAlloc(NULL, reserved, MEM_RESERVE, PAGE_NOACCESS)))
    return 0;
  if (initial && VirtualAlloc(data, initial, MEM_COMMIT, PAGE_READWRITE) != data) {
    VirtualFree(data, 0, MEM_RELEASE);
    return 0;
  }
#else
  if ((data = mmap(NULL, reserved, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0)) == MAP_FAILED)
    return 0;
  if (initial && mprotect(data, initial, PROT_READ | PROT_WRITE) != 0) {
    munmap(data, reserved);
    return 0;
  }
#endif
#endif
  memory->data = data;
  memory->data_end = data + reserved;
  memory->page_size = WASM_DEFAULT_PAGE_SIZE;
  memory->pages = initial_pages;
  memory->max_pages = max_pages;
  memory->size = initial;
  memory->is64 = false;
  return 1;
}

static void free_memory(wasm_rt_memory_t *memory)
{
#if !WASM_RT_USE_MMAP
  free(memory->data);
#elif defined(_WIN32)
  VirtualFree(memory->data, 0, MEM_RELEASE);
#else
  munmap(memory->data, (size_t)(memory->data_end - memory->data));
#endif
}

int host_in_memory(const sandbox *session, uint64_t address, uint64_t length)
{
  return address <= session->env.memory.size && length <= session->env.memory.size - address;
}

static int read_record(const sandbox *session, uint32_t address, void *record, size_t size)
{
  if (!host_in_memory(session, address, size))
    return 0;
  memcpy(record, session->env.memory.data + address, size);
  return 1;
}

static void set_message(sandbox *session, const char *message)
{
  strncpy(session->message, message, SANDBOX_MESSAGE_SIZE - 1);
  session->message[SANDBOX_MESSAGE_SIZE - 1] = 0;
}

static int copy_guest_text(const sandbox *session, uint32_t address, char *text)
{
  uint64_t n = 0;

  if (address == 0 || !host_in_memory(session, address, 1))
    return 0;
  while (n < SANDBOX_MESSAGE_SIZE - 1 && address + n < session->env.memory.size && session->env.memory.data[address + n])
    n++;
  memcpy(text, session->env.memory.data + address, n);
  text[n] = 0;
  return n > 0;
}

static int copy_guest_message(sandbox *session, uint32_t address)
{
  return copy_guest_text(session, address, session->message);
}

const char *sandbox_status_message(int status)
{
  switch (status) {
  case SANDBOX_DEADLINE:
    return "deadline exceeded";
  case SANDBOX_MEMORY_LIMIT:
    return "image is too large";
  case SANDBOX_OUT_OF_MEMORY:
    return "out of memory";
  case SANDBOX_INVALID_ARGUMENT:
    return "invalid argument";
  case SANDBOX_INVALID_OUTPUT:
    return "invalid sandbox output";
  case SANDBOX_INPUT:
    return "input read error";
  case SANDBOX_SIGNAL_HANDLER:
    return "signal handler replaced";
  default:
    return "sandbox failure";
  }
}

static int failure(sandbox *session, int status)
{
  if (status == SANDBOX_TRAP)
    snprintf(session->message, SANDBOX_MESSAGE_SIZE, "sandbox trap %u", session->trap);
  else
    set_message(session, sandbox_status_message(status));
  return status;
}

static int decoder_failure(sandbox *session, uint32_t address)
{
  if (session->grow_failed)
    return failure(session, session->grow_failed);
  if (address == session->too_large_address)
    return failure(session, SANDBOX_MEMORY_LIMIT);
  if (copy_guest_message(session, address))
    return SANDBOX_DECODER;
  return failure(session, SANDBOX_INVALID_OUTPUT);
}

static int unsupported(sandbox *session, int status, uint32_t address)
{
  if (copy_guest_message(session, address))
    return status;
  return failure(session, SANDBOX_INVALID_OUTPUT);
}

static int trapped(sandbox *session)
{
  char too_large[SANDBOX_MESSAGE_SIZE];

  if (session->env.stopped)
    return failure(session, session->env.stopped);
  if (session->grow_failed)
    return failure(session, session->grow_failed);
  if (session->trap == WASM_RT_TRAP_UNREACHABLE && session->instantiated && copy_guest_message(session, session->message_address))
    return copy_guest_text(session, session->too_large_address, too_large) && !strcmp(session->message, too_large) ? SANDBOX_MEMORY_LIMIT : SANDBOX_DECODER;
  return failure(session, SANDBOX_TRAP);
}

uint64_t sandbox_now_ns(void)
{
#ifdef _WIN32
  LARGE_INTEGER count, frequency;

  QueryPerformanceCounter(&count);
  QueryPerformanceFrequency(&frequency);
  return (uint64_t)(count.QuadPart / frequency.QuadPart) * 1000000000u +
         (uint64_t)(count.QuadPart % frequency.QuadPart) * 1000000000u / (uint64_t)frequency.QuadPart;
#else
  struct timespec t;

  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
#endif
}

static uint64_t thread_cpu_ns(const worker *w)
{
#ifdef _WIN32
  FILETIME created, exited, kernel, user;

  if (!GetThreadTimes(w->thread, &created, &exited, &kernel, &user))
    return 0;
  return ((((uint64_t)kernel.dwHighDateTime << 32) | kernel.dwLowDateTime) + (((uint64_t)user.dwHighDateTime << 32) | user.dwLowDateTime)) * 100;
#elif defined(__APPLE__)
  thread_basic_info_data_t info;
  mach_msg_type_number_t count = THREAD_BASIC_INFO_COUNT;

  if (thread_info(pthread_mach_thread_np(w->thread), THREAD_BASIC_INFO, (thread_info_t)&info, &count) != KERN_SUCCESS)
    return 0;
  return ((uint64_t)info.user_time.seconds + (uint64_t)info.system_time.seconds) * 1000000000u +
         ((uint64_t)info.user_time.microseconds + (uint64_t)info.system_time.microseconds) * 1000u;
#else
  struct timespec t;

  if (clock_gettime(w->clock, &t) != 0)
    return 0;
  return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
#endif
}

#ifdef _WIN32
#ifndef CREATE_WAITABLE_TIMER_HIGH_RESOLUTION
#define CREATE_WAITABLE_TIMER_HIGH_RESOLUTION 0x00000002
#endif

static struct {
  SRWLOCK lock;
  HANDLE changed;
  HANDLE timer;
  sandbox *armed;
  uint64_t wake_ns;
  int started;
} watchdog = {SRWLOCK_INIT, NULL, NULL, NULL, UINT64_MAX, 0};

static INIT_ONCE watchdog_once = INIT_ONCE_STATIC_INIT;

static void lock_watchdog(void)
{
  AcquireSRWLockExclusive(&watchdog.lock);
}

static void unlock_watchdog(void)
{
  ReleaseSRWLockExclusive(&watchdog.lock);
}

static void wake_watchdog(void)
{
  SetEvent(watchdog.changed);
}

static void wait_until(uint64_t ns)
{
  const HANDLE events[2] = {watchdog.changed, watchdog.timer};
  const uint64_t now = sandbox_now_ns(), ms = ns <= now ? 0 : (ns - now) / 1000000u + 1;
  LARGE_INTEGER due;

  if (ns != UINT64_MAX && ns <= now)
    return;
  unlock_watchdog();
  if (ns == UINT64_MAX) {
    WaitForSingleObject(watchdog.changed, INFINITE);
  } else {
    due.QuadPart = -(LONGLONG)((ns - now + 99) / 100);
    if (SetWaitableTimer(watchdog.timer, &due, 0, NULL, NULL, FALSE))
      WaitForMultipleObjects(2, events, FALSE, INFINITE);
    else
      WaitForSingleObject(watchdog.changed, ms < INFINITE ? (DWORD)ms : INFINITE - 1);
  }
  lock_watchdog();
}

static void interrupt(sandbox *session)
{
  worker *w = session->worker;
  CONTEXT context;

  if (SuspendThread(w->thread) == (DWORD)-1)
    return;
  memset(&context, 0, sizeof(context));
  context.ContextFlags = CONTEXT_CONTROL;
  if (GetThreadContext(w->thread, &context) && session->in_module) {
    w->stepping = 1;
    context.EFlags |= 0x100;
    if (!SetThreadContext(w->thread, &context))
      w->stepping = 0;
  }
  ResumeThread(w->thread);
}

static LONG CALLBACK deadline_exception(PEXCEPTION_POINTERS exception)
{
  worker *w;
  sandbox *session;

  if (exception->ExceptionRecord->ExceptionCode != EXCEPTION_SINGLE_STEP || !(w = this_worker()) || !w->stepping)
    return EXCEPTION_CONTINUE_SEARCH;
  w->stepping = 0;
  if ((session = w->session) && session->in_module)
    stop(&session->env, SANDBOX_DEADLINE);
  return EXCEPTION_CONTINUE_EXECUTION;
}

static int deadline_handled(void)
{
  return 1;
}

static void watch_deadlines(void);

static DWORD WINAPI watch(LPVOID argument)
{
  (void)argument;
  watch_deadlines();
  return 0;
}

static BOOL CALLBACK add_deadline_handler(PINIT_ONCE once, PVOID parameter, PVOID *context)
{
  (void)once;
  (void)parameter;
  (void)context;
  return AddVectoredExceptionHandler(1, deadline_exception) != NULL;
}

static int start_watchdog(void)
{
  HANDLE thread;

  if (!watchdog.changed)
    watchdog.changed = CreateEventW(NULL, FALSE, FALSE, NULL);
  if (!watchdog.timer && !(watchdog.timer = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS)))
    watchdog.timer = CreateWaitableTimerW(NULL, FALSE, NULL);
  if (!watchdog.changed || !watchdog.timer || !(thread = CreateThread(NULL, 0, watch, NULL, 0, NULL)))
    return 0;
  CloseHandle(thread);
  watchdog.started = 1;
  return 1;
}

int host_run_watchdog(void)
{
  int started;

  if (!InitOnceExecuteOnce(&watchdog_once, add_deadline_handler, NULL, NULL))
    return 0;
  lock_watchdog();
  started = watchdog.started || start_watchdog();
  unlock_watchdog();
  return started;
}

static SRWLOCK pool_lock = SRWLOCK_INIT;

static CONDITION_VARIABLE pool_changed = CONDITION_VARIABLE_INIT;

static void lock_pool(void)
{
  AcquireSRWLockExclusive(&pool_lock);
}

static void unlock_pool(void)
{
  ReleaseSRWLockExclusive(&pool_lock);
}

static void wait_pool(void)
{
  SleepConditionVariableSRW(&pool_changed, &pool_lock, INFINITE, 0);
}

static void wake_pool(void)
{
  WakeAllConditionVariable(&pool_changed);
}

static void lock_worker(worker *w)
{
  AcquireSRWLockExclusive(&w->lock);
}

static void unlock_worker(worker *w)
{
  ReleaseSRWLockExclusive(&w->lock);
}

static void wait_worker(worker *w)
{
  SleepConditionVariableSRW(&w->changed, &w->lock, INFINITE, 0);
}

static void wake_worker(worker *w)
{
  WakeConditionVariable(&w->changed);
}

static void serve(worker *w);

static int worker_started(worker *w);

static DWORD WINAPI work(LPVOID argument)
{
  serve(argument);
  return 0;
}

static int start_worker(worker *w)
{
  InitializeSRWLock(&w->lock);
  InitializeConditionVariable(&w->changed);
  if (!(w->thread = CreateThread(NULL, WORKER_STACK, work, w, STACK_SIZE_PARAM_IS_A_RESERVATION, NULL)))
    return 0;
  if (worker_started(w))
    return 1;
  CloseHandle(w->thread);
  return 0;
}

static void unblock_signals(void)
{
}
#else
static struct {
  pthread_mutex_t lock;
#ifdef __APPLE__
  int queue;
#else
  pthread_cond_t changed;
#endif
  sandbox *armed;
  uint64_t wake_ns;
  int handled;
  int prepared;
  int started;
} watchdog = {.lock = PTHREAD_MUTEX_INITIALIZER, .wake_ns = UINT64_MAX};

static pthread_once_t watchdog_once = PTHREAD_ONCE_INIT;

static struct sigaction previous_deadline;

static void lock_watchdog(void)
{
  pthread_mutex_lock(&watchdog.lock);
}

static void unlock_watchdog(void)
{
  pthread_mutex_unlock(&watchdog.lock);
}

#ifdef __APPLE__
static int prepare_wait(void)
{
  struct kevent wake;

  EV_SET(&wake, 0, EVFILT_USER, EV_ADD | EV_CLEAR, 0, 0, NULL);
  if ((watchdog.queue = kqueue()) < 0)
    return 0;
  if (kevent(watchdog.queue, &wake, 1, NULL, 0, NULL) == 0)
    return 1;
  close(watchdog.queue);
  return 0;
}

static void wake_watchdog(void)
{
  struct kevent wake;

  EV_SET(&wake, 0, EVFILT_USER, 0, NOTE_TRIGGER, 0, NULL);
  kevent(watchdog.queue, &wake, 1, NULL, 0, NULL);
}

static void wait_until(uint64_t ns)
{
  const uint64_t now = sandbox_now_ns();
  struct kevent timer, event;

  if (ns != UINT64_MAX && ns <= now)
    return;
  EV_SET(&timer, 1, EVFILT_TIMER, EV_ADD | EV_ONESHOT, NOTE_NSECONDS | NOTE_CRITICAL, (intptr_t)(ns - now), NULL);
  unlock_watchdog();
  kevent(watchdog.queue, &timer, ns == UINT64_MAX ? 0 : 1, &event, 1, NULL);
  lock_watchdog();
}
#else
static int prepare_wait(void)
{
  pthread_condattr_t condition;
  int ready;

  if (pthread_condattr_init(&condition) != 0)
    return 0;
  ready = pthread_condattr_setclock(&condition, CLOCK_MONOTONIC) == 0 && pthread_cond_init(&watchdog.changed, &condition) == 0;
  pthread_condattr_destroy(&condition);
  return ready;
}

static void wake_watchdog(void)
{
  pthread_cond_signal(&watchdog.changed);
}

static void wait_until(uint64_t ns)
{
  struct timespec t;

  if (ns == UINT64_MAX) {
    pthread_cond_wait(&watchdog.changed, &watchdog.lock);
    return;
  }
  t.tv_sec = (time_t)(ns / 1000000000u);
  t.tv_nsec = (long)(ns % 1000000000u);
  pthread_cond_timedwait(&watchdog.changed, &watchdog.lock, &t);
}
#endif

#ifdef __APPLE__
static void interrupt(sandbox *session)
{
  worker *w = session->worker;

  atomic_store(&w->sending, 1);
  atomic_fetch_add(&w->sent, 1);
  if (pthread_kill(w->thread, DEADLINE_SIGNAL) != 0)
    atomic_fetch_sub(&w->sent, 1);
  atomic_store(&w->sending, 0);
}

static int sent_by_watchdog(worker *w, const siginfo_t *info)
{
  unsigned int sent;
  sigset_t pending;

  (void)info;
  do {
    while (atomic_load(&w->sending))
      ;
    sent = atomic_load(&w->sent);
  } while (atomic_load(&w->sending));
  if (!sent)
    return 0;
  if (sigpending(&pending) == 0 && !sigismember(&pending, DEADLINE_SIGNAL))
    atomic_fetch_sub(&w->sent, sent);
  return 1;
}
#else
static void interrupt(sandbox *session)
{
  siginfo_t info;

  memset(&info, 0, sizeof(info));
  info.si_signo = DEADLINE_SIGNAL;
  info.si_code = SI_QUEUE;
  info.si_pid = getpid();
  info.si_uid = getuid();
  info.si_value.sival_ptr = &watchdog;
  syscall(SYS_rt_tgsigqueueinfo, getpid(), session->worker->tid, DEADLINE_SIGNAL, &info);
}

static int sent_by_watchdog(worker *w, const siginfo_t *info)
{
  (void)w;
  return info->si_code == SI_QUEUE && info->si_pid == getpid() && info->si_value.sival_ptr == &watchdog;
}
#endif

static void chain(const struct sigaction *previous, int signal, siginfo_t *info, void *context)
{
  if (previous->sa_handler == SIG_DFL || previous->sa_handler == SIG_IGN)
    return;
  if (previous->sa_flags & SA_SIGINFO)
    previous->sa_sigaction(signal, info, context);
  else
    previous->sa_handler(signal);
}

static void deadline_signal(int signal, siginfo_t *info, void *context)
{
  worker *w = this_worker();
  sandbox *session;

  if (!w || !sent_by_watchdog(w, info))
    chain(&previous_deadline, signal, info, context);
  else if ((session = w->session) && session->expired && session->in_module)
    stop(&session->env, SANDBOX_DEADLINE);
}

static int deadline_handled(void)
{
  struct sigaction installed;

  return sigaction(DEADLINE_SIGNAL, NULL, &installed) == 0 && (installed.sa_flags & SA_SIGINFO) && installed.sa_sigaction == deadline_signal;
}

static void watch_deadlines(void);

static void name_thread(const char *name)
{
#ifdef __APPLE__
  pthread_setname_np(name);
#else
  pthread_setname_np(pthread_self(), name);
#endif
}

#ifdef __ANDROID__
static void clamp_utilization(uint32_t minimum);
#endif

static void *watch(void *argument)
{
  (void)argument;
  name_thread("sandbox-watch");
#ifdef __linux__
  setpriority(PRIO_PROCESS, 0, 0);
#endif
#ifdef __ANDROID__
  clamp_utilization(0);
#endif
  watch_deadlines();
  return NULL;
}

#if defined(__ANDROID__) && !defined(__LP64__)
typedef uint64_t Mask;

static void block_signals(Mask *previous)
{
  Mask all = ~(Mask)0;
  int reserved;

  for (reserved = __SIGRTMIN + 1; reserved < SIGRTMIN; reserved++)
    all &= ~(1ull << (reserved - 1));
  syscall(__NR_rt_sigprocmask, SIG_SETMASK, &all, previous, sizeof(all));
}

static void restore_signals(const Mask *previous)
{
  syscall(__NR_rt_sigprocmask, SIG_SETMASK, previous, NULL, sizeof(*previous));
}

static void unblock_signals(void)
{
  const uint64_t signals = 1ull << (DEADLINE_SIGNAL - 1) | 1ull << (SIGSEGV - 1) | 1ull << (SIGBUS - 1);

  syscall(__NR_rt_sigprocmask, SIG_UNBLOCK, &signals, NULL, sizeof(signals));
}
#else
typedef sigset_t Mask;

static void block_signals(Mask *previous)
{
  sigset_t all;

  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, previous);
}

static void restore_signals(const Mask *previous)
{
  pthread_sigmask(SIG_SETMASK, previous, NULL);
}

static void unblock_signals(void)
{
  sigset_t signals;

  sigemptyset(&signals);
  sigaddset(&signals, DEADLINE_SIGNAL);
  sigaddset(&signals, SIGSEGV);
  sigaddset(&signals, SIGBUS);
  pthread_sigmask(SIG_UNBLOCK, &signals, NULL);
}
#endif

static void install_deadline_handler(void)
{
  struct sigaction action;

  memset(&action, 0, sizeof(action));
  action.sa_sigaction = deadline_signal;
  action.sa_flags = SA_SIGINFO | SA_RESTART;
  sigemptyset(&action.sa_mask);
  watchdog.handled = sigaction(DEADLINE_SIGNAL, &action, &previous_deadline) == 0;
}

static int start_watchdog(void)
{
  pthread_attr_t attributes;
  Mask mask;
  pthread_t thread;

  if (!watchdog.prepared && !(watchdog.prepared = prepare_wait()))
    return 0;
  if (pthread_attr_init(&attributes) != 0)
    return 0;
#ifdef __APPLE__
  pthread_attr_set_qos_class_np(&attributes, QOS_CLASS_USER_INTERACTIVE, 0);
#endif
  block_signals(&mask);
  watchdog.started = pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED) == 0 && pthread_create(&thread, &attributes, watch, NULL) == 0;
  restore_signals(&mask);
  pthread_attr_destroy(&attributes);
  return watchdog.started;
}

int host_run_watchdog(void)
{
  int started;

  if (pthread_once(&watchdog_once, install_deadline_handler) != 0 || !watchdog.handled)
    return 0;
  lock_watchdog();
  started = watchdog.started || start_watchdog();
  unlock_watchdog();
  return started;
}

static pthread_mutex_t pool_lock = PTHREAD_MUTEX_INITIALIZER;

static pthread_cond_t pool_changed = PTHREAD_COND_INITIALIZER;

static void lock_pool(void)
{
  pthread_mutex_lock(&pool_lock);
}

static void unlock_pool(void)
{
  pthread_mutex_unlock(&pool_lock);
}

static void wait_pool(void)
{
  pthread_cond_wait(&pool_changed, &pool_lock);
}

static void wake_pool(void)
{
  pthread_cond_broadcast(&pool_changed);
}

static void lock_worker(worker *w)
{
  pthread_mutex_lock(&w->lock);
}

static void unlock_worker(worker *w)
{
  pthread_mutex_unlock(&w->lock);
}

static void wait_worker(worker *w)
{
  pthread_cond_wait(&w->changed, &w->lock);
}

static void wake_worker(worker *w)
{
  pthread_cond_signal(&w->changed);
}

static void serve(worker *w);

static int worker_started(worker *w);

static void *work(void *argument)
{
  name_thread("sandbox-worker");
  serve(argument);
  return NULL;
}

static int create_thread(worker *w)
{
  pthread_attr_t attributes;
  Mask mask;
  int created;

  if (pthread_attr_init(&attributes) != 0)
    return 0;
  block_signals(&mask);
  created = pthread_attr_setstacksize(&attributes, WORKER_STACK) == 0 && pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED) == 0 &&
            pthread_create(&w->thread, &attributes, work, w) == 0;
  restore_signals(&mask);
  pthread_attr_destroy(&attributes);
  return created;
}

static int start_worker(worker *w)
{
  if (pthread_mutex_init(&w->lock, NULL) == 0) {
    if (pthread_cond_init(&w->changed, NULL) == 0) {
      if (create_thread(w) && worker_started(w))
        return 1;
      pthread_cond_destroy(&w->changed);
    }
    pthread_mutex_destroy(&w->lock);
  }
  return 0;
}

#endif

#if !WASM_RT_MEMCHECK_GUARD_PAGES
int host_handle_faults(void)
{
  return 1;
}

static int faults_kept(void)
{
  return 1;
}
#elif defined(_WIN32)
static INIT_ONCE faults_once = INIT_ONCE_STATIC_INIT;

static LONG CALLBACK fault_exception(PEXCEPTION_POINTERS exception)
{
  const EXCEPTION_RECORD *record = exception->ExceptionRecord;
  const uint8_t *address;
  sandbox *session;

  if (record->ExceptionCode != EXCEPTION_ACCESS_VIOLATION || record->NumberParameters < 2)
    return EXCEPTION_CONTINUE_SEARCH;
  session = current();
  address = (const uint8_t *)record->ExceptionInformation[1];
  if (session && session->in_module && address >= session->env.memory.data && address < session->env.memory.data_end)
    wasm_rt_trap(WASM_RT_TRAP_OOB);
  return EXCEPTION_CONTINUE_SEARCH;
}

static BOOL CALLBACK install_fault_handler(PINIT_ONCE once, PVOID parameter, PVOID *context)
{
  (void)once;
  (void)parameter;
  (void)context;
  return AddVectoredExceptionHandler(1, fault_exception) != NULL;
}

int host_handle_faults(void)
{
  return InitOnceExecuteOnce(&faults_once, install_fault_handler, NULL, NULL);
}

static int faults_kept(void)
{
  return 1;
}
#else
static pthread_once_t faults_once = PTHREAD_ONCE_INIT;
static struct sigaction previous_segv, previous_bus;
static int faults_handled;

static void fault_signal(int signal, siginfo_t *info, void *context)
{
  const struct sigaction *previous = signal == SIGBUS ? &previous_bus : &previous_segv;
  const uint8_t *address = info->si_addr;
  sandbox *session = current();
  struct sigaction fallback;

  if (session && session->in_module && address >= session->env.memory.data && address < session->env.memory.data_end)
    wasm_rt_trap(WASM_RT_TRAP_OOB);
  if (previous->sa_handler != SIG_DFL && previous->sa_handler != SIG_IGN) {
    chain(previous, signal, info, context);
    return;
  }
  memset(&fallback, 0, sizeof(fallback));
  fallback.sa_handler = SIG_DFL;
  sigemptyset(&fallback.sa_mask);
  sigaction(signal, &fallback, NULL);
}

static int install_fault_signal(int signal, struct sigaction *previous)
{
  struct sigaction action;

  if (sigaction(signal, NULL, previous) != 0)
    return 0;
  memset(&action, 0, sizeof(action));
  action.sa_sigaction = fault_signal;
  action.sa_flags = SA_SIGINFO | (previous->sa_flags & SA_ONSTACK);
  sigemptyset(&action.sa_mask);
  return sigaction(signal, &action, NULL) == 0;
}

static void install_fault_handlers(void)
{
  faults_handled = install_fault_signal(SIGSEGV, &previous_segv) && install_fault_signal(SIGBUS, &previous_bus);
}

int host_handle_faults(void)
{
  return pthread_once(&faults_once, install_fault_handlers) == 0 && faults_handled;
}

static int fault_handled(int signal)
{
  struct sigaction installed;

  return sigaction(signal, NULL, &installed) == 0 && (installed.sa_flags & SA_SIGINFO) && installed.sa_sigaction == fault_signal;
}

static int faults_kept(void)
{
  return fault_handled(SIGSEGV) && fault_handled(SIGBUS);
}
#endif

static uint64_t next_interrupt(const sandbox *session, uint64_t now, uint64_t cpu_ns)
{
  const uint64_t left = session->module_cpu_deadline_ns > cpu_ns ? session->module_cpu_deadline_ns - cpu_ns : 0,
                 module = now + (left > MODULE_CHECK_NS ? left : MODULE_CHECK_NS);

  return module < session->env.deadline_ns ? module : session->env.deadline_ns;
}

static int module_time_left(sandbox *session, uint64_t now)
{
  uint64_t cpu_ns;

  if (session->expired || !session->module_cpu_deadline_ns || now >= session->env.deadline_ns ||
      (cpu_ns = thread_cpu_ns(session->worker)) >= session->module_cpu_deadline_ns)
    return 0;
  session->interrupt_ns = next_interrupt(session, now, cpu_ns);
  return 1;
}

static void watch_deadlines(void)
{
  sandbox *session;
  uint64_t now, next;

  lock_watchdog();
  for (;;) {
    now = sandbox_now_ns();
    next = UINT64_MAX;
    for (session = watchdog.armed; session; session = session->next_armed) {
      if (session->interrupt_ns <= now && !module_time_left(session, now)) {
        session->expired = 1;
        interrupt(session);
        session->interrupt_ns = now + INTERRUPT_INTERVAL_NS;
      }
      if (session->interrupt_ns < next)
        next = session->interrupt_ns;
    }
    watchdog.wake_ns = next;
    wait_until(next);
  }
}

static void set_interrupt(sandbox *session, uint64_t cpu_ns)
{
  session->interrupt_ns = next_interrupt(session, sandbox_now_ns(), cpu_ns);
  if (session->interrupt_ns < watchdog.wake_ns)
    wake_watchdog();
}

static void start_module_clock(sandbox *session)
{
  uint64_t cpu_ns;

  host_leave_module(session);
  cpu_ns = thread_cpu_ns(session->worker);
  lock_watchdog();
  session->module_cpu_deadline_ns = cpu_ns + session->header_cpu_ns;
  set_interrupt(session, cpu_ns);
  unlock_watchdog();
  host_enter_module(session);
}

static void pause_module_clock(sandbox *session)
{
  const uint64_t cpu_ns = thread_cpu_ns(session->worker);

  lock_watchdog();
  session->paused_cpu_ns = cpu_ns;
  session->interrupt_ns = session->env.deadline_ns;
  unlock_watchdog();
}

static void resume_module_clock(sandbox *session)
{
  const uint64_t cpu_ns = thread_cpu_ns(session->worker);

  lock_watchdog();
  session->module_cpu_deadline_ns += cpu_ns - session->paused_cpu_ns;
  set_interrupt(session, cpu_ns);
  unlock_watchdog();
}

static int arm(sandbox *session, worker *w)
{
  session->expired = 0;
  session->module_cpu_deadline_ns = 0;
  session->worker = w;
  if (!host_run_watchdog())
    return SANDBOX_OUT_OF_MEMORY;
  if (!deadline_handled() || !faults_kept())
    return SANDBOX_SIGNAL_HANDLER;
  session->interrupt_ns = session->env.deadline_ns;
  lock_watchdog();
  session->next_armed = watchdog.armed;
  watchdog.armed = session;
  if (session->interrupt_ns < watchdog.wake_ns)
    wake_watchdog();
  unlock_watchdog();
  return 0;
}

static void disarm(sandbox *session)
{
  sandbox **armed;

  lock_watchdog();
  for (armed = &watchdog.armed; *armed != session; armed = &(*armed)->next_armed)
    ;
  *armed = session->next_armed;
  unlock_watchdog();
}

static int execute(worker *w)
{
  sandbox *session = w->session;
  int status = 0;

  session->grow_failed = 0;
  session->env.stopped = 0;
  session->env.depth = 0;
  if (session->message_address != 0 && host_in_memory(session, session->message_address, 1))
    session->env.memory.data[session->message_address] = 0;
  unblock_signals();
  if ((status = arm(session, w)) != 0)
    return failure(session, status);
  if (SET_JUMP(session->jump) == 0) {
    host_enter_module(session);
    w->call(session, w->argument);
    host_leave_module(session);
  } else {
    unblock_signals();
    status = trapped(session);
  }
  disarm(session);
  return status;
}

#ifdef __ANDROID__
#define MAX_UTILIZATION 1024u

struct sched_attributes {
  uint32_t size, policy;
  uint64_t flags;
  int32_t nice;
  uint32_t priority;
  uint64_t runtime, deadline, period;
  uint32_t util_min, util_max;
};

static void clamp_utilization(uint32_t minimum)
{
  struct sched_attributes attributes = {.size = sizeof(attributes), .flags = SCHED_FLAG_KEEP_ALL | SCHED_FLAG_UTIL_CLAMP_MIN, .util_min = minimum};

  syscall(__NR_sched_setattr, 0, &attributes, 0);
}
#endif

static atomic_int fail_next_set;

void host_fail_next_worker_set(void)
{
  atomic_store(&fail_next_set, 1);
}

static void serve(worker *w)
{
  const int set = !atomic_exchange(&fail_next_set, 0) && set_worker(w);

#if defined(__linux__)
  w->tid = (pid_t)syscall(SYS_gettid);
  if (pthread_getcpuclockid(pthread_self(), &w->clock) != 0)
    w->clock = CLOCK_MONOTONIC;
#endif
  lock_worker(w);
  w->started = set ? 1 : -1;
  wake_worker(w);
  if (!set) {
    unlock_worker(w);
    return;
  }
  for (;;) {
    while (!w->running)
      wait_worker(w);
    unlock_worker(w);
#ifdef __APPLE__
    pthread_set_qos_class_self_np(w->qos == QOS_CLASS_UNSPECIFIED ? QOS_CLASS_DEFAULT : w->qos, 0);
#elif defined(__linux__)
    setpriority(PRIO_PROCESS, 0, w->nice);
#endif
#ifdef __ANDROID__
    clamp_utilization(w->session->call != CALL_PREPARE && !w->session->frame_read ? MAX_UTILIZATION : 0);
#endif
    w->status = execute(w);
    w->session = NULL;
    lock_worker(w);
    w->running = 0;
    wake_worker(w);
  }
}

static int worker_started(worker *w)
{
  int started;

  lock_worker(w);
  while (!w->started)
    wait_worker(w);
  started = w->started > 0;
  unlock_worker(w);
  return started;
}

static worker *idle_workers;

static uint32_t workers, decoding, preparing, large_inputs;

static int header_read(const sandbox *session)
{
  return session->call == CALL_HEADER && session->size <= LARGE_INPUT;
}

static worker *take_worker(const sandbox *session)
{
  const int header = header_read(session);
  const int prepare = session->call == CALL_PREPARE;
  const int large = session->size > LARGE_INPUT;
  worker *w;

  lock_pool();
  while ((!idle_workers && workers == MAX_WORKERS) || (!header && decoding == MAX_DECODING) || (prepare && preparing == MAX_PREPARING) ||
         (large && large_inputs == MAX_LARGE_INPUTS))
    wait_pool();
  decoding += !header;
  preparing += prepare;
  large_inputs += large;
  if ((w = idle_workers))
    idle_workers = w->next_idle;
  else
    workers++;
  unlock_pool();
  if (w || ((w = calloc(1, sizeof(*w))) && start_worker(w)))
    return w;
  free(w);
  lock_pool();
  workers--;
  decoding -= !header;
  preparing -= prepare;
  large_inputs -= large;
  wake_pool();
  unlock_pool();
  return NULL;
}

static void give_back(worker *w, const sandbox *session)
{
  lock_pool();
  w->next_idle = idle_workers;
  idle_workers = w;
  decoding -= !header_read(session);
  preparing -= session->call == CALL_PREPARE;
  large_inputs -= session->size > LARGE_INPUT;
  wake_pool();
  unlock_pool();
}

int host_guarded(sandbox *session, Call call, void *argument)
{
  worker *w;
  int status;

  if (!(w = take_worker(session)))
    return failure(session, SANDBOX_OUT_OF_MEMORY);
  session->env.deadline_ns = sandbox_now_ns() + session->timeout_ns;
  lock_worker(w);
  w->session = session;
  w->call = call;
  w->argument = argument;
#ifdef __APPLE__
  w->qos = qos_class_self();
#elif defined(__linux__)
  w->nice = getpriority(PRIO_PROCESS, 0);
#endif
  w->running = 1;
  wake_worker(w);
  while (w->running)
    wait_worker(w);
  status = w->status;
  unlock_worker(w);
  give_back(w, session);
  return status;
}

typedef struct {
  Call call;
  void *argument;
} First;

static void instantiate(sandbox *session, void *argument)
{
  const First *first = argument;

  session->instantiated = 1;
  wasm2c_image_instantiate(&session->instance, &session->env, &session->wasi);
  w2c_image_0x5Finitialize(&session->instance);
  session->message_address = w2c_image_error(&session->instance);
  session->too_large_address = w2c_image_oversize(&session->instance);
  if (header_read(session))
    start_module_clock(session);
  first->call(session, first->argument);
}

int host_start(const sandbox_limits *limits, size_t size, sandbox_reader reader, void *context, Call call, void *argument, sandbox **result)
{
  const uint64_t max_pages = limits->memory_limit / WASM_DEFAULT_PAGE_SIZE, header_pages = (uint64_t)wasm2c_image_min_env_memory + HEADER_GROWTH_PAGES;
  First first = {call, argument};
  sandbox *session;

  *result = NULL;
  if (size > UINT32_MAX || max_pages > wasm2c_image_max_env_memory || limits->memory_limit > PTRDIFF_MAX || !limits->timeout_ns || limits->call > CALL_HEADER ||
      limits->input > INPUT_DIB)
    return SANDBOX_INVALID_ARGUMENT;
  if (max_pages < wasm2c_image_min_env_memory)
    return SANDBOX_MEMORY_LIMIT;
  if (!init_key() || !host_handle_faults() || !(session = calloc(1, sizeof(*session))))
    return SANDBOX_OUT_OF_MEMORY;
  *result = session;
  session->timeout_ns = limits->timeout_ns;
  session->header_cpu_ns = limits->header_cpu_ns;
  session->memory_mb = (uint32_t)(limits->memory_limit >> 20);
  session->call = limits->call;
  session->input = limits->input;
  session->size = (uint32_t)size;
  session->reader = reader;
  session->context = context;
  if (!allocate_memory(&session->env.memory, wasm2c_image_min_env_memory, header_read(session) && max_pages > header_pages ? header_pages : max_pages))
    return failure(session, SANDBOX_OUT_OF_MEMORY);
  session->memory_allocated = 1;
  return host_guarded(session, instantiate, &first);
}

void host_probe(sandbox *session, void *argument)
{
  Probe *call = argument;

  call->header = w2c_image_probe(&session->instance, session->size, session->input);
}

int host_read_header(sandbox *session, uint32_t address, sandbox_header *header)
{
  sandbox_module_header record;

  if (!read_record(session, address, &record, sizeof(record)) || !session->format_reported || record.header.format != session->reported_format)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  if (record.message != 0)
    return record.header.format == FORMAT_UNSUPPORTED ? unsupported(session, SANDBOX_UNSUPPORTED, record.message)
           : record.header.format == FORMAT_UNKNOWN   ? unsupported(session, SANDBOX_UNKNOWN_FORMAT, record.message)
                                                      : decoder_failure(session, record.message);
  *header = record.header;
  if (header->format < FORMAT_JPEG || header->format > FORMAT_TIFF || header->width < 1 || header->width > MAX_SIDE || header->height < 1 ||
      header->height > MAX_SIDE || header->frames < 1 || header->loops > MAX_LOOPS || header->orientation < 1 || header->orientation > 8)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  session->header = *header;
  return 0;
}

int host_read_memory(void *context, uint64_t offset, uint8_t *bytes, uint32_t size)
{
  memcpy(bytes, (const uint8_t *)context + offset, size);
  return 0;
}

int sandbox_open(const uint8_t *data, size_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header)
{
  return sandbox_open_reader(host_read_memory, (void *)data, size, limits, session, header);
}

int sandbox_open_reader(sandbox_reader reader, void *context, uint64_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header)
{
  Probe call = {0};
  int status;

  memset(header, 0, sizeof(*header));
  *session = NULL;
  if (size > UINT32_MAX)
    return SANDBOX_INVALID_ARGUMENT;
  if ((status = host_start(limits, (size_t)size, reader, context, host_probe, &call, session)) != 0 ||
      (status = host_read_header(*session, call.header, header)) != 0)
    return status;
  (*session)->probed = 1;
  return 0;
}

static int guest_bytes(const sandbox *session, uint32_t address, uint64_t size, const uint8_t **bytes)
{
  *bytes = NULL;
  if (!host_in_memory(session, address, size))
    return 0;
  *bytes = session->env.memory.data + address;
  return 1;
}

static uint64_t output_length(const sandbox_prepare_request *request, uint32_t size)
{
  return request->request & PREPARE_DATA_URI ? SANDBOX_DATA_URI_PREFIX + 4 * (((uint64_t)size + 2) / 3) : size;
}

static int within_header(const sandbox *session, uint32_t width, uint32_t height)
{
  return width >= 1 && width <= session->header.width && height >= 1 && height <= session->header.height && (uint64_t)width * height <= SANDBOX_MAX_PIXELS;
}

typedef struct {
  uint32_t max_side, options, count;
  const sandbox_prepare_request *requests;
  uint32_t record;
} Prepare;

static void prepare(sandbox *session, void *argument)
{
  Prepare *call = argument;
  const sandbox_prepare_request *r = call->requests;

  call->record = w2c_image_prepare(&session->instance, session->size, call->max_side, call->options, session->memory_mb, call->count,
                                   r[0].request, r[0].max_size, call->count > 1 ? r[1].request : 0, call->count > 1 ? r[1].max_size : 0);
}

static int encoded_as(uint32_t format, const uint8_t *bytes, uint32_t size)
{
  return format == FORMAT_JPEG ? size >= 3 && !memcmp(bytes, "\xFF\xD8\xFF", 3) : size >= 8 && !memcmp(bytes, "\x89PNG\r\n\x1a\n", 8);
}

int host_read_prepared(sandbox *session, uint32_t address, uint32_t count, const sandbox_prepare_request *requests, sandbox_prepared *prepared)
{
  sandbox_module_prepared record;
  const sandbox_module_output *output;
  uint32_t i;

  if (!read_record(session, address, &record, sizeof(record)))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  if (record.message != 0)
    return decoder_failure(session, record.message);
  if (record.count != count)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  for (i = 0; i < count; i++) {
    output = &record.outputs[i];
    if (output->message != 0) {
      if (!copy_guest_text(session, output->message, prepared[i].message))
        return failure(session, SANDBOX_INVALID_OUTPUT);
    } else if ((output->format != FORMAT_JPEG && output->format != FORMAT_PNG) || output->size == 0 ||
               output_length(&requests[i], output->size) > requests[i].max_size || !guest_bytes(session, output->bytes, output->size, &prepared[i].bytes) ||
               !encoded_as(output->format, prepared[i].bytes, output->size)) {
      return failure(session, SANDBOX_INVALID_OUTPUT);
    } else {
      prepared[i].format = output->format;
      prepared[i].size = output->size;
    }
  }
  return 0;
}

int sandbox_prepare(sandbox *session, uint32_t max_side, uint32_t options, uint32_t count, const sandbox_prepare_request *requests, uint64_t timeout_ns,
                    sandbox_prepared *prepared)
{
  Prepare call = {max_side, options, count, requests, 0};
  int status;

  if (count < 1 || count > SANDBOX_MAX_PREPARED)
    return failure(session, SANDBOX_INVALID_ARGUMENT);
  memset(prepared, 0, sizeof(*prepared) * count);
  if (!session->probed || max_side < 1 || max_side > MAX_SIDE || (options & ~(uint32_t)(PREPARE_SQUARE | PREPARE_FITTED)) || !timeout_ns)
    return failure(session, SANDBOX_INVALID_ARGUMENT);
  session->timeout_ns = timeout_ns;
  if ((status = host_guarded(session, prepare, &call)) != 0)
    return status;
  return host_read_prepared(session, call.record, count, requests, prepared);
}

static int stop_frames(sandbox *session, int status)
{
  session->frames_failure = status;
  return status;
}

typedef struct {
  uint32_t box_width, box_height, playback, record;
} Start;

static void start_frames(sandbox *session, void *argument)
{
  Start *call = argument;

  call->record = w2c_image_start(&session->instance, session->size, call->box_width, call->box_height, session->memory_mb, call->playback);
}

static uint32_t covered_side(uint32_t cover, uint32_t side)
{
  const uint32_t smallest = side / WEBP_MAX_SCALE_DOWN + (side % WEBP_MAX_SCALE_DOWN != 0);

  return cover > smallest ? cover : smallest;
}

static int within_box(const sandbox *session, uint32_t width, uint32_t height, uint32_t box_width, uint32_t box_height, uint32_t playback)
{
  const int swapped = session->header.orientation >= 5;
  const uint32_t side_width = swapped ? box_height : box_width, side_height = swapped ? box_width : box_height;

  if (session->header.format == FORMAT_WEBP && playback == PLAYBACK_STILL)
    return width <= covered_side(side_width, session->header.width) && height <= covered_side(side_height, session->header.height);
  return width <= side_width && height <= side_height;
}

int host_read_start(sandbox *session, uint32_t address, uint32_t box_width, uint32_t box_height, uint32_t playback, sandbox_frames *frames)
{
  const int swapped = session->header.orientation >= 5;
  sandbox_module_start record;
  uint32_t width, height;

  if (!read_record(session, address, &record, sizeof(record)))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  if (record.message != 0)
    return decoder_failure(session, record.message);
  width = swapped ? record.frames.height : record.frames.width;
  height = swapped ? record.frames.width : record.frames.height;
  if (record.frames.alpha > 1 || record.frames.profile > 1 || !within_header(session, width, height) ||
      !within_box(session, width, height, box_width, box_height, playback))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  *frames = record.frames;
  return 0;
}

int sandbox_start(sandbox *session, uint32_t box_width, uint32_t box_height, uint32_t playback, uint64_t timeout_ns, sandbox_frames *frames)
{
  Start call = {box_width, box_height, playback, 0};
  int status;

  memset(frames, 0, sizeof(*frames));
  if (session->frames_failure)
    return session->frames_failure;
  if (!session->probed || session->frame_width != 0 || box_width < 1 || box_height < 1 || playback > PLAYBACK_ANIMATION || !timeout_ns)
    return stop_frames(session, failure(session, SANDBOX_INVALID_ARGUMENT));
  session->timeout_ns = timeout_ns;
  status = host_guarded(session, start_frames, &call);
  if (playback == PLAYBACK_ANIMATION)
    session->reader = NULL;
  if (status != 0 || (status = host_read_start(session, call.record, box_width, box_height, playback, frames)) != 0)
    return stop_frames(session, status);
  session->frame_width = frames->width;
  session->frame_height = frames->height;
  session->still = playback == PLAYBACK_STILL;
  return 0;
}

typedef struct {
  uint32_t record;
} Next;

static void next_frame(sandbox *session, void *argument)
{
  Next *call = argument;

  call->record = w2c_image_next(&session->instance);
}

static void copy_row(uint8_t *destination, const uint8_t *source, uint32_t width, uint32_t order)
{
  uint32_t x;

  if (order == PIXELS_RGBA) {
    memcpy(destination, source, (size_t)width * 4);
    return;
  }
  for (x = 0; x < width; x++, destination += 4, source += 4) {
    destination[0] = source[2];
    destination[1] = source[1];
    destination[2] = source[0];
    destination[3] = source[3];
  }
}

int host_read_frame(sandbox *session, uint32_t address, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t *duration)
{
  const uint32_t width = session->frame_width, height = session->frame_height;
  const size_t row = (size_t)width * 4;
  sandbox_module_frame record;
  uint32_t y;

  if (!read_record(session, address, &record, sizeof(record)))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  if (record.message != 0)
    return decoder_failure(session, record.message);
  if (record.width != width || record.height != height || record.duration > MAX_DURATION_MS)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  if (session->still) {
    if (session->rows_written != (session->header.orientation >= 5 ? width : height))
      return failure(session, SANDBOX_INVALID_OUTPUT);
  } else {
    if (!host_in_memory(session, record.pixels, (uint64_t)row * height))
      return failure(session, SANDBOX_INVALID_OUTPUT);
    for (y = 0; y < height; y++)
      copy_row(pixels + y * row_bytes, session->env.memory.data + record.pixels + y * row, width, order);
  }
  *duration = record.duration;
  return 0;
}

int sandbox_next(sandbox *session, uint64_t timeout_ns, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t height, uint32_t *duration)
{
  Next call = {0};
  int status;

  *duration = 0;
  if (session->frames_failure)
    return session->frames_failure;
  if (session->frame_width == 0 || order > PIXELS_BGRA || !pixels || row_bytes < (size_t)session->frame_width * 4 || height < session->frame_height ||
      row_bytes > SIZE_MAX / session->frame_height || !timeout_ns)
    return stop_frames(session, failure(session, SANDBOX_INVALID_ARGUMENT));
  session->timeout_ns = timeout_ns;
  if (session->still) {
    session->rows_target = pixels;
    session->rows_bytes = row_bytes;
    session->rows_order = order;
    session->rows_written = 0;
  }
  status = host_guarded(session, next_frame, &call);
  if (status == 0)
    status = host_read_frame(session, call.record, order, pixels, row_bytes, duration);
  session->rows_target = NULL;
  if (session->still)
    session->reader = NULL;
  if (status != 0)
    return stop_frames(session, status);
  session->frame_read = 1;
  return 0;
}

void sandbox_close(sandbox *session)
{
  if (!session)
    return;
  if (session->instantiated)
    wasm2c_image_free(&session->instance);
  if (session->memory_allocated)
    free_memory(&session->env.memory);
  free(session);
}

const char *sandbox_message(const sandbox *session)
{
  return session->message;
}

uint64_t sandbox_initial_memory(void)
{
  return (uint64_t)wasm2c_image_min_env_memory * WASM_DEFAULT_PAGE_SIZE;
}
