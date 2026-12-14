#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <setjmp.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "env.h"
#include "sandbox.h"
#ifdef _WIN32
#include <windows.h>
#else
#include <pthread.h>
#include <sys/mman.h>
#include <time.h>
#include <unistd.h>
#endif
#ifdef __linux__
#include <sys/syscall.h>
#endif
#ifdef __APPLE__
#include <sys/event.h>
#endif

#if defined(_WIN32) && !defined(_M_X64) && !defined(__x86_64__)
#error "the sandbox stops calls at the deadline on Windows only on x86-64"
#endif

#define HEADER_SIZE 28
#define OUTPUT_SIZE 36
#define START_SIZE 20
#define FRAME_SIZE 20
#define PREPARED_OUTPUT_SIZE 16
#define PREPARED_SIZE (8 + PREPARED_OUTPUT_SIZE * SANDBOX_MAX_PREPARED)
#define MAX_METADATA (64u << 20)
#define MAX_SIDE 65535
#define MAX_OUTPUT_PIXELS ((1u << 30) - 1)
#define MAX_LOOPS (1u << 16)
#define MAX_DURATION_MS ((1u << 24) - 1)
#define INTERRUPT_INTERVAL_NS 50000000u
#define WORKER_STACK ((size_t)8 << 20)
#define MAX_WORKERS 4
#define MAX_PREPARING 2
#if WASM_RT_MEMCHECK_GUARD_PAGES
#define GUARDED_BYTES (((size_t)1 << 32) + ((size_t)2 << 20))
#endif
#ifdef __APPLE__
#define DEADLINE_SIGNAL SIGUSR1
#elif !defined(_WIN32)
#define DEADLINE_SIGNAL (SIGRTMAX - 4)
#endif

#ifdef _WIN32
typedef jmp_buf Jump;
#define SET_JUMP(jump) setjmp(jump)
#define JUMP(jump) longjmp(jump, 1)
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
  sandbox_reader reader;
  void *context;
  uint32_t size;
  uint32_t memory_mb;
  uint32_t call;
  sandbox_header header;
  uint32_t frame_width;
  uint32_t frame_height;
  uint32_t restart;
  int frames_failure;
  char message[SANDBOX_MESSAGE_SIZE];
  volatile sig_atomic_t in_module;
  volatile sig_atomic_t expired;
  uint64_t interrupt_ns;
  sandbox *next_armed;
  worker *worker;
};

typedef void (*Call)(sandbox *session, void *argument);

struct worker {
  sandbox *volatile session;
  Call call;
  void *argument;
  int status;
  int running;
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
  key_created = pthread_key_create(&key, free) == 0;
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


static void leave_module(sandbox *session)
{
  session->in_module = 0;
  atomic_signal_fence(memory_order_seq_cst);
}

void wasm_rt_trap(wasm_rt_trap_t code)
{
  sandbox *session = current();

  if (!session)
    abort();
  leave_module(session);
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

static void enter_module(sandbox *session)
{
  session->in_module = 1;
  atomic_signal_fence(memory_order_seq_cst);
  if (session->expired)
    stop(&session->env, SANDBOX_DEADLINE);
}

void wasm_rt_allocate_funcref_table(wasm_rt_funcref_table_t *table, uint32_t elements, uint32_t max_elements)
{
  sandbox *session = current();

  leave_module(session);
  table->size = elements;
  table->max_size = max_elements;
  if (!(table->data = calloc(elements, sizeof(*table->data))))
    stop(&session->env, SANDBOX_OUT_OF_MEMORY);
  enter_module(session);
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

  leave_module(session);
  pages = wasm_rt_grow_memory(memory, delta);
  if (pages == (uint64_t)-1)
    session->grow_failed = beyond_limit ? SANDBOX_MEMORY_LIMIT : SANDBOX_OUT_OF_MEMORY;
  enter_module(session);
  return pages;
}

void w2c_env_read(struct w2c_env *env, u64 offset, u32 destination, u32 length)
{
  sandbox *session = (sandbox *)env;

  leave_module(session);
  if ((uint64_t)destination + length > env->memory.size || offset > session->size || length > session->size - offset)
    wasm_rt_trap(WASM_RT_TRAP_OOB);
  if (length && (!session->reader || session->reader(session->context, offset, env->memory.data + destination, length)))
    stop(env, SANDBOX_INPUT);
  enter_module(session);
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
#if WASM_RT_MEMCHECK_GUARD_PAGES
  const size_t reserved = GUARDED_BYTES;
#else
  const size_t reserved = (size_t)max_pages * WASM_DEFAULT_PAGE_SIZE;
#endif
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

static int in_memory(const sandbox *session, uint64_t address, uint64_t length)
{
  return address <= session->env.memory.size && length <= session->env.memory.size - address;
}

static uint32_t read_u32(const sandbox *session, uint32_t address)
{
  const uint8_t *p = session->env.memory.data + address;

  return p[0] | p[1] << 8 | p[2] << 16 | (uint32_t)p[3] << 24;
}

static void set_message(sandbox *session, const char *message)
{
  strncpy(session->message, message, SANDBOX_MESSAGE_SIZE - 1);
  session->message[SANDBOX_MESSAGE_SIZE - 1] = 0;
}

static int copy_guest_text(const sandbox *session, uint32_t address, char *text)
{
  uint64_t n = 0;

  if (address == 0 || !in_memory(session, address, 1))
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

static int failure(sandbox *session, int status)
{
  switch (status) {
  case SANDBOX_DEADLINE:
    set_message(session, "deadline exceeded");
    break;
  case SANDBOX_MEMORY_LIMIT:
    set_message(session, "image is too large");
    break;
  case SANDBOX_OUT_OF_MEMORY:
    set_message(session, "out of memory");
    break;
  case SANDBOX_INVALID_ARGUMENT:
    set_message(session, "invalid argument");
    break;
  case SANDBOX_INVALID_OUTPUT:
    set_message(session, "invalid sandbox output");
    break;
  case SANDBOX_INPUT:
    set_message(session, "input read error");
    break;
  case SANDBOX_SIGNAL_HANDLER:
    set_message(session, "signal handler replaced");
    break;
  case SANDBOX_TRAP:
    snprintf(session->message, SANDBOX_MESSAGE_SIZE, "sandbox trap %u", session->trap);
    break;
  }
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

static int unsupported(sandbox *session, uint32_t address)
{
  if (copy_guest_message(session, address))
    return SANDBOX_UNSUPPORTED;
  return failure(session, SANDBOX_INVALID_OUTPUT);
}

static int trapped(sandbox *session)
{
  if (session->env.stopped)
    return failure(session, session->env.stopped);
  if (session->grow_failed)
    return failure(session, session->grow_failed);
  if (session->trap == WASM_RT_TRAP_UNREACHABLE && session->instantiated && copy_guest_message(session, session->message_address))
    return SANDBOX_DECODER;
  return failure(session, SANDBOX_TRAP);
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

static BOOL CALLBACK start_watchdog(PINIT_ONCE once, PVOID parameter, PVOID *context)
{
  HANDLE thread;

  (void)once;
  (void)parameter;
  (void)context;
  watchdog.changed = CreateEventW(NULL, FALSE, FALSE, NULL);
  watchdog.timer = CreateWaitableTimerExW(NULL, NULL, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
  if (!watchdog.timer)
    watchdog.timer = CreateWaitableTimerW(NULL, FALSE, NULL);
  if (watchdog.changed && watchdog.timer && AddVectoredExceptionHandler(1, deadline_exception) &&
      (thread = CreateThread(NULL, 0, watch, NULL, 0, NULL))) {
    CloseHandle(thread);
    watchdog.started = 1;
  }
  return TRUE;
}

static int run_watchdog(void)
{
  return InitOnceExecuteOnce(&watchdog_once, start_watchdog, NULL, NULL) && watchdog.started;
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

static DWORD WINAPI work(LPVOID argument)
{
  serve(argument);
  return 0;
}

static int start_worker(worker *w)
{
  InitializeSRWLock(&w->lock);
  InitializeConditionVariable(&w->changed);
  return (w->thread = CreateThread(NULL, WORKER_STACK, work, w, STACK_SIZE_PARAM_IS_A_RESERVATION, NULL)) != NULL;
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
  return (watchdog.queue = kqueue()) >= 0 && kevent(watchdog.queue, &wake, 1, NULL, 0, NULL) == 0;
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

static void *watch(void *argument)
{
  (void)argument;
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

static void save_signals(Mask *mask)
{
  syscall(__NR_rt_sigprocmask, SIG_BLOCK, NULL, mask, sizeof(*mask));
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

static void save_signals(Mask *mask)
{
  pthread_sigmask(SIG_BLOCK, NULL, mask);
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

static void start_watchdog(void)
{
  pthread_attr_t attributes;
  struct sigaction action;
  Mask mask;
  pthread_t thread;

  memset(&action, 0, sizeof(action));
  action.sa_sigaction = deadline_signal;
  action.sa_flags = SA_SIGINFO | SA_RESTART;
  sigemptyset(&action.sa_mask);
  if (!prepare_wait() || sigaction(DEADLINE_SIGNAL, &action, &previous_deadline) != 0 || pthread_attr_init(&attributes) != 0)
    return;
#ifdef __APPLE__
  pthread_attr_set_qos_class_np(&attributes, QOS_CLASS_USER_INTERACTIVE, 0);
#endif
  block_signals(&mask);
  watchdog.started = pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED) == 0 && pthread_create(&thread, &attributes, watch, NULL) == 0;
  restore_signals(&mask);
  pthread_attr_destroy(&attributes);
}

static int run_watchdog(void)
{
  return pthread_once(&watchdog_once, start_watchdog) == 0 && watchdog.started;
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

static void *work(void *argument)
{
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
      if (create_thread(w))
        return 1;
      pthread_cond_destroy(&w->changed);
    }
    pthread_mutex_destroy(&w->lock);
  }
  return 0;
}

#endif

#if !WASM_RT_MEMCHECK_GUARD_PAGES
static int handle_faults(void)
{
  return 1;
}

static int faults_kept(void)
{
  return 1;
}
#elif defined(_WIN32)
static INIT_ONCE faults_once = INIT_ONCE_STATIC_INIT;
static int faults_handled;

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
  faults_handled = AddVectoredExceptionHandler(1, fault_exception) != NULL;
  return TRUE;
}

static int handle_faults(void)
{
  return InitOnceExecuteOnce(&faults_once, install_fault_handler, NULL, NULL) && faults_handled;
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

static int handle_faults(void)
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

static void watch_deadlines(void)
{
  sandbox *session;
  uint64_t now, next;

  lock_watchdog();
  for (;;) {
    now = sandbox_now_ns();
    next = UINT64_MAX;
    for (session = watchdog.armed; session; session = session->next_armed) {
      if (session->interrupt_ns <= now) {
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

static int arm(sandbox *session, worker *w)
{
  session->expired = 0;
  session->worker = w;
  if (!run_watchdog())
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
  if (session->message_address != 0 && in_memory(session, session->message_address, 1))
    session->env.memory.data[session->message_address] = 0;
  unblock_signals();
  if ((status = arm(session, w)) != 0)
    return failure(session, status);
  if (SET_JUMP(session->jump) == 0) {
    enter_module(session);
    w->call(session, w->argument);
    leave_module(session);
  } else {
    unblock_signals();
    status = trapped(session);
  }
  disarm(session);
  return status;
}

static void serve(worker *w)
{
  set_worker(w);
#if defined(__linux__)
  w->tid = (pid_t)syscall(SYS_gettid);
#endif
  lock_worker(w);
  for (;;) {
    while (!w->running)
      wait_worker(w);
    unlock_worker(w);
#ifdef __APPLE__
    pthread_set_qos_class_self_np(w->qos == QOS_CLASS_UNSPECIFIED ? QOS_CLASS_DEFAULT : w->qos, 0);
#endif
    w->status = execute(w);
    w->session = NULL;
    lock_worker(w);
    w->running = 0;
    wake_worker(w);
  }
}

static worker *idle_workers;

static uint32_t workers, preparing;

static worker *take_worker(uint32_t call)
{
  const int prepare = call == CALL_PREPARE;
  worker *w;

  lock_pool();
  while ((!idle_workers && workers == MAX_WORKERS) || (prepare && preparing == MAX_PREPARING))
    wait_pool();
  preparing += prepare;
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
  preparing -= prepare;
  wake_pool();
  unlock_pool();
  return NULL;
}

static void give_back(worker *w, uint32_t call)
{
  lock_pool();
  w->next_idle = idle_workers;
  idle_workers = w;
  preparing -= call == CALL_PREPARE;
  wake_pool();
  unlock_pool();
}

static int guarded(sandbox *session, Call call, void *argument)
{
  const uint64_t requested_ns = sandbox_now_ns();
  worker *w;
  int status;

  if (!(w = take_worker(session->call)))
    return failure(session, SANDBOX_OUT_OF_MEMORY);
  session->env.deadline_ns += sandbox_now_ns() - requested_ns;
  lock_worker(w);
  w->session = session;
  w->call = call;
  w->argument = argument;
#ifdef __APPLE__
  w->qos = qos_class_self();
#endif
  w->running = 1;
  wake_worker(w);
  while (w->running)
    wait_worker(w);
  status = w->status;
  unlock_worker(w);
  give_back(w, session->call);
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
  session->too_large_address = w2c_image_too_large(&session->instance);
  first->call(session, first->argument);
}

static int start(const sandbox_limits *limits, size_t size, sandbox_reader reader, void *context, Call call, void *argument, sandbox **result)
{
  const uint64_t max_pages = limits->memory_limit / WASM_DEFAULT_PAGE_SIZE;
  First first = {call, argument};
  sandbox *session;

  *result = NULL;
  if (size > UINT32_MAX || max_pages > wasm2c_image_max_env_memory || limits->memory_limit > PTRDIFF_MAX || !limits->deadline_ns || limits->call > CALL_PREPARE)
    return SANDBOX_INVALID_ARGUMENT;
  if (max_pages < wasm2c_image_min_env_memory)
    return SANDBOX_MEMORY_LIMIT;
  if (!init_key() || !handle_faults() || !(session = calloc(1, sizeof(*session))))
    return SANDBOX_OUT_OF_MEMORY;
  *result = session;
  session->env.deadline_ns = limits->deadline_ns;
  session->memory_mb = (uint32_t)(limits->memory_limit >> 20);
  session->call = limits->call;
  session->size = (uint32_t)size;
  session->reader = reader;
  session->context = context;
  if (!allocate_memory(&session->env.memory, wasm2c_image_min_env_memory, max_pages))
    return failure(session, SANDBOX_OUT_OF_MEMORY);
  session->memory_allocated = 1;
  return guarded(session, instantiate, &first);
}

typedef struct {
  uint32_t header;
} Probe;

static void probe(sandbox *session, void *argument)
{
  Probe *call = argument;

  call->header = w2c_image_probe(&session->instance, session->size);
}

static int read_header(sandbox *session, uint32_t address, sandbox_header *header)
{
  uint32_t message;

  if (!in_memory(session, address, HEADER_SIZE))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  message = read_u32(session, address);
  if (message != 0)
    return read_u32(session, address + 4) == 0 ? unsupported(session, message) : decoder_failure(session, message);
  header->format = read_u32(session, address + 4);
  header->width = read_u32(session, address + 8);
  header->height = read_u32(session, address + 12);
  header->frames = read_u32(session, address + 16);
  header->loops = read_u32(session, address + 20);
  header->orientation = read_u32(session, address + 24);
  if (header->format < FORMAT_JPEG || header->format > FORMAT_TIFF || header->width < 1 || header->width > MAX_SIDE || header->height < 1 ||
      header->height > MAX_SIDE || header->frames < 1 || header->loops > MAX_LOOPS || header->orientation < 1 || header->orientation > 8)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  session->header = *header;
  return 0;
}

static int read_memory(void *context, uint64_t offset, uint8_t *bytes, uint32_t size)
{
  memcpy(bytes, (const uint8_t *)context + offset, size);
  return 0;
}

int sandbox_open(const uint8_t *data, size_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header)
{
  return sandbox_open_reader(read_memory, (void *)data, size, limits, session, header);
}

int sandbox_open_reader(sandbox_reader reader, void *context, uint64_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header)
{
  Probe call = {0};
  int status;

  memset(header, 0, sizeof(*header));
  *session = NULL;
  if (size > UINT32_MAX)
    return SANDBOX_INVALID_ARGUMENT;
  if ((status = start(limits, (size_t)size, reader, context, probe, &call, session)) != 0 ||
      (status = read_header(*session, call.header, header)) != 0)
    return status;
  (*session)->probed = 1;
  return 0;
}

typedef struct {
  uint32_t box_width, box_height, output;
} Decode;

static void decode(sandbox *session, void *argument)
{
  Decode *call = argument;

  call->output = w2c_image_decode(&session->instance, session->size, call->box_width, call->box_height, session->memory_mb);
}

static uint32_t layout_channels(uint32_t format, uint32_t layout)
{
  switch (layout) {
  case LAYOUT_Y8:
    return format == FORMAT_JPEG ? 1 : 0;
  case LAYOUT_RGB8:
    return format == FORMAT_GIF || format == FORMAT_BMP || format == FORMAT_TIFF ? 0 : 3;
  case LAYOUT_RGBA8:
    return format == FORMAT_JPEG ? 0 : 4;
  case LAYOUT_CMYK8:
    return format == FORMAT_JPEG ? 4 : 0;
  default:
    return 0;
  }
}

static int guest_bytes(const sandbox *session, uint32_t address, uint64_t size, uint64_t limit, const uint8_t **bytes)
{
  *bytes = NULL;
  if (address == 0 && size == 0)
    return 1;
  if (size > limit || !in_memory(session, address, size))
    return 0;
  *bytes = session->env.memory.data + address;
  return 1;
}

static int within_header(const sandbox *session, uint32_t width, uint32_t height)
{
  return width >= 1 && width <= session->header.width && height >= 1 && height <= session->header.height && (uint64_t)width * height <= MAX_OUTPUT_PIXELS;
}

static int read_output(sandbox *session, uint32_t address, sandbox_image *image)
{
  uint32_t message, width, height, layout, channels;

  if (!in_memory(session, address, OUTPUT_SIZE))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  message = read_u32(session, address);
  if (message != 0)
    return decoder_failure(session, message);
  width = read_u32(session, address + 4);
  height = read_u32(session, address + 8);
  layout = read_u32(session, address + 12);
  channels = layout_channels(session->header.format, layout);
  if (!within_header(session, width, height) || channels == 0)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  image->width = width;
  image->height = height;
  image->layout = layout;
  image->icc_size = read_u32(session, address + 24);
  image->exif_size = read_u32(session, address + 32);
  if (!guest_bytes(session, read_u32(session, address + 16), (uint64_t)width * height * channels, SIZE_MAX, &image->pixels) ||
      !guest_bytes(session, read_u32(session, address + 20), image->icc_size, MAX_METADATA, &image->icc) ||
      !guest_bytes(session, read_u32(session, address + 28), image->exif_size, session->size, &image->exif)) {
    memset(image, 0, sizeof(*image));
    return failure(session, SANDBOX_INVALID_OUTPUT);
  }
  return 0;
}

int sandbox_decode(sandbox *session, uint32_t box_width, uint32_t box_height, uint64_t deadline_ns, sandbox_image *image)
{
  Decode call = {box_width, box_height, 0};
  int status;

  memset(image, 0, sizeof(*image));
  if (!session->probed || box_width < 1 || box_height < 1 || !deadline_ns)
    return failure(session, SANDBOX_INVALID_ARGUMENT);
  session->env.deadline_ns = deadline_ns;
  if ((status = guarded(session, decode, &call)) != 0)
    return status;
  return read_output(session, call.output, image);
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

static int read_prepared(sandbox *session, uint32_t address, const Prepare *call, sandbox_prepared *prepared)
{
  uint32_t message, i, at, format, size;

  if (!in_memory(session, address, PREPARED_SIZE))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  message = read_u32(session, address);
  if (message != 0)
    return decoder_failure(session, message);
  if (read_u32(session, address + 4) != call->count)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  for (i = 0; i < call->count; i++) {
    at = address + 8 + PREPARED_OUTPUT_SIZE * i;
    message = read_u32(session, at);
    format = read_u32(session, at + 4);
    size = read_u32(session, at + 12);
    if (message != 0) {
      if (!copy_guest_text(session, message, prepared[i].message))
        return failure(session, SANDBOX_INVALID_OUTPUT);
    } else if ((format != FORMAT_JPEG && format != FORMAT_PNG) || size == 0 || size > call->requests[i].max_size ||
               !guest_bytes(session, read_u32(session, at + 8), size, call->requests[i].max_size, &prepared[i].bytes) ||
               !encoded_as(format, prepared[i].bytes, size)) {
      memset(prepared, 0, sizeof(*prepared) * call->count);
      return failure(session, SANDBOX_INVALID_OUTPUT);
    } else {
      prepared[i].format = format;
      prepared[i].size = size;
    }
  }
  return 0;
}

int sandbox_prepare(sandbox *session, uint32_t max_side, uint32_t options, uint32_t count, const sandbox_prepare_request *requests, uint64_t deadline_ns,
                    sandbox_prepared *prepared)
{
  Prepare call = {max_side, options, count, requests, 0};
  int status;

  if (count < 1 || count > SANDBOX_MAX_PREPARED)
    return failure(session, SANDBOX_INVALID_ARGUMENT);
  memset(prepared, 0, sizeof(*prepared) * count);
  if (!session->probed || max_side < 1 || max_side > MAX_SIDE || (options & ~(uint32_t)(PREPARE_SQUARE | PREPARE_FITTED)) || !deadline_ns)
    return failure(session, SANDBOX_INVALID_ARGUMENT);
  session->env.deadline_ns = deadline_ns;
  if ((status = guarded(session, prepare, &call)) != 0)
    return status;
  return read_prepared(session, call.record, &call, prepared);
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

static int read_start(sandbox *session, uint32_t address, sandbox_frames *frames)
{
  const int swapped = session->header.orientation >= 5;
  uint32_t message, alpha, profile, width, height;

  if (!in_memory(session, address, START_SIZE))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  message = read_u32(session, address);
  if (message != 0)
    return decoder_failure(session, message);
  alpha = read_u32(session, address + 4);
  profile = read_u32(session, address + 8);
  width = read_u32(session, address + 12);
  height = read_u32(session, address + 16);
  if (alpha > 1 || profile > 1 || !within_header(session, swapped ? height : width, swapped ? width : height))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  frames->alpha = alpha;
  frames->profile = profile;
  frames->width = width;
  frames->height = height;
  return 0;
}

int sandbox_start(sandbox *session, uint32_t box_width, uint32_t box_height, uint32_t playback, uint64_t deadline_ns, sandbox_frames *frames)
{
  Start call = {box_width, box_height, playback, 0};
  int status;

  memset(frames, 0, sizeof(*frames));
  if (session->frames_failure)
    return session->frames_failure;
  if (!session->probed || session->frame_width != 0 || box_width < 1 || box_height < 1 || playback > PLAYBACK_ANIMATION || !deadline_ns)
    return stop_frames(session, failure(session, SANDBOX_INVALID_ARGUMENT));
  session->env.deadline_ns = deadline_ns;
  status = guarded(session, start_frames, &call);
  session->reader = NULL;
  if (status != 0 || (status = read_start(session, call.record, frames)) != 0)
    return stop_frames(session, status);
  session->frame_width = frames->width;
  session->frame_height = frames->height;
  return 0;
}

typedef struct {
  uint32_t restart, record;
} Next;

static void next_frame(sandbox *session, void *argument)
{
  Next *call = argument;

  call->record = w2c_image_next(&session->instance, call->restart);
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

static int read_frame(sandbox *session, uint32_t address, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t *duration)
{
  const uint32_t width = session->frame_width, height = session->frame_height;
  const size_t row = (size_t)width * 4;
  uint32_t message, source, milliseconds, y;

  if (!in_memory(session, address, FRAME_SIZE))
    return failure(session, SANDBOX_INVALID_OUTPUT);
  message = read_u32(session, address);
  if (message != 0)
    return decoder_failure(session, message);
  source = read_u32(session, address + 12);
  milliseconds = read_u32(session, address + 16);
  if (read_u32(session, address + 4) != width || read_u32(session, address + 8) != height || !in_memory(session, source, (uint64_t)row * height) ||
      milliseconds > MAX_DURATION_MS)
    return failure(session, SANDBOX_INVALID_OUTPUT);
  for (y = 0; y < height; y++)
    copy_row(pixels + y * row_bytes, session->env.memory.data + source + y * row, width, order);
  *duration = milliseconds;
  return 0;
}

int sandbox_next(sandbox *session, uint64_t deadline_ns, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t *duration)
{
  Next call = {session->restart, 0};
  int status;

  *duration = 0;
  if (session->frames_failure)
    return session->frames_failure;
  if (session->frame_width == 0 || order > PIXELS_BGRA || !pixels || row_bytes < (size_t)session->frame_width * 4 ||
      row_bytes > SIZE_MAX / session->frame_height || !deadline_ns)
    return stop_frames(session, failure(session, SANDBOX_INVALID_ARGUMENT));
  session->env.deadline_ns = deadline_ns;
  if ((status = guarded(session, next_frame, &call)) != 0 || (status = read_frame(session, call.record, order, pixels, row_bytes, duration)) != 0)
    return stop_frames(session, status);
  session->restart = 0;
  return 0;
}

void sandbox_rewind(sandbox *session)
{
  session->restart = 1;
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

typedef struct {
  uint32_t argument, value;
} Test;

static void load(sandbox *session, void *argument)
{
  Test *call = argument;

  call->value = w2c_image_load(&session->instance, call->argument);
}

static void spin(sandbox *session, void *argument)
{
  (void)argument;
  w2c_image_spin(&session->instance);
}

static void tree(sandbox *session, void *argument)
{
  Test *call = argument;

  call->value = w2c_image_tree(&session->instance, call->argument);
}

static void grow(sandbox *session, void *argument)
{
  Test *call = argument;

  call->value = w2c_image_grow(&session->instance, call->argument);
}

typedef struct {
  uint32_t address, length, format, width, height;
  const uint8_t *data;
  sandbox_header header;
  int status;
} Placed;

static void place(sandbox *session, const Placed *placed)
{
  if (placed->length && in_memory(session, placed->address, placed->length))
    memcpy(session->env.memory.data + placed->address, placed->data, placed->length);
}

static void read_placed_header(sandbox *session, void *argument)
{
  Placed *placed = argument;

  place(session, placed);
  placed->status = read_header(session, placed->address, &placed->header);
}

static void read_placed_output(sandbox *session, void *argument)
{
  Placed *placed = argument;
  sandbox_image image = {0};

  place(session, placed);
  session->header.format = placed->format;
  session->header.width = placed->width;
  session->header.height = placed->height;
  placed->status = read_output(session, placed->address, &image);
}

static int run_test(const sandbox_limits *limits, size_t size, Call call, void *argument, char *message)
{
  sandbox *session;
  int status = start(limits, size, NULL, NULL, call, argument, &session);

  message[0] = 0;
  if (session)
    memcpy(message, session->message, SANDBOX_MESSAGE_SIZE);
  sandbox_close(session);
  return status;
}

int sandbox_load(const sandbox_limits *limits, uint32_t address, uint32_t *value, char *message)
{
  Test test = {address, 0};
  int status = run_test(limits, 0, load, &test, message);

  *value = test.value;
  return status;
}

int sandbox_spin(const sandbox_limits *limits, char *message)
{
  Test test = {0, 0};

  return run_test(limits, 0, spin, &test, message);
}

int sandbox_tree(const sandbox_limits *limits, uint32_t depth, uint32_t *value, char *message)
{
  Test test = {depth, 0};
  int status = run_test(limits, 0, tree, &test, message);

  *value = test.value;
  return status;
}

int sandbox_grow(const sandbox_limits *limits, uint32_t iterations, uint32_t *pages, char *message)
{
  Test test = {iterations, 0};
  int status = run_test(limits, 0, grow, &test, message);

  *pages = test.value;
  return status;
}

int sandbox_trap_after_failures(const sandbox_limits *limits, const uint8_t *data, size_t size, char *message)
{
  Probe probing = {0};
  Test growth = {0, 0}, beyond = {UINT32_MAX, 0};
  sandbox *session;
  int status = start(limits, size, read_memory, (void *)data, probe, &probing, &session);

  message[0] = 0;
  if (status == 0 && (status = guarded(session, grow, &growth)) == 0)
    status = guarded(session, load, &beyond);
  if (session)
    memcpy(message, session->message, SANDBOX_MESSAGE_SIZE);
  sandbox_close(session);
  return status;
}

int sandbox_read_header(const sandbox_limits *limits, uint32_t address, const uint8_t *data, uint32_t length, sandbox_header *header, char *message)
{
  Placed placed = {.address = address, .length = length, .data = data};
  int status = run_test(limits, 0, read_placed_header, &placed, message);

  *header = placed.header;
  return status ? status : placed.status;
}

int sandbox_read_output(const sandbox_limits *limits, uint32_t size, uint32_t format, uint32_t width, uint32_t height, uint32_t address,
                        const uint8_t *data, uint32_t length, char *message)
{
  Placed placed = {.address = address, .length = length, .format = format, .width = width, .height = height, .data = data};
  int status = run_test(limits, size, read_placed_output, &placed, message);

  return status ? status : placed.status;
}

static void read_placed_start(sandbox *session, void *argument)
{
  Placed *placed = argument;
  sandbox_frames frames = {0};

  place(session, placed);
  session->header.width = placed->width;
  session->header.height = placed->height;
  placed->status = read_start(session, placed->address, &frames);
}

int sandbox_read_start(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t address, const uint8_t *data, uint32_t length,
                       char *message)
{
  Placed placed = {.address = address, .length = length, .width = width, .height = height, .data = data};
  int status = run_test(limits, 0, read_placed_start, &placed, message);

  return status ? status : placed.status;
}

static void read_placed_frame(sandbox *session, void *argument)
{
  Placed *placed = argument;
  uint8_t *pixels;
  uint32_t duration;

  leave_module(session);
  pixels = malloc((size_t)placed->width * placed->height * 4 + 1);
  place(session, placed);
  session->frame_width = placed->width;
  session->frame_height = placed->height;
  placed->status = pixels ? read_frame(session, placed->address, placed->format, pixels, (size_t)placed->width * 4, &duration) : SANDBOX_OUT_OF_MEMORY;
  free(pixels);
  enter_module(session);
}

int sandbox_read_frame(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t address, const uint8_t *data, uint32_t length,
                       char *message)
{
  Placed placed = {.address = address, .length = length, .format = PIXELS_BGRA, .width = width, .height = height, .data = data};
  int status = run_test(limits, 0, read_placed_frame, &placed, message);

  return status ? status : placed.status;
}

int sandbox_load_replaced(const sandbox_limits *limits, uint32_t replaced, char *message)
{
  Test test = {0, 0};
#ifdef _WIN32
  (void)replaced;
  return run_test(limits, 0, load, &test, message);
#else
  const int signal = replaced == 0 ? DEADLINE_SIGNAL : replaced == 1 ? SIGSEGV : SIGBUS;
  struct sigaction other, saved;
  int status;

  if (!run_watchdog() || !handle_faults())
    return SANDBOX_OUT_OF_MEMORY;
  memset(&other, 0, sizeof(other));
  other.sa_handler = SIG_IGN;
  sigemptyset(&other.sa_mask);
  if (sigaction(signal, &other, &saved) != 0)
    return SANDBOX_INVALID_ARGUMENT;
  status = run_test(limits, 0, load, &test, message);
  sigaction(signal, &saved, NULL);
  return status;
#endif
}
