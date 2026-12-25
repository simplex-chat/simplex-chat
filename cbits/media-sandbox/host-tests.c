#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <stdlib.h>
#include <string.h>
#include "host.h"
#include "trunc-sat.h"
#ifdef __linux__
#include <dirent.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdio.h>
#include <sys/resource.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>
#endif
#ifdef __APPLE__
#include <mach/mach.h>
#include <pthread.h>
#include <time.h>
#endif

#if defined(SIMDE_X86_SSE2_NATIVE) && !defined(SIMDE_X86_AVX512VL_NATIVE)
#define simde_wasm_u32x4_trunc_sat_f32x4 sandbox_u32x4_trunc_sat_f32x4
#endif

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

static void colour_error(sandbox *session, void *argument)
{
  Test *call = argument;

  call->value = w2c_image_colour_error(&session->instance, call->argument);
}

typedef struct {
  uint32_t address, length, format, width, height, count;
  const uint8_t *data;
  sandbox_header header;
  const uint32_t *formats;
  const sandbox_prepare_request *requests;
  sandbox_prepared *prepared;
  int status;
} Placed;

static void place(sandbox *session, const Placed *placed)
{
  if (placed->length && host_in_memory(session, placed->address, placed->length))
    memcpy(session->env.memory.data + placed->address, placed->data, placed->length);
}

static void read_placed_header(sandbox *session, void *argument)
{
  Placed *placed = argument;
  uint32_t i;

  place(session, placed);
  for (i = 0; i < placed->count; i++)
    w2c_env_format(&session->env, placed->formats[i]);
  placed->status = host_read_header(session, placed->address, &placed->header);
}

static int run_test(const sandbox_limits *limits, size_t size, Call call, void *argument, char *message)
{
  sandbox *session;
  int status = host_start(limits, size, NULL, NULL, call, argument, &session);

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

int sandbox_spin(const sandbox_limits *limits, size_t size, char *message)
{
  Test test = {0, 0};

  return run_test(limits, size, spin, &test, message);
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

int sandbox_colour_error(const sandbox_limits *limits, const uint8_t *data, size_t size, uint32_t *error, char *message)
{
  Test test = {(uint32_t)size, 0};
  sandbox *session;
  int status = host_start(limits, size, host_read_memory, (void *)data, colour_error, &test, &session);

  message[0] = 0;
  if (session)
    memcpy(message, session->message, SANDBOX_MESSAGE_SIZE);
  sandbox_close(session);
  *error = test.value;
  return status;
}

int sandbox_trap_after_failures(const sandbox_limits *limits, const uint8_t *data, size_t size, char *message)
{
  Probe probing = {0};
  Test growth = {0, 0}, beyond = {UINT32_MAX, 0};
  sandbox *session;
  int status = host_start(limits, size, host_read_memory, (void *)data, host_probe, &probing, &session);

  message[0] = 0;
  if (status == 0 && (status = host_guarded(session, grow, &growth)) == 0)
    status = host_guarded(session, load, &beyond);
  if (session)
    memcpy(message, session->message, SANDBOX_MESSAGE_SIZE);
  sandbox_close(session);
  return status;
}

int sandbox_read_header(const sandbox_limits *limits, uint32_t address, const uint8_t *data, uint32_t length, const uint32_t *formats, uint32_t count,
                        sandbox_header *header, char *message)
{
  Placed placed = {.address = address, .length = length, .count = count, .data = data, .formats = formats};
  int status = run_test(limits, 0, read_placed_header, &placed, message);

  *header = placed.header;
  return status ? status : placed.status;
}

typedef struct {
  Placed placed;
  uint32_t orientation, box_width, box_height, playback;
} Started;

static void read_placed_start(sandbox *session, void *argument)
{
  Started *started = argument;
  sandbox_frames frames = {0};

  place(session, &started->placed);
  session->header.format = started->placed.format;
  session->header.width = started->placed.width;
  session->header.height = started->placed.height;
  session->header.orientation = started->orientation;
  started->placed.status = host_read_start(session, started->placed.address, started->box_width, started->box_height, started->playback, &frames);
}

int sandbox_read_start(const sandbox_limits *limits, uint32_t format, uint32_t width, uint32_t height, uint32_t orientation, uint32_t box_width,
                       uint32_t box_height, uint32_t playback, uint32_t address, const uint8_t *data, uint32_t length, char *message)
{
  Started started = {{.address = address, .length = length, .format = format, .width = width, .height = height, .data = data}, orientation, box_width,
                     box_height, playback};
  int status = run_test(limits, 0, read_placed_start, &started, message);

  return status ? status : started.placed.status;
}

static void read_placed_frame(sandbox *session, void *argument)
{
  Placed *placed = argument;
  uint8_t *pixels;
  uint32_t duration;

  host_leave_module(session);
  pixels = malloc((size_t)placed->width * placed->height * 4 + 1);
  place(session, placed);
  session->frame_width = placed->width;
  session->frame_height = placed->height;
  placed->status = pixels ? host_read_frame(session, placed->address, placed->format, pixels, (size_t)placed->width * 4, &duration) : SANDBOX_OUT_OF_MEMORY;
  free(pixels);
  host_enter_module(session);
}

int sandbox_read_frame(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t address, const uint8_t *data, uint32_t length,
                       char *message)
{
  Placed placed = {.address = address, .length = length, .format = PIXELS_BGRA, .width = width, .height = height, .data = data};
  int status = run_test(limits, 0, read_placed_frame, &placed, message);

  return status ? status : placed.status;
}

typedef struct {
  Placed placed;
  uint32_t orientation;
  int still;
  const uint32_t *strips;
  uint32_t count;
  uint8_t *pixels;
  size_t row_bytes;
} Rows;

static void write_placed_rows(sandbox *session, void *argument)
{
  Rows *rows = argument;
  const int swapped = rows->orientation >= 5;
  uint32_t duration, i;

  place(session, &rows->placed);
  session->header.orientation = rows->orientation;
  session->frame_width = swapped ? rows->placed.height : rows->placed.width;
  session->frame_height = swapped ? rows->placed.width : rows->placed.height;
  session->still = 1;
  if (rows->still) {
    session->rows_target = rows->pixels;
    session->rows_bytes = rows->row_bytes;
    session->rows_order = rows->placed.format;
  }
  for (i = 0; i < rows->count; i++)
    w2c_env_rows(&session->env, rows->strips[3 * i], rows->strips[3 * i + 1], rows->strips[3 * i + 2]);
  host_leave_module(session);
  rows->placed.status = host_read_frame(session, rows->placed.address, rows->placed.format, rows->pixels, rows->row_bytes, &duration);
  host_enter_module(session);
}

int sandbox_write_rows(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t orientation, uint32_t order, int still, uint32_t address,
                       const uint8_t *data, uint32_t length, const uint32_t *strips, uint32_t count, uint8_t *pixels, size_t row_bytes, char *message)
{
  Rows rows = {{.address = address, .length = length, .format = order, .width = width, .height = height, .data = data}, orientation, still, strips, count,
               pixels, row_bytes};
  int status = run_test(limits, 0, write_placed_rows, &rows, message);

  return status ? status : rows.placed.status;
}

static void read_placed_prepared(sandbox *session, void *argument)
{
  Placed *placed = argument;

  place(session, placed);
  placed->status = host_read_prepared(session, placed->address, placed->count, placed->requests, placed->prepared);
}

int sandbox_read_prepared(const sandbox_limits *limits, uint32_t count, uint32_t max_size, uint32_t address, const uint8_t *data, uint32_t length,
                          uint32_t *size, char *output_message, char *message)
{
  const sandbox_prepare_request requests[SANDBOX_MAX_PREPARED] = {{PREPARE_JPEG, max_size}, {PREPARE_DATA_URI, max_size}};
  sandbox_prepared prepared[SANDBOX_MAX_PREPARED];
  Placed placed = {.address = address, .length = length, .count = count, .data = data, .requests = requests, .prepared = prepared};
  int status;

  memset(prepared, 0, sizeof(prepared));
  status = run_test(limits, 0, read_placed_prepared, &placed, message);
  *size = prepared[0].size;
  memcpy(output_message, prepared[0].message, SANDBOX_MESSAGE_SIZE);
  return status ? status : placed.status;
}

uint64_t sandbox_memory_bytes(const sandbox *session)
{
  return session->env.memory.size;
}

#ifdef __linux__
static uint32_t signal_workers(void)
{
  DIR *tasks = opendir("/proc/self/task");
  const struct dirent *task;
  char path[64], name[32];
  uint32_t sent = 0;
  FILE *comm;

  if (!tasks)
    return 0;
  while ((task = readdir(tasks))) {
    if (task->d_name[0] == '.')
      continue;
    snprintf(path, sizeof(path), "/proc/self/task/%s/comm", task->d_name);
    if (!(comm = fopen(path, "r")))
      continue;
    if (fgets(name, sizeof(name), comm) && !strcmp(name, "sandbox-worker\n") && syscall(SYS_tgkill, getpid(), atoi(task->d_name), DEADLINE_SIGNAL) == 0)
      sent++;
    fclose(comm);
  }
  closedir(tasks);
  return sent;
}
#elif defined(__APPLE__)
static uint32_t signal_workers(void)
{
  thread_act_array_t threads;
  mach_msg_type_number_t count, i;
  char name[32];
  uint32_t sent = 0;
  pthread_t thread;

  if (task_threads(mach_task_self(), &threads, &count) != KERN_SUCCESS)
    return 0;
  for (i = 0; i < count; i++) {
    if ((thread = pthread_from_mach_thread_np(threads[i])) && pthread_getname_np(thread, name, sizeof(name)) == 0 && !strcmp(name, "sandbox-worker") &&
        pthread_kill(thread, DEADLINE_SIGNAL) == 0)
      sent++;
    mach_port_deallocate(mach_task_self(), threads[i]);
  }
  vm_deallocate(mach_task_self(), (vm_address_t)threads, count * sizeof(*threads));
  return sent;
}
#endif

uint32_t sandbox_signal_workers(uint32_t milliseconds)
{
#if defined(__linux__) || defined(__APPLE__)
  const uint64_t end = sandbox_now_ns() + (uint64_t)milliseconds * 1000000;
  const struct timespec pause = {0, 1000000};
  uint32_t sent = 0;

  while (sandbox_now_ns() < end) {
    sent += signal_workers();
    nanosleep(&pause, NULL);
  }
  return sent;
#else
  (void)milliseconds;
  return 0;
#endif
}

#ifdef __linux__
static atomic_int crowding;

static void *crowd(void *argument)
{
  (void)argument;
  while (atomic_load(&crowding))
    ;
  return NULL;
}
#endif

int sandbox_crowd_one_cpu(uint32_t competitors)
{
#ifdef __linux__
  DIR *tasks;
  const struct dirent *task;
  cpu_set_t one;
  pthread_t thread;
  const int cpu = sched_getcpu();
  uint32_t i;

  if (cpu < 0 || !(tasks = opendir("/proc/self/task")))
    return -1;
  CPU_ZERO(&one);
  CPU_SET(cpu, &one);
  while ((task = readdir(tasks)))
    if (task->d_name[0] != '.')
      sched_setaffinity(atoi(task->d_name), sizeof(one), &one);
  closedir(tasks);
  atomic_store(&crowding, 1);
  for (i = 0; i < competitors; i++)
    if (pthread_create(&thread, NULL, crowd, NULL) != 0 || pthread_detach(thread) != 0) {
      atomic_store(&crowding, 0);
      return -1;
    }
  return 0;
#else
  (void)competitors;
  return -1;
#endif
}

void sandbox_end_crowd(void)
{
#ifdef __linux__
  atomic_store(&crowding, 0);
#endif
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

  if (!host_run_watchdog() || !host_handle_faults())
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

typedef struct {
  int nice;
  int tid;
} Priority;

static void read_priority(sandbox *session, void *argument)
{
  Priority *priority = argument;

  (void)session;
#ifdef __linux__
  priority->nice = getpriority(PRIO_PROCESS, 0);
  priority->tid = (int)syscall(SYS_gettid);
#else
  (void)priority;
#endif
}

int sandbox_call_priority(const sandbox_limits *limits, int raise, int *caller, int *worker, int *tid, int *lowered, char *message)
{
  Priority priority = {0, 0};
  int status;
#ifdef __linux__
  const int before = getpriority(PRIO_PROCESS, 0);

  if (raise && setpriority(PRIO_PROCESS, 0, before + raise) != 0)
    return SANDBOX_INVALID_ARGUMENT;
  *caller = getpriority(PRIO_PROCESS, 0);
#else
  (void)raise;
  *caller = 0;
#endif
  status = run_test(limits, 0, read_priority, &priority, message);
  *worker = priority.nice;
  *tid = priority.tid;
#ifdef __linux__
  *lowered = raise && setpriority(PRIO_PROCESS, 0, before) == 0;
#else
  *lowered = 0;
#endif
  return status;
}

void sandbox_trunc_sat_lanes(const float *lanes, uint32_t *truncated, size_t count)
{
  simde_v128_t vector;
  size_t i;

  for (i = 0; i + 4 <= count; i += 4) {
    memcpy(&vector, lanes + i, sizeof(vector));
    vector = simde_wasm_u32x4_trunc_sat_f32x4(vector);
    memcpy(truncated + i, &vector, sizeof(vector));
  }
}
