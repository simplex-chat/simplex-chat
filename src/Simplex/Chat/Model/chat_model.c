#include "chat_model.h"
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
typedef SRWLOCK lock_t;
typedef CONDITION_VARIABLE cond_t;
#define LOCK_INIT SRWLOCK_INIT
#define COND_INIT CONDITION_VARIABLE_INIT
static void lock(lock_t *l) { AcquireSRWLockExclusive(l); }
static void unlock(lock_t *l) { ReleaseSRWLockExclusive(l); }
static void cond_wait(cond_t *c, lock_t *l) { SleepConditionVariableSRW(c, l, INFINITE, 0); }
static void cond_broadcast(cond_t *c) { WakeAllConditionVariable(c); }
static void sleep_us(uint32_t us) { Sleep((us + 999) / 1000); }
#else
#include <pthread.h>
#include <time.h>
typedef pthread_mutex_t lock_t;
typedef pthread_cond_t cond_t;
#define LOCK_INIT PTHREAD_MUTEX_INITIALIZER
#define COND_INIT PTHREAD_COND_INITIALIZER
static void lock(lock_t *l) { pthread_mutex_lock(l); }
static void unlock(lock_t *l) { pthread_mutex_unlock(l); }
static void cond_wait(cond_t *c, lock_t *l) { pthread_cond_wait(c, l); }
static void cond_broadcast(cond_t *c) { pthread_cond_broadcast(c); }
static void sleep_us(uint32_t us) { struct timespec t = {us / 1000000, (long)(us % 1000000) * 1000}; nanosleep(&t, NULL); }
#endif

#ifdef __APPLE__
#include <dispatch/dispatch.h>
#endif

#ifdef __linux__
#include <sys/eventfd.h>
#endif

#define LOAD(p) __atomic_load_n(p, __ATOMIC_ACQUIRE)
#define STORE(p, v) __atomic_store_n(p, v, __ATOMIC_RELEASE)
#define EXCHANGE(p, v) __atomic_exchange_n(p, v, __ATOMIC_ACQ_REL)

#define CLASS_COUNT 12
#define MAX_CHUNKS 256
#define NO_CHUNK UINT32_MAX

typedef struct { uint32_t chunk; uint32_t off; } loc;

typedef struct {
  uint8_t state;
  uint32_t gen;
  loc value;
  uint32_t size;
  int64_t zone;
} cell;

typedef struct {
  cell root;
  uint8_t *chunks[MAX_CHUNKS];
  uint32_t nchunks;
  loc free[CLASS_COUNT];
  uint32_t bumpChunk, bumpOff;
  uint64_t writes;
} part;

static struct {
  lock_t openLock;
  bool writerOpen;
  uint32_t typeCount;
  part *parts;
  uint32_t *observers;
  uint8_t *deferred;
  chat_model_read *reads;
  uint32_t nreads;
  uint32_t scanFrom;
  bool renderingStopped;
  bool wakePending;
  lock_t wakeLock;
  cond_t wakeCond;
  int64_t wakeSeq, cancelSeq;
  void (*mainQueueWake)(void *);
  int eventFd;
  uint32_t testWriteDelayUs;
} store = {.openLock = LOCK_INIT, .wakeLock = LOCK_INIT, .wakeCond = COND_INIT, .eventFd = -1};

static uint8_t *at(part *p, loc l) { return p->chunks[l.chunk] + l.off; }

static uint32_t class_of(uint32_t size) {
  uint32_t k = 0;
  while ((16u << k) < size) k++;
  return k;
}

static bool alloc_block(part *p, uint32_t size, loc *l) {
  uint32_t k = class_of(size), cap = 16u << k;
  if (p->free[k].chunk != NO_CHUNK) {
    *l = p->free[k];
    memcpy(&p->free[k], at(p, *l), sizeof(loc));
    return true;
  }
  if (p->bumpChunk == NO_CHUNK || p->bumpOff + cap > CHAT_MODEL_CHUNK_SIZE) {
    if (p->nchunks == MAX_CHUNKS) return false;
    uint8_t *base = calloc(1, CHAT_MODEL_CHUNK_SIZE);
    if (base == NULL) return false;
    p->chunks[p->nchunks] = base;
    p->bumpChunk = p->nchunks;
    p->bumpOff = 0;
    STORE(&p->nchunks, p->nchunks + 1);
  }
  *l = (loc){p->bumpChunk, p->bumpOff};
  p->bumpOff += cap;
  return true;
}

static void free_block(part *p, loc l, uint32_t size) {
  uint32_t k = class_of(size);
  memcpy(at(p, l), &p->free[k], sizeof(loc));
  p->free[k] = l;
}

static void create(uint32_t typeCount) {
  store.parts = calloc(typeCount, sizeof(part));
  store.observers = calloc(typeCount, sizeof(uint32_t));
  store.deferred = calloc(typeCount, 1);
  store.reads = calloc(typeCount, sizeof(chat_model_read));
  if (store.parts == NULL || store.observers == NULL || store.deferred == NULL || store.reads == NULL) abort();
  for (uint32_t t = 0; t < typeCount; t++) {
    part *p = &store.parts[t];
    p->root.value = (loc){NO_CHUNK, 0};
    for (int k = 0; k < CLASS_COUNT; k++) p->free[k] = (loc){NO_CHUNK, 0};
    p->bumpChunk = NO_CHUNK;
  }
  STORE(&store.typeCount, typeCount);
}

static void wake(void) {
  if (__atomic_load_n(&store.wakePending, __ATOMIC_SEQ_CST) || EXCHANGE(&store.wakePending, true)) return;
  lock(&store.wakeLock);
  store.wakeSeq++;
  cond_broadcast(&store.wakeCond);
#ifdef __APPLE__
  void (*mainQueueWake)(void *) = store.mainQueueWake;
#endif
#ifdef __linux__
  int fd = LOAD(&store.eventFd);
#endif
  unlock(&store.wakeLock);
#ifdef __APPLE__
  if (mainQueueWake != NULL) dispatch_async_f(dispatch_get_main_queue(), NULL, mainQueueWake);
#endif
#ifdef __linux__
  if (fd >= 0) eventfd_write(fd, 1);
#endif
}

static bool write_begin(cell *c) {
  uint8_t s = __atomic_load_n(&c->state, __ATOMIC_ACQUIRE);
  for (;;) {
    if (s & CHAT_MODEL_R) return false;
    if (__atomic_compare_exchange_n(&c->state, &s, (uint8_t)(s | CHAT_MODEL_W), false, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) return true;
  }
}

static bool write_end(cell *c) {
  uint8_t s = __atomic_load_n(&c->state, __ATOMIC_RELAXED);
  for (;;) {
    uint8_t next = (uint8_t)((s & ~CHAT_MODEL_W) | CHAT_MODEL_C);
    if (__atomic_compare_exchange_n(&c->state, &s, next, false, __ATOMIC_SEQ_CST, __ATOMIC_RELAXED)) return (s & CHAT_MODEL_O) != 0;
  }
}

static bool unchanged(part *p, cell *c, const chat_model_write *w, const uint8_t *blocks, int64_t zone) {
  if (c->zone != zone) return false;
  if (w->op == CHAT_MODEL_DELETE) return c->value.chunk == NO_CHUNK;
  return c->value.chunk != NO_CHUNK && c->size == w->size && memcmp(at(p, c->value), blocks + w->off, w->size) == 0;
}

static void write_value(part *p, cell *c, const chat_model_write *w, const uint8_t *blocks, loc fresh, int64_t zone) {
  c->zone = zone;
  if (w->op == CHAT_MODEL_DELETE) {
    if (c->value.chunk != NO_CHUNK) free_block(p, c->value, c->size);
    c->value = (loc){NO_CHUNK, 0};
    c->size = 0;
    c->gen++;
  } else {
    if (fresh.chunk != NO_CHUNK) {
      if (c->value.chunk != NO_CHUNK) free_block(p, c->value, c->size);
      c->value = fresh;
    }
    uint8_t *v = at(p, c->value);
    uint32_t delay = LOAD(&store.testWriteDelayUs);
    uint32_t half = delay > 0 ? w->size / 2 : w->size;
    memcpy(v, blocks + w->off, half);
    if (delay > 0) sleep_us(delay);
    memcpy(v + half, blocks + w->off + half, w->size - half);
    c->size = w->size;
  }
}

int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks, int64_t zone) {
  uint32_t typeCount = LOAD(&store.typeCount);
  for (uint32_t i = 0; i < count; i++) {
    const chat_model_write *w = &writes[i];
    if (w->type >= typeCount || w->id != 0 || (w->op != CHAT_MODEL_PUT && w->op != CHAT_MODEL_DELETE)) return -1;
    if (w->op == CHAT_MODEL_PUT && (w->size == 0 || w->size > CHAT_MODEL_CHUNK_SIZE / 2)) return -1;
  }
  if (!LOAD(&store.writerOpen)) return -2;
  int r = (int)count;
  bool observed = false;
  for (uint32_t i = 0; i < count; i++) {
    const chat_model_write *w = &writes[i];
    part *p = &store.parts[w->type];
    cell *c = &p->root;
    __atomic_store_n(&p->writes, p->writes + 1, __ATOMIC_RELAXED);
    if (unchanged(p, c, w, blocks, zone)) continue;
    loc fresh = {NO_CHUNK, 0};
    if (w->op == CHAT_MODEL_PUT && (c->value.chunk == NO_CHUNK || class_of(c->size) != class_of(w->size)) && !alloc_block(p, w->size, &fresh)) {
      r = -3;
      break;
    }
    if (!write_begin(c)) {
      if (fresh.chunk != NO_CHUNK) free_block(p, fresh, w->size);
      r = (int)i;
      break;
    }
    write_value(p, c, w, blocks, fresh, zone);
    observed |= write_end(c);
  }
  if (observed) wake();
  return r;
}

int chat_model_put_subs_total(int64_t id, int64_t active, int64_t pending, int has_session, int64_t zone) {
  chat_model_subs_total t;
  memset(&t, 0, sizeof t);
  t.subs.active = active;
  t.subs.pending = pending;
  t.has_session = has_session != 0;
  chat_model_write w = {CHAT_MODEL_TYPE_SUBS_TOTAL, CHAT_MODEL_PUT, id, 0, sizeof t};
  return chat_model_apply(&w, 1, (const uint8_t *)&t, zone);
}

static cell *find(uint32_t type, int64_t id) {
  return type < LOAD(&store.typeCount) && id == 0 ? &store.parts[type].root : NULL;
}

static void open_read(uint32_t type, cell *c) {
  store.reads[store.nreads++] = c->value.chunk == NO_CHUNK
    ? (chat_model_read){type, 0, 0, 0, c->zone}
    : (chat_model_read){type, c->value.chunk, c->value.off, c->size, c->zone};
}

static bool read_begin(uint32_t type, cell *c) {
  uint8_t s = __atomic_fetch_or(&c->state, CHAT_MODEL_R, __ATOMIC_ACQ_REL);
  if (s & CHAT_MODEL_W) {
    if (store.renderingStopped) {
      store.deferred[type] = 0;
      __atomic_fetch_and(&c->state, (uint8_t)~CHAT_MODEL_R, __ATOMIC_ACQ_REL);
      return false;
    }
    store.deferred[type] = 1;
    return true;
  }
  if (!(s & CHAT_MODEL_R) || store.deferred[type]) {
    store.deferred[type] = 0;
    open_read(type, c);
  }
  return false;
}

int chat_model_observe(uint32_t type, int64_t id, const chat_model_read **reads, int *count) {
  if (LOAD(&store.typeCount) == 0) {
    lock(&store.openLock);
    if (LOAD(&store.typeCount) == 0) create(CHAT_MODEL_TYPE_COUNT);
    unlock(&store.openLock);
  }
  uint32_t first = store.nreads;
  *reads = &store.reads[first];
  *count = 0;
  cell *c = find(type, id);
  if (c == NULL) return -1;
  if (store.observers[type]++ == 0) __atomic_fetch_or(&c->state, CHAT_MODEL_O, __ATOMIC_ACQ_REL);
  bool deferred = read_begin(type, c);
  *count = (int)(store.nreads - first);
  return deferred ? 1 : 0;
}

int chat_model_unobserve(uint32_t type, int64_t id) {
  cell *c = find(type, id);
  if (c == NULL || store.observers[type] == 0) return -1;
  if (--store.observers[type] == 0) __atomic_fetch_and(&c->state, (uint8_t)~CHAT_MODEL_O, __ATOMIC_ACQ_REL);
  return 0;
}

int chat_model_pass_begin(const chat_model_read **reads, int *count) {
  STORE(&store.wakePending, false);
  __atomic_thread_fence(__ATOMIC_SEQ_CST);
  uint32_t typeCount = LOAD(&store.typeCount);
  bool again = false;
  store.nreads = 0;
  for (uint32_t t = 0; t < typeCount; t++) {
    if (!store.deferred[t]) continue;
    cell *c = &store.parts[t].root;
    if (store.observers[t] > 0) {
      again |= read_begin(t, c);
    } else if (__atomic_load_n(&c->state, __ATOMIC_ACQUIRE) & CHAT_MODEL_W) {
      again = true;
    } else {
      store.deferred[t] = 0;
      __atomic_fetch_and(&c->state, (uint8_t)~CHAT_MODEL_R, __ATOMIC_ACQ_REL);
    }
  }
  for (uint32_t k = 0; k < typeCount; k++) {
    uint32_t t = (store.scanFrom + k) % typeCount;
    if (store.observers[t] == 0 || store.deferred[t]) continue;
    cell *c = &store.parts[t].root;
    uint8_t s = __atomic_load_n(&c->state, __ATOMIC_ACQUIRE);
    if ((s & CHAT_MODEL_C) && !(s & CHAT_MODEL_R)) again |= read_begin(t, c);
  }
  *reads = store.reads;
  *count = (int)store.nreads;
  return again ? 1 : 0;
}

void chat_model_pass_end(int decoded) {
  uint32_t d = decoded < 0 ? 0 : (uint32_t)decoded;
  for (uint32_t i = 0; i < store.nreads; i++) {
    uint8_t ended = i < d ? (CHAT_MODEL_R | CHAT_MODEL_C) : CHAT_MODEL_R;
    __atomic_fetch_and(&store.parts[store.reads[i].type].root.state, (uint8_t)~ended, __ATOMIC_ACQ_REL);
  }
  if (d < store.nreads) store.scanFrom = store.reads[d].type;
  store.nreads = 0;
}

void chat_model_set_rendering(int rendering) {
  store.renderingStopped = !rendering;
  if (rendering) return;
  uint32_t typeCount = LOAD(&store.typeCount);
  for (uint32_t t = 0; t < typeCount; t++) {
    if (!store.deferred[t]) continue;
    store.deferred[t] = 0;
    __atomic_fetch_and(&store.parts[t].root.state, (uint8_t)~CHAT_MODEL_R, __ATOMIC_ACQ_REL);
  }
}

char *chat_model_chunk(uint32_t type, uint32_t chunk, int *size) {
  if (type >= LOAD(&store.typeCount)) return NULL;
  part *p = &store.parts[type];
  if (chunk >= LOAD(&p->nchunks)) return NULL;
  *size = (int)CHAT_MODEL_CHUNK_SIZE;
  return (char *)p->chunks[chunk];
}

int chat_model_open(uint32_t typeCount) {
  lock(&store.openLock);
  uint32_t current = LOAD(&store.typeCount);
  int r = LOAD(&store.writerOpen) ? -1 : current != 0 && current != typeCount ? -2 : 0;
  if (r == 0) {
    if (current == 0) create(typeCount);
    STORE(&store.writerOpen, true);
  }
  unlock(&store.openLock);
  return r;
}

void chat_model_close(void) {
  lock(&store.openLock);
  STORE(&store.writerOpen, false);
  unlock(&store.openLock);
}

int chat_model_wait(int64_t *seenWake, int64_t *seenCancel) {
  lock(&store.wakeLock);
  while (store.wakeSeq == *seenWake && store.cancelSeq == *seenCancel) cond_wait(&store.wakeCond, &store.wakeLock);
  int woken = store.wakeSeq != *seenWake;
  *seenWake = store.wakeSeq;
  *seenCancel = store.cancelSeq;
  unlock(&store.wakeLock);
  return woken;
}

void chat_model_wait_cancel(void) {
  lock(&store.wakeLock);
  store.cancelSeq++;
  cond_broadcast(&store.wakeCond);
  unlock(&store.wakeLock);
}

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*mainQueueWake)(void *)) {
  lock(&store.wakeLock);
  store.mainQueueWake = mainQueueWake;
  unlock(&store.wakeLock);
  dispatch_async_f(dispatch_get_main_queue(), NULL, mainQueueWake);
}
#endif

#ifdef __linux__
int chat_model_event_fd(void) {
  lock(&store.wakeLock);
  int fd = LOAD(&store.eventFd);
  if (fd < 0) {
    fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    STORE(&store.eventFd, fd);
  }
  unlock(&store.wakeLock);
  return fd;
}
#endif

int simplex_model_test_state(uint32_t type, int64_t id) {
  cell *c = find(type, id);
  return c == NULL ? -1 : __atomic_load_n(&c->state, __ATOMIC_ACQUIRE);
}

int simplex_model_test_write_begin(uint32_t type, int64_t id) {
  cell *c = find(type, id);
  return c == NULL ? -1 : write_begin(c);
}

int simplex_model_test_write_end(uint32_t type, int64_t id) {
  cell *c = find(type, id);
  if (c == NULL) return -1;
  bool observed = write_end(c);
  if (observed) wake();
  return observed;
}

void simplex_model_test_write_delay(uint32_t us) { STORE(&store.testWriteDelayUs, us); }

uint64_t simplex_model_test_apply_count(void) {
  uint64_t n = 0;
  uint32_t typeCount = LOAD(&store.typeCount);
  for (uint32_t t = 0; t < typeCount; t++) n += __atomic_load_n(&store.parts[t].writes, __ATOMIC_RELAXED);
  return n;
}

void simplex_model_test_reset(void) {
  lock(&store.openLock);
  uint32_t typeCount = LOAD(&store.typeCount);
  for (uint32_t t = 0; t < typeCount; t++)
    for (uint32_t n = 0; n < store.parts[t].nchunks; n++) free(store.parts[t].chunks[n]);
  free(store.parts);
  free(store.observers);
  free(store.deferred);
  free(store.reads);
  store.parts = NULL;
  store.observers = NULL;
  store.deferred = NULL;
  store.reads = NULL;
  store.nreads = 0;
  store.scanFrom = 0;
  store.renderingStopped = false;
  STORE(&store.writerOpen, false);
  STORE(&store.typeCount, 0);
  STORE(&store.wakePending, false);
  STORE(&store.testWriteDelayUs, 0);
  unlock(&store.openLock);
}
