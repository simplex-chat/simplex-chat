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
static bool try_lock(lock_t *l) { return TryAcquireSRWLockExclusive(l) != 0; }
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
static bool try_lock(lock_t *l) { return pthread_mutex_trylock(l) == 0; }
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
#include <unistd.h>
#endif

#define LOAD(p) __atomic_load_n(p, __ATOMIC_ACQUIRE)
#define STORE(p, v) __atomic_store_n(p, v, __ATOMIC_RELEASE)
#define EXCHANGE(p, v) __atomic_exchange_n(p, v, __ATOMIC_ACQ_REL)

#define CLASS_COUNT 12
#define NO_CHUNK UINT32_MAX

typedef struct { uint8_t *base; uint32_t size; uint32_t id; } chunk;
typedef struct { uint32_t chunk; uint32_t off; } loc;

typedef struct {
  chunk *chunks; uint32_t nchunks, capchunks;
  loc free[CLASS_COUNT];
  uint32_t bumpChunk, bumpOff;
} version;

typedef struct { chat_model_key *keys; uint32_t count, cap; } keyset;

static struct {
  lock_t lock;
  lock_t wakeLock;
  cond_t wakeCond;
  version v[2];
  uint32_t typeCount;
  uint32_t front;
  uint32_t written;
  bool exchanged;
  bool writerOpen;
  keyset changed, copy;
  chat_model_key *notified; uint32_t notifiedCount, notifiedCap;
  bool wakePending;
  bool swapRequested;
  int64_t wakeSeq, cancelSeq;
  void (*mainQueueSwap)(void *);
  int eventFd;
  uint32_t nextChunkId;
  uint32_t testLockDelayUs;
  uint64_t applyCount;
} store = {.lock = LOCK_INIT, .wakeLock = LOCK_INIT, .wakeCond = COND_INIT, .eventFd = -1};

static uint8_t *at(version *v, loc l) { return v->chunks[l.chunk].base + l.off; }

static uint32_t class_of(uint32_t size) {
  uint32_t k = 0;
  while ((16u << k) < size) k++;
  return k;
}

static bool same_capacity(uint32_t a, uint32_t b) {
  return a > CHAT_MODEL_CHUNK_SIZE / 2 || b > CHAT_MODEL_CHUNK_SIZE / 2 ? a == b : class_of(a) == class_of(b);
}

static uint32_t new_chunk(version *v, uint32_t size) {
  uint32_t n = 0;
  while (n < v->nchunks && v->chunks[n].id != 0) n++;
  if (n == v->nchunks) {
    if (v->nchunks == v->capchunks) {
      v->capchunks = v->capchunks ? 2 * v->capchunks : 8;
      v->chunks = realloc(v->chunks, v->capchunks * sizeof(chunk));
      if (v->chunks == NULL) abort();
    }
    v->nchunks++;
  }
  uint8_t *base = calloc(1, size);
  if (base == NULL) abort();
  v->chunks[n] = (chunk){base, size, ++store.nextChunkId};
  return n;
}

static loc alloc_block(version *v, uint32_t size) {
  if (size > CHAT_MODEL_CHUNK_SIZE / 2) return (loc){new_chunk(v, size), 0};
  uint32_t k = class_of(size), cap = 16u << k;
  loc l = v->free[k];
  if (l.chunk != NO_CHUNK) {
    memcpy(&v->free[k], at(v, l), sizeof(loc));
    memset(at(v, l), 0, cap);
    return l;
  }
  if (v->bumpChunk == NO_CHUNK || v->bumpOff + cap > CHAT_MODEL_CHUNK_SIZE) {
    v->bumpChunk = new_chunk(v, CHAT_MODEL_CHUNK_SIZE);
    v->bumpOff = 0;
  }
  l = (loc){v->bumpChunk, v->bumpOff};
  v->bumpOff += cap;
  return l;
}

static void free_block(version *v, loc l, uint32_t size) {
  if (size > CHAT_MODEL_CHUNK_SIZE / 2) {
    free(v->chunks[l.chunk].base);
    v->chunks[l.chunk] = (chunk){NULL, 0, 0};
    return;
  }
  uint32_t k = class_of(size);
  memcpy(at(v, l), &v->free[k], sizeof(loc));
  v->free[k] = l;
}

static uint32_t slot_of(int64_t id, uint32_t mask) {
  return (uint32_t)(((uint64_t)id * 0x9E3779B97F4A7C15ull) >> 32) & mask;
}

static chat_model_table *table_of(version *v, uint32_t type) {
  return &((chat_model_directory *)at(v, (loc){0, 0}))->tables[type];
}

static chat_model_entry *entries_of(version *v, chat_model_table *t) {
  return (chat_model_entry *)at(v, (loc){t->chunk, t->off});
}

static chat_model_entry *index_find(version *v, uint32_t type, int64_t id) {
  chat_model_table *t = table_of(v, type);
  chat_model_entry *es = entries_of(v, t);
  for (uint32_t s = slot_of(id, t->mask);; s = (s + 1) & t->mask) {
    if (!es[s].used) return NULL;
    if (es[s].id == id) return &es[s];
  }
}

static void index_grow(version *v, uint32_t type) {
  chat_model_table *t = table_of(v, type);
  uint32_t cap = 2 * (t->mask + 1);
  loc nl = alloc_block(v, cap * sizeof(chat_model_entry));
  chat_model_entry *old = entries_of(v, t), *es = (chat_model_entry *)at(v, nl);
  for (uint32_t i = 0; i <= t->mask; i++) {
    if (!old[i].used) continue;
    uint32_t s = slot_of(old[i].id, cap - 1);
    while (es[s].used) s = (s + 1) & (cap - 1);
    es[s] = old[i];
  }
  free_block(v, (loc){t->chunk, t->off}, (t->mask + 1) * sizeof(chat_model_entry));
  *t = (chat_model_table){nl.chunk, nl.off, cap - 1, t->count};
}

static void index_put(version *v, uint32_t type, int64_t id, loc l, uint32_t size) {
  if (2 * (table_of(v, type)->count + 1) > table_of(v, type)->mask + 1) index_grow(v, type);
  chat_model_table *t = table_of(v, type);
  chat_model_entry *es = entries_of(v, t);
  uint32_t s = slot_of(id, t->mask);
  while (es[s].used) s = (s + 1) & t->mask;
  es[s] = (chat_model_entry){id, l.chunk, l.off, size, 1};
  t->count++;
}

static void index_del(version *v, uint32_t type, chat_model_entry *e) {
  chat_model_table *t = table_of(v, type);
  chat_model_entry *es = entries_of(v, t);
  uint32_t hole = (uint32_t)(e - es);
  for (uint32_t j = (hole + 1) & t->mask; es[j].used; j = (j + 1) & t->mask) {
    uint32_t home = slot_of(es[j].id, t->mask);
    if (((j - home) & t->mask) >= ((j - hole) & t->mask)) {
      es[hole] = es[j];
      hole = j;
    }
  }
  es[hole] = (chat_model_entry){0};
  t->count--;
}

static bool put(version *v, uint32_t type, int64_t id, const uint8_t *bytes, uint32_t size) {
  chat_model_entry *e = index_find(v, type, id);
  if (e != NULL && e->size == size && memcmp(at(v, (loc){e->chunk, e->off}), bytes, size) == 0) return false;
  if (e != NULL && same_capacity(e->size, size)) {
    memcpy(at(v, (loc){e->chunk, e->off}), bytes, size);
    e->size = size;
    return true;
  }
  loc l = alloc_block(v, size);
  memcpy(at(v, l), bytes, size);
  if (e == NULL) {
    index_put(v, type, id, l, size);
  } else {
    free_block(v, (loc){e->chunk, e->off}, e->size);
    *e = (chat_model_entry){id, l.chunk, l.off, size, 1};
  }
  return true;
}

static bool del(version *v, uint32_t type, int64_t id) {
  chat_model_entry *e = index_find(v, type, id);
  if (e == NULL) return false;
  free_block(v, (loc){e->chunk, e->off}, e->size);
  index_del(v, type, e);
  return true;
}

static void create_version(version *v, uint32_t typeCount) {
  *v = (version){0};
  for (int k = 0; k < CLASS_COUNT; k++) v->free[k] = (loc){NO_CHUNK, 0};
  v->bumpChunk = NO_CHUNK;
  loc d = alloc_block(v, sizeof(chat_model_directory) + typeCount * sizeof(chat_model_table));
  ((chat_model_directory *)at(v, d))->typeCount = typeCount;
  for (uint32_t t = 0; t < typeCount; t++) {
    loc l = alloc_block(v, 16 * sizeof(chat_model_entry));
    *table_of(v, t) = (chat_model_table){l.chunk, l.off, 15, 0};
  }
}

static void keys_add(keyset *s, chat_model_key k) {
  if (2 * (s->count + 1) > s->cap) {
    uint32_t cap = s->cap ? 2 * s->cap : 16;
    keyset n = {calloc(cap, sizeof(chat_model_key)), 0, cap};
    if (n.keys == NULL) abort();
    for (uint32_t i = 0; i < s->cap; i++)
      if (s->keys[i].used) keys_add(&n, s->keys[i]);
    free(s->keys);
    *s = n;
  }
  for (uint32_t i = slot_of(k.id ^ k.type, s->cap - 1);; i = (i + 1) & (s->cap - 1)) {
    if (!s->keys[i].used) {
      s->keys[i] = (chat_model_key){k.type, 1, k.id};
      s->count++;
      return;
    }
    if (s->keys[i].type == k.type && s->keys[i].id == k.id) return;
  }
}

static void keys_clear(keyset *s) {
  if (s->keys != NULL) memset(s->keys, 0, s->cap * sizeof(chat_model_key));
  s->count = 0;
}

static void notified_add(chat_model_key k) {
  if (store.notifiedCount == store.notifiedCap) {
    store.notifiedCap = store.notifiedCap ? 2 * store.notifiedCap : 16;
    store.notified = realloc(store.notified, store.notifiedCap * sizeof(chat_model_key));
    if (store.notified == NULL) abort();
  }
  store.notified[store.notifiedCount++] = k;
}

static void wake(void) {
  lock(&store.wakeLock);
  store.wakeSeq++;
  cond_broadcast(&store.wakeCond);
#ifdef __APPLE__
  void (*swap)(void *) = store.mainQueueSwap;
#endif
#ifdef __linux__
  int fd = LOAD(&store.eventFd);
#endif
  unlock(&store.wakeLock);
#ifdef __APPLE__
  if (swap != NULL) dispatch_async_f(dispatch_get_main_queue(), NULL, swap);
#endif
#ifdef __linux__
  if (fd >= 0) eventfd_write(fd, 1);
#endif
}

int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks) {
  uint32_t typeCount = LOAD(&store.typeCount);
  for (uint32_t i = 0; i < count; i++)
    if (writes[i].type >= typeCount || (writes[i].op != CHAT_MODEL_PUT && writes[i].op != CHAT_MODEL_DELETE)) return -1;
  for (int i = 0; i < 16 && LOAD(&store.swapRequested); i++) sleep_us(1000);
  STORE(&store.swapRequested, false);
  lock(&store.lock);
  if (!store.writerOpen) {
    unlock(&store.lock);
    return -2;
  }
  version *front = &store.v[store.front], *back = &store.v[1 - store.front];
  if (store.exchanged) {
    for (uint32_t i = 0; i < store.copy.cap; i++) {
      chat_model_key k = store.copy.keys[i];
      if (!k.used) continue;
      chat_model_entry *e = index_find(front, k.type, k.id);
      if (e != NULL) put(back, k.type, k.id, at(front, (loc){e->chunk, e->off}), e->size);
      else del(back, k.type, k.id);
    }
    keys_clear(&store.copy);
    store.exchanged = false;
  }
  for (uint32_t i = 0; i < count; i++) {
    const chat_model_write *w = &writes[i];
    bool written = w->op == CHAT_MODEL_PUT ? put(back, w->type, w->id, blocks + w->off, w->size) : del(back, w->type, w->id);
    if (written) keys_add(&store.changed, (chat_model_key){w->type, 1, w->id});
  }
  store.applyCount++;
  uint32_t delay = LOAD(&store.testLockDelayUs);
  if (delay > 0) sleep_us(delay);
  store.written = 1 - store.front;
  bool pending = store.changed.count > 0;
  unlock(&store.lock);
  if (pending && !EXCHANGE(&store.wakePending, true)) wake();
  return 0;
}

int chat_model_swap(void) {
#ifdef __linux__
  int fd = LOAD(&store.eventFd);
  uint64_t count;
  if (fd >= 0 && read(fd, &count, sizeof count) != sizeof count) count = 0;
#endif
  STORE(&store.wakePending, false);
  if (!try_lock(&store.lock)) {
    STORE(&store.swapRequested, true);
    return -1;
  }
  int r = 0;
  if (store.changed.count > 0) {
    store.front = 1 - store.front;
    store.notifiedCount = 0;
    for (uint32_t i = 0; i < store.changed.cap; i++) {
      if (!store.changed.keys[i].used) continue;
      keys_add(&store.copy, store.changed.keys[i]);
      notified_add(store.changed.keys[i]);
    }
    keys_clear(&store.changed);
    store.exchanged = true;
    r = 1;
  }
  STORE(&store.swapRequested, false);
  unlock(&store.lock);
  return r;
}

int chat_model_open(uint32_t typeCount) {
  lock(&store.lock);
  uint32_t current = LOAD(&store.typeCount);
  int r = store.writerOpen ? -1 : current != 0 && current != typeCount ? -2 : 0;
  if (r == 0) {
    if (current == 0) {
      create_version(&store.v[0], typeCount);
      create_version(&store.v[1], typeCount);
      store.front = 0;
      store.written = 1;
      STORE(&store.typeCount, typeCount);
    }
    store.writerOpen = true;
  }
  bool pending = store.changed.count > 0;
  unlock(&store.lock);
  if (pending && !EXCHANGE(&store.wakePending, true)) wake();
  return r;
}

void chat_model_close(void) {
  lock(&store.lock);
  store.writerOpen = false;
  uint32_t delay = LOAD(&store.testLockDelayUs);
  if (delay > 0) sleep_us(delay);
  bool pending = store.changed.count > 0;
  unlock(&store.lock);
  if (pending && !EXCHANGE(&store.wakePending, true)) wake();
}

const uint8_t *chat_model_lookup(uint32_t type, int64_t id, uint32_t *size) {
  if (type >= LOAD(&store.typeCount)) return NULL;
  version *v = &store.v[store.written];
  chat_model_entry *e = index_find(v, type, id);
  if (e == NULL) return NULL;
  *size = e->size;
  return at(v, (loc){e->chunk, e->off});
}

char *chat_model_front_block(int type, long long id, int *size) {
  if (type < 0 || (uint32_t)type >= LOAD(&store.typeCount)) return NULL;
  version *v = &store.v[store.front];
  chat_model_entry *e = index_find(v, (uint32_t)type, id);
  if (e == NULL) return NULL;
  *size = (int)e->size;
  return (char *)at(v, (loc){e->chunk, e->off});
}

int chat_model_front(void) { return (int)store.front; }

int chat_model_chunk_count(int version) {
  return LOAD(&store.typeCount) == 0 || (uint32_t)version > 1 ? 0 : (int)store.v[version].nchunks;
}

char *chat_model_chunk(int version, int n, int *size, int *id) {
  if (chat_model_chunk_count(version) <= n || n < 0) return NULL;
  chunk c = store.v[version].chunks[n];
  *size = (int)c.size;
  *id = (int)c.id;
  return (char *)c.base;
}

char *chat_model_notified(int *count) {
  *count = (int)store.notifiedCount;
  return (char *)store.notified;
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
void chat_model_wake_main_queue(void (*swap)(void *)) {
  lock(&store.wakeLock);
  store.mainQueueSwap = swap;
  unlock(&store.wakeLock);
  dispatch_async_f(dispatch_get_main_queue(), NULL, swap);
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

void simplex_model_test_lock_delay(uint32_t us) { STORE(&store.testLockDelayUs, us); }

void simplex_model_test_reset(void) {
  lock(&store.lock);
  for (int i = 0; i < 2; i++) {
    for (uint32_t n = 0; n < store.v[i].nchunks; n++) free(store.v[i].chunks[n].base);
    free(store.v[i].chunks);
    store.v[i] = (version){0};
  }
  free(store.changed.keys);
  free(store.copy.keys);
  store.changed = (keyset){0};
  store.copy = (keyset){0};
  store.notifiedCount = 0;
  store.exchanged = false;
  store.writerOpen = false;
  store.front = 0;
  store.written = 0;
  STORE(&store.typeCount, 0);
  STORE(&store.wakePending, false);
  STORE(&store.swapRequested, false);
  unlock(&store.lock);
}

uint64_t simplex_model_test_apply_count(void) {
  lock(&store.lock);
  uint64_t n = store.applyCount;
  unlock(&store.lock);
  return n;
}
