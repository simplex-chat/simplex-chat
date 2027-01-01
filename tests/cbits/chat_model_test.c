#include "../../src/core-ui/Simplex/Core/UI/Model/chat_model.c"

#include <stdio.h>
#include <unistd.h>

static int failures = 0;

#define CHECK(cond)                                                            \
  do {                                                                         \
    if (!(cond)) {                                                             \
      fprintf(stderr, "%s:%d %s: %s\n", __FILE__, __LINE__, __func__, #cond);  \
      failures++;                                                              \
    }                                                                          \
  } while (0)

#define W CHAT_MODEL_W
#define R CHAT_MODEL_R
#define C CHAT_MODEL_C
#define O CHAT_MODEL_O
#define ABSENT INT64_MIN
#define BIG_SIZE (CHAT_MODEL_CHUNK_SIZE / 2)

typedef struct {
  int r;
  int count;
  uint32_t type[4];
  int64_t zone[4];
  int64_t value[4];
} reads_t;

static void reset(void) {
  for (uint32_t t = 0; t < store.typeCount; t++)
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
  store.writerOpen = false;
  store.typeCount = 0;
  store.wakePending = false;
}

static void open_store(uint32_t typeCount) {
  reset();
  CHECK(chat_model_open(typeCount) == 0);
}

static unsigned state(uint32_t type) { return __atomic_load_n(&store.parts[type].root.state, __ATOMIC_ACQUIRE); }

static int begin(uint32_t type) { return write_begin(&store.parts[type].root); }

static int end(uint32_t type) {
  bool observed = write_end(&store.parts[type].root);
  if (observed) wake();
  return observed;
}

static int write_zone(uint32_t type, uint32_t op, int64_t n, int64_t zone) {
  int64_t block[2] = {n, n};
  chat_model_write w = {type, op, 0, 0, op == CHAT_MODEL_PUT ? (uint32_t)sizeof block : 0};
  return chat_model_apply(&w, 1, (const uint8_t *)block, zone);
}

static int put(uint32_t type, int64_t n) { return write_zone(type, CHAT_MODEL_PUT, n, 0); }

static int put_all(const uint32_t *types, uint32_t count, int64_t n) {
  chat_model_write ws[4];
  int64_t blocks[8];
  for (uint32_t i = 0; i < count; i++) {
    blocks[2 * i] = n;
    blocks[2 * i + 1] = n;
    ws[i] = (chat_model_write){types[i], CHAT_MODEL_PUT, 0, 16 * i, 16};
  }
  return chat_model_apply(ws, count, (const uint8_t *)blocks, 0);
}

static const uint8_t *value_at(const chat_model_read *rd) {
  int size;
  return (const uint8_t *)chat_model_chunk(rd->type, rd->chunk, &size) + rd->off;
}

static reads_t collect(int r, const chat_model_read *reads, int count) {
  reads_t x = {r, count, {0}, {0}, {0}};
  for (int i = 0; i < count && i < 4; i++) {
    x.type[i] = reads[i].type;
    x.zone[i] = reads[i].zone;
    if (reads[i].size == 0) {
      x.value[i] = ABSENT;
    } else {
      int64_t a, b;
      memcpy(&a, value_at(&reads[i]), 8);
      memcpy(&b, value_at(&reads[i]) + 8, 8);
      CHECK(a == b);
      x.value[i] = a;
    }
  }
  chat_model_pass_end(count);
  return x;
}

static reads_t observe(uint32_t type) {
  const chat_model_read *reads;
  int count;
  int r = chat_model_observe(type, 0, &reads, &count);
  return collect(r, reads, count);
}

static reads_t pass(void) {
  const chat_model_read *reads;
  int count;
  int r = chat_model_pass_begin(&reads, &count);
  return collect(r, reads, count);
}

static int pass_open(uint32_t *types) {
  const chat_model_read *reads;
  int count;
  chat_model_pass_begin(&reads, &count);
  for (int i = 0; i < count && i < 4; i++) types[i] = reads[i].type;
  return count;
}

static bool read_one(reads_t x, int r, uint32_t type, int64_t value) {
  return x.r == r && x.count == 1 && x.type[0] == type && x.value[0] == value;
}

static bool read_none(reads_t x, int r) { return x.r == r && x.count == 0; }

static void test_write_begin_end(void) {
  open_store(1);
  CHECK(state(0) == 0);
  CHECK(begin(0) == 1);
  CHECK(state(0) == W);
  CHECK(end(0) == 0);
  CHECK(state(0) == C);
  CHECK(read_one(observe(0), 0, 0, ABSENT));
  CHECK(state(0) == O);
  CHECK(begin(0) == 1);
  CHECK(end(0) == 1);
  CHECK(state(0) == (C | O));
  uint32_t types[4];
  CHECK(pass_open(types) == 1 && types[0] == 0);
  CHECK(state(0) == (R | C | O));
  CHECK(begin(0) == 0);
  chat_model_pass_end(1);
  CHECK(state(0) == O);
}

static void test_read_deferred(void) {
  open_store(1);
  CHECK(put(0, 1) == 1);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(begin(0) == 1);
  CHECK(end(0) == 1);
  CHECK(begin(0) == 1);
  CHECK(read_none(pass(), 1));
  CHECK(state(0) == (W | R | C | O));
  CHECK(read_none(pass(), 1));
  CHECK(end(0) == 1);
  CHECK(state(0) == (R | C | O));
  CHECK(begin(0) == 0);
  CHECK(read_one(pass(), 0, 0, 1));
  CHECK(state(0) == O);
}

static void test_batch_stops_at_busy_cell(void) {
  open_store(3);
  for (uint32_t t = 0; t < 3; t++) CHECK(put(t, 1) == 1);
  for (uint32_t t = 0; t < 3; t++) CHECK(read_one(observe(t), 0, t, 1));
  CHECK(put(1, 2) == 1);
  uint32_t types[4];
  CHECK(pass_open(types) == 1 && types[0] == 1);
  uint32_t all[3] = {0, 1, 2};
  CHECK(put_all(all, 3, 3) == 1);
  chat_model_pass_end(1);
  CHECK(read_one(pass(), 0, 0, 3));
  CHECK(put_all(all + 1, 2, 3) == 2);
  reads_t x = pass();
  CHECK(x.r == 0 && x.count == 2 && x.type[0] == 1 && x.value[0] == 3 && x.type[1] == 2 && x.value[1] == 3);
}

static void test_unobserve_deferred(void) {
  open_store(1);
  CHECK(put(0, 1) == 1);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(begin(0) == 1);
  CHECK(read_none(observe(0), 1));
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(state(0) == (W | R));
  CHECK(read_none(pass(), 1));
  CHECK(end(0) == 0);
  CHECK(state(0) == (R | C));
  CHECK(read_none(pass(), 0));
  CHECK(state(0) == C);
}

static void test_stop_rendering(void) {
  open_store(2);
  for (uint32_t t = 0; t < 2; t++) {
    CHECK(put(t, 1) == 1);
    CHECK(read_one(observe(t), 0, t, 1));
    CHECK(begin(t) == 1);
    CHECK(read_none(observe(t), 1));
  }
  CHECK(end(1) == 1);
  chat_model_set_rendering(0);
  CHECK(state(0) == (W | O));
  CHECK(state(1) == (C | O));
  CHECK(begin(1) == 1);
  CHECK(read_none(pass(), 0));
  CHECK(state(1) == (W | C | O));
  CHECK(end(1) == 1);
  CHECK(end(0) == 1);
  chat_model_set_rendering(1);
  reads_t x = pass();
  CHECK(x.r == 0 && x.count == 2 && x.type[0] == 0 && x.value[0] == 1 && x.type[1] == 1 && x.value[1] == 1);
  CHECK(begin(0) == 1);
  CHECK(end(0) == 1);
  CHECK(begin(0) == 1);
  CHECK(read_none(pass(), 1));
}

static void test_invalid_writes(void) {
  static uint8_t big[BIG_SIZE + 1];
  memset(big, 1, sizeof big);
  int64_t block[2] = {1, 1};
  open_store(1);
  chat_model_write empty = {0, CHAT_MODEL_PUT, 0, 0, 0};
  CHECK(chat_model_apply(&empty, 1, big, 0) == -1);
  chat_model_write over = {0, CHAT_MODEL_PUT, 0, 0, BIG_SIZE + 1};
  CHECK(chat_model_apply(&over, 1, big, 0) == -1);
  chat_model_write id1 = {0, CHAT_MODEL_PUT, 1, 0, 16};
  CHECK(chat_model_apply(&id1, 1, (const uint8_t *)block, 0) == -1);
  chat_model_write type1 = {1, CHAT_MODEL_PUT, 0, 0, 16};
  CHECK(chat_model_apply(&type1, 1, (const uint8_t *)block, 0) == -1);
  chat_model_write batch[2] = {{0, CHAT_MODEL_PUT, 0, 0, 16}, {0, CHAT_MODEL_DELETE, 1, 0, 0}};
  CHECK(chat_model_apply(batch, 2, (const uint8_t *)block, 0) == -1);
  CHECK(state(0) == 0);
  chat_model_write max = {0, CHAT_MODEL_PUT, 0, 0, BIG_SIZE};
  CHECK(chat_model_apply(&max, 1, big, 0) == 1);
  CHECK(state(0) == C);
}

static void test_observe_reads(void) {
  open_store(1);
  CHECK(put(0, 1) == 1);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(read_none(pass(), 0));
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(state(0) == 0);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(state(0) == O);
}

static void test_observers_count(void) {
  open_store(1);
  CHECK(read_one(observe(0), 0, 0, ABSENT));
  CHECK(read_one(observe(0), 0, 0, ABSENT));
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(state(0) == O);
  CHECK(put(0, 1) == 1);
  CHECK(read_one(pass(), 0, 0, 1));
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(state(0) == 0);
  CHECK(put(0, 2) == 1);
  CHECK(read_none(pass(), 0));
  CHECK(chat_model_unobserve(0, 0) == -1);
  CHECK(state(0) == C);
  CHECK(read_one(observe(0), 0, 0, 2));
  CHECK(read_none(observe(1), -1));
}

static void test_observe_before_open(void) {
  reset();
  uint32_t t = CHAT_MODEL_TYPE_SUBS_TOTAL;
  CHECK(chat_model_unobserve(t, 0) == -1);
  const chat_model_read *reads;
  int count;
  CHECK(chat_model_observe(t, 0, &reads, &count) == 0 && count == 1 && reads[0].type == t && reads[0].size == 0);
  chat_model_pass_end(count);
  CHECK(chat_model_open(CHAT_MODEL_TYPE_COUNT) == 0);
  CHECK(chat_model_put_subs_total(0, 3, 1, 1, 0) == 1);
  CHECK(state(t) == (C | O));
  CHECK(chat_model_pass_begin(&reads, &count) == 0 && count == 1 && reads[0].size == sizeof(chat_model_subs_total));
  chat_model_subs_total v;
  memcpy(&v, value_at(&reads[0]), sizeof v);
  CHECK(v.subs.active == 3 && v.subs.pending == 1 && v.has_session == 1);
  chat_model_pass_end(count);
  CHECK(chat_model_unobserve(t, 0) == 0);
  CHECK(chat_model_unobserve(t, 0) == -1);
  chat_model_close();
}

static void test_equal_write_and_delete(void) {
  open_store(1);
  CHECK(put(0, 1) == 1);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(put(0, 1) == 1);
  CHECK(state(0) == O);
  CHECK(write_zone(0, CHAT_MODEL_DELETE, 0, 0) == 1);
  CHECK(state(0) == (C | O));
  CHECK(read_one(pass(), 0, 0, ABSENT));
  CHECK(write_zone(0, CHAT_MODEL_DELETE, 0, 0) == 1);
  CHECK(state(0) == O);
  CHECK(put(0, 2) == 1);
  CHECK(read_one(pass(), 0, 0, 2));
  CHECK(write_zone(0, CHAT_MODEL_PUT, 2, 7) == 1);
  CHECK(state(0) == (C | O));
  reads_t x = pass();
  CHECK(read_one(x, 0, 0, 2) && x.zone[0] == 7);
  CHECK(write_zone(0, CHAT_MODEL_PUT, 2, 7) == 1);
  CHECK(state(0) == O);
  CHECK(write_zone(0, CHAT_MODEL_DELETE, 0, 7) == 1);
  CHECK(write_zone(0, CHAT_MODEL_DELETE, 0, 0) == 1);
  CHECK(state(0) == (C | O));
  x = pass();
  CHECK(read_one(x, 0, 0, ABSENT) && x.zone[0] == 0);
}

static void test_pass_end_decoded(void) {
  open_store(3);
  for (uint32_t t = 0; t < 3; t++) {
    CHECK(put(t, 1) == 1);
    CHECK(read_one(observe(t), 0, t, 1));
    CHECK(put(t, 2) == 1);
  }
  uint32_t types[4];
  CHECK(pass_open(types) == 3 && types[0] == 0 && types[1] == 1 && types[2] == 2);
  chat_model_pass_end(1);
  CHECK(state(0) == O && state(1) == (C | O) && state(2) == (C | O));
  CHECK(put(0, 3) == 1);
  CHECK(pass_open(types) == 3 && types[0] == 1 && types[1] == 2 && types[2] == 0);
  chat_model_pass_end(3);
  CHECK(state(0) == O && state(1) == O && state(2) == O);
}

#define CONCURRENT_VALUES 2000

static int64_t bigBlock[BIG_SIZE / 8];
static bool writerDone;

static void *write_values(void *arg) {
  (void)arg;
  for (int64_t n = 1; n <= CONCURRENT_VALUES; n++) {
    for (size_t i = 0; i < BIG_SIZE / 8; i++) bigBlock[i] = n;
    chat_model_write w = {0, CHAT_MODEL_PUT, 0, 0, BIG_SIZE};
    while (chat_model_apply(&w, 1, (const uint8_t *)bigBlock, 0) != 1) usleep(100);
  }
  __atomic_store_n(&writerDone, true, __ATOMIC_RELEASE);
  chat_model_wait_cancel();
  return NULL;
}

static int64_t read_big(const chat_model_read *rd) {
  const uint8_t *v = value_at(rd);
  int64_t first;
  memcpy(&first, v, 8);
  for (uint32_t i = 8; i < rd->size; i += 8) {
    int64_t next;
    memcpy(&next, v + i, 8);
    if (next != first) return -1;
  }
  return first;
}

static void test_concurrent_writer_and_reader(void) {
  open_store(1);
  writerDone = false;
  const chat_model_read *reads;
  int count;
  chat_model_observe(0, 0, &reads, &count);
  chat_model_pass_end(count);
  pthread_t writer;
  CHECK(pthread_create(&writer, NULL, write_values, NULL) == 0);
  int64_t last = 0, seenWake = 0, seenCancel = 0;
  bool torn = false, lower = false;
  for (;;) {
    bool done = __atomic_load_n(&writerDone, __ATOMIC_ACQUIRE);
    chat_model_pass_begin(&reads, &count);
    for (int i = 0; i < count; i++) {
      int64_t v = read_big(&reads[i]);
      if (v < 0) torn = true;
      if (v < last) lower = true;
      if (v > last) last = v;
    }
    chat_model_pass_end(count);
    if (done) break;
    chat_model_wait(&seenWake, &seenCancel);
  }
  pthread_join(writer, NULL);
  CHECK(!torn);
  CHECK(!lower);
  CHECK(last == CONCURRENT_VALUES);
}

#ifdef __linux__
static uint64_t read_count(int fd) {
  uint64_t n;
  return read(fd, &n, sizeof n) == (ssize_t)sizeof n ? n : 0;
}

static void test_wake_event_fd(void) {
  open_store(1);
  int fd = chat_model_event_fd();
  CHECK(fd >= 0);
  read_count(fd);
  CHECK(put(0, 1) == 1);
  CHECK(read_count(fd) == 0);
  CHECK(read_one(observe(0), 0, 0, 1));
  CHECK(read_count(fd) == 0);
  CHECK(put(0, 2) == 1);
  CHECK(read_count(fd) >= 1);
  CHECK(put(0, 3) == 1);
  CHECK(read_count(fd) == 0);
  CHECK(read_one(pass(), 0, 0, 3));
  CHECK(put(0, 4) == 1);
  CHECK(read_count(fd) >= 1);
  CHECK(read_one(pass(), 0, 0, 4));
  CHECK(chat_model_unobserve(0, 0) == 0);
  CHECK(put(0, 5) == 1);
  CHECK(read_count(fd) == 0);
}

static void test_no_wake_while_rendering_stopped(void) {
  open_store(1);
  int fd = chat_model_event_fd();
  read_count(fd);
  CHECK(read_one(observe(0), 0, 0, ABSENT));
  int64_t wakes = store.wakeSeq;
  chat_model_set_rendering(0);
  CHECK(put(0, 1) == 1);
  CHECK(put(0, 2) == 1);
  CHECK(read_count(fd) == 0);
  CHECK(store.wakeSeq == wakes);
  chat_model_set_rendering(1);
  CHECK(read_count(fd) == 1);
  CHECK(store.wakeSeq == wakes + 1);
  CHECK(read_one(pass(), 0, 0, 2));
  CHECK(put(0, 3) == 1);
  CHECK(read_count(fd) == 1);
  CHECK(read_one(pass(), 0, 0, 3));
  chat_model_set_rendering(0);
  chat_model_set_rendering(1);
  CHECK(read_count(fd) == 0);
}
#endif

int main(void) {
  test_write_begin_end();
  test_read_deferred();
  test_batch_stops_at_busy_cell();
  test_unobserve_deferred();
  test_stop_rendering();
  test_invalid_writes();
  test_observe_reads();
  test_observers_count();
  test_observe_before_open();
  test_equal_write_and_delete();
  test_pass_end_decoded();
  test_concurrent_writer_and_reader();
#ifdef __linux__
  test_wake_event_fd();
  test_no_wake_while_rendering_stopped();
#endif
  if (failures > 0) {
    fprintf(stderr, "%d checks failed\n", failures);
    return 1;
  }
  printf("chat_model tests passed\n");
  return 0;
}
