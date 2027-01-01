#ifndef CHAT_MODEL_H
#define CHAT_MODEL_H

#include <stddef.h>
#include <stdint.h>

#define CHAT_MODEL_CHUNK_SIZE 65536u
#define CHAT_MODEL_PUT 1u
#define CHAT_MODEL_DELETE 2u

#define CHAT_MODEL_TYPE_SUBS_TOTAL 0u
#define CHAT_MODEL_TYPE_COUNT 1u

#define CHAT_MODEL_W 1u
#define CHAT_MODEL_R 2u
#define CHAT_MODEL_C 4u
#define CHAT_MODEL_O 8u

typedef struct {
  int64_t active;
  int64_t pending;
} chat_model_server_subs;

typedef struct {
  chat_model_server_subs subs;
  uint8_t has_session;
  int64_t remote_host_id;
} chat_model_subs_total;

typedef struct {
  uint32_t type;
  uint32_t op;
  int64_t id;
  uint32_t off;
  uint32_t size;
} chat_model_write;

typedef struct {
  uint32_t type;
  uint32_t chunk;
  uint32_t off;
  uint32_t size;
} chat_model_read;

_Static_assert(sizeof(chat_model_write) == 24 && offsetof(chat_model_write, off) == 16, "chat_model_write");
_Static_assert(sizeof(chat_model_read) == 16 && offsetof(chat_model_read, size) == 12, "chat_model_read");
_Static_assert(sizeof(chat_model_subs_total) == 32 && offsetof(chat_model_subs_total, subs.pending) == 8
  && offsetof(chat_model_subs_total, has_session) == 16 && offsetof(chat_model_subs_total, remote_host_id) == 24,
  "chat_model_subs_total");

int chat_model_open(uint32_t typeCount);
void chat_model_close(void);
int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks);
int chat_model_put_subs_total(int64_t id, int64_t active, int64_t pending, int has_session, int64_t remote_host_id);

int chat_model_observe(uint32_t type, int64_t id, const chat_model_read **reads, int *count);
int chat_model_unobserve(uint32_t type, int64_t id);
int chat_model_pass_begin(const chat_model_read **reads, int *count);
void chat_model_pass_end(int decoded);
void chat_model_set_rendering(int rendering);
char *chat_model_chunk(uint32_t type, uint32_t chunk, int *size);

int chat_model_wait(int64_t *seenWake, int64_t *seenCancel);
void chat_model_wait_cancel(void);

#ifdef __linux__
int chat_model_event_fd(void);
#endif

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*wake)(void *));
#endif

int simplex_model_test_state(uint32_t type, int64_t id);
int simplex_model_test_write_begin(uint32_t type, int64_t id);
int simplex_model_test_write_end(uint32_t type, int64_t id);
void simplex_model_test_write_delay(uint32_t us);
uint64_t simplex_model_test_apply_count(void);
void simplex_model_test_reset(void);

#endif
