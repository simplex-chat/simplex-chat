#ifndef CHAT_MODEL_H
#define CHAT_MODEL_H

#include <stddef.h>
#include <stdint.h>

#define CHAT_MODEL_CHUNK_SIZE 65536u
#define CHAT_MODEL_PUT 1u
#define CHAT_MODEL_DELETE 2u

#define CHAT_MODEL_TYPE_SUBS_TOTAL 0u
#define CHAT_MODEL_TYPE_COUNT 1u

typedef struct {
  int64_t active;
  int64_t pending;
} chat_model_server_subs;

typedef struct {
  chat_model_server_subs subs;
  uint8_t has_session;
} chat_model_subs_total;

typedef struct {
  uint32_t type;
  uint32_t used;
  int64_t id;
} chat_model_key;

typedef struct {
  uint32_t type;
  uint32_t op;
  int64_t id;
  uint32_t off;
  uint32_t size;
} chat_model_write;

typedef struct {
  int64_t id;
  uint32_t chunk;
  uint32_t off;
  uint32_t size;
  uint32_t used;
} chat_model_entry;

typedef struct {
  uint32_t chunk;
  uint32_t off;
  uint32_t mask;
  uint32_t count;
} chat_model_table;

typedef struct {
  uint32_t typeCount;
  uint32_t pad[3];
  chat_model_table tables[];
} chat_model_directory;

_Static_assert(sizeof(chat_model_key) == 16 && offsetof(chat_model_key, id) == 8, "chat_model_key");
_Static_assert(sizeof(chat_model_write) == 24 && offsetof(chat_model_write, off) == 16, "chat_model_write");
_Static_assert(sizeof(chat_model_entry) == 24 && offsetof(chat_model_entry, chunk) == 8 && offsetof(chat_model_entry, off) == 12
  && offsetof(chat_model_entry, size) == 16 && offsetof(chat_model_entry, used) == 20, "chat_model_entry");
_Static_assert(sizeof(chat_model_table) == 16 && offsetof(chat_model_table, mask) == 8, "chat_model_table");
_Static_assert(sizeof(chat_model_directory) == 16 && offsetof(chat_model_directory, tables) == 16, "chat_model_directory");
_Static_assert(sizeof(chat_model_subs_total) == 24 && offsetof(chat_model_subs_total, subs.pending) == 8
  && offsetof(chat_model_subs_total, has_session) == 16, "chat_model_subs_total");

int chat_model_open(uint32_t typeCount);
void chat_model_close(void);
int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks);
int chat_model_put_subs_total(int64_t id, int64_t active, int64_t pending, int has_session);

int chat_model_swap(void);
int chat_model_front(void);
int chat_model_chunk_count(int version);
char *chat_model_chunk(int version, int n, int *size, int *id);
char *chat_model_front_block(int type, long long id, int *size);
char *chat_model_notified(int *count);

int chat_model_wait(int64_t *seenWake, int64_t *seenCancel);
void chat_model_wait_cancel(void);

#ifdef __linux__
int chat_model_event_fd(void);
#endif

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*swap)(void *));
#endif

void simplex_model_test_lock_delay(uint32_t us);
uint64_t simplex_model_test_apply_count(void);
void simplex_model_test_reset(void);

#endif
