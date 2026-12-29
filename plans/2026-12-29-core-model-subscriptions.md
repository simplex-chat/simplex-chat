# Subscription indicator from the core's model: implementation plan

The subscription indicator is refreshed by each app asking the core every second; each answer reads all users
from the database and passes through JSON. With this change, the core keeps the totals in shared C memory,
updated when the agent's subscriptions change, and the apps read them on their main threads; users see no change.

The servers summary is a later part; section 8 states the layout rules for nested data that this design keeps open.
The indicator needs no action of the apps and no events: its writer reads the agent's state in STM.

Paths: `K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, `I` is `apps/ios/`,
`M` is `src/Simplex/Chat/Model/`. Line numbers are of simplex-chat `e34dc95a4b` and simplexmq `3c607d362b`.
Comments in the code below are for the reader of this plan; the committed code has none,
except the first line of each generated file.

```mermaid
flowchart LR
  subgraph core["Core, Haskell threads"]
    agent["Agent: currentSubs, smpClients (TVars)"]
    users["usersHidden (TVar), currentUser (TVar)"]
    writer["Model writer: one thread"]
  end
  subgraph c["Store, C memory of the core"]
    back["back version"]
    front["front version"]
  end
  subgraph app["App, main thread"]
    root["SubsTotalModel"]
    view["Indicator view, as today"]
  end
  agent --> writer
  users --> writer
  writer -->|"chat_model_apply: one block per change"| back
  back <-->|"chat_model_swap: exchange"| front
  front -->|"read in place"| root
  root --> view
```

## 1. Types

### 1.1 simplexmq, `src/Simplex/Messaging/Agent/Client.hs`

```haskell
data SMPServerSubs = SMPServerSubs
  { ssActive :: Int,
    ssPending :: Int
  }
  deriving (Eq, Show, Generic)          -- :2674-2678; Eq and Generic are new

getAgentSubsTotal :: AgentClient -> [UserId] -> STM (SMPServerSubs, Bool)   -- :2687; was IO
```

### 1.2 Core, Haskell

```haskell
-- src/Simplex/Chat/Controller.hs, ChatController (:312-362), two new fields after contactMergeEnabled
    usersHidden :: TVar (Map UserId Bool),          -- agent user id -> viewPwdHash is set, for every user
    modelWriterAsync :: TVar (Maybe (Async ()))

-- ChatCommand (:393), one new field
  | StartChat {mainApp :: Bool, enableSndFiles :: Bool, serviceRequests :: Bool, model :: Bool}
```

```haskell
-- src/Simplex/Chat/Model.hs, new module Simplex.Chat.Model,
-- with {-# OPTIONS_GHC -Wno-orphans #-} for the instance of SMPServerSubs, as src/Simplex/Chat/Util.hs:5
data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show, Generic)

instance ModelValue SMPServerSubs
instance ModelValue SubsTotal

data RootType = RTSubsTotal            -- the entities of the model, each with id 0
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = fromIntegral . fromEnum

rootShape :: RootType -> Shape
rootShape = \case
  RTSubsTotal -> valueShape (Proxy @SubsTotal)

data ModelWrite
  = MWPut Word32 Int64 ByteString      -- type id, entity id, block
  | MWDelete Word32 Int64
```

Revision in progress: `Shape`, `Layout`, `ModelValue` and `GRecord` below give way to a `Storable` instance of
`SubsTotal` in a `.hsc` module, with `#{peek}`, `#{poke}`, `#{size}` and `#{alignment}` of the struct defined once
in `chat_model.h`.

```haskell
-- src/Simplex/Chat/Model/Layout.hs, new module Simplex.Chat.Model.Layout
data Shape
  = SInt                               -- Haskell Int: C int64_t
  | SBool                              -- C uint8_t, 0 or 1
  | SRecord Text [(Text, Shape)]       -- type name; fields in declaration order
  deriving (Eq, Show)

data Layout = Layout {size :: Int, align :: Int}

newtype BlockWriter = BlockWriter (Ptr Word8)      -- section 8 adds the cursor of variable data
newtype BlockReader = BlockReader (Ptr Word8)

class ModelValue a where
  valueShape :: Proxy a -> Shape
  pokeValue :: BlockWriter -> Int -> a -> IO ()
  peekValue :: BlockReader -> Int -> IO a
```

Section 4.3 has the code of these, the generic instances included.

### 1.3 C, `M/chat_model.h`

```c
#ifndef CHAT_MODEL_H
#define CHAT_MODEL_H

#include <stddef.h>
#include <stdint.h>

#define CHAT_MODEL_CHUNK_SIZE 65536u
#define CHAT_MODEL_PUT 1u
#define CHAT_MODEL_DELETE 2u

typedef struct {                       // an entity: its type and id
  uint32_t type;
  uint32_t used;                       // 1 in a used slot of a set
  int64_t id;
} chat_model_key;

typedef struct {                       // one write of a batch, built by the writer
  uint32_t type;
  uint32_t op;                         // CHAT_MODEL_PUT or CHAT_MODEL_DELETE
  int64_t id;
  uint32_t off;                        // PUT: offset of the block in the batch's buffer, a multiple of 16
  uint32_t size;                       // PUT: size of the block, a multiple of 16
} chat_model_write;

typedef struct {                       // an entry of a type's index, read in place by the apps
  int64_t id;
  uint32_t chunk;                      // chunk number in the version
  uint32_t off;                        // offset of the block in the chunk, a multiple of 16
  uint32_t size;
  uint32_t used;                       // 0 empty, 1 used
} chat_model_entry;

typedef struct {                       // a type's index; the directory holds one per type
  uint32_t chunk;
  uint32_t off;
  uint32_t mask;                       // capacity - 1, the capacity a power of two
  uint32_t count;
} chat_model_table;

typedef struct {                       // the first block of chunk 0 of each version
  uint32_t typeCount;
  uint32_t pad[3];
  chat_model_table tables[];
} chat_model_directory;

_Static_assert(sizeof(chat_model_key) == 16 && offsetof(chat_model_key, id) == 8, "chat_model_key");
_Static_assert(sizeof(chat_model_write) == 24 && offsetof(chat_model_write, off) == 16, "chat_model_write");
_Static_assert(sizeof(chat_model_entry) == 24 && offsetof(chat_model_entry, used) == 20, "chat_model_entry");
_Static_assert(sizeof(chat_model_table) == 16 && sizeof(chat_model_directory) == 16, "chat_model_table");

// the writer, called by Haskell in the same library
int chat_model_open(uint32_t typeCount);
void chat_model_close(void);
int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks);
const uint8_t *chat_model_lookup(uint32_t type, int64_t id, uint32_t *size);

// the apps' main thread
int chat_model_swap(void);
int chat_model_front(void);
int chat_model_chunk_count(int version);
char *chat_model_chunk(int version, int n, int *size, int *id);
char *chat_model_front_block(int type, long long id, int *size);
char *chat_model_notified(int *count);

// the Kotlin waiter threads, each with its own counts
int chat_model_wait(int64_t *seenWake, int64_t *seenCancel);
void chat_model_wait_cancel(void);

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*swap)(void *));
#endif

// the core's tests, through FFI
void chat_model_test_lock_delay(uint32_t us);
uint64_t chat_model_test_apply_count(void);

#endif
```

### 1.4 C, inside `M/chat_model.c`

```c
#include "chat_model.h"
#include "chat_model_types.h"          // its assertions are compiled with the store, on every target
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

#define LOAD(p) __atomic_load_n(p, __ATOMIC_ACQUIRE)
#define STORE(p, v) __atomic_store_n(p, v, __ATOMIC_RELEASE)
#define EXCHANGE(p, v) __atomic_exchange_n(p, v, __ATOMIC_ACQ_REL)

#define CLASS_COUNT 12                 // blocks of 16 B << k, k < 12: 16 B to 32 KiB
#define NO_CHUNK UINT32_MAX

typedef struct { uint8_t *base; uint32_t size; uint32_t id; } chunk;   // id 0: a free number
typedef struct { uint32_t chunk; uint32_t off; } loc;

typedef struct {
  chunk *chunks; uint32_t nchunks, capchunks;   // by chunk number; chunk 0 starts with the directory
  loc free[CLASS_COUNT];                         // free lists; the link is in the freed block's first 8 bytes
  uint32_t bumpChunk, bumpOff;                   // the 64 KiB chunk being carved
} version;

typedef struct { chat_model_key *keys; uint32_t count, cap; } keyset;  // open addressing, grown at half load

static struct {
  lock_t lock;                         // the swap lock
  lock_t wakeLock;                     // the waiter's mutex
  cond_t wakeCond;
  version v[2];
  uint32_t typeCount;                  // 0 until the first chat_model_open; LOAD and STORE
  uint32_t front;                      // changed by the main thread under lock
  uint32_t written;                    // the version of the writer's last batch; the writer's own
  bool exchanged;                      // under lock
  bool writerOpen;                     // under lock
  keyset changed, copy;                // under lock
  chat_model_key *notified; uint32_t notifiedCount, notifiedCap;   // the main thread's own
  bool wakePending;                    // LOAD, STORE and EXCHANGE
  bool swapRequested;                  // LOAD, STORE and EXCHANGE
  int64_t wakeSeq, cancelSeq;          // under wakeLock
  void (*mainQueueSwap)(void *);       // under wakeLock; set by the iOS app
  uint32_t nextChunkId;                // the writer's own
  uint32_t testLockDelayUs;            // LOAD and STORE; tests only
  uint64_t applyCount;                 // under lock; tests only
} store = {.lock = LOCK_INIT, .wakeLock = LOCK_INIT, .wakeCond = COND_INIT};
```

The atomics are GCC and Clang builtins, which every core toolchain has (NDK and Apple Clang, GHC's MinGW GCC),
without `<stdatomic.h>`: the Windows script compiles `text` with `__STDC_NO_ATOMICS__` (`build-lib-windows.sh:50-52`).

### 1.5 Generated code, as committed

Revision in progress: the generator and its three files are removed. The struct is written once in `chat_model.h`;
Swift reads it through the imported C header, and Kotlin reads at offsets taken from C.

`M/chat_model_types.h`:

```c
// This file is generated automatically.

#ifndef CHAT_MODEL_TYPES_H
#define CHAT_MODEL_TYPES_H

#include <stddef.h>
#include <stdint.h>

#define CHAT_MODEL_TYPE_SubsTotal 0
#define CHAT_MODEL_TYPE_COUNT 1

typedef struct {
  _Alignas(8) int64_t ssActive;
  _Alignas(8) int64_t ssPending;
} chat_model_SMPServerSubs;

_Static_assert(offsetof(chat_model_SMPServerSubs, ssActive) == 0, "chat_model_SMPServerSubs.ssActive");
_Static_assert(offsetof(chat_model_SMPServerSubs, ssPending) == 8, "chat_model_SMPServerSubs.ssPending");
_Static_assert(sizeof(chat_model_SMPServerSubs) == 16, "chat_model_SMPServerSubs");

typedef struct {
  chat_model_SMPServerSubs subs;
  uint8_t hasSession;
} chat_model_SubsTotal;

_Static_assert(offsetof(chat_model_SubsTotal, subs) == 0, "chat_model_SubsTotal.subs");
_Static_assert(offsetof(chat_model_SubsTotal, hasSession) == 16, "chat_model_SubsTotal.hasSession");
_Static_assert(sizeof(chat_model_SubsTotal) == 24, "chat_model_SubsTotal");

#endif
```

`K/model/ModelTypes.kt`:

```kotlin
// This file is generated automatically.

package chat.simplex.common.model

const val MODEL_TYPE_SubsTotal = 0

object SubsTotalModel : ModelRoot<SubsTotal>(MODEL_TYPE_SubsTotal, 24) {
  val value: SubsTotal? get() = read { readSubsTotal(it, 0) }
}

internal fun readSubsTotal(b: ModelBlock, off: Int) = SubsTotal(
  subs = readSMPServerSubs(b, off + 0),
  hasSession = b.byte(off + 16) != 0.toByte(),
)

internal fun readSMPServerSubs(b: ModelBlock, off: Int) = SMPServerSubs(
  ssActive = b.long(off + 0).toInt(),
  ssPending = b.long(off + 8).toInt(),
)
```

`I/Shared/Model/ModelTypes.swift`:

```swift
// This file is generated automatically.

import Foundation

let MODEL_TYPE_SubsTotal = 0

@MainActor final class SubsTotalModel: ModelRoot<SubsTotal> {
    static let shared = SubsTotalModel(MODEL_TYPE_SubsTotal, 24) { readSubsTotal($0, 0) }
}

func readSubsTotal(_ b: ModelBlock, _ off: Int) -> SubsTotal {
    SubsTotal(
        subs: readSMPServerSubs(b, off + 0),
        hasSession: b.uint8(off + 16) != 0
    )
}

func readSMPServerSubs(_ b: ModelBlock, _ off: Int) -> SMPServerSubs {
    SMPServerSubs(
        ssActive: Int(b.int64(off + 0)),
        ssPending: Int(b.int64(off + 8))
    )
}
```

The header line follows the generated TypeScript and Markdown files of the Bot API docs (`types.ts:1-2`).
The readers build the apps' types with named arguments: the Haskell field names, the JSON keys these types decode
today (`defaultJSON` keeps field names, simplexmq `Parsers.hs:142-143`), so the compilers check every name.
The second argument of each root is the size of its record: a shorter block reads as absent.

### 1.6 The apps' runtime, handwritten

```kotlin
// K/model/ModelStore.kt
class ModelBlock(private val buffer: ByteBuffer, private val base: Int, val size: Int) {
  fun long(off: Int): Long = buffer.getLong(base + off)
  fun byte(off: Int): Byte = buffer.get(base + off)
}

abstract class ModelRoot<T : Any>(val type: Int, private val recordSize: Int) {
  internal val version = mutableIntStateOf(0)
  private var cachedVersion = -1
  private var cached: T? = null
  init { ModelStore.roots[type] = this }
  protected fun read(decode: (ModelBlock) -> T): T? {
    assert(isMainThread())
    val v = version.intValue
    if (v != cachedVersion) {
      cached = ModelStore.block(type, 0)?.takeIf { it.size >= recordSize }?.let(decode)
      cachedVersion = v
    }
    return cached
  }
}

// K/model/SimpleXAPI.kt, beside SMPServerSubs
@Serializable data class SubsTotal(val subs: SMPServerSubs, val hasSession: Boolean)
```

```swift
// I/Shared/Model/ModelStore.swift
struct ModelBlock {
    let base: UnsafeRawPointer
    let size: Int
    func int64(_ off: Int) -> Int64 { base.load(fromByteOffset: off, as: Int64.self) }
    func uint8(_ off: Int) -> UInt8 { base.load(fromByteOffset: off, as: UInt8.self) }
}

@MainActor protocol AnyModelRoot: AnyObject {
    func changed()
}

@MainActor class ModelRoot<T>: ObservableObject, AnyModelRoot {
    let type: Int
    private let recordSize: Int
    private let decode: (ModelBlock) -> T
    private var version = 0
    private var cachedVersion = -1
    private var cached: T?

    init(_ type: Int, _ recordSize: Int, _ decode: @escaping (ModelBlock) -> T) {
        self.type = type
        self.recordSize = recordSize
        self.decode = decode
        ModelStore.roots[type] = self
    }

    var value: T? {
        assert(Thread.isMainThread)
        if version != cachedVersion {
            cached = ModelStore.block(type, 0).flatMap { $0.size >= recordSize ? decode($0) : nil }
            cachedVersion = version
        }
        return cached
    }

    func changed() {
        objectWillChange.send()
        version += 1
    }
}

// I/Shared/Model/AppAPITypes.swift, beside SMPServerSubs
struct SubsTotal: Codable { var subs: SMPServerSubs; var hasSession: Bool }
```

## 2. The store and its swap

One store per process, created by the first `chat_model_open`. Each version has its own chunks, its own directory,
its own index per type and its own blocks; a block's offsets are relative to the block, so a block is copied
between versions byte for byte. Chunks never move; a chunk is freed only in the back version.

### 2.1 Writer: `chat_model_apply(writes, count, blocks)`, a safe call

1. Validate every write: an unknown type or operation returns -1 before any change.
2. While `swapRequested` is set and for at most 16 iterations, sleep 1 ms; then clear `swapRequested`.
   A requested swap is waited for at most one frame period per request, so a burst of batches never keeps
   the old version on screen. On Windows a 1 ms `Sleep` lasts until the next timer tick, 15.6 ms by default,
   so the wait there is one or two ticks.
3. Lock. A closed store returns -2.
4. If `exchanged`: for each key in `copy`, copy the front's block into the back, or delete it in the back
   when the front has none; empty `copy`; clear `exchanged`.
5. For each write: a PUT whose bytes equal the back's block is dropped; any other PUT replaces the block
   (in place when its size class is the same, otherwise in a new block, the old one freed);
   a DELETE of an absent key is dropped; any other DELETE frees the block and removes its index entry.
   The key of each write not dropped is added to `changed`.
6. `written = back`; note whether `changed` is not empty; unlock.
7. If `changed` was not empty and `EXCHANGE(&wakePending, true)` returned false: wake (section 2.5).
   The wake is posted also after a batch whose writes are all dropped, for the changes of earlier batches,
   so a swap refused while that batch held the lock is followed by another.

### 2.2 Main thread: `chat_model_swap()`, never waits

1. `STORE(&wakePending, false)`.
2. Try the lock. When it is held: `STORE(&swapRequested, true)`, return -1.
   A wake is posted at step 7 of the batch that holds it, as the pending wake was cleared at step 1,
   so a new swap follows.
3. When `changed` is empty: clear `swapRequested`, unlock, return 0.
4. `front = 1 - front`; add `changed` to `copy`; `exchanged = true`; copy `changed` into `notified`; empty `changed`;
   clear `swapRequested`; unlock; return 1.

After 1, in the same turn: Kotlin refreshes its chunk buffers of the new front and raises the version
of each root in `notified` in one `Snapshot.withMutableSnapshot`; Swift calls `changed()` of each root in `notified`.

```mermaid
sequenceDiagram
  participant A as Agent (TVars)
  participant W as Writer thread
  participant S as Store (C)
  participant T as Kotlin waiter
  participant M as Main thread
  participant V as Indicator
  A->>W: currentSubs or smpClients written; the STM transaction runs again
  W->>S: chat_model_lookup(0, 0): the block of the version written last
  W->>W: decodeBlock: last SubsTotal; currentSubsTotal differs; encodeBlock
  W->>S: chat_model_apply: lock, catch-up, PUT, unlock
  S->>T: wakeSeq + 1 (iOS: dispatch_async_f to the main queue)
  T->>M: swap launched on Dispatchers.Main
  M->>S: chat_model_swap: wakePending false, trylock, exchange, notified, unlock
  M->>M: chunk buffers of the front; SubsTotalModel.version + 1
  V->>M: recomposition: SubsTotalModel.value decoded once from the front
```

When the lock is held at a swap:

```mermaid
sequenceDiagram
  participant W as Writer
  participant S as Store
  participant M as Main thread
  W->>S: batch k: lock
  M->>S: swap: wakePending false; trylock fails; swapRequested true; -1
  W->>S: batch k: unlock; changed not empty, wakePending false -> true: wake posted
  M->>S: swap: trylock; exchange; swapRequested false; 1
  W->>S: batch k + 1: no wait; lock; catch-up of copy
```

### 2.3 Rules

- A swap is made only with a non-empty `changed`, so an older version is never shown again.
- Between two swaps there is always a batch, and `copy` is emptied by its catch-up; no change is lost in either version.
- After a refused swap, a wake follows while `changed` is not empty.
- The apps resolve an entity by its id in the front's index; a deleted entity reads as absent,
  and a block reused for another entity is never read for the deleted one.
- `notified` is written only by the swap; the next batch does not touch it.
- A chunk freed in the back and a new chunk at its number have different ids; the apps replace that buffer
  at the next swap.
- No Haskell code runs under the lock: steps 3 to 6 are C, and the writer's Haskell work precedes the call.
- The main thread waits for no lock of the store: it only tries the swap lock.
- Each Kotlin waiter keeps its own counts of wakes and cancels, so a stopped waiter and the one started after it
  both see every wake and every cancel, and only the stopped one ends at a cancel.

### 2.4 Memory of a version

```c
static uint8_t *at(version *v, loc l) { return v->chunks[l.chunk].base + l.off; }

static uint32_t class_of(uint32_t size) {                 // 0 < size <= 32 KiB
  uint32_t k = 0;
  while ((16u << k) < size) k++;
  return k;
}

static bool same_capacity(uint32_t a, uint32_t b) {
  return a > CHAT_MODEL_CHUNK_SIZE / 2 || b > CHAT_MODEL_CHUNK_SIZE / 2 ? a == b : class_of(a) == class_of(b);
}

static uint32_t new_chunk(version *v, uint32_t size) {
  uint32_t n = 0;
  while (n < v->nchunks && v->chunks[n].id != 0) n++;     // a freed number is reused
  if (n == v->nchunks) {
    if (v->nchunks == v->capchunks) {
      v->capchunks = v->capchunks ? 2 * v->capchunks : 8;
      v->chunks = realloc(v->chunks, v->capchunks * sizeof(chunk));
      if (v->chunks == NULL) abort();
    }
    v->nchunks++;
  }
  uint8_t *base = calloc(1, size);                         // aligned to at least 8 bytes on every target
  if (base == NULL) abort();
  v->chunks[n] = (chunk){base, size, ++store.nextChunkId};
  return n;
}

static loc alloc_block(version *v, uint32_t size) {       // zero-filled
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

static void index_put(version *v, uint32_t type, int64_t id, loc l, uint32_t size) {   // id absent
  if (2 * (table_of(v, type)->count + 1) > table_of(v, type)->mask + 1) index_grow(v, type);
  chat_model_table *t = table_of(v, type);
  chat_model_entry *es = entries_of(v, t);
  uint32_t s = slot_of(id, t->mask);
  while (es[s].used) s = (s + 1) & t->mask;
  es[s] = (chat_model_entry){id, l.chunk, l.off, size, 1};
  t->count++;
}

static void index_del(version *v, uint32_t type, chat_model_entry *e) {   // backward shift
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
  loc d = alloc_block(v, sizeof(chat_model_directory) + typeCount * sizeof(chat_model_table));   // chunk 0, offset 0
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

static void notified_add(chat_model_key k) {               // the main thread only
  if (store.notifiedCount == store.notifiedCap) {
    store.notifiedCap = store.notifiedCap ? 2 * store.notifiedCap : 16;
    store.notified = realloc(store.notified, store.notifiedCap * sizeof(chat_model_key));
    if (store.notified == NULL) abort();
  }
  store.notified[store.notifiedCount++] = k;
}
```

- `alloc_block` never moves a chunk: only the `chunks` array of the back grows, and it is read by the main thread
  only for the front (`chat_model_chunk`). Pointers into chunks stay valid across `alloc_block`.
- 64 KiB chunks stay while the store exists; a block over 32 KiB has a chunk of its own, freed with the block.
- A failed allocation aborts the process, as the runtime does when its heap cannot grow.

### 2.5 The functions

```c
static void wake(void) {
  lock(&store.wakeLock);
  store.wakeSeq++;
  cond_broadcast(&store.wakeCond);
  void (*swap)(void *) = store.mainQueueSwap;
  unlock(&store.wakeLock);
#ifdef __APPLE__
  if (swap != NULL) dispatch_async_f(dispatch_get_main_queue(), NULL, swap);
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
  unlock(&store.lock);
  return r;
}

void chat_model_close(void) {
  lock(&store.lock);
  store.writerOpen = false;
  unlock(&store.lock);
}

const uint8_t *chat_model_lookup(uint32_t type, int64_t id, uint32_t *size) {   // the writer only
  if (type >= LOAD(&store.typeCount)) return NULL;
  version *v = &store.v[store.written];
  chat_model_entry *e = index_find(v, type, id);
  if (e == NULL) return NULL;
  *size = e->size;
  return at(v, (loc){e->chunk, e->off});
}

char *chat_model_front_block(int type, long long id, int *size) {              // the main thread only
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

void chat_model_test_lock_delay(uint32_t us) { STORE(&store.testLockDelayUs, us); }

uint64_t chat_model_test_apply_count(void) {
  lock(&store.lock);
  uint64_t n = store.applyCount;
  unlock(&store.lock);
  return n;
}
```

- Before the first `chat_model_open`, the store is the zero-initialised static above: `chat_model_swap` returns 0,
  `chat_model_front` 0, `chat_model_chunk_count` 0, `chat_model_chunk`, `chat_model_front_block` and
  `chat_model_lookup` NULL, `chat_model_notified` a count of 0, `chat_model_apply` -1 or -2;
  `chat_model_wait` returns at once for counts that differ from the store's, and otherwise waits.
- A waiter passes the counts of its last return, so a cancel made between its check of its stop flag and its wait
  ends that wait. A waiter of a stopped UI and the waiter of the next UI both see every wake (section 4.4).
- `chat_model_wake_main_queue` posts one swap, which clears a wake left pending while no callback was registered.
- The test functions are compiled into every core; the apps do not call them.

## 3. The writer

Revision in progress: `encodeBlock` and `decodeBlock` below become `poke` and `peek` of the `Storable` instance.

```haskell
-- src/Simplex/Chat/Model.hs; E is UnliftIO.Exception, as in Commands.hs:151
runModelWriter :: CM' ()
runModelWriter = do
  ChatController {smpAgent, currentUser, usersHidden, modelWriterAsync} <- ask
  let writeChange = do
        last_ <- lookupSubsTotal
        t <- atomically $ do
          activeId <- fmap aUserId <$> readTVar currentUser
          totals <- currentSubsTotal smpAgent usersHidden activeId
          if Just totals == last_ then retry else pure totals
        applyWrites . (: []) . MWPut (rootTypeId RTSubsTotal) 0 =<< encodeBlock t
      stopped = atomically $ writeTVar modelWriterAsync Nothing
  liftIO $ c_chat_model_open (fromIntegral $ length [minBound .. maxBound :: RootType]) >>= \case
    0 ->
      forever writeChange
        `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)
        `E.finally` (c_chat_model_close >> stopped)
    r -> logError ("chat model is open by another writer: " <> tshow r) >> stopped

currentSubsTotal :: AgentClient -> TVar (Map UserId Bool) -> Maybe UserId -> STM SubsTotal
currentSubsTotal a hiddenVar activeId = do
  hidden <- readTVar hiddenVar
  uncurry SubsTotal <$> getAgentSubsTotal a (countedUserIds activeId hidden)

countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
countedUserIds activeId hidden = maybe id (:) activeId [uId | (uId, False) <- M.assocs hidden, Just uId /= activeId]

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

lookupSubsTotal :: IO (Maybe SubsTotal)
lookupSubsTotal = alloca $ \sizePtr -> do
  p <- c_chat_model_lookup (rootTypeId RTSubsTotal) 0 sizePtr
  if p == nullPtr then pure Nothing else Just <$> decodeBlock p

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt
foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()
foreign import ccall safe "chat_model_apply" c_chat_model_apply :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "chat_model_lookup" c_chat_model_lookup :: Word32 -> Int64 -> Ptr Word32 -> IO (Ptr Word8)
```

`applyWrites`, the batch handed to C in one call:

```haskell
applyWrites :: [ModelWrite] -> IO ()
applyWrites ws =
  allocaBytesAligned (24 * length ws) 8 $ \wp ->
    allocaBytesAligned (max 16 $ sum [B.length b | MWPut _ _ b <- ws]) 16 $ \bp -> do
      foldM_ (pokeWrite wp bp) 0 (zip [0 ..] ws)
      r <- c_chat_model_apply wp (fromIntegral $ length ws) bp
      unless (r == 0) $ E.throwIO $ userError $ "chat_model_apply returned " <> show r
  where
    pokeWrite :: Ptr Word8 -> Ptr Word8 -> Int -> (Int, ModelWrite) -> IO Int
    pokeWrite wp bp off (i, w) = case w of
      MWPut t eid b -> do
        pokeEntry t 1 eid off (B.length b)
        BU.unsafeUseAsCString b $ \s -> copyBytes (bp `plusPtr` off) (castPtr s) (B.length b)
        pure $ off + B.length b
      MWDelete t eid -> pokeEntry t 2 eid 0 0 $> off
      where
        pokeEntry :: Word32 -> Word32 -> Int64 -> Int -> Int -> IO ()
        pokeEntry t op eid o n = do
          let p = wp `plusPtr` (24 * i) :: Ptr Word8
          pokeByteOff p 0 t
          pokeByteOff p 4 op
          pokeByteOff p 8 eid
          pokeByteOff p 16 (fromIntegral o :: Word32)
          pokeByteOff p 20 (fromIntegral n :: Word32)
```

The offsets are those of `chat_model_write` (section 1.3); `BU` is `Data.ByteString.Unsafe`.

- One thread, one STM transaction per change. In the transaction, `currentUser`, `usersHidden` and the agent's
  `currentSubs` and `smpClients` (section 4.1) are read, and `retry` is called while the totals equal the stored ones;
  the STM runtime runs the transaction again after a write of any of these variables. At the first run, nothing is
  stored, or the totals of an earlier writer are, and the totals are written when they differ.
- The stored totals are read back from C each time (`lookupSubsTotal`), not kept in the Haskell heap.
- Blocks are multiples of 16 bytes (`encodeBlock`), so each block's offset in the buffer stays 16-aligned.
  The memory of `allocaBytesAligned` is pinned, so it stays in place during the safe call.
- On a synchronous exception, such as a result of `chat_model_apply` other than 0, the writer logs it, closes the
  store, clears `modelWriterAsync` and ends, so the next start of the chat runs a writer again.
  A writer that continued after a failed batch would retry the same batch at once, without an STM wait.
  The cancel at a stop is an asynchronous exception, which is not caught by the `catch` of UnliftIO:
  only `finally` runs, and nothing is logged.
- `countedUserIds` is the rule of `Commands.hs:3864`: the active user, and every user without a view password.
- The roots are an enumeration with an explicit case per root (`rootShape`), not a list of values of an existential
  type: each root's type and reader are found by its constructor.

## 4. Changes by function

### 4.1 simplexmq, `src/Simplex/Messaging/Agent/Client.hs`

`getAgentSubsTotal` (:2687-2705), now:

```haskell
getAgentSubsTotal :: AgentClient -> [UserId] -> IO (SMPServerSubs, Bool)
getAgentSubsTotal c userIds = do
  (ssActive, ssPending) <- SS.foldSessionSubs addSub (0, 0) $ currentSubs c
  sess <- hasSession . M.toList =<< readTVarIO (smpClients c)
  ...
```

New, the same rule read in one transaction:

```haskell
getAgentSubsTotal :: AgentClient -> [UserId] -> STM (SMPServerSubs, Bool)
getAgentSubsTotal c userIds = do
  (ssActive, ssPending) <- foldM addSub (0, 0) . M.assocs =<< readTVar (SS.sessionSubs $ currentSubs c)
  sess <- hasSession . M.toList =<< readTVar (smpClients c)
  pure (SMPServerSubs {ssActive, ssPending}, sess)
  where
    addSub :: (Int, Int) -> (SMPTransportSession, SS.SessSubs) -> STM (Int, Int)
    addSub acc@(!ssActive, !ssPending) ((userId, _, _), s)
      | userId `elem` userIds = do
          active <- M.size <$> readTVar (SS.activeSubs s)
          pending <- M.size <$> readTVar (SS.pendingSubs s)
          pure (ssActive + active, ssPending + pending)
      | otherwise = pure acc
    hasSession :: [(SMPTransportSession, SMPClientVar)] -> STM Bool
    hasSession = \case
      [] -> pure False
      (s : ss) -> ifM (isConnected s) (pure True) (hasSession ss)
    isConnected ((userId, _, _), SessionVar {sessionVar})
      | userId `elem` userIds = maybe False isRight <$> tryReadTMVar sessionVar
      | otherwise = pure False
```

`TSessionSubs (sessionSubs)` and `SessSubs (..)` are exported (`TSessionSubs.hs:8-9`). `foldSessionSubs` and `mapSubs`
stay for `getAgentServersSummary` (:2735) and `getAgentSubscriptions` (:2772). `SMPServerSubs` (:2674-2678) derives
`Eq` and `Generic`, with `DeriveGeneric` and `import GHC.Generics (Generic)`.

### 4.2 Core, Haskell

Where the C code is built: the store's C file is added to the compilation of `Simplex.Chat.Model` with
Template Haskell, in place of `c-sources`:

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Simplex.Chat.Model where
...
$(do
    addForeignFilePath LangC "src/Simplex/Chat/Model/chat_model.c"
    mapM_ addDependentFile ["src/Simplex/Chat/Model/chat_model.c", "src/Simplex/Chat/Model/chat_model.h", "src/Simplex/Chat/Model/chat_model_types.h"]
    pure [])
```

A file added with `addForeignFilePath` "will be compiled and linked to the object for the current module"
(template-haskell, `addForeignSource`): GHC compiles it to a temporary object within the module's compilation.
The options below are passed to that compilation today, as to every module, and the name of its object is unchanged.
Placements of the C file:

| Placement | Cost |
|---|---|
| `addForeignFilePath` in `Simplex.Chat.Model` | a Template Haskell splice, as in many modules of the core |
| `c-sources` of simplex-chat | Cabal compiles each C file in a GHC run with the package's options (`sourcesGhcOptions` from `componentGhcOptions`, whose `ghcOptExtra` is the package's `ghc-options`, Cabal `Distribution/Simple/GHC/Internal.hs`), here `-shared -o libsimplex.so` (`flake.nix:325`, 414-415) and `-shared ... -o libsimplex.dll libsimplex.dll.def` (`flake.nix:242-251`, `build-lib-windows.sh:53-54`): the object is written to the library's name |
| a local package with the C file | the command-line `--ghc-options` of `cabal build` are applied to the local packages, so its shared library is given the core's name: `-optl-Wl,-soname,libsimplex.so` (`build-lib-linux.sh:32`, :35), `-optl-Wl,-install_name,@rpath/libsimplex.dylib` (`build-lib-mac.sh:34`, :37); on macOS the JNI library is linked only with the RTS and libsimplex (`CMakeLists.txt:68-77`) |
| simplexmq | the costs of a package, and the store is part of the chat core |

On Windows, the joining of the C object with the module's object is the step that today's builds show least:
the Windows script adds an "ld command" entry to GHC's settings (`build-lib-windows.sh:57`).
The Windows build of section 9 shows it before the apps' code is written; if it fails, the work stops there
for a decision.
The three C files are listed in `extra-source-files` of `simplex-chat.cabal`; with `addDependentFile`, the module is
recompiled when one of them changes.

`newChatController`, `src/Simplex/Chat.hs:159-272`; the signature is unchanged. The users read by `agentServers`
(:302) are read once in its transaction and passed to it and to `mkChatController`:

```haskell
    (users, servers) <- withTransaction chatStore $ \db -> do
      users <- getUsers db
      (users,) <$> agentServers db users config randomPresetServers randomAgentServers
    runExceptT (getSMPAgentClient aCfg {tbqSize} servers agentStore backgroundMode)
      >>= mapM (mkChatController config randomPresetServers randomAgentServers users)
    where
      mkChatController config randomPresetServers randomAgentServers users smpAgent = do
        ...
        usersHidden <- newTVarIO $ M.fromList $ map hiddenEntry users
        modelWriterAsync <- newTVarIO Nothing
        ...
      agentServers :: DB.Connection -> [User] -> ChatConfig -> NonEmpty PresetOperator -> RandomAgentServers -> IO InitialAgentServers
      agentServers db users ChatConfig {...} presetOps as = do   -- its read of users (:302) removed
```

`GetAgentSubsTotal`, `src/Simplex/Chat/Library/Commands.hs:3862-3866`, now:

```haskell
  GetAgentSubsTotal userId -> withUserId userId $ \user -> do
    users <- withStore' $ \db -> getUsers db
    let userIds = map aUserId $ filter (\u -> isNothing (viewPwdHash u) || aUserId u == aUserId user) users
    (subsTotal, hasSession) <- lift $ withAgent' $ \a -> getAgentSubsTotal a userIds
    pure $ CRAgentSubsTotal user subsTotal hasSession
```

New, without a database read:

```haskell
  GetAgentSubsTotal userId -> withUserId userId $ \user -> do
    ChatController {smpAgent, usersHidden} <- ask
    SubsTotal subsTotal hasSession <- atomically $ currentSubsTotal smpAgent usersHidden (Just $ aUserId user)
    pure $ CRAgentSubsTotal user subsTotal hasSession
```

The pattern is positional, as `hasSession` is also a field of `CRAgentSubsTotal` (`Controller.hs:983`).

`CreateActiveUser` (:479-502): after `atomically . writeTVar u $ Just user` (:501):

```haskell
    chatModifyVar usersHidden $ uncurry M.insert (hiddenEntry user)
```

`setUserPrivacy` (:4578-4586), `User -> User -> CM ChatResponse`, unchanged signature; hide, unhide, mute and unmute
pass here. In both branches, after `withFastStore' (`updateUserPrivacy` user')`:

```haskell
          chatModifyVar usersHidden $ uncurry M.insert (hiddenEntry user')
```

`deleteChatUser` (:4592-4602), `User -> Bool -> CM ChatResponse`:
after `withFastStore' (`deleteUserRecord` user)` (:4600):

```haskell
      chatModifyVar usersHidden $ M.delete (aUserId user)
```

The map depends on which users exist and on `view_pwd_hash`, and the three functions above are their only writers:

| Statement in `src/Simplex/Chat/Store` | Function | Called in Commands.hs |
|---|---|---|
| the only `INSERT INTO users`, `Profiles.hs:150` | `createUserRecordAt` | :496, in `CreateActiveUser` |
| the only `DELETE FROM users`, `Profiles.hs:321` | `deleteUserRecord` | :4600, in `deleteChatUser` |
| the only write of `view_pwd_hash`, `Profiles.hs:328-329` | `updateUserPrivacy` | :4582, :4585, in `setUserPrivacy` |

The other writes of `users` set other columns: `Profiles.hs:157`, :172, :232-241, :341-370, :382, :390, :430, :1185,
`Badges.hs:499`, :553, :767.
Archive import, storage deletion and re-encryption require a stopped chat and mark the store changed
(:685-690, :3922-3928); the controller then refuses to start (:622, :3930-3931), and the apps start a new one,
which reads the users again.

`StartChat` (:619-622):

```haskell
  StartChat {mainApp, enableSndFiles, serviceRequests, model} -> withUser' $ \_ ->
    asks agentAsync >>= readTVarIO >>= \case
      Just _ -> pure CRChatRunning
      _ -> checkStoreNotChanged . lift $ startChatController mainApp enableSndFiles serviceRequests model $> CRChatStarted
```

For a running chat, the result is `CRChatRunning`, and no writer is started. The apps start a stopped chat only
with `model=on` (sections 4.4, 4.5), so a running chat of the apps has its writer.

`startChatController` (:253-349), `Bool -> Bool -> Bool -> CM' (Async ())`,
now `Bool -> Bool -> Bool -> Bool -> CM' (Async ())`, its fourth parameter `model`.
In `start` (:273-293), in the `mainApp` branch after `startCleanupManager` (:286):

```haskell
          when model startModelWriter
  ...
    startModelWriter = do
      writerAsync <- asks modelWriterAsync
      readTVarIO writerAsync >>= \case
        Nothing -> do
          a <- Just <$> async runModelWriter
          atomically $ writeTVar writerAsync a
        _ -> pure ()
```

as `startCleanupManager` (:311-317). In `Core.hs:97`, the new argument is `False`.

`stopChatController` (:390-421): `modelWriterAsync` added to its pattern, and `cancelAsync modelWriterAsync`
before `disconnectAgentClient smpAgent` (:394), so that no batch is written while the agent disconnects:
the indicator shows the totals of the time before the stop, as today's apps stop asking when the chat stops
(`ChatListView.kt:702`, `ChatListView.swift:751`). The cancel is complete after the writer's `finally` has run
(`uninterruptibleCancel` in `cancelAsync`, :413-414).

The parser (:6920-6925):

```haskell
      "/_start " *> do
        mainApp <- "main=" *> onOffP
        enableSndFiles <- " snd_files=" *> onOffP <|> pure mainApp
        serviceRequests <- " service_requests=" *> onOffP <|> pure False
        model <- " model=" *> onOffP <|> pure False
        pure StartChat {mainApp, enableSndFiles, serviceRequests, model},
      "/_start" $> StartChat {mainApp = True, enableSndFiles = True, serviceRequests = False, model = False},
```

`bots/src/API/Docs/Commands.hs:219`: `<> OnOffParam "model" "model" (Just False)`; COMMANDS.md and the TypeScript and
Python types are regenerated by `/Bot API docs/`.

`simplex-chat.cabal`: library modules `Simplex.Chat.Model` and `Simplex.Chat.Model.Layout`; the three C files in
`extra-source-files`; test modules `ModelTests` and `ModelGenerate`.

### 4.3 Layout, `M/Layout.hs`

Revision in progress: this module is replaced by the `Storable` instance of section 1.2's note.

```haskell
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Simplex.Chat.Model.Layout where

roundUp :: Int -> Int -> Int
roundUp a n = (n + a - 1) `div` a * a

shapeLayout :: Shape -> Layout
shapeLayout = \case
  SInt -> Layout 8 8
  SBool -> Layout 1 1
  SRecord _ fs ->
    let al = maximum (1 : map (align . shapeLayout . snd) fs)
     in Layout (roundUp al $ foldl' (\end (_, s) -> snd $ place s end) 0 fs) al

place :: Shape -> Int -> (Int, Int)            -- the offset of a field placed after `end`, and its own end
place s end = let Layout sz al = shapeLayout s; o = roundUp al end in (o, o + sz)

fieldOffsets :: [(Text, Shape)] -> [Int]
fieldOffsets = snd . mapAccumL (\end (_, s) -> let (o, end') = place s end in (end', o)) 0

class ModelValue a where
  valueShape :: Proxy a -> Shape
  pokeValue :: BlockWriter -> Int -> a -> IO ()
  peekValue :: BlockReader -> Int -> IO a
  default valueShape :: (Generic a, GRecord (Rep a)) => Proxy a -> Shape
  valueShape _ = SRecord (gName @(Rep a)) (gFields @(Rep a))
  default pokeValue :: (Generic a, GRecord (Rep a)) => BlockWriter -> Int -> a -> IO ()
  pokeValue w off = gPoke w off . from
  default peekValue :: (Generic a, GRecord (Rep a)) => BlockReader -> Int -> IO a
  peekValue r off = to <$> gPeek r off

class GRecord f where                          -- a type of one constructor with selectors
  gName :: Text
  gFields :: [(Text, Shape)]
  gPoke :: BlockWriter -> Int -> f p -> IO ()
  gPeek :: BlockReader -> Int -> IO (f p)

instance (Datatype d, GFields f) => GRecord (D1 d (C1 c f)) where
  gName = T.pack $ datatypeName (undefined :: D1 d (C1 c f) ())
  gFields = gFieldList @f
  gPoke w off (M1 (M1 x)) = void $ gPokeFields w off x
  gPeek r off = M1 . M1 . fst <$> gPeekFields r off

class GFields f where                          -- the fields, each placed after the end of the previous one
  gFieldList :: [(Text, Shape)]
  gPokeFields :: BlockWriter -> Int -> f p -> IO Int
  gPeekFields :: BlockReader -> Int -> IO (f p, Int)

instance (GFields f, GFields g) => GFields (f :*: g) where
  gFieldList = gFieldList @f <> gFieldList @g
  gPokeFields w end (x :*: y) = gPokeFields w end x >>= \end' -> gPokeFields w end' y
  gPeekFields r end = do
    (x, end') <- gPeekFields r end
    (y, end'') <- gPeekFields r end'
    pure (x :*: y, end'')

instance (KnownSymbol name, ModelValue a) => GFields (S1 ('MetaSel ('Just name) su ss ds) (K1 i a)) where
  gFieldList = [(T.pack $ symbolVal (Proxy @name), valueShape (Proxy @a))]
  gPokeFields w end (M1 (K1 v)) = let (o, end') = place (valueShape (Proxy @a)) end in pokeValue w o v $> end'
  gPeekFields r end = let (o, end') = place (valueShape (Proxy @a)) end in (\v -> (M1 (K1 v), end')) <$> peekValue r o

instance ModelValue Int where
  valueShape _ = SInt
  pokeValue (BlockWriter p) off v = pokeByteOff p off (fromIntegral v :: Int64)
  peekValue (BlockReader p) off = fromIntegral <$> (peekByteOff p off :: IO Int64)

instance ModelValue Bool where
  valueShape _ = SBool
  pokeValue (BlockWriter p) off v = pokeByteOff p off (if v then 1 else 0 :: Word8)
  peekValue (BlockReader p) off = (/= (0 :: Word8)) <$> peekByteOff p off

encodeBlock :: forall a. ModelValue a => a -> IO ByteString
encodeBlock v = create n $ \p -> fillBytes p 0 n >> pokeValue (BlockWriter p) 0 v
  where
    n = roundUp 16 $ size $ shapeLayout $ valueShape (Proxy @a)

decodeBlock :: ModelValue a => Ptr Word8 -> IO a
decodeBlock p = peekValue (BlockReader p) 0
```

- A record is placed at an offset that is a multiple of its alignment, so the offset of each field from `place` equals
  its offset in `fieldOffsets`, used by the generator, and its `offsetof` in C (section 6).
- A sum type has no `D1 d (C1 c f)` representation, and a constructor without selectors has no `'Just name`:
  the compilation of either fails until its layout is designed.
- The memory of `create` is pinned and not zeroed, so the padding is zeroed with `fillBytes`:
  the store's comparison of equal blocks depends on it.
- Haskell `Int` is 32 bits on armeabi-v7a and is stored sign-extended in 64 bits.

### 4.4 Android and desktop

Revision in progress: on Android the wake moves to an eventfd of the store, watched on the main looper with
`MessageQueue.addOnFileDescriptorEventListener`, without a waiter thread; desktop keeps the waiter thread below.
Reads stay on direct ByteBuffers, with offsets taken from C.

`K/platform/CoreBindings.kt`: externals and the seams that tests replace, as `chatRecvMsgWait` is (:47):

```kotlin
@JvmName("chatModelSwap") external fun nativeChatModelSwap(): Int
@JvmName("chatModelFront") external fun nativeChatModelFront(): Int
@JvmName("chatModelChunkCount") external fun nativeChatModelChunkCount(version: Int): Int
@JvmName("chatModelChunkId") external fun nativeChatModelChunkId(version: Int, n: Int): Int
@JvmName("chatModelChunkBuffer") external fun nativeChatModelChunkBuffer(version: Int, n: Int): ByteBuffer?
@JvmName("chatModelNotified") external fun nativeChatModelNotified(): ByteBuffer?
@JvmName("chatModelWait") external fun nativeChatModelWait(seen: LongArray): Int
@JvmName("chatModelWaitCancel") external fun nativeChatModelWaitCancel()

var chatModelSwap: () -> Int = ::nativeChatModelSwap
var chatModelWait: (LongArray) -> Int = ::nativeChatModelWait
// one var for each of the other six
```

`cpp/android/simplex-api.c` and `cpp/desktop/simplex-api.c`, the same functions in both:

```c
extern int chat_model_swap(void);
extern int chat_model_front(void);
extern int chat_model_chunk_count(int version);
extern char *chat_model_chunk(int version, int n, int *size, int *id);
extern char *chat_model_notified(int *count);
extern int chat_model_wait(int64_t *seenWake, int64_t *seenCancel);
extern void chat_model_wait_cancel(void);

JNIEXPORT jint JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelSwap(JNIEnv *env, jclass clazz) {
    return chat_model_swap();
}

JNIEXPORT jint JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelChunkId(JNIEnv *env, jclass clazz, jint version, jint n) {
    int size = 0, id = 0;
    chat_model_chunk(version, n, &size, &id);
    return id;
}

JNIEXPORT jobject JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelChunkBuffer(JNIEnv *env, jclass clazz, jint version, jint n) {
    int size = 0, id = 0;
    char *p = chat_model_chunk(version, n, &size, &id);
    return p == NULL ? NULL : (*env)->NewDirectByteBuffer(env, p, size);
}

JNIEXPORT jobject JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelNotified(JNIEnv *env, jclass clazz) {
    int count = 0;
    char *p = chat_model_notified(&count);
    return count == 0 ? NULL : (*env)->NewDirectByteBuffer(env, p, (jlong) count * 16);
}

JNIEXPORT jint JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelWait(JNIEnv *env, jclass clazz, jlongArray seen) {
    jlong s[2];
    (*env)->GetLongArrayRegion(env, seen, 0, 2, s);
    int64_t wake = s[0], cancel = s[1];
    int r = chat_model_wait(&wake, &cancel);
    s[0] = wake;
    s[1] = cancel;
    (*env)->SetLongArrayRegion(env, seen, 0, 2, s);
    return r;
}
// chatModelFront, chatModelChunkCount and chatModelWaitCancel call their functions as chatModelSwap does
```

Both files include `<stdint.h>` today (`cpp/android/simplex-api.c:3`, `cpp/desktop/simplex-api.c:4`).

`K/model/ModelStore.kt`, new:

```kotlin
var startModelWaiter: () -> Unit = { ModelStore.startWaiter() }

object ModelStore {
  internal val roots = HashMap<Int, ModelRoot<*>>()
  private class Chunk(val id: Int, val buffer: ByteBuffer)
  private val chunks = arrayOf(ArrayList<Chunk?>(), ArrayList<Chunk?>())
  private var front = -1
  private val main = CoroutineScope(Dispatchers.Main)
  private val waiter = AtomicReference<AtomicBoolean?>(null)

  fun startWaiter() {
    val stop = AtomicBoolean(false)
    if (!waiter.compareAndSet(null, stop)) return
    Thread({
      val seen = LongArray(2)
      main.launch { if (!stop.get()) attach() }
      while (!stop.get()) if (chatModelWait(seen) == 1) main.launch { if (!stop.get()) swap() }
    }, "simplex-model-wake").apply { isDaemon = true; start() }
  }

  fun stopWaiter() {
    val stop = waiter.getAndSet(null) ?: return
    stop.set(true)
    chatModelWaitCancel()
  }

  private fun attach() {
    front = chatModelFront()
    refresh(front)
    Snapshot.withMutableSnapshot { roots.values.forEach { it.version.intValue++ } }
    swap()
  }

  fun swap() {
    assert(isMainThread())
    if (chatModelSwap() != 1) return
    front = chatModelFront()
    refresh(front)
    val keys = chatModelNotified()?.order(ByteOrder.nativeOrder()) ?: return
    Snapshot.withMutableSnapshot {
      for (i in 0 until keys.capacity() / 16) roots[keys.getInt(i * 16)]?.let { it.version.intValue++ }
    }
  }

  private fun refresh(v: Int) {
    val cs = chunks[v]
    val n = chatModelChunkCount(v)
    while (cs.size > n) cs.removeAt(cs.size - 1)
    for (i in 0 until n) {
      val id = chatModelChunkId(v, i)
      val chunk = if (id == 0) null else cs.getOrNull(i)?.takeIf { it.id == id }
        ?: chatModelChunkBuffer(v, i)?.order(ByteOrder.nativeOrder())?.let { Chunk(id, it) }
      if (i < cs.size) cs[i] = chunk else cs.add(chunk)
    }
  }

  fun block(type: Int, id: Long): ModelBlock? {
    val cs = chunks.getOrNull(front) ?: return null
    val dir = cs.getOrNull(0)?.buffer ?: return null
    if (type >= dir.getInt(0)) return null
    val t = 16 + type * 16
    val index = cs.getOrNull(dir.getInt(t))?.buffer ?: return null
    val base = dir.getInt(t + 4)
    val mask = dir.getInt(t + 8)
    var slot = ((id * -7046029254386353131L) ushr 32).toInt() and mask
    while (true) {
      val e = base + slot * 24
      if (index.getInt(e + 20) == 0) return null
      if (index.getLong(e) == id) {
        val b = cs.getOrNull(index.getInt(e + 8))?.buffer ?: return null
        return ModelBlock(b, index.getInt(e + 12), index.getInt(e + 16))
      }
      slot = (slot + 1) and mask
    }
  }
}
```

- `-7046029254386353131L` is `0x9E3779B97F4A7C15` as a signed `Long`, so the slot equals C's.
  Direct buffers are read big-endian by default; with `order(ByteOrder.nativeOrder())` they are read little-endian,
  as the core writes them on every target.
- The waiter waits without a timeout, and its wait is ended by `chat_model_wait_cancel`. The thread is not joined
  in `stopWaiter`, so the main thread does not wait.
- At a desktop UI reload (`reloadUi`, `DesktopApp.kt:113-123`), the waiter is stopped through `handOffForReload`,
  and a new one is started with the reloaded UI, possibly before the old thread returns from its wait.
  Each waiter has its own counts (`seen`), so the new one sees every wake. A swap posted by the old one after its stop
  is run on the main thread after `stopWaiter`, when its flag is set, so it is skipped, and the old UI takes
  no notification of the new one.

`K/platform/AppCommon.kt`: `expect fun isMainThread(): Boolean`; androidMain `Looper.getMainLooper().isCurrentThread`;
desktopMain `java.awt.EventQueue.isDispatchThread()`, the thread of desktop's `Dispatchers.Main`.
`assert` is checked in desktopTest only: Gradle enables Java assertions in tests, ART runs without them.

`K/model/SimpleXAPI.kt`:

```kotlin
  class StartChat(val mainApp: Boolean, val model: Boolean = false): CC()                     // :4120
    is StartChat -> "/_start main=${onOff(mainApp)}" + if (model) " model=on" else ""          // :4319

  suspend fun apiStartChat(ctrl: ChatCtrl? = null, model: Boolean = false): Boolean {          // :1152
    val r = sendCmd(null, CC.StartChat(mainApp = true, model = model), ctrl)
    ...
  }
```

`startChat(user)` (:734-773): `apiStartChat(model = true)` (:761). It is called at every main start of the Kotlin apps,
the start after a UI reload included (`Core.kt:170`).
The waiter runs while the event receiver runs: `startModelWaiter()` is called in `startReceiver()` (:856) after its
check of `chatCtrl`, and `ModelStore.stopWaiter()` in `stopReceiver()` (:909-916), which is reached from `setChatCtrl`,
`handOffForReload` (:576-587) and `DatabaseView.kt:606`; with no waiter running, no native function is called.
In `startChatWithTemporaryDatabase` (:807), `apiStartChat(ctrl)` is kept, without the model.

`K/views/chatlist/ChatListView.kt`, `SubscriptionStatusIndicator(click: (() -> Unit))` (:695-729), the same signature;
today's body is moved unchanged into the `else` branch:

```kotlin
@Composable
fun SubscriptionStatusIndicator(click: (() -> Unit)) {
  if (chatModel.currentRemoteHost.value == null) {
    val t = SubsTotalModel.value
    SimpleButtonFrame(click = click, disabled = chatModel.chatRunning.value != true) {
      SubscriptionStatusIndicatorView(subs = t?.subs ?: SMPServerSubs.newSMPServerSubs, hasSess = t?.hasSession == true)
    }
  } else {
    // :697-728 of today: the request every second to the controlled phone
  }
}
```

### 4.5 iOS

`I/SimpleXChat/SimpleX.h`, with `int`, `char *` and `void` results,
the forms for which `scripts/ci/ios-stub-libs.sh:18-24` writes stubs:

```c
extern int chat_model_swap(void);
extern char *chat_model_front_block(int type, long long id, int *size);
extern char *chat_model_notified(int *count);
extern void chat_model_wake_main_queue(void (*swap)(void *));
```

The stub of `chat_model_front_block` returns a 1-byte allocation, and `*size` is left at 0, so the block is read
as absent in `ModelRoot.value` (section 1.6); the stub of `chat_model_swap` returns 0.

`I/Shared/Model/ModelStore.swift`, new:

```swift
enum ModelStore {
    @MainActor static var roots: [Int: AnyModelRoot] = [:]

    static func registerWake() {
        chat_model_wake_main_queue { _ in MainActor.assumeIsolated { ModelStore.swap() } }
    }

    @MainActor static func swap() {
        assert(Thread.isMainThread)
        guard chat_model_swap() == 1 else { return }
        var count: Int32 = 0
        guard let keys = chat_model_notified(&count) else { return }
        let p = UnsafeRawPointer(keys)
        for i in 0..<Int(count) {
            roots[Int(p.load(fromByteOffset: i * 16, as: UInt32.self))]?.changed()
        }
    }

    static func block(_ type: Int, _ id: Int64) -> ModelBlock? {
        var size: Int32 = 0
        guard let p = chat_model_front_block(Int32(type), id, &size) else { return nil }
        return ModelBlock(base: UnsafeRawPointer(p), size: Int(size))
    }
}
```

On iOS the block is resolved in C, as a call from Swift into C has no JNI transition; the swap callback is run on
the main queue.

`I/Shared/Model/AppAPITypes.swift`:

```swift
    case startChat(mainApp: Bool, enableSndFiles: Bool, model: Bool)                            // :30
            case let .startChat(mainApp, enableSndFiles, model):                                // :234
                return "/_start main=\(onOff(mainApp)) snd_files=\(onOff(enableSndFiles))" + (model ? " model=on" : "")
```

`I/Shared/Model/SimpleXAPI.swift`, `apiStartChat(ctrl: chat_ctrl? = nil)` (:340-347), now
`apiStartChat(ctrl: chat_ctrl? = nil, model: Bool = false)`:

```swift
func apiStartChat(ctrl: chat_ctrl? = nil, model: Bool = false) throws -> Bool {
    if model { ModelStore.registerWake() }
    let r: ChatResponse0 = try chatSendCmdSync(.startChat(mainApp: true, enableSndFiles: true, model: model), ctrl: ctrl)
    ...
}
```

`model: true` is passed at both main starts, in `startChat` (:2470) and in Database settings
(`DatabaseView.swift:472`), so the swap callback is registered whichever start is made; after a launch with the chat
stopped (:2443-2453), the chat is started only in Database settings. In `startChatWithTemporaryDatabase` (:2504),
no model is requested. `getAgentSubsTotal()` (:2238-2244) is removed with its last caller.

`I/Shared/Views/ChatList/ChatListView.swift`, `SubsStatusIndicator` (:715-771): the task, `startTask`, `stopTask`
and the two `@State` values are removed:

```swift
struct SubsStatusIndicator: View {
    @ObservedObject private var model = SubsTotalModel.shared
    @State private var showServersSummary = false

    @AppStorage(DEFAULT_SHOW_SUBSCRIPTION_PERCENTAGE) private var showSubscriptionPercentage = false

    var body: some View {
        let t = model.value ?? SubsTotal(subs: SMPServerSubs.newSMPServerSubs, hasSession: false)
        Button {
            showServersSummary = true
        } label: {
            HStack(spacing: 4) {
                Text("Chats").foregroundStyle(Color.primary).fixedSize().font(.headline)
                SubscriptionStatusIndicatorView(subs: t.subs, hasSess: t.hasSession)
                if showSubscriptionPercentage {
                    SubscriptionStatusPercentageView(subs: t.subs, hasSess: t.hasSession)
                }
            }
        }
        .disabled(ChatModel.shared.chatRunning != true)
        .appSheet(isPresented: $showServersSummary) { ... }               // :742-745, unchanged
    }
}
```

`I/SimpleX.xcodeproj/project.pbxproj`: `ModelStore.swift` and `ModelTypes.swift` in the app target, and
`ModelReadersTests.swift` in SimpleX Unit Tests: a PBXBuildFile, a PBXFileReference, the group and the Sources phase.

### 4.6 Exported C functions per platform

| Function | Called by | Android `libsimplex.so` | iOS SimpleXChat | Linux, macOS | Windows `libsimplex.dll` |
|---|---|---|---|---|---|
| `int chat_model_swap(void)` | Kotlin, Swift | `chat_*` of the version script (flake.nix:157) | `_chat_*` (exported_symbols.txt); SimpleX.h | all global | libsimplex.dll.def |
| `int chat_model_front(void)` | Kotlin | as above | | all global | libsimplex.dll.def |
| `int chat_model_chunk_count(int version)` | Kotlin | as above | | all global | libsimplex.dll.def |
| `char *chat_model_chunk(int version, int n, int *size, int *id)` | Kotlin | as above | | all global | libsimplex.dll.def |
| `char *chat_model_notified(int *count)` | Kotlin, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `int chat_model_wait(int64_t *seenWake, int64_t *seenCancel)` | Kotlin | as above | | all global | libsimplex.dll.def |
| `void chat_model_wait_cancel(void)` | Kotlin | as above | | all global | libsimplex.dll.def |
| `char *chat_model_front_block(int type, long long id, int *size)` | Swift | | `_chat_*`; SimpleX.h | | |
| `void chat_model_wake_main_queue(void (*swap)(void *))` | Swift | | `_chat_*`; SimpleX.h; `__APPLE__` only | | |

- The aarch64 library takes the core's objects from archives, whose members are linked only when referenced,
  so the foreign exports of `Mobile.hs`, referenced by nothing, are listed with `-u` (flake.nix:425-461).
  The store needs no such entry: `startChatController` calls `runModelWriter`, so the member of `Simplex.Chat.Model`,
  which holds the store's object, is linked, and the version script makes `chat_*` global (flake.nix:157),
  which lld keeps under `--gc-sections` (flake.nix:421). The JNI files' note to add each new function to
  libsimplex.dll.def and flake.nix (`cpp/desktop/simplex-api.c:26-31`) is followed for the .def file.
- The checks of the desktop build scripts compare the foreign exports of `Mobile.hs` with libsimplex.dll.def and
  flake.nix (`build-lib-windows.sh:20-22`, `build-lib-mac.sh:23-25`, `build-lib-linux.sh:25-27`); the store's functions
  are C functions, outside these checks.

## 5. What stays on today's path

- While a desktop controls a phone, `chatModel.currentRemoteHost.value != null`, and the desktop's indicator sends
  `/get subs total` to the phone every second through `chat_send_remote_cmd_retry`, as today. The phone answers
  with the same `currentSubsTotal`, from its memory of users.
- `GetAgentSubsTotal` stays for that path and for bots; `GetAgentServersSummary` and the servers summary are unchanged.

## 6. Generator

Revision in progress: removed with the generator (section 1.5); its tests in section 7 go with it.

| | |
|---|---|
| Input | `[minBound .. maxBound :: RootType]` and `rootShape`; the records reachable from them, depth first, each once |
| Code | `tests/ModelGenerate.hs`: `cHeader`, `kotlinTypes`, `swiftTypes :: [RootType] -> Text` |
| Runs | the hspec test `/Core model/generated files/`, with `testGenerate` of `tests/APIDocs.hs:159-164` |
| Output | `M/chat_model_types.h`, `K/model/ModelTypes.kt`, `I/Shared/Model/ModelTypes.swift` |
| Check | a changed file fails the run in `checkGeneratedFiles` (`Test.hs:87`); CI's step "Check generated files" fails and uploads the patch, as for the Bot API docs |

Per shape, a field at offset `o` from `fieldOffsets` is read as:

| Shape | C | Kotlin | Swift |
|---|---|---|---|
| `SInt` | `_Alignas(8) int64_t` | `b.long(off + o).toInt()` | `Int(b.int64(off + o))` |
| `SBool` | `uint8_t` | `b.byte(off + o) != 0.toByte()` | `b.uint8(off + o) != 0` |
| `SRecord n` | `chat_model_n` | `readn(b, off + o)` | `readn(b, off + o)` |

The Haskell side is not generated text: `ModelValue` instances derive from GHC.Generics in the library (section 4.3),
as a committed generated module would stop the library compiling after a type change,
before the generator, in the test suite that depends on the library (simplex-chat.cabal:930), could run.

## 7. Tests

Revision in progress: the rows of the layout laws, the generated files and the readers' fixtures change with the
`Storable` instance and the Android wake.

| Checks | Test | Suite |
|---|---|---|
| update on a change | `testModelSubsTotal`: alice with `/_start main=on model=on` connects to bob; the `SubsTotal` read as the apps read it (swap, then the front's block, `decodeBlock`) becomes equal to the response to `/get subs total 1`, with `hasSession`; alice deletes bob: the front's active subscriptions decrease, without a command | core, `/Core model/` |
| update on a change | `testModelWritesOnChange`: after the totals settle, `chat_model_test_apply_count` stays the same for 2 s; a new contact: it grows | core |
| users counted | `testHiddenUserSubsTotal`: two users with contacts; the second hidden: `/get subs total` and the model exclude its subscriptions; it made active: both include them; unhidden, then deleted: the totals and `usersHidden` match `getUsers` after each command | core, `/SimpleX chat client/direct tests/multiple users/`, beside `testUserPrivacy` (`ChatTests/Direct.hs:164`) |
| users counted | `countedUserIds`: a hidden active user, a hidden other user, a visible user, no active user | core, unit |
| no database read | `testSubsTotalClosedStore`: after `chatCloseStore`, `/get subs total 1` returns the totals; on master it returns a database error, as it reads the users (Commands.hs:3863) | core, `/Mobile API Tests/` |
| controlled phone | `SubscriptionIndicatorTest`: with `currentRemoteHost` set, the indicator sends `/get subs total` to that host (recorded responses); without it, sends nothing and shows `SubsTotalModel.value` (seams) | Kotlin desktopTest |
| store and readers | `testStoreSchedules`, through the C functions with blocks of type 0 and ids above 0: a swap without changes returns 0 and keeps the front; write x, swap, write y, swap: both versions hold x and y (catch-up); delete id 1, insert id 2, swap: 1 absent, 2 read by its id, also when its block took 1's; `notified` unchanged by a later batch; a block over 32 KiB replaced: the same chunk number, another id; an equal PUT: `chat_model_swap` returns 0; 20 ids inserted and 10 deleted: every remaining id found (index growth and backward shift) | core, `/Core model/store/` |
| store and readers | `testStoreRefusedSwap`: write x; the test's first `chat_model_wait`, with counts of 0, returns 1 and records the store's counts; with `chat_model_test_lock_delay(50 000)`, a batch of an equal PUT on a thread; 10 ms later `chat_model_swap` returns -1; after the batch, the second `chat_model_wait` returns 1, not the 0 of a cancel that the test makes 1 s later, and `chat_model_swap` returns 1 with x. Without the wake of step 7 for earlier changes, the second wait returns 0 | core |
| store and readers | `testStoreConcurrent`: with `chat_model_test_lock_delay(1000)`, a writer thread applies 2 000 batches, each a block of `SubsTotal` with `ssActive = ssPending = n`, back to back; a bound thread, as the main thread, swaps on each return of `chat_model_wait`: every front read has `ssActive == ssPending`, never lower than the previous front's; the last front has the last `n`; at least 500 swaps succeed. Without the swap request, a batch follows the previous one within microseconds and holds the lock for 1 ms, so most swaps are refused | core |
| store and readers | `testOneWriter`: a second `chat_model_open` returns -1; `/_start model=on` on a second controller leaves its writer ended and `modelWriterAsync` empty; after `/_stop` of the first, a restart of the second starts its writer | core |
| store and readers | `testWriterError`: a chat started with `model=on`; the test calls `chat_model_close`, then connects a contact: the writer's batch returns -2, the writer ends and `modelWriterAsync` becomes empty; after `/_stop` and `/_start main=on model=on`, the model's totals equal `/get subs total 1` | core |
| store and readers | layout laws, QuickCheck with `genericArbitrary`: `decodeBlock` after `encodeBlock` is the identity on `SubsTotal`; equal values give equal bytes; the padding bytes are zero; `fieldOffsets` agree with the generated C assertions, which `chat_model.c` compiles on every target | core, `/Core model/layout/` |
| store and readers | `/Core model/generated files/`: the three files equal the committed ones | core |
| store and readers | `/Core model/app fixtures/`: `tests/fixtures/api/model/subs-total.json`, an object with `values`, an array of `{"json": ..., "block": base64}` for `SubsTotal {SMPServerSubs 3 1, True}` and `SubsTotal {SMPServerSubs 0 0, False}`, the JSON built in the test as `J.object ["subs" .= subs, "hasSession" .= hasSession]`, written with `writeApiFixture` (`ChatTests/Utils.hs:1033`); the pattern is added to the recording tests of the CI guide (scripts/ci/README.md, core) | core recording |
| store and readers | `ModelReadersTest`: `readSubsTotal` of each fixture block equals the fixture's JSON decoded as `SubsTotal` | Kotlin desktopTest |
| store and readers | `ModelReadersTests`: the same with `JSONDecoder` | iOS SimpleX Unit Tests |
| store and readers | `ModelStoreTest`: with the seams returning fixture chunks and keys: a swap raises the version of `SubsTotalModel` only when its key is notified; `value` is decoded once per version; a block shorter than 24 bytes reads as absent; `swap()` off the main thread fails its assertion; `block` finds the entry after a probe past a used slot; a wake returned to a waiter after `stopWaiter` calls no `chatModelSwap` | Kotlin desktopTest |
| store and readers | `testModelSubsTotal` in SnapshotTests: after `waitUntilChatActive`, `SubsTotalModel.shared.value` is set within 10 s | iOS, the macOS job with the core |
| store and readers | `scripts/ci/desktop-linux/jni-test.java`: with a user created and `/_start main=on model=on`, `chatModelWait` with its counts, `chatModelSwap` and `chatModelChunkBuffer` under `-Xcheck:jni`, and the `SubsTotal` block read from the buffer | desktop-linux |

Shared changes of the tests:

```haskell
-- tests/ChatTests/Utils.hs
modelStoreLock :: MVar ()
modelStoreLock = unsafePerformIO $ newMVar ()
{-# NOINLINE modelStoreLock #-}

withModelStore :: IO a -> IO a
withModelStore test = withMVar modelStoreLock $ \_ -> drain >> test
  where
    drain = c_chat_model_swap >>= \r -> unless (r == 0) drain
```

- Every test that opens the store or starts a chat with `model=on` runs in `withModelStore`: the suite runs in
  parallel (`Test.hs:87`) and the store is one per process. The drain swaps until no change is left, so a test starts
  with an empty `changed`; tests delete the entities they add, other than id 0, and stop their chats inside the lock.
- `testStartChatFixture` (`ChatTests/Direct.hs:1784-1787`) records `/_start main=on snd_files=on model=on` and
  `/_start main=on model=on` in place of today's two start commands, inside `withModelStore`.
- `DatabaseBackupsTest.kt:51` and :54, and `DatabaseBackupsTests.swift:81` and :84, expect the new start texts.
  `UiReloadTest.kt:392` answers `CC.StartChat(mainApp = true, model = true).cmdString` in place of
  `CC.StartChat(mainApp = true).cmdString`; otherwise the new text is answered with `CMD_OK` (:403),
  and `apiStartChat` throws.
- `recorded` of `RecordedApiTest` (`NameAlertsTest.kt:109`), which `DatabaseBackupsTest` uses, and the set-up of
  `UiReloadTest` (:131), whose receivers run, set `startModelWaiter` to a function that does nothing and restore it
  at tear-down, as the test JVM does not load the core library (TESTS.md, "Kotlin apps").
- `testSubsTotalClosedStore` fails on master. The command part of `testHiddenUserSubsTotal` passes on master,
  whose rule is kept; the model's tests are committed with the interfaces they call.

## 8. A later part: nested data

Revision in progress: text and lists become offset and length fields of the struct, written by the same `Storable` code.

Not built here. The design above leaves these rules open, and the block format already places a record at
offset 0 with room after it:

| Haskell | C, in the record | Variable data | Align |
|---|---|---|---|
| `Int64` | `_Alignas(8) int64_t` | | 8 |
| `Text`, server addresses by `strEncode` | `struct {uint32_t off; uint32_t len;}` | UTF-8 at block offset `off`, no terminator | 4 |
| `UTCTime` | `struct {_Alignas(8) int64_t sec; uint32_t nsec; uint32_t pad;}` | | 8 |
| `Maybe a` | `uint8_t present`, then `a` at its alignment, zero when absent | | `align a` |
| `[a]` | `struct {uint32_t off; uint32_t count;}` | `count` elements of `a` at block offset `off` | 4 |
| a record | struct, fields in order | | the largest field's |

Variable data is appended after the root record, depth first in field order, each part at its alignment,
padding zero; offsets are relative to the block, so the copy between versions stays a byte copy.
`BlockWriter` gains the cursor of the appended data; `Shape` gains `SInt64`, `SText`, `STime`, `SMaybe` and `SList`.
A part whose entities belong to a database makes `chat_model_open` clear the store when the database differs.

## 9. Order of work and its proof in CI

```mermaid
flowchart LR
  Q["simplexmq:<br>STM getAgentSubsTotal"] --> C1
  C1["1 users in memory,<br>the command from memory"] --> C2["2 store in C"]
  C2 --> C3["3 layout, generator,<br>fixtures"]
  C3 --> C4["4 writer, model=on,<br>Windows exports"]
  C4 --> P{"every core built<br>with the store"}
  P -->|"yes"| C5["5 apps, app tests"]
  P -->|"no"| D["stop: a decision<br>on the placement"]
  C5 --> C6["6 app workflows"]
```

1. simplexmq: `getAgentSubsTotal` in STM, `Eq` and `Generic` of `SMPServerSubs`; a pull request of its own.
2. simplex-chat, the draft https://github.com/simplex-chat/simplex-chat/pull/8702, titled `DO NOT MERGE` while
   cabal.project references the simplexmq fork; commits, each pushed first to a working branch of the fork:
   1. the simplexmq pin; `usersHidden` and its three writers; `GetAgentSubsTotal` from memory;
      `testHiddenUserSubsTotal`, `countedUserIds`, `testSubsTotalClosedStore`;
   2. `chat_model.h`, `chat_model.c` with `addForeignFilePath`, the writer's FFI; the store tests;
   3. `Simplex.Chat.Model.Layout`, `ModelGenerate`, the generated files and the fixture from CI's patch;
      the layout laws;
   4. the writer, `model=on`, the Bot API docs; `testModelSubsTotal`, `testModelWritesOnChange`, `testOneWriter`,
      `testWriterError`, the start fixture; the seven names of section 4.6 in libsimplex.dll.def.
      From this commit the store is referenced by the writer, so it is linked into every core; before the apps' code,
      every core is built from this commit on the fork's working branch:

      | Core | Run | Proof |
      |---|---|---|
      | Linux x86_64, with the tests | a dispatch of build.yml with the patterns of `ci-tests` | the store and model tests link and pass |
      | Android arm64-v8a, armeabi-v7a | internal-release.yml dispatched on the branch: `android-core-arm64`, `android-core-armv7a` | `llvm-nm -D` of each uploaded libsimplex.so lists the seven functions |
      | Windows x86_64 | the same run: `desktop-windows`, with build-lib-windows.sh | the DLL links: ld refuses a name of libsimplex.dll.def without a definition |
      | macOS aarch64, x86_64 | the same run: `desktop-macos`, with build-lib-mac.sh | `nm -gU` of each libsimplex.dylib lists them |
      | Linux desktop | the same run: `desktop-linux` | `nm -D` of its libsimplex.so lists them |
      | iOS device, Nix `aarch64-darwin-ios:lib:simplex-chat` | the same run: `ios-build`; and the macOS job of the build.yml dispatch, as simplex-chat.cabal changed (ios-core) | `nm` of the core archive lists `_chat_model_swap`; `checkCpu` passes, which disassembles every object of the archives (flake.nix:102-104, 117) |

      In a fork the internal release runs up to the signing steps (scripts/ci/README.md, "Internal releases"),
      and each job builds its core, as no approved release has the hash of these sources.
      The Nix Windows library (`flake.nix:217-291`) is built by the zw3rk Hydra after the merge, as a job of
      `hydraJobs` (:593); its options `-shared -o libsimplex.dll libsimplex.dll.def` (:242-252) are those of
      build-lib-windows.sh:54, whose build the internal release runs.
   5. Kotlin, iOS, JNI and SimpleX.h; the app tests and jni-test.java, in which the functions are called through
      the JNI library; the iOS app, linked with the static core, cannot be linked without them;
   6. one run each of android-emu with `armv7a`, desktop-linux and ios-sim, with the apps uploaded.

   `ci-tests`: `/Core model/`, `/SimpleX chat client/direct tests/multiple users/`, `/Mobile API Tests/`,
   `/start chat recorded for the apps/`, `/Bot API docs/`.
