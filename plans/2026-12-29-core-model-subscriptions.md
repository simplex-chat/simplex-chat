# Subscription indicator from the core's model: implementation plan

The subscription indicator is refreshed by each app asking the core every second; each answer reads all users
from the database and passes through JSON. With this change, the core keeps the totals in shared C memory,
updated when the agent's subscriptions change, and the apps read them on their main threads; users see the same
counts, updated as subscriptions change.

The servers summary is a later part; section 8 states the layout rules for nested data that this design keeps open.
The indicator needs no action of the apps and no events: its writer reads the agent's state in STM.
While a desktop controls a phone, the desktop's writer reads the phone's state through the data API of section 10.

Paths: `K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, `I` is `apps/ios/`,
`M` is `src/Simplex/Chat/Model/`. Line numbers are of simplex-chat `e34dc95a4b` and simplexmq `3c607d362b`.
Comments in the code below are for the reader of this plan; the committed code has none.

```mermaid
flowchart LR
  subgraph core["Core, Haskell threads"]
    agent["Agent: currentSubs, smpClients (TVars)"]
    users["usersHidden (TVar), currentUser (TVar)"]
    writer["Model writer of the totals: one thread, started by startModel"]
  end
  subgraph c["Store, C memory of the core"]
    cell["the totals' cell: state W R C O, its value written in place"]
  end
  subgraph app["App, main thread"]
    pass["a pass per frame: observed cells with C set"]
    root["SubsTotalModel: the decoded value"]
    view["Indicator view, as today"]
  end
  agent --> writer
  users --> writer
  writer -->|"chat_model_put_subs_total: W, write, C; wake if O"| cell
  cell -->|"R, decode, then R and C cleared"| pass
  pass --> root
  root --> view
```

## 1. Types

### 1.1 simplexmq, `src/Simplex/Messaging/Agent/Client.hs`

```haskell
data SMPServerSubs = SMPServerSubs
  { ssActive :: Int,
    ssPending :: Int
  }
  deriving (Eq, Show)                   -- :2674-2678; Eq is new

getAgentSubsTotal :: AgentClient -> [UserId] -> STM (SMPServerSubs, Bool)   -- :2687; was IO
```

### 1.2 Core, Haskell

```haskell
-- src/Simplex/Chat/Controller.hs, ChatController (:312-362), two new fields after contactMergeEnabled
    usersHidden :: TVar (Map UserId Bool),          -- agent user id -> viewPwdHash is set, for every user
    modelWriters :: TVar (Maybe ModelWriters)       -- set by startModel when it opened the store

newtype ModelWriters = ModelWriters [Async ()]      -- one async per writer

-- ChatCommand (:393), one new field
  | StartChat {mainApp :: Bool, enableSndFiles :: Bool, serviceRequests :: Bool, model :: Bool}
```

The struct of each entity is defined once, in `chat_model.h` (section 1.3), and only C writes it: a put function per
entity fills the struct and applies it. Haskell calls the function through `capi`: each import is compiled as a C call
under the header's prototype, so a name or a count of parameters that differs from the header fails the build:

```haskell
-- src/Simplex/Chat/Model/Types.hs, new module Simplex.Chat.Model.Types
data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

data RootType = RTSubsTotal            -- the entities of the model, each with id 0
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = \case
  RTSubsTotal -> typeSubsTotal

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_SUBS_TOTAL" typeSubsTotal :: Word32

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_COUNT" rootTypeCount :: Word32
```

- `simplex-chat.cabal` gains `include-dirs: src/Simplex/Chat/Model`, used by the `capi` stubs and by the store's
  compilation.
- Each root is reached through an explicit case of `RootType`: its type id here, its put function in the writer
  (section 3).

### 1.3 C, `M/chat_model.h`

```c
#ifndef CHAT_MODEL_H
#define CHAT_MODEL_H

#include <stddef.h>
#include <stdint.h>

#define CHAT_MODEL_CHUNK_SIZE 65536u
#define CHAT_MODEL_PUT 1u
#define CHAT_MODEL_DELETE 2u

#define CHAT_MODEL_TYPE_SUBS_TOTAL 0u
#define CHAT_MODEL_TYPE_COUNT 1u

#define CHAT_MODEL_W 1u                // a cell's state bits: written by its writer
#define CHAT_MODEL_R 2u                // read by the main thread, or its read deferred to the next frame
#define CHAT_MODEL_C 4u                // changed since the last read
#define CHAT_MODEL_O 8u                // observed by a view

typedef struct {
  int64_t active;
  int64_t pending;
} chat_model_server_subs;

typedef struct {                       // the subscription indicator, entity id 0
  chat_model_server_subs subs;
  uint8_t has_session;                 // 0 or 1
} chat_model_subs_total;

typedef struct {                       // one write of a batch, built by the writer
  uint32_t type;
  uint32_t op;                         // CHAT_MODEL_PUT or CHAT_MODEL_DELETE
  int64_t id;
  uint32_t off;                        // PUT: offset of the value in the batch's buffer
  uint32_t size;                       // PUT: size of the value
} chat_model_write;

typedef struct {                       // an open read, valid until chat_model_pass_end
  uint32_t type;
  uint32_t chunk;                      // the value's chunk, numbered in its type's arena
  uint32_t off;                        // the value's offset in the chunk, a multiple of 16
  uint32_t size;                       // 0 when the value is absent
  int64_t zone;                        // the cell's zone: 0 for the local profiles, else the controlled phone's host id
} chat_model_read;

_Static_assert(sizeof(chat_model_write) == 24 && offsetof(chat_model_write, off) == 16, "chat_model_write");
_Static_assert(sizeof(chat_model_read) == 24 && offsetof(chat_model_read, size) == 12 && offsetof(chat_model_read, zone) == 16,
  "chat_model_read");
_Static_assert(sizeof(chat_model_subs_total) == 24 && offsetof(chat_model_subs_total, subs.pending) == 8
  && offsetof(chat_model_subs_total, has_session) == 16, "chat_model_subs_total");

// the core's writer threads: open by startModel, close by stopModel; a type's cells written by its one writer
int chat_model_open(uint32_t typeCount);
void chat_model_close(void);
int chat_model_apply(const chat_model_write *writes, uint32_t count, const uint8_t *blocks, int64_t zone);
int chat_model_put_subs_total(int64_t id, int64_t active, int64_t pending, int has_session, int64_t zone);

// the apps' main thread
int chat_model_observe(uint32_t type, int64_t id, const chat_model_read **reads, int *count);
int chat_model_unobserve(uint32_t type, int64_t id);
int chat_model_pass_begin(const chat_model_read **reads, int *count);
void chat_model_pass_end(int decoded);
void chat_model_set_rendering(int rendering);
char *chat_model_chunk(uint32_t type, uint32_t chunk, int *size);

// the wake of the main thread
int chat_model_wait(int64_t *seenWake, int64_t *seenCancel);   // the desktop waiter threads, each with its own counts
void chat_model_wait_cancel(void);

#ifdef __linux__
int chat_model_event_fd(void);         // an eventfd, written at each wake; created at the first call; used by Android
#endif

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*wake)(void *));
#endif

// the core's tests, through FFI; outside chat_*, so that no export list of the apps' libraries names them
int simplex_model_test_state(uint32_t type, int64_t id);
int simplex_model_test_write_begin(uint32_t type, int64_t id);
int simplex_model_test_write_end(uint32_t type, int64_t id);
void simplex_model_test_write_delay(uint32_t us);
uint64_t simplex_model_test_apply_count(void);
void simplex_model_test_reset(void);

#endif
```

- A cell is one entity: its type and its id. This part has one cell per type, the root, id 0; other ids return -1.
  Entities of other ids, with an index from id to cell, come with the first part of the model that has them.
- A cell keeps the zone of its last write: each batch and each put carries the zone of the writer's transaction,
  0 for the local profiles, else the remote host id of the controlled phone (section 10). A write is a change when
  its value or its zone differs from the cell's, and each read carries its cell's zone.
- `chat_model_apply` returns the count of writes done, in their order: `count` when every write is done, and less
  when it stops at a cell being read, whose write and the writes after it are not made. -1 is returned for an invalid
  batch, before any write: an unknown type, an id other than 0, an unknown operation, a PUT of 0 bytes or of more than
  32 KiB; -2 for a closed store; -3 when a value finds no block, as its type's 256 chunks are used or an allocation
  fails, with the writes before it done. `chat_model_put_subs_total` returns 1 when its write is done and 0 when its
  cell is being read.
- `chat_model_observe` raises the cell's count of observing views, sets O at the count's step from 0 to 1, and reads
  the cell at once, whatever C is: it returns 0, with the read in `reads`, or 1 when the cell is being written and its
  read waits for the next pass; -1 for an unknown cell. `chat_model_unobserve` lowers the count and clears O at its
  step from 1 to 0; at a count of 0 it returns -1.
- The store is created by the first `chat_model_observe` or `chat_model_open`; an observe before the first open
  creates it with `CHAT_MODEL_TYPE_COUNT` types, so a view observes before the chat starts.
- `chat_model_pass_begin` returns 1 when a read waits for the next pass, and 0 otherwise.
  `chat_model_pass_end(decoded)` ends the reads of the pass or of the observe: the first `decoded` with R and C
  cleared, the others with R cleared and C kept, and the next pass begins at the first of these.
- `chat_model_set_rendering(0)` ends every read waiting for a pass, without decoding: R cleared, C kept; until
  `chat_model_set_rendering(1)`, a read that finds W set ends at once in the same way instead of waiting, as a frame
  callback queued before the stop can still run a pass. The apps call it when they stop and resume rendering.
- `chat_model_chunk` returns a chunk's base and size, or NULL; a chunk never moves while the process runs.
- The test functions run operations 1 and 2 of section 2.1 alone and read a cell's state byte, so that a test can
  stop a write between them; `simplex_model_test_write_delay` makes each PUT of `chat_model_apply` sleep that long
  between the two halves of its value, holding W;
  `simplex_model_test_apply_count` sums the writes reached by `chat_model_apply`, counted by each type's writer.

### 1.4 C, inside `M/chat_model.c`

```c
#define CLASS_COUNT 12                 // blocks of 16 B << k, k < 12: 16 B to 32 KiB
#define MAX_CHUNKS 256                 // chunks per type, 16 MiB
#define NO_CHUNK UINT32_MAX

typedef struct { uint32_t chunk; uint32_t off; } loc;

typedef struct {                       // a cell; state by atomics, the rest by its writer under W, by the main thread under R
  uint8_t state;                       // W, R, C, O
  uint32_t gen;                        // raised on delete
  loc value;                           // NO_CHUNK when absent
  uint32_t size;
  int64_t zone;                        // the zone of the last write
} cell;

typedef struct {                       // a type: its cells and its arena, written only by the type's one writer
  cell root;
  uint8_t *chunks[MAX_CHUNKS];         // a fixed table: the main thread reads a base without a lock
  uint32_t nchunks;                    // its writer's; the main thread loads it, acquire
  loc free[CLASS_COUNT];               // free lists; the link is in the freed block's first 8 bytes
  uint32_t bumpChunk, bumpOff;
  uint64_t writes;                     // its writer's, a relaxed store; tests only
} part;

static struct {
  lock_t openLock;                     // creation, open and close
  bool writerOpen;                     // under openLock; LOAD by writes
  uint32_t typeCount;                  // 0 until the store is created; LOAD and STORE
  part *parts;                         // one per type
  uint32_t *observers;                 // the main thread's own: per type, the count of observing views
  uint8_t *deferred;                   // the main thread's own: per type, a read waiting for the next pass
  chat_model_read *reads; uint32_t nreads;    // the main thread's own: the open reads
  uint32_t scanFrom;                   // the main thread's own: where the next pass begins
  bool renderingStopped;               // the main thread's own: set by chat_model_set_rendering(0)
  bool wakePending;                    // writers: seq_cst load, then EXCHANGE; the pass: STORE, then a seq_cst fence
  lock_t wakeLock;
  cond_t wakeCond;
  int64_t wakeSeq, cancelSeq;          // under wakeLock
  void (*mainQueueWake)(void *);       // under wakeLock; set by the iOS app
  int eventFd;                         // LOAD and STORE, created under wakeLock; Linux, -1 until chat_model_event_fd
  uint32_t testWriteDelayUs;           // LOAD and STORE; tests only
} store = {.openLock = LOCK_INIT, .wakeLock = LOCK_INIT, .wakeCond = COND_INIT, .eventFd = -1};
```

- The store is created under `openLock` and stays for the life of the process, so that the main thread reads before
  the first start and after a stop of the chat.
- A type's arena, free lists and cells are written by the type's one writer: here the totals' writer, the only writer
  of its type. A type's arena holds at most 256 chunks; past them a value fails its batch with -3, which ends its
  writer (section 3). A type of one cell uses one chunk: its value takes a new block only at a new size class, and
  a freed block is reused by its class, so its blocks take at most 65,520 bytes, one of each class; the cap is reached
  only by the types of many cells of later parts.
- What every writer touches is `wakePending`, once per write of an observed cell, and `writerOpen`, loaded once per
  batch.
- The atomics are GCC and Clang builtins, as before (`build-lib-windows.sh:50-52`).

### 1.5 Readers of the struct

Swift reads the struct through the C header (section 4.5). Kotlin reads it at constants; the constants of the
directory, tables and index entries go, as the apps no longer read an index:

```kotlin
// K/model/ModelLayout.kt
object ModelLayout {
  const val TYPE_SUBS_TOTAL = 0          // CHAT_MODEL_TYPE_SUBS_TOTAL
  const val SUBS_TOTAL_SIZE = 24         // sizeof(chat_model_subs_total)
  const val SUBS_ACTIVE = 0              // offsetof(chat_model_subs_total, subs.active)
  const val SUBS_PENDING = 8
  const val HAS_SESSION = 16
}
```

`SubsTotalModel.decode` is unchanged. The values Kotlin uses stay asserted in `chat_model.h`, and the readers'
fixture test checks them against the bytes that C writes (section 7).

### 1.6 The apps' runtime, handwritten

A root holds its decoded value. The value is decoded while its cell's R is set, as the writer writes in place once R
is clear. A view observes its root for as long as the platform keeps it: Compose's `DisposableEffect` and its
`onDispose`, and in Swift an observation object that observes in `init` and stops in `deinit`, as SwiftUI does not
pair `onAppear` and `onDisappear`.

```kotlin
// K/model/ModelStore.kt
abstract class ModelRoot<T : Any>(val type: Int, private val recordSize: Int) {
  private val state = mutableStateOf<T?>(null)
  private val zone = mutableStateOf(0L)
  val value: T? get() = if (zone.value == (ChatModel.remoteHostId() ?: 0L)) state.value else null   // absent in another zone
  init { ModelStore.roots[type] = this }

  abstract fun decode(b: ModelBlock): T

  @Composable
  fun observe(): T? {                    // the indicator view calls it, in place of today's polling
    DisposableEffect(Unit) {
      ModelStore.observe(type)
      onDispose { ModelStore.unobserve(type) }
    }
    return value
  }

  internal fun update(b: ModelBlock?, cellZone: Long) {
    state.value = if (b != null && b.size >= recordSize) decode(b) else null
    zone.value = cellZone
  }
}

object ModelStore {
  const val PASS_BUDGET_NS = 4_000_000L
  internal val roots = HashMap<Int, ModelRoot<*>>()
  private val chunks = ArrayList<ArrayList<ByteBuffer>>()      // by type, then chunk number

  fun observe(type: Int) {               // main thread
    if (read(chatModelObserve(type, 0, known()))) requestModelPass()
  }

  fun pass(): Boolean = read(chatModelPassBegin(known()))     // main thread, at most once per frame

  // unobserve and setRendering call their C functions

  private fun read(r: Array<Any?>): Boolean {
    ...                                  // new chunk buffers appended by type
    var decoded = 0
    try {
      while (decoded < count && (decoded == 0 || System.nanoTime() - start < PASS_BUDGET_NS)) {
        roots[type]?.update(if (size > 0) ModelBlock(chunks[type][chunk], off, size) else null, zone)
        decoded++
      }
    } finally {
      chatModelPassEnd(decoded)
    }
    return head[0] == 1L || decoded < count
  }
}
```

```swift
// I/Shared/Model/ModelStore.swift; main-thread use asserted at run time, as before
final class ModelObservation: ObservableObject {     // a view's @StateObject
    init(_ root: AnyModelRoot) { ... DispatchQueue.main.async { ModelStore.observe(type) } }
    deinit { DispatchQueue.main.async { ModelStore.unobserve(type) } }
}

enum ModelStore {
    static func pass() -> Bool {                      // in the display link's callback
        var reads: UnsafePointer<chat_model_read>?
        var count: Int32 = 0
        return read(chat_model_pass_begin(&reads, &count), reads, Int(count))
    }
    // read: each read's pointer is chat_model_chunk(type, chunk) + off; decoded within passBudgetNs,
    // then chat_model_pass_end(decoded) in a defer; both C calls through the seams modelChunk and modelPassEnd;
    // a root reads a cell of a zone other than 0 as absent, as the iOS app controls no phone
}
```

A pass runs at most once per frame, requested on a wake, after an observe whose read waits, or after a pass that
returned 1:

| Platform | Wake | Frame | Rendering stops; resumes |
|---|---|---|---|
| Android | the eventfd on the main looper: the listener reads its 8 bytes, then requests a pass | `Choreographer.postFrameCallback`, posted once until it runs; the pass in the callback | `MainActivity.onStop`; `onStart` |
| desktop | the waiter thread, as now, sends to a conflated channel | `ModelPasses()` in the window: a `LaunchedEffect` receives from the channel and runs the pass in `withFrameNanos`, again while it returns true | the window hidden or minimized; shown, from a `snapshotFlow` |
| iOS | `dispatch_async_f` to the main queue, as now | a `CADisplayLink`, resumed on a request and paused after a pass that returned false | `scenePhase` becoming `.background`; any other phase |

`PASS_BUDGET_NS` and `passBudgetNs` are 4 ms; the first read of a pass is always decoded. Swift's observation object
observes on the main queue after its `init`, as a `@StateObject` is made during a view update, in which a root's
change must not be published; its `deinit` stops on the main queue after that observe.
The JNI functions, in both JNI files:

| Kotlin | C |
|---|---|
| `chatModelObserve(type: Int, id: Long, known: IntArray): Array<Any?>` | `chat_model_observe` |
| `chatModelUnobserve(type: Int, id: Long): Int` | `chat_model_unobserve` |
| `chatModelPassBegin(known: IntArray): Array<Any?>` | `chat_model_pass_begin` |
| `chatModelPassEnd(decoded: Int)` | `chat_model_pass_end` |
| `chatModelSetRendering(rendering: Boolean)` | `chat_model_set_rendering` |

The array of `chatModelObserve` and `chatModelPassBegin`: element 0 a `LongArray` of the return value, the count of
reads, each type's count of chunks for the types of `known`, then type, chunk, offset, size and zone of each read;
then a direct `ByteBuffer` for each chunk numbered at or above `known[type]`, by type, then chunk number.
Kotlin passes the count of chunks it holds per type, so that the JNI functions keep no state across a desktop UI
reload.
`chatModelSwap` goes.

## 2. The store and its cells

One store per process, created by the first `chat_model_observe` or `chat_model_open`. Each type has its cells and
its arena of 64 KiB chunks; a value is written in place, once, and read in place.

### 2.1 The cell

```mermaid
stateDiagram-v2
  [*] --> Free
  Free --> Writing: 1 write begins, W 0 to 1 while R is 0
  Writing --> Free: 2 write ends, W cleared, C set, wake if O
  Free --> Reading: 3 read begins, R set, W was 0
  Reading --> Free: 4 read ends, R and C cleared
  Writing --> ReadDeferred: 3 read begins, R set, W was 1
  ReadDeferred --> Reading: 2 write ends, W cleared, C set
  ReadDeferred --> Writing: stop rendering clears R
  Reading --> Free: stop rendering, or a pass after stop observing, clears R and keeps C
  Writing --> Writing: 3 while rendering is stopped clears R at once and keeps C
  Reading --> Reading: 3 again, the deferred read decodes; 1 fails, the batch stops
  ReadDeferred --> ReadDeferred: 3 again, skipped one more frame
```

| State | W | R |
|---|---|---|
| Free | 0 | 0 |
| Writing | 1 | 0 |
| Reading: decoding, or a deferred read whose write ended | 0 | 1 |
| Read deferred: the frame keeps the previous value; no new write can begin | 1 | 1 |

| Operation, one atomic step | Free | Writing | Reading | Read deferred |
|---|---|---|---|---|
| 1 write begins: CAS W 0 to 1, only while R is 0 | Writing; the value written in place, or into a new block when its size class changes, the old block freed at once | cannot happen: one writer per cell | fails: the batch stops, and the writer retries from this cell after a pause of 1 ms, doubled at each refusal up to 16 ms | cannot happen |
| 2 write ends: clear W and set C, returning O | cannot happen | Free; wake if O was set | cannot happen | Reading; read at the next pass |
| 3 read begins: set R, returning W | Reading; decode | Read deferred; the cell goes on the deferred list; while rendering is stopped, R cleared at once and C kept, no read | Reading; decode: the deferred read | Read deferred, one more frame |
| 4 read ends: clear R and C | cannot happen | cannot happen | Free | cannot happen |
| observe: set O at the count's step from 0 to 1, then 3, whatever C is | | | | |
| stop observing: clear O at the count's step from 1 to 0; a deferred read is ended at the next pass with W clear, without decoding: R cleared, C kept | | | | |
| stop rendering: every deferred read ended without decoding: R cleared, C kept; no read waits until rendering resumes | | | | |
| delete: a write that sets the value absent and raises `gen` | | | | |

Every step is an atomic read-modify-write with acquire and release order, so the bytes of a value written under W
are seen by the read that follows, and the bytes read under R are read before the next write begins. Operation 2 is a
seq_cst CAS loop, as it clears one bit and sets another in one step, and its order with the writer's load of
`wakePending` keeps the wake (section 2.4).

### 2.2 Writer: `chat_model_apply(writes, count, blocks, zone)`, a safe call that never waits

1. Validate every write (section 1.3); -1 or -2 before any write.
2. For each write, in its order:
   - a write in the cell's zone that leaves its value as it is, a PUT of equal bytes or a DELETE of an absent value,
     is dropped; a write in another zone is done, and the cell takes its zone;
   - a PUT whose size class differs from the value's takes a new block of the type's arena; without one, the batch
     stops with -3;
   - 1; when it fails, the new block is freed, and the batch stops at this cell;
   - the value written in place or into its new block, the old block freed at once; a DELETE sets the value absent
     and raises `gen`;
   - 2; its O noted.
3. If any write's 2 returned O: wake (section 2.4). Return the count of writes done: `count`, or the position of the
   cell where the batch stopped.

`chat_model_put_subs_total` builds one PUT of the zeroed and filled struct and calls `chat_model_apply`. No Haskell
code runs while W is held: the safe call is all C, and it returns without waiting for a read. The writer retries
the rest of its batch from the cell where it stopped after a pause of 1 ms, doubled at each refusal up to 16 ms, about
one frame, and never after its own update interval; the pause is in Haskell, so that a cancel interrupts it
(section 3).

### 2.3 Main thread

`chat_model_observe(type, id, &reads, &count)`, when a view starts observing: the store created if it is not; count
+ 1; at the step from 0 to 1, set O; then 3. W clear: the read opens, decoded by the app at once and ended by
`chat_model_pass_end`. W set: the cell goes on the deferred list, and 1 is returned, so the app requests a pass.

`chat_model_unobserve(type, id)`, when a view stops observing: count - 1; at 0, clear O. A deferred read of the cell
stays on the list until the next pass with W clear, which ends it without decoding: R cleared, C kept.

`chat_model_pass_begin(&reads, &count)`:
1. `wakePending` stored false, then a seq_cst fence.
2. Each deferred cell: if observed, 3: W set, it stays deferred; W clear, its read opens. If not observed: W set, it
   stays; W clear, R cleared, C kept.
3. Each observed cell not on the deferred list, from `scanFrom`, with C set and R clear: 3. W set: the cell goes on the
   deferred list, or, while rendering is stopped, its R is cleared at once, C kept. W clear: its read opens.
4. Return the open reads, and 1 when a cell stays deferred.

`chat_model_pass_end(decoded)`: 4 on the first `decoded` open reads; R cleared, C kept, on the others; `scanFrom`
set to the type of the first of these. The app decodes within its budget between the two calls, and its `finally`,
or Swift's `defer`, ends the reads also after a failed decode.

`chat_model_set_rendering(0)`, when the app stops rendering: each deferred cell's R cleared, C kept, and the list
emptied; until `chat_model_set_rendering(1)`, when it resumes, operation 3 on a cell with W set clears R at once, C
kept, so that a frame callback queued before the stop defers no read. A write that ends meanwhile on an observed cell
wakes the app, whose frame request runs a pass on return, which reads the observed cells with C set.

### 2.4 Wake

`wake()`: if a seq_cst load of `wakePending` is false and `EXCHANGE(&wakePending, true)` returns false, signal the
main thread, as now: `wakeSeq` + 1 and a broadcast for the desktop waiter, the eventfd on Linux, `dispatch_async_f`
on Apple. With the writer's seq_cst operation 2 and seq_cst load, and the pass's store and seq_cst fence, either the
writer's load sees the pass's false and it signals, or the pass's loads see the writer's C. A write of a cell nobody
observes never wakes. `chat_model_open`, `chat_model_close` and `chat_model_observe` do not wake.

### 2.5 Rules

| Case | Outcome |
|---|---|
| torn read | none: W and R exclude each other |
| writer starved | the C call never waits: a batch stops at a cell being read, and its writer retries from that cell after 1 ms, then 2, 4, 8 and 16 ms; R is held for one decode, or until the next pass after a deferred read, so a write is put off at most about one frame |
| frames stopped with a read deferred: background, screen off, a hidden window | the app's stop of rendering ends the deferred reads, and until it resumes no read waits, also in a frame callback queued before the stop, so writes go on; a frame request reads the changed cells on return |
| writer cancelled at a stop | the C call never waits, so a cancel never waits for a frame |
| reader starved | a deferred read blocks new writes of its cell, so the cell's update is skipped at most one frame |
| lost change | C is set at a write's end and cleared only by operation 4, while no write can begin; a read left undecoded keeps C |
| lost wake | operation 2 returns O in the step that sets C; a new observer sets O and reads at once; the pass clears `wakePending` with a fence before it loads C |
| main thread blocked | never: it sets and clears bits, and its decode stops at its budget |
| writes nobody observes | never wait; no wake; no main-thread work |
| an observed cell written often | one read per frame |
| many observed cells changed at once | the app decodes within its budget; the rest keep C, and the next pass begins with them |
| observer gone while its read is deferred | the read ends at the next pass with W clear, without decoding |
| writer paused by the OS while W is held | the cell's update is skipped until the write ends; the main thread never waits |
| global bottleneck | none: a byte per cell; one wake flag per main thread |

### 2.6 Memory

Each value is held once, in its type's arena, in a block of its size class: the indicator's 24-byte struct in a
32-byte block of one 64 KiB chunk, allocated at its first write. The two versions held each value twice, each version
with its own index, and the store kept the sets of changed and copied keys; all of these go. Per cell: the state byte,
`gen`, the value's place and size, and its zone, 32 bytes in all.

## 3. The writer

```haskell
-- src/Simplex/Chat/Model.hs; E is UnliftIO.Exception, as in Commands.hs:151
data ModelWriter = SubsTotalWriter
  deriving (Eq, Show, Enum, Bounded)

startModel :: CM' ()
startModel = do
  ChatController {modelWriters} <- ask
  E.mask $ \restore ->
    readTVarIO modelWriters >>= \case
      Just _ -> pure ()
      Nothing ->
        liftIO (c_chat_model_open rootTypeCount) >>= \case
          0 -> do
            ws <- mapM (async . restore . runModelWriter) [minBound .. maxBound]
            atomically $ writeTVar modelWriters $ Just $ ModelWriters ws
          -1 -> logError "chat model is open by another controller"
          r -> logError ("chat model has another count of types: " <> tshow r)

stopModel :: ChatController -> IO ()
stopModel ChatController {modelWriters} =
  atomically (swapTVar modelWriters Nothing) >>= mapM_ (\(ModelWriters ws) -> mapM_ uninterruptibleCancel ws >> c_chat_model_close)

runModelWriter :: ModelWriter -> CM' ()
runModelWriter = \case
  SubsTotalWriter -> do
    cc <- ask
    liftIO $ followChanges cc (readSubsTotal cc) (uncurry $ writeSubsTotal 0) `E.catch` (\(e :: E.SomeException) -> logError $ "model writer stopped: " <> tshow e)

readSubsTotal :: ChatController -> StateT CallsRead STM (Maybe RemoteHostId, SubsTotal)   -- the zone, then the totals
readSubsTotal cc@ChatController {currentRemoteHost} = do
  rhId_ <- lift $ readTVar currentRemoteHost
  activeId <- lift . activeUserValue =<< callData cc DCActiveUser
  hidden <- lift . hiddenUsersValue =<< callData cc DCHiddenUsers
  total <- lift . subsTotalValue =<< callData cc (subsTotalCall activeId hidden)
  pure (rhId_, total)

followChanges :: Eq a => ChatController -> StateT CallsRead STM a -> (a -> IO ()) -> IO ()
followChanges cc@ChatController {currentRemoteHost} source write = follow Nothing S.empty
  where
    follow last_ held =                                 -- held: the calls this writer holds, section 10.2
      E.try (atomically change) >>= \case
        Left (CallNotObserved sc) -> observeRemoteCall cc sc >> follow last_ (S.insert sc held)
        Right (rhId_, v, held')
          | Just v == last_ -> follow last_ held'
          | otherwise -> write v >> pause rhId_ >> follow (Just v) held'
      where
        change = do
          rhId_ <- readTVar currentRemoteHost
          (v, callsRead) <- runStateT source S.empty
          held' <- holdCalls cc held callsRead
          when (Just v == last_ && held' == held) retry
          pure (rhId_, v, held')
    pause rhId_ = do
      expired <- registerDelay 100000
      atomically $ (readTVar expired >>= checkSTM) `orElse` (readTVar currentRemoteHost >>= checkSTM . (/= rhId_))

writeSubsTotal :: Int64 -> Maybe RemoteHostId -> SubsTotal -> IO ()
writeSubsTotal eid rhId_ SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0) (fromMaybe 0 rhId_)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

currentSubsTotal :: ChatController -> Maybe UserId -> STM SubsTotal
currentSubsTotal cc activeId = do
  hidden <- hiddenUsersValue =<< callLocal cc DCHiddenUsers
  subsTotalValue =<< callLocal cc (subsTotalCall activeId hidden)

subsTotalCall :: Maybe UserId -> Map UserId Bool -> DataCall
subsTotalCall activeId = DCSubsTotal . countedUserIds activeId

countedUserIds :: Maybe UserId -> Map UserId Bool -> Set UserId
countedUserIds activeId = maybe id S.insert activeId . M.keysSet . M.filter not

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt
foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()
foreign import capi safe "chat_model.h chat_model_put_subs_total" c_chat_model_put_subs_total :: Int64 -> Int64 -> Int64 -> CInt -> Int64 -> IO CInt
```

`ModelWrite` and `applyWrites` are in `tests/ModelTests.hs`, the only code that hands C a batch of writes: they test
`chat_model_apply`'s batch, in the zone of a remote host or in zone 0; `applyWrites` returns the count of writes done:

```haskell
data ModelWrite
  = MWPut Word32 Int64 ByteString      -- type id, entity id, block
  | MWDelete Word32 Int64

foreign import ccall safe "chat_model_apply" c_chat_model_apply :: Ptr Word8 -> Word32 -> Ptr Word8 -> Int64 -> IO CInt

applyWrites :: Maybe RemoteHostId -> [ModelWrite] -> IO Int
applyWrites rhId_ ws =
  allocaBytesAligned (24 * length ws) 8 $ \wp ->
    allocaBytesAligned (max 16 $ sum [B.length b | MWPut _ _ b <- ws]) 16 $ \bp -> do
      foldM_ (pokeWrite wp bp) 0 (zip [0 ..] ws)
      r <- c_chat_model_apply wp (fromIntegral $ length ws) bp (fromMaybe 0 rhId_)
      when (r < 0) $ throwIO $ userError $ "chat_model_apply returned " <> show r
      pure $ fromIntegral r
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

- The model owns the store: `startModel` opens it once, and only when the open returns 0 does it start every writer
  and keep their asyncs in `modelWriters`; `stopModel` cancels every writer, then closes the store, only when
  its `modelWriters` holds writers, as the C close is unconditional and a controller whose open was refused must not
  close the store of the controller that holds it. Writers only apply. The rule of one controller stays in C:
  `writerOpen` refuses a second open with -1, and that controller starts no writers.
- `startModel` and `stopModel` are in `Simplex.Chat.Model`, with the writers; `startChatController` calls
  `startModel`, and `stopChatController` calls `stopModel` before it disconnects the agent (section 4.2).
- The writers are an enumeration with an explicit case per writer (`runModelWriter`), not a list of functions,
  so each writer's code is found by its constructor; the indicator's writer is the first.
- The open and the start of the writers run masked, so a cancel during them is raised once `modelWriters` holds the
  writers that the stop cancels; each writer runs with the mask of the code that started the model.
- One thread, one STM transaction per change. In the transaction, the calls of the data API are evaluated by
  `callData` (section 10): without a controlled phone, `currentUser`, `usersHidden` and the agent's `currentSubs` and
  `smpClients` (section 4.1) are read, and `retry` is called while the totals and the calls read equal the last ones;
  the STM runtime runs the transaction again after a write of any of these variables. `followChanges` is the loop
  of every writer and of the phone's observers (section 10.3).
- The writer keeps the totals it wrote last in its loop, starting empty, so its first transaction writes the totals.
  After a restart, a write of the bytes already stored is dropped by `chat_model_apply`, with no change and no wake.
- After each write the writer waits 100 ms before its next transaction, so that a burst of changes, such as the
  subscriptions of thousands of connections at a start, is counted once per 100 ms and not once per change,
  as each count reads every session of the agent. The wait is ended by a change of `currentRemoteHost`, so that the
  totals of the newly shown host are written at once.
- A write refused while the main thread reads the cell, a result of 0, is retried by `writeSubsTotal` until it is done:
  the retry from the busy cell, which for this writer is its one cell. The pause starts at 1 ms and doubles at each
  refusal up to 16 ms, about one frame, so that a read held for a frame costs a few retries. The pause is a
  `threadDelay`, which a cancel interrupts. The 100 ms interval follows the write that is done.
- `startModel` logs a refused open as what it is: -1, the store open by another controller; -2, a store of another
  count of types.
- `chat_model_put_subs_total` zeroes the struct before it fills it, as the store compares values byte for byte,
  padding included; the value is the struct, 24 bytes, in a 32-byte block.
- The writer's value is the zone and its totals: `currentRemoteHost`, read in the transaction, is the zone of the
  put, 0 for the local profiles, so the totals are written again at a switch of the zone even when they are equal,
  and the apps read a cell of another zone as absent (section 1.6).
- On a synchronous exception, such as a negative result of `chat_model_put_subs_total`, the writer logs it and
  ends; it stays ended until the next stop and start of the chat. A writer that continued after a failed write would
  retry it at once, without an STM wait. The cancel at a stop is an asynchronous exception, which is not caught by
  the `catch` of UnliftIO, and nothing is logged.
- `countedUserIds` is the rule of `Commands.hs:3864`: the active user, and every user without a view password.
- The roots are an enumeration with an explicit case per root (`rootTypeId`), not a list of values of an existential
  type: each root's type id and put function are found by its constructor.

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
`Eq`, for the writer's comparison of totals.

### 4.2 Core, Haskell

Where the C code is built: the store's C file is added to the compilation of `Simplex.Chat.Model` with
Template Haskell, in place of `c-sources`:

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Simplex.Chat.Model where
...
$(do
    addForeignFilePath LangC "src/Simplex/Chat/Model/chat_model.c"
    mapM_ addDependentFile ["src/Simplex/Chat/Model/chat_model.c", "src/Simplex/Chat/Model/chat_model.h"]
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
The two C files are listed in `extra-source-files` of `simplex-chat.cabal`; with `addDependentFile`, the module is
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
        modelWriters <- newTVarIO Nothing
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
    cc <- ask
    SubsTotal subsTotal hasSession <- atomically $ currentSubsTotal cc (Just $ aUserId user)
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
          when model startModel
```

As `startCleanupManager` (:311-317) does, running writers are kept: `startModel` (section 3) returns when
`modelWriters` holds writers. Of two controllers, the one whose open `chat_model_open` refuses starts no writers.
In `Core.hs:97`, the new argument is `False`.

`stopChatController` (:390-421): `stopModel` (section 3), with the controller bound by an as-pattern, before
`disconnectAgentClient smpAgent` (:394), so that no batch is written while the agent disconnects:
the indicator shows the totals of the time before the stop, as today's apps stop asking when the chat stops
(`ChatListView.kt:702`, `ChatListView.swift:751`). The store is closed after every writer's cancel is complete
(`uninterruptibleCancel`).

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
Python types are regenerated by `/Bot API docs/`. The generated `StartChat` types of both languages require the new
field, so the Node.js library (`packages/simplex-chat-nodejs/src/api.ts:138`) and the Python library
(`packages/simplex-chat-python/src/simplex_chat/api.py:107-109`) pass `model: false`, as they pass `serviceRequests`.

`simplex-chat.cabal`: library modules `Simplex.Chat.Model` and `Simplex.Chat.Model.Types`; the two C files in
`extra-source-files`; `include-dirs: src/Simplex/Chat/Model`; the test module `ModelTests`.

### 4.3 The struct as the one definition

The struct of `chat_model.h` is written only by C, by its put function, which Haskell calls through `capi`, compiled
as a C call under the prototype (section 1.2); it is read by the C importer for Swift (section 4.5),
and by Kotlin at constants checked against the bytes that C writes (sections 1.5, 7).
What this path does not do, that a layout derived from the Haskell types did:

- Kotlin's readers are written by hand, so a new field needs Kotlin code and a constant; the fixture test finds
  a wrong offset, not a missing field.
- The put function's parameters are passed by hand: a name or a count of parameters that differs from the prototype
  fails the C compilation of the `capi` call, an integer of another width is converted, and the put test of
  section 7 finds a field written wrong.
- A Haskell type no longer defines its own layout; a new entity type is a struct and a put function in `chat_model.h`
  first.

Haskell `Int` is 32 bits on armeabi-v7a; `fromIntegral` stores it sign-extended in the struct's `int64_t`.

### 4.4 Android and desktop

Reads go through direct ByteBuffers over the store's chunks, at the constants of section 1.5. A view's observe costs
one JNI call, and a pass two: `chatModelPassBegin`, which returns the open reads with the buffers of chunks new to the
app, and `chatModelPassEnd`. The wake reaches the main thread on Android through an eventfd of the store, watched by
the main looper, without a thread of the app; on desktop through a waiter thread blocked in C, in a JNI call of its
own, `chatModelWait`.

`K/platform/CoreBindings.kt`: externals and the seams that tests replace, as `chatRecvMsgWait` is (:47):

```kotlin
@JvmName("chatModelObserve") external fun nativeChatModelObserve(type: Int, id: Long, known: IntArray): Array<Any?>
@JvmName("chatModelUnobserve") external fun nativeChatModelUnobserve(type: Int, id: Long): Int
@JvmName("chatModelPassBegin") external fun nativeChatModelPassBegin(known: IntArray): Array<Any?>
@JvmName("chatModelPassEnd") external fun nativeChatModelPassEnd(decoded: Int)
@JvmName("chatModelSetRendering") external fun nativeChatModelSetRendering(rendering: Boolean)
@JvmName("chatModelEventFd") external fun nativeChatModelEventFd(): Int                   // Android only
@JvmName("chatModelWait") external fun nativeChatModelWait(seen: LongArray): Int         // desktop only
@JvmName("chatModelWaitCancel") external fun nativeChatModelWaitCancel()                 // desktop only

var chatModelObserve: (Int, Long, IntArray) -> Array<Any?> = ::nativeChatModelObserve
// one var for each of the others
```

`chatSendRemoteCmdRetry` becomes a seam in the same way (`@JvmName("chatSendRemoteCmdRetry") external fun
nativeChatSendRemoteCmdRetry`, and a var beside `chatSendCmdRetry` in `K/platform/Core.kt`), so that
`SubscriptionIndicatorTest` sees that no request goes to a controlled phone; the JNI name is unchanged.

`cpp/android/simplex-api.c` and `cpp/desktop/simplex-api.c` both get the five functions of section 1.6; the Android
file also has `chatModelEventFd`, the desktop file `chatModelWait` and `chatModelWaitCancel`. Both `CMakeLists.txt`
add the core's `src/Simplex/Chat/Model` to the include directories of `app-lib`, so the JNI files include
`chat_model.h`:

```c
static jclass objectClass;                                       // a global reference, made at the first call

static jobjectArray model_reads(JNIEnv *env, int r, const chat_model_read *reads, int count, jintArray knownArray) {
    jsize types = (*env)->GetArrayLength(env, knownArray);
    jint *known = (*env)->GetIntArrayElements(env, knownArray, NULL);
    jlongArray headArray = (*env)->NewLongArray(env, 2 + types + 5 * count);
    jlong *head = (*env)->GetLongArrayElements(env, headArray, NULL);
    head[0] = r;
    head[1] = count;
    jsize buffers = 0;
    for (jsize t = 0; t < types; t++) {                          // each type's chunks, from the first the app lacks
        int size = 0;
        jint n = known[t];
        while (chat_model_chunk(t, n, &size) != NULL) n++;
        head[2 + t] = n;
        buffers += n - known[t];
    }
    ...                                                          // type, chunk, offset, size and zone of each read
    jobjectArray result = (*env)->NewObjectArray(env, 1 + buffers, objectClass, NULL);
    ...                                                          // a direct ByteBuffer for each new chunk
    return result;
}

JNIEXPORT jobjectArray JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelObserve(JNIEnv *env, jclass clazz, jint type, jlong id, jintArray known) {
    const chat_model_read *reads;
    int count;
    int r = chat_model_observe(type, id, &reads, &count);
    return model_reads(env, r, reads, count, known);
}
// chatModelPassBegin calls model_reads after chat_model_pass_begin; the other functions return the results of their
// C functions
```

Both JNI files include `<stdint.h>` today (`cpp/android/simplex-api.c:3`, `cpp/desktop/simplex-api.c:4`); the
Android file avoids `<stdlib.h>` (:8-12), and this code allocates nothing with it.

`K/model/ModelStore.kt`: section 1.6. `known()` gives an entry to each type of a registered root, and `read` appends
each new buffer, ordered native, to its type's list before it decodes. Direct buffers are read big-endian by default;
with `order(ByteOrder.nativeOrder())` they are read little-endian, as the core writes them on every target.

Android, `common/src/androidMain/.../platform/AppCommon.android.kt`:

```kotlin
private var passRequested = false                // the main thread's own

actual fun startModelWake() {
  ...                                            // the eventfd wrapped and registered, as before
  mainHandler.post {
    if (wakeFd.get() !== fd) return@post
    Looper.myQueue().addOnFileDescriptorEventListener(fd.fileDescriptor, EVENT_INPUT) { d, _ ->
      try {
        Os.read(d, ByteArray(8), 0, 8)
      } catch (e: ErrnoException) {
        Log.e(TAG, "model wake: ${e.message}")
      }
      requestModelPass()
      EVENT_INPUT
    }
    requestModelPass()
  }
}

actual fun requestModelPass() {
  if (passRequested) return
  passRequested = true
  Choreographer.getInstance().postFrameCallback {
    passRequested = false
    if (ModelStore.pass()) requestModelPass()
  }
}
```

`MainActivity.onStop` calls `ModelStore.setRendering(false)`, and `onStart` `ModelStore.setRendering(true)`.

Desktop, `common/src/desktopMain/.../platform/AppCommon.desktop.kt`:

```kotlin
internal val modelPassRequests = Channel<Unit>(Channel.CONFLATED)

actual fun startModelWake() {
  val stop = AtomicBoolean(false)
  if (!waiter.compareAndSet(null, stop)) return
  Thread({
    val seen = LongArray(2)
    requestModelPass()
    while (!stop.get()) if (chatModelWait(seen) == 1) requestModelPass()
  }, "simplex-model-wake").apply { isDaemon = true; start() }
}

actual fun requestModelPass() {
  modelPassRequests.trySend(Unit)
}

@Composable
fun ModelPasses() {                              // in the window's content, DesktopApp.kt
  LaunchedEffect(Unit) {
    while (true) {
      modelPassRequests.receive()
      while (withFrameNanos { ModelStore.pass() }) {}
    }
  }
  LaunchedEffect(Unit) {
    snapshotFlow { simplexWindowState.windowVisible.value && !simplexWindowState.windowState.isMinimized }
      .collect { rendering -> ModelStore.setRendering(rendering) }
  }
}
```

- Android: the eventfd reaches Kotlin as an `int` from `chatModelEventFd` and is wrapped with
  `ParcelFileDescriptor.fromFd`, which duplicates it; -1, or a failed duplication, is logged and leaves the wake off.
  `MessageQueue.addOnFileDescriptorEventListener` (API 23, the app's minimum is 26) runs the listener on the main
  thread; the listener reads the eventfd's 8 bytes, so the level-triggered descriptor is not readable until the next
  wake, and a frame callback is posted once until it runs. The listener is added and removed on the main thread,
  through the main looper's `Handler`: `stopReceiver` is also reached on other threads (`SimpleXAPI.kt:868`, on
  `Dispatchers.IO`), and a close there could free the descriptor's number while the listener runs. At stop, the
  listener is removed and the duplicate closed; the store's eventfd stays.
- The first pass, requested when the wake starts, clears a `wakePending` left by wakes before it.
- Desktop: the waiter waits without a timeout, and its wait is ended by `chat_model_wait_cancel`. The thread is not
  joined in `stopModelWake`, so the main thread does not wait. The passes run in the window's frames; `snapshotFlow`
  runs without frames, so a hidden or minimized window ends its deferred reads.
- At a desktop UI reload (`reloadUi`, `DesktopApp.kt:113-123`), the waiter is stopped through `handOffForReload`,
  and a new one is started with the reloaded UI, possibly before the old thread returns from its wait.
  Each waiter has its own counts (`seen`), so the new one sees every wake; a request of the old waiter goes to the
  channel of the old UI, which no window receives from.

`K/platform/AppCommon.kt`: `expect fun isMainThread(): Boolean`; androidMain `Looper.getMainLooper().isCurrentThread`;
desktopMain `java.awt.EventQueue.isDispatchThread()`, the thread of desktop's `Dispatchers.Main`.
`assert` is checked in desktopTest only: Gradle enables Java assertions in tests, ART runs without them.
`expect fun requestModelPass()`.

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
The wake runs while the event receiver runs: `startModelWaiter()` is called in `startReceiver()` (:856) after its
check of `chatCtrl`, and `stopModelWake()` in `stopReceiver()` (:909-916), which is reached from `setChatCtrl`,
`handOffForReload` (:576-587) and `DatabaseView.kt:606`. The indicator is composed before `apiStartChat` (:748),
so its observe creates the store (section 1.3).
In `startChatWithTemporaryDatabase` (:807), `apiStartChat(ctrl)` is kept, without the model.

`K/views/chatlist/ChatListView.kt`, `SubscriptionStatusIndicator(click: (() -> Unit))` (:695-729), the same signature,
reads the cell in every zone; its body is in section 10.4.

### 4.5 iOS

How the struct reaches Swift: the app's Swift calls the core's C functions declared in `SimpleX.h` today
(`CreateProfile.swift:472`, `UserProfilesView.swift:451`), as `SimpleX.h` is a public header of SimpleXChat
(`project.pbxproj:130`) and includes the framework's other public headers (`SimpleX.h:12-13`). `chat_model.h` of the
core becomes one more public header of SimpleXChat, referenced at its place in the core's sources, and `SimpleX.h`
includes it; the struct has one copy, so no check of copies is needed. `SimpleX.h` is SimpleXChat's bridging header
(`SWIFT_OBJC_BRIDGING_HEADER`, `project.pbxproj:2695`), read at its place in the sources by the framework and by every
target that imports it, so it includes the header by its path from there, without a header search path.

| Header for Swift | Cost |
|---|---|
| the core's `chat_model.h`, a public header of SimpleXChat by reference | a PBXFileReference outside `apps/ios` and a PBXBuildFile in the Headers phase |
| a copy of the struct in `SimpleX.h` | a second definition and a CI check that the copies are identical |

`I/SimpleXChat/SimpleX.h`, the functions that Swift calls, for which `scripts/ci/ios-stub-libs.sh` writes stubs:

```c
#include "../../../src/Simplex/Chat/Model/chat_model.h"

extern int chat_model_observe(uint32_t type, int64_t id, const chat_model_read **reads, int *count);
extern int chat_model_unobserve(uint32_t type, int64_t id);
extern int chat_model_pass_begin(const chat_model_read **reads, int *count);
extern void chat_model_pass_end(int decoded);
extern void chat_model_set_rendering(int rendering);
extern char *chat_model_chunk(uint32_t type, uint32_t chunk, int *size);
extern void chat_model_wake_main_queue(void (*wake)(void *));
```

The stub script reads only the `extern` lines of `SimpleX.h`, so the functions that Swift calls are declared there
too; a repeated identical prototype is valid C. The script's stub file includes `chat_model.h`, compiled with
`-I src/Simplex/Chat/Model`, for the types of these prototypes. The stubs of `chat_model_observe` and
`chat_model_pass_begin` return 0 and leave the count at the 0 that Swift passes, so no read is decoded.

`I/Shared/Model/ModelStore.swift`: section 1.6. `ModelRoot` publishes its decoded `value`; `ModelFrames`, an
`NSObject`, owns the `CADisplayLink`, added to the main run loop in the common modes and paused until a request;
`registerWake` passes `{ _ in ModelStore.requestPass() }` to `chat_model_wake_main_queue`, which also dispatches it
at once, so the first pass clears a `wakePending` left by earlier wakes.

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
(`DatabaseView.swift:472`), so the wake is registered whichever start is made; after a launch with the chat
stopped (:2443-2453), the chat is started only in Database settings. In `startChatWithTemporaryDatabase` (:2504),
no model is requested. `getAgentSubsTotal()` (:2238-2244) is removed with its last caller, and with it
the command `getAgentSubsTotal` and the response `agentSubsTotal` of `AppAPITypes.swift`, their row in
`I/spec/api.md`, and `/get subs total 1` of the previews recording (`previewCommands` in `tests/MobileTests.hs`).

`I/Shared/SimpleXApp.swift`: `ModelStore.setRendering(phase != .background)` at each change of `scenePhase`.

`I/Shared/Views/ChatList/ChatListView.swift`, `SubsStatusIndicator` (:715-771): the task, `startTask`, `stopTask`
and the two `@State` values are removed:

```swift
struct SubsStatusIndicator: View {
    @ObservedObject private var model = SubsTotalModel.shared
    @StateObject private var observation = ModelObservation(SubsTotalModel.shared)
    @State private var showServersSummary = false

    @AppStorage(DEFAULT_SHOW_SUBSCRIPTION_PERCENTAGE) private var showSubscriptionPercentage = false

    var body: some View {
        let t = model.value ?? SubsTotal(subs: SMPServerSubs.newSMPServerSubs, hasSession: false)
        ...                                                              // :742-745, unchanged
    }
}
```

`I/SimpleX.xcodeproj/project.pbxproj`: `ModelStore.swift` in the app target, and `ModelReadersTests.swift` in
SimpleX Unit Tests: a PBXBuildFile, a PBXFileReference, the group and the Sources phase; `chat_model.h`,
a PBXFileReference with the path `../../src/Simplex/Chat/Model/chat_model.h` from the project's directory, in the
Headers phase of SimpleXChat with the attribute Public, as `SimpleX.h` (:130).

`scripts/ci/packages_release.py:78`: `src/Simplex/Chat/Model/chat_model.h` joins the "ios" list, as Swift compiles it,
with a case in `scripts/ci/test_packages_release.py` that a change of the header prints the ios scope.

### 4.6 Exported C functions per platform

| Function | Called by | Android `libsimplex.so` | iOS SimpleXChat | Linux, macOS | Windows `libsimplex.dll` |
|---|---|---|---|---|---|
| `chat_model_observe` | JNI `chatModelObserve`, Swift | `chat_*` of the version script (flake.nix:157) | `_chat_*` (exported_symbols.txt); SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_unobserve` | JNI `chatModelUnobserve`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_pass_begin` | JNI `chatModelPassBegin`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_pass_end` | JNI `chatModelPassEnd`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_set_rendering` | JNI `chatModelSetRendering`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_chunk` | the JNI functions, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_event_fd` | JNI `chatModelEventFd`, Android | as above | | Linux only, global; for the core's tests | |
| `chat_model_wait` | JNI `chatModelWait`, desktop | as above | | all global | libsimplex.dll.def |
| `chat_model_wait_cancel` | JNI `chatModelWaitCancel`, desktop | as above | | all global | libsimplex.dll.def |
| `chat_model_wake_main_queue` | Swift | | `_chat_*`; SimpleX.h; `__APPLE__` only | | |

- The aarch64 library takes the core's objects from archives, whose members are linked only when referenced,
  so the foreign exports of `Mobile.hs`, referenced by nothing, are listed with `-u` (flake.nix:425-461).
  The store needs no such entry: `startChatController` calls `startModel`, so the member of
  `Simplex.Chat.Model`, which holds the store's object, is linked, and the version script makes `chat_*` global
  (flake.nix:157), which lld keeps under `--gc-sections` (flake.nix:421).
  The JNI files' note to add each new function to libsimplex.dll.def and flake.nix (`cpp/desktop/simplex-api.c:26-31`)
  is followed for the .def file.
- The checks of the desktop build scripts compare the foreign exports of `Mobile.hs` with libsimplex.dll.def and
  flake.nix (`build-lib-windows.sh:20-22`, `build-lib-mac.sh:23-25`, `build-lib-linux.sh:25-27`); the store's functions
  are C functions, outside these checks.

## 5. What stays on today's path

- `GetAgentSubsTotal` stays for bots and the CLI, with the same `currentSubsTotal`, from the core's memory of users;
  the apps no longer send it, also while a desktop controls a phone (section 10.4). `GetAgentServersSummary` and the
  servers summary are unchanged.
- The release that ships `RCRequest` and `RCGet` sets both remote minimum versions, `minRemoteCtrlVersion` and
  `minRemoteHostVersion` in Remote.hs, to its own version.

## 6. How each reader is checked against the struct

| Side | Reads the struct through | Checked by |
|---|---|---|
| C, the store | `chat_model.h` | `_Static_assert` of every offset that Kotlin uses, in every core's compilation |
| Haskell, the writer | `chat_model_put_subs_total` through `capi` | the C compiler, which compiles the call under the prototype: its name and the count of parameters; the put test (section 7) |
| Swift | the struct imported from `chat_model.h` | the Swift compiler |
| Kotlin | the constants of `ModelLayout` | the readers' test on the blocks recorded by the core (section 7) |

## 7. Tests

The eventfd code is compiled under `__linux__`, Android included, so the core's tests on Linux check its C side.
The Android app's side is checked by a step of the android-emu smoke test, which CI runs, as androidTest holds only
a template that no CI job runs:

| | |
|---|---|
| Set-up | `scripts/ci/android/prefs.py` types `ShowSubscriptionPercentage` as a boolean (`TYPES`, :9), and `smoke-test.sh` starts the app with `ShowSubscriptionPercentage=true` (:326), the key of `networkShowSubscriptionPercentage` (`SimpleXAPI.kt:169`, :473), so the indicator shows its share of active subscriptions as text beside the title "Chats" (`ServersSummaryView.kt:123`, `ChatListView.kt:659-666`) |
| Step | `check_indicator`, after the images and before the final crash check, in the cases `layouts` and `backend`, as the case `onboarding` stops at the chat list for an agent: back to the chat list; no element's label is exactly "100%"; "Start new chat", then "Create 1-time link" (`NewChatSheet.kt:189`), then a wait for "Or show this code" (`NewChatView.kt:507`), shown once the link's queue exists on a server; back to the chat list, with "Keep" in the alert "Keep unused invitation?" that closing the link's screen shows (`NewChatView.kt:80`), as "Delete" would delete the queue |
| Observed | an element's label becomes exactly "100%" within 30 s, the indicator's text with one active subscription and a session, where it read "%" with none |
| Exact match | `find` and `wait` match a part of a label after removing all but letters and digits (`screen-tree.py:24-25`, 66-68), so a row's time today, such as "10:04 AM" (`ContactConnectionView.kt:56`, `ChatPreviewView.kt:424`), would match "100%". The step compares whole labels instead: `"$ui" text` prints each label with its spaces collapsed (`screen-tree.py:28-29`, 55-57), and `grep -qx '[0-9]*,[0-9]* 100%'` matches a whole line. In both the precondition and the wait, the screen is read first, `out=$("$ui" text) \|\| fail "no screen"`, and then searched, `grep -qx '[0-9]*,[0-9]* 100%' <<< "$out"`, so a failed read fails the step and never passes the precondition (`smoke-test.sh:15` sets `pipefail`). This is chosen over an exact mode of `screen-tree.py` and `ui`, as it changes neither helper, and over the element beside "Chats", whose place depends on the toolbar's layout |
| Why it fails without the wake | the indicator's root is updated only in a pass, and after the read of its observe a pass is run only after the listener on the store's eventfd |

The cell's tests run the store's C functions through FFI, with blocks of two equal 64-bit values. Each fails with its
rule reversed, shown by a probe of that reversal in CI (section 9):

| Checks | Test | Suite |
|---|---|---|
| operations 1 to 4 | `testWriteBeginEnd`: 1 in Free gives W; 2 sets C and returns O; an observe reads the cell at once; 3 in Free opens a read; 1 is refused while R is set; 4 clears R and C | core, `/Core model/cell/` |
| a read that waits | `testReadDeferred`: a pass meets W: no read, 1 returned, W, R, C and O set; the next pass keeps it deferred; 2 gives Reading, and 1 is refused; the next pass decodes the value, and R and C are cleared | core |
| a batch stops at a busy cell | `testBatchStopsAtBusyCell`: three cells, the second's read open: a batch of the three returns 1, the first written and the third not; after the read, the batch from the busy cell returns 2 | core |
| stop observing while a read waits | `testUnobserveDeferred`: a second view's observe of a cell being written waits; both views stop; a pass keeps the read deferred while W is set; 2 returns 0, as O is clear; the next pass clears R without a read, and C stays | core |
| stop rendering | `testStopRendering`: two deferred reads, one with W still set and one whose write ended: `chat_model_set_rendering(0)` clears R on both and keeps C; a write then begins, and a pass meeting it neither reads nor defers, C kept; after `chat_model_set_rendering(1)`, a pass reads both, and a pass meeting W defers again | core |
| invalid batches | `testInvalidWrites`: a PUT of 0 bytes, of 32 769 bytes, of id 1 or of an unknown type, and a batch whose second write is invalid, each refused with -1 and nothing written; a PUT of 32 768 bytes written | core |
| observe | `testObserveReads`: a second observe of a cell with C clear reads it; after both stop, a new observe reads it at once | core |
| count of observers | `testObserversCount`: O is kept after one of two views stops; a change is read; after the last stop O is cleared and a change is not read; a stop at a count of 0 returns -1; an unknown cell returns -1 | core |
| observe before the open | `testObserveBeforeOpen`: a stop before the store exists returns -1; an observe creates it and reads an absent value; after `chat_model_open`, the totals' write sets C and O, and a pass reads them | core |
| equal writes and deletes | `testEqualWriteAndDelete`: an equal PUT leaves C clear; a DELETE sets C and reads as absent; a DELETE of an absent value leaves C clear; an equal PUT of zone 7 sets C and is read with zone 7, and its repetition leaves C clear; a DELETE of an absent value of zone 7 in zone 0 sets C and is read with zone 0 | core |
| the decode's budget | `testPassEndDecoded`: three changed cells, `chat_model_pass_end(1)`: the first's C cleared, the others' kept; the next pass opens them first, then the first, changed again | core |
| concurrency | `testConcurrentWriterAndReader`: with `simplex_model_test_write_delay(100)`, so that a read during a write would see the halves of two values, a writer thread applies 2 000 values, each retried after 100 µs while its cell is read; a bound thread, as the main thread, runs a pass at each return of `chat_model_wait`: every value read has two equal halves, never lower than the previous one; the last is read; at least one pass returns 1 | core |
| wake | `testWakeEventFd`: an unobserved write and an observe leave the eventfd at 0; an observed change writes it; a second change before a pass does not; after the last view's stop, a change does not | core, Linux |
| put | `testPutSubsTotal`: the totals' block is 24 bytes, its 7 bytes after `has_session` zero, and reads back as the totals written; an equal put leaves C clear; while the cell is read, `chat_model_put_subs_total` returns 0, and `writeSubsTotal` does not return and tries 5 to 39 times in 200 ms, as its pause doubles; once the read ends, it returns, and a pass reads its totals; the same totals put in zone 7 are read with zone 7 | core, `/Core model/put/` |
| fixture | `/Core model/app fixtures/`: three `SubsTotal` values written by `chat_model_put_subs_total` and each read in a pass; `tests/fixtures/api/model/subs-total.json`, an object with `values`, an array of `{"json": ..., "block": base64}`, the JSON built in the test as `J.object ["subs" .= subs, "hasSession" .= hasSession]`, written with `writeApiFixture` | core recording |
| update on a change | `testModelSubsTotal`: alice with `/_start main=on model=on` connects to bob; the `SubsTotal` read as the apps read it (observe, decode, pass end, stop) becomes equal to the response to `/get subs total 1`, with `hasSession`; alice deletes bob: the active subscriptions decrease, without a command | core, `/Core model/writer/` |
| update on a change | `testModelWritesOnChange`: after the totals settle, `simplex_model_test_apply_count` stays the same for 2 s; a new contact: it grows | core |
| one writer | `testOneWriter`: a second `chat_model_open` returns -1; `/_start model=on` on a second controller starts no writers; after `/_stop` of the first, a restart of the second starts them | core |
| writer error | `testWriterError`: the test calls `chat_model_close`, then connects a contact: the writer's put returns -2 and the writer ends; after `/_stop` and `/_start main=on model=on`, the totals equal `/get subs total 1` | core |
| users counted | `testHiddenUserSubsTotal`: two users with contacts; the second hidden: `/get subs total` and the model exclude its subscriptions; it made active: both include them; unhidden, then deleted: the totals and `usersHidden` match `getUsers` after each command | core, `/SimpleX chat client/direct tests/multiple users/` |
| users counted | `countedUserIds`: a hidden active user, a hidden other user, a visible user, no active user | core, unit |
| no database read | `testSubsTotalClosedStore`: after `chatCloseStore`, `/get subs total 1` returns the totals | core, `/Mobile API Tests/` |
| Kotlin's constants | `ModelReadersTest`: `SubsTotalModel`'s reader on each fixture block gives the fixture's JSON decoded as `SubsTotal` | Kotlin desktopTest |
| Kotlin's store | `ModelStoreTest`, with the seams returning arrays built from the fixture's blocks: an observe decodes its read at once and ends it with 1; an observe whose read waits requests a pass; a second pass passes the count of chunks the app holds and reads a block from a kept buffer; an absent value and a block shorter than 24 bytes read as null; a pass whose first decode exceeds the budget ends its reads with 1 and returns true; a decode that throws still ends the reads, with 0; a read of zone 7 gives no value without `currentRemoteHost`, its value with remote host 7, and none again without it; `pass()` off the main thread fails its assertion; a desktop waiter requests a pass at its start and at a wake, and none after `stopModelWake`; `ModelPasses` stops rendering when the window is hidden or minimized, and resumes it when shown | Kotlin desktopTest |
| controlled phone | `SubscriptionIndicatorTest`, with the percentage shown and the observe seam returning the fixture's totals: without `currentRemoteHost`, the indicator shows "75%" from the first value in zone 0, sends nothing, observes the totals' cell once and stops observing it when disposed; with remote host 7, it shows "75%" from the first value in zone 7 in the same way; composed without `currentRemoteHost`, then with remote host 7, it shows "%" while the cell holds the value of zone 0, "0%" after a pass reads the third value in zone 7, and "%" again without `currentRemoteHost` | Kotlin desktopTest |
| Swift's struct | `ModelReadersTests`: each fixture block loaded as `chat_model_subs_total` gives the JSON decoded with `JSONDecoder` | iOS SimpleX Unit Tests |
| Swift's pass | `ModelStoreTests`, with the seams `modelChunk` and `modelPassEnd`: a pass whose first decode exceeds the budget ends its reads with 1 and returns true; each pass ends the reads it decoded with their count and returns true while reads remain, and the next pass decodes the rest, so two reads are decoded once each, in order, whatever the budget leaves to each pass | iOS SimpleX Unit Tests |
| iOS with the core | `testModelSubsTotal` in SnapshotTests: after `waitUntilChatActive`, with a `ModelObservation` held by the test, `SubsTotalModel.shared.value` is set within 10 s | iOS, the macOS job with the core |
| JNI | `scripts/ci/desktop-linux/jni-test.java`, under `-Xcheck:jni`: with a user created, `chatModelObserve` reads an absent value before the chat starts; after `/_start main=on model=on`, `chatModelWait` returns 1 at the wake of the writer's first write, and the block read by `chatModelPassBegin` from the returned buffers, of 24 bytes in zone 0, is zero; with a second database as a phone, which the first core controls through a remote session, passes read the cell until a read of 24 bytes carries zone 1, the zone of that remote host; after `/stop remote host 1` and the phone's `/_stop`, `chatModelSetRendering`, `chatModelWait` after `chatModelWaitCancel`, and `chatModelUnobserve`, refused at a count of 0 | desktop-linux |
| Android wake, app | `check_indicator` of the android-emu smoke test, above; an exception in the listener or the frame callback ends the app on its main thread, which fails the final check `app_running` with the crash from logcat (`smoke-test.sh:85-90`, :365) | android-emu, linux-apps |

Rules without a test that CI runs:
- the Android listener's read of the eventfd, and `MainActivity`'s stop and start of rendering: no CI job runs
  instrumented Android tests, as androidTest holds a template, and the JVM of desktopTest has neither Android's
  `MessageQueue` nor the core's eventfd;
- iOS's stop and start of rendering at `scenePhase`: the system sets the phase of the app's scene, which the unit tests
  do not run;
- -3 at the cap: a type of one cell uses one chunk (section 1.4), so this part's store cannot reach it.

Failure observed once, in "Run iOS unit tests" of the ios-sim run on 07b91302c4;
the next run on the same iOS code, at efe896f4aa, passed:
https://github.com/evgeny-simplex/simplex-chat/actions/runs/52974630904/job/164091497131
https://github.com/evgeny-simplex/simplex-chat/actions/runs/53005446129/job/164154607922
- `DatabaseBackupsTests.testStartDeletesOldBackups`: failed after 40 s at the timeout of `waitFor`
  (`NameAlertsTests.swift:437`, 30 s), in `waitFor { !BadgeStore.shared.checkingPurchases }`.
- `ModerationTests.testBlockPendingMember`, later in the run, at its tear-down:
  `("["/_badge state 1"]") is not equal to ("[]") - requests without recorded responses`.
- `checkingPurchases` is false once `reconciledOnce` is set in `BadgeStore.presentUnfinished`, a Task started in
  `startChat`: after `Transaction.unfinished` is read and `/_badge state <userId>` is sent.
  No chat is started in ModerationTests.
- A recurrence is first observed with timed log lines around `Transaction.unfinished` and `loadCurrentBadgeState`,
  on a probe branch.

Shared changes of the tests:

```haskell
-- tests/ChatTests/Utils.hs
withModelStore :: IO a -> IO a
withModelStore test = withMVar modelStoreLock $ \_ -> c_simplex_model_test_reset >> test

modelZonedReads :: (Ptr (Ptr Word8) -> Ptr CInt -> IO CInt) -> IO (CInt, [(Word32, Int64, Maybe ByteString)])
-- opens reads with chat_model_pass_begin or chat_model_observe, copies each value with its zone, ends them all;
-- modelPass and modelObserve drop the zones

modelSubsTotal :: IO (Maybe (Maybe Int64, SubsTotal))   -- read as the apps read it, with the zone, Nothing for 0
modelSubsTotal = do
  let t = rootTypeId RTSubsTotal
  (_, rs) <- modelZonedReads $ c_chat_model_observe t 0
  _ <- c_chat_model_unobserve t 0
  case [(zone, b) | (t', zone, Just b) <- rs, t' == t] of
    (zone, b) : _ -> (\s -> Just (if zone == 0 then Nothing else Just zone, s)) <$> B.useAsCString b (peekSubsTotal . castPtr)
    [] -> pure Nothing
```

- Every test that opens the store or starts a chat with `model=on` runs in `withModelStore`: the suite runs in
  parallel (`Test.hs:87`) and the store is one per process. `simplex_model_test_reset` frees the store and returns
  it to its state before its creation, so each test starts from the same store; tests stop their chats inside the
  lock.
- The tests of the writer start chat clients, so they are a second `describe "Core model"` of `Test.hs`, in its
  bracket of an SMP server per test, with `around_ withModelStore`; the store's tests stay outside the bracket.
  `testHiddenUserSubsTotal` is registered as `withModelStore . testHiddenUserSubsTotal`.
- `testStartChatFixture` (`ChatTests/Direct.hs:1784-1787`) records `/_start main=on snd_files=on model=on` and
  `/_start main=on model=on` in place of today's two start commands, inside `withModelStore`: the app tests answer the
  apps' requests from these recordings.
- `DatabaseBackupsTest.kt:51` and :54, and `DatabaseBackupsTests.swift:81` and :84, expect the new start texts.
  `UiReloadTest.kt:392` answers `CC.StartChat(mainApp = true, model = true).cmdString`.
- `recorded` of `RecordedApiTest` (`NameAlertsTest.kt:109`), which `DatabaseBackupsTest` uses, and the set-up of
  `UiReloadTest` (:131), whose receivers run, set `startModelWaiter` to a function that does nothing, and `recorded`
  sets the observe, stop and pass-end seams to stubs, as its chat list composes the indicator; each is restored at
  tear-down, as the test JVM does not load the core library (TESTS.md, "Kotlin apps").

## 8. A later part: nested data

Not built here. An entity's struct stays at offset 0 of its block, and its variable data follows it:

```c
typedef struct { uint32_t off; uint32_t len; } chat_model_text;     // UTF-8 at block offset off, no terminator
typedef struct { uint32_t off; uint32_t count; } chat_model_list;   // count structs at block offset off
```

- The same `poke` writes the variable data after the struct, each part at its alignment, with zero padding,
  and sets the offset and length fields; Swift and Kotlin read each part at its offset.
- Offsets are relative to the block, so the copy between versions stays a byte copy.
- A time is an `int64_t` of seconds and a `uint32_t` of nanoseconds; an optional value has a `uint8_t` flag before it.
- A part whose entities belong to a database makes `chat_model_open` clear the store when the database differs.
- A type written by several writer threads gives each writer an arena, with each cell in its writer's arena.
- A view's first frame shows no value when its root was never read, as the read of its observe runs after the
  composition, in Compose's `DisposableEffect` and in Swift's observe on the main queue: one frame at start for the
  indicator. The list part reads a row during its composition, without setting O, before the paired observe, so that
  a row entering the view shows its value in its first frame.
- A value over 32 KiB, refused by `chat_model_apply` here, takes a block of its own size.
- Inputs from a bench of this part's store with 1 001 one-cell types, a batch writer of 1 000 cells and the
  indicator's writer, on Android 64-bit:
  https://github.com/evgeny-simplex/simplex-chat/actions/runs/53027832855
  - Reads are ended in groups during a pass, so that R is held for one group's decode, not for the whole pass.
    Here `chat_model_pass_begin` opens every changed observed cell and `chat_model_pass_end` ends them all,
    and a refused writer pauses for at least 1 ms. With all 1 000 cells observed, 1 589 ms of the batch writer's
    3 s were spent in pauses and 1 630 ms in `chat_model_apply`.
  - A type's cells are kept compact. With a part per cell, each a 2 192-byte record with its own 64 KiB chunk,
    unobserved batches of 1 000 cells were written 5 047 times a second; with a 128-byte chunk per part, 6 593.

## 9. Order of work and its proof in CI

```mermaid
flowchart LR
  Q["simplexmq:<br>STM getAgentSubsTotal"] --> C1
  C1["1 users in memory,<br>the command from memory"] --> C2["2 store in C"]
  C2 --> C3["3 struct and Storable,<br>fixtures"]
  C3 --> C4["4 writer, model=on,<br>Windows exports"]
  C4 --> P{"every core built<br>with the store"}
  P -->|"yes"| C5["5 apps, app tests"]
  P -->|"no"| D["stop: a decision<br>on the placement"]
  C5 --> C6["6 app workflows"]
```

1. simplexmq: `getAgentSubsTotal` in STM, `Eq` of `SMPServerSubs`; a pull request of its own.
2. simplex-chat, the draft https://github.com/simplex-chat/simplex-chat/pull/8702, titled `DO NOT MERGE` while
   cabal.project references the simplexmq fork; commits, each pushed first to a working branch of the fork:
   1. the simplexmq pin; `usersHidden` and its three writers; `GetAgentSubsTotal` from memory;
      `testHiddenUserSubsTotal`, `countedUserIds`, `testSubsTotalClosedStore`;
   2. `chat_model.h`, `chat_model.c` with `addForeignFilePath`, the writer's FFI; the store tests;
   3. `Simplex.Chat.Model.Types` with the `Storable` instance through hsc2hs, the struct in `chat_model.h`,
      `include-dirs`; the round-trip test and the fixture from CI's patch;
   4. the writer, `model=on`, the Bot API docs and the libraries' start commands; `testModelSubsTotal`,
      `testModelWritesOnChange`, `testOneWriter`, `testWriterError`, the model's part of `testHiddenUserSubsTotal`;
      the eight names of section 4.6 in libsimplex.dll.def.
      The store's test functions, `simplex_model_test_write_delay`, `simplex_model_test_apply_count` and
      `simplex_model_test_reset`, are named outside `chat_*`, so that neither the version script of Android
      (`chat_*`) nor the export list of iOS (`_chat_*`) exports them, and libsimplex.dll.def does not list them;
      the Linux and macOS libraries export all global symbols, these included.
      The core's tests call them inside the same executable.
      From this commit the store is referenced by the writer, so it is linked into every core; before the apps' code,
      every core is built from this commit on the fork's working branch:

      | Core | Run | Proof |
      |---|---|---|
      | Linux x86_64, with the tests | a dispatch of build.yml with the patterns of `ci-tests` | the store and model tests link and pass |
      | Android arm64-v8a, armeabi-v7a | internal-release.yml dispatched on the branch: `android-core-arm64`, `android-core-armv7a` | `llvm-nm -D` of each uploaded libsimplex.so lists the functions of section 4.6 for Android |
      | Windows x86_64 | the same run: `desktop-windows`, with build-lib-windows.sh | the DLL links: ld refuses a name of libsimplex.dll.def without a definition |
      | macOS aarch64, x86_64 | the same run: `desktop-macos`, with build-lib-mac.sh | `nm -gU` of each libsimplex.dylib lists them |
      | Linux desktop | the same run: `desktop-linux` | `nm -D` of its libsimplex.so lists them |
      | iOS device, Nix `aarch64-darwin-ios:lib:simplex-chat` | the same run: `ios-build`; and the macOS job of the build.yml dispatch, as simplex-chat.cabal changed (ios-core) | `nm` of the core archive lists the functions of section 4.6 for iOS; `checkCpu` passes, which disassembles every object of the archives (flake.nix:102-104, 117) |

      In a fork the internal release runs up to the signing steps (scripts/ci/README.md, "Internal releases"),
      and each job builds its core, as no approved release has the hash of these sources.
      The Nix Windows library (`flake.nix:217-291`) is built by the zw3rk Hydra after the merge, as a job of
      `hydraJobs` (:593); its options `-shared -o libsimplex.dll libsimplex.dll.def` (:242-252) are those of
      build-lib-windows.sh:54, whose build the internal release runs.
   5. Kotlin, iOS, JNI and SimpleX.h; the start fixture; the app tests and jni-test.java, in which the functions are
      called through the JNI library; the iOS app, linked with the static core, cannot be linked without them;
   6. one run each of android-emu with `armv7a`, desktop-linux and ios-sim, with the apps uploaded;
   7. after the reviews: `chat_model_put_subs_total`, imported through `capi`, in place of the `Storable` instance
      and hsc2hs, with the module renamed from `.hsc` to `.hs` in a commit of its own; the writer's read-back removed;
      `startModel`, `stopModel` and `ModelWriters` (section 3); the put test; every core built again by
      internal-release.yml, as the `capi` stubs are compiled in each core's build;
   8. the cells of section 2 in place of the two versions: the store, the writer's retry, the JNI functions, the
      apps' passes and observations, the stop of rendering, and their tests in one commit; the fixture from CI's patch
      in a commit of its own; for each new cell test, a probe on a branch of its own with the test's rule reversed,
      whose run fails that test;
   9. the controlled phone's data (section 10): the data API in the writers' transactions, the phone's observations
      through `RCRequest` and `RCGet`, the indicator reading the cell in every zone, and the tests of section 10.5.

   `ci-tests`: `/Core model/`, `/Remote session/`, `/previews recorded for the apps/`,
   `/SimpleX chat client/direct tests/multiple users/`, `/Mobile API Tests/`, `/start chat recorded for the apps/`,
   `/Bot API docs/`.

## 10. The controlled phone's data

The model and its C memory are kept on the device that shows the UI. While a desktop controls a phone, the desktop's
writers compute the desktop's cells from the phone's data, and only their calls to the data API, the functions that
they call for local data, are sent over the remote connection.

```mermaid
sequenceDiagram
  participant W as desktop: model writer
  participant S as desktop: session's threads
  participant O as phone: observer of a call
  participant P as phone: any thread
  W->>W: calls the data API in one transaction, aborted at a call not observed
  W->>S: inserts the replica and queues the observation, in one transaction
  S->>O: RCRequest: observe the call
  P->>O: commits a change of the call's TVars
  O->>O: evaluates the call, keeps the newest value of each call
  S->>O: RCGet, a long poll of 10 s
  O->>S: RRUpdate with every pending value
  S->>W: writes the replicas
  W->>W: wakes from retry, writes the cell
```

### 10.1 Types

```haskell
-- src/Simplex/Chat/Remote/API.hs, new module
data DataCall                                           -- a function of the data API with its arguments
  = DCActiveUser
  | DCHiddenUsers
  | DCSubsTotal {userIds :: Set UserId}
  deriving (Eq, Ord, Show)

data DataValue                                          -- the result of a call
  = DVActiveUser {activeUserId :: Maybe UserId}
  | DVHiddenUsers {hiddenUsers :: Map UserId Bool}
  | DVSubsTotal {subsTotal :: SubsTotal}
  deriving (Eq, Show)

data RemoteRequest
  = RQObserve {call :: DataCall}
  | RQDrop {call :: DataCall}
  deriving (Show)

data RemoteReply
  = RPObserving
  | RPDropped
  deriving (Show)

-- src/Simplex/Chat/Remote/Protocol.hs, new constructors and functions
  | RCRequest {request :: RemoteRequest}                -- RemoteCommand
  | RCGet {wait :: Int}
  | RRResponse {response :: RRResult RemoteReply}       -- RemoteResponse
  | RRUpdate {update :: [(DataCall, DataValue)]}

remoteRequest :: RemoteHostClient -> RemoteRequest -> ExceptT RemoteProtocolError IO (Either ChatError RemoteReply)
remoteGet :: RemoteHostClient -> Int -> ExceptT RemoteProtocolError IO [(DataCall, DataValue)]

-- src/Simplex/Chat/Remote/Types.hs
    callReplicas :: TM.TMap DataCall CallReplica,       -- RemoteHostClient, the desktop's replicas
    callRequests :: TQueue RemoteRequest                -- the requests for the session's thread

data CallReplica = CallReplica
  { replicaValue :: TVar (Maybe DataValue),
    replicaReaders :: TVar Int                          -- the writers that hold the call
  }

data RemoteObservation = RemoteObservation              -- the phone's, in RCSessionConnected (Controller.hs)
  { observers :: TVar (Maybe (M.Map DataCall (Async ()))),   -- Nothing after the server's end
    pendingValues :: TM.TMap DataCall DataValue
  }
    updatesAction :: Async (),                          -- RHSessionConnected, after pollAction
```

- JSON forms, derived with `taggedObjectJSON`: a call is `{"type": "activeUser"}`, `{"type": "hiddenUsers"}` or
  `{"type": "subsTotal", "userIds": [1, 2]}`; a value is `{"type": "activeUser", "activeUserId": 1}`,
  `{"type": "hiddenUsers", "hiddenUsers": {"1": false}}` or `{"type": "subsTotal", "subsTotal": ...}`;
  a request is `{"type": "observe", "call": ...}` or `{"type": "drop", "call": ...}`;
  a reply is `{"type": "observing"}` or `{"type": "dropped"}`; an update is a list of `[call, value]` pairs.
  The JSON of `SubsTotal` is derived with `defaultJSON`. `RCRequest`, `RCGet`, `RRResponse` and `RRUpdate` are
  encoded by the derived instances of `RemoteCommand` and `RemoteResponse`, as their other constructors.
- The phone answers a request with `RRResponse`: its reply, or the error of a refused request, in `RRResult`,
  as `RRChatResponse` answers a command. The types of the calls and of their results are plain sum types;
  a writer reads each value with a function that matches its constructor (section 10.2).

### 10.2 The desktop

```haskell
-- src/Simplex/Chat/Model.hs
data SessionCall = SessionCall RemoteHostId SessionSeq DataCall   -- a call in one session of a host
  deriving (Eq, Ord, Show)

type CallsRead = Set SessionCall

data CallNotObserved = CallNotObserved SessionCall

callData :: ChatController -> DataCall -> StateT CallsRead STM DataValue
callData cc@ChatController {currentRemoteHost} call =
  lift (readTVar currentRemoteHost) >>= \case
    Nothing -> lift $ callLocal cc call
    Just rhId -> do
      (sc, v) <- lift $ callReplica cc rhId call
      v <$ modify' (S.insert sc)

callLocal :: ChatController -> DataCall -> STM DataValue
callLocal ChatController {smpAgent, currentUser, usersHidden} = \case
  DCActiveUser -> DVActiveUser . fmap aUserId <$> readTVar currentUser
  DCHiddenUsers -> DVHiddenUsers <$> readTVar usersHidden
  DCSubsTotal userIds -> DVSubsTotal . uncurry SubsTotal <$> getAgentSubsTotal smpAgent (S.toList userIds)

activeUserValue :: DataValue -> STM (Maybe UserId)
activeUserValue = \case
  DVActiveUser userId_ -> pure userId_
  v -> unexpectedValue v

hiddenUsersValue :: DataValue -> STM (Map UserId Bool)
hiddenUsersValue = \case
  DVHiddenUsers hidden -> pure hidden
  v -> unexpectedValue v

subsTotalValue :: DataValue -> STM SubsTotal
subsTotalValue = \case
  DVSubsTotal total -> pure total
  v -> unexpectedValue v

unexpectedValue :: DataValue -> STM a
unexpectedValue v = throwSTM $ userError $ "unexpected data value: " <> show v

callReplica :: ChatController -> RemoteHostId -> DataCall -> STM (SessionCall, DataValue)
callReplica cc rhId call =
  connectedClient cc rhId >>= \case
    Nothing -> retry
    Just (sseq, RemoteHostClient {callReplicas}) -> do
      let sc = SessionCall rhId sseq call
      TM.lookup call callReplicas >>= \case
        Nothing -> throwSTM $ CallNotObserved sc
        Just CallReplica {replicaValue} -> readTVar replicaValue >>= maybe retry (\v -> pure (sc, v))

sessionClient :: ChatController -> SessionCall -> STM (Maybe RemoteHostClient)   -- while the call's session lives

observeRemoteCall :: ChatController -> SessionCall -> IO ()
observeRemoteCall cc sc@(SessionCall _ _ call) = atomically $ do
  client_ <- sessionClient cc sc
  forM_ client_ $ \RemoteHostClient {callReplicas, callRequests} ->
    ifM (TM.member call callReplicas) (addCallReader cc sc) $ do
      replica <- CallReplica <$> newTVar Nothing <*> newTVar 1
      TM.insert call replica callReplicas
      writeTQueue callRequests $ RQObserve call

holdCalls :: ChatController -> CallsRead -> CallsRead -> STM CallsRead
holdCalls cc held callsRead = do
  mapM_ (addCallReader cc) $ S.difference callsRead held   -- replicaReaders + 1
  mapM_ (removeCallReader cc) replaced                     -- replicaReaders - 1; at 0 the replica deleted, RQDrop queued
  S.union callsRead . S.fromList <$> filterM (fmap isJust . sessionClient cc) (S.toList $ S.difference held replaced)
  where
    replaced = S.filter (\sc -> any (replaces sc) callsRead) $ S.difference held callsRead
    replaces (SessionCall rhId sseq call) (SessionCall rhId' sseq' call') =
      rhId == rhId' && sseq == sseq' && sameFunction call call'
    sameFunction call call' = case (call, call') of
      (DCActiveUser, DCActiveUser) -> True
      (DCHiddenUsers, DCHiddenUsers) -> True
      (DCSubsTotal _, DCSubsTotal _) -> True
      _ -> False
```

The session's threads, in `startRemoteHost` of `src/Simplex/Chat/Remote.hs`; `cancelRemoteHost` cancels
`updatesAction` after `pollAction`, and the switch to connected cancels it when the session ended before it, with an
error or a cancel:

```haskell
      bracketOnError (asyncWithUnmask $ \unmask -> unmask $ concurrently_ (pollUpdates remoteHostId rhClient) (sendCallRequests remoteHostId rhClient)) uninterruptibleCancel $ \updatesAction -> do
        void . forkIO $ monitorUpdates rhKey' sseq updatesAction
        withRemoteHostSession rhKey' sseq $ \case
          RHSessionConfirmed _ RHPendingSession {rchClient} -> Right ((), RHSessionConnected {rchClient, tls, rhClient, pollAction, updatesAction, storePath})
          _ -> Left $ ChatErrorRemoteHost rhKey RHEBadState

    monitorUpdates rhKey sseq updatesAction =
      waitCatch updatesAction >>= \case
        Left e | not (isAsyncCancellation e) -> do
          logError $ "remote host updates stopped: " <> tshow e
          cancelRemoteHostSession (Just (sseq, RHSRDisconnected)) rhKey
        _ -> pure ()
    pollUpdates rhId rhClient@RemoteHostClient {callReplicas} = getUpdates 1000000
      where
        getUpdates pause =
          tryAllErrors (liftRH rhId $ remoteGet rhClient 10000000) >>= \case
            Right vs -> atomically (mapM_ writeReplica vs) >> getUpdates 1000000
            Left e@(ChatErrorRemoteHost _ (RHEProtocolError (RPEHTTP2 _))) -> do
              logError $ "remote host update: " <> tshow e
              threadDelay pause
              getUpdates $ min 32000000 $ 2 * pause
            Left e -> throwError e
        writeReplica (call, v) = TM.lookup call callReplicas >>= mapM_ (\CallReplica {replicaValue} -> writeTVar replicaValue $ Just v)
    sendCallRequests rhId rhClient@RemoteHostClient {callRequests} =
      forever $ atomically (readTQueue callRequests) >>= liftRH rhId . remoteRequest rhClient >>= liftEither
```

```mermaid
stateDiagram-v2
  [*] --> Empty: a call read without replica, RQObserve queued
  Empty --> Value: RRUpdate with its value
  Value --> Value: RRUpdate with a newer value
  Empty --> [*]: replaced by the same call with other arguments, readers at 0, RQDrop queued
  Value --> [*]: replaced by the same call with other arguments, readers at 0, RQDrop queued
```

Every replica is removed with its session.

- The writer never waits on the network. At a call without a replica its transaction is aborted with
  `CallNotObserved`; the writer inserts the replica and queues `RQObserve` in one transaction, then runs its
  transaction again, with `retry` until a value is written to the replica. `sendCallRequests`, a thread of the
  session, sends the queued requests in order.
- A writer holds the calls that it read or requested in a session, a `SessionCall` each, until the session ends or
  the call is replaced: a held call is replaced when the writer reads the same function of the data API with other
  arguments in the same session, as `DCSubsTotal` of another set of users. `replicaReaders` is the count of the
  writers that hold the call; at 0 the replica is deleted and `RQDrop` queued, so that the phone computes only
  what the desktop shows. The counts are kept in the writer's successful transaction, from the calls read;
  at a switch to the desktop's own profiles no call is dropped, so no round trip is made at a return to the phone's
  zone.
- The held calls of an ended session are removed from the writer's set in its next successful transaction, with no
  count changed, as the replicas were removed with the session; a new session of the host is another `SessionSeq`.
- The replacement rule assumes one call of each function per writer in a session: a writer that reads several calls
  of one function in separate transactions drops and observes them in turn.
- A transaction is aborted at its first call not observed, so calls are observed one per round trip: three at a
  session's start, `DCActiveUser`, `DCHiddenUsers` and `DCSubsTotal`, each an `RCRequest` round trip followed by
  its value in an `RCGet` response.
- At a failed `RCRequest`, an error of the protocol or the error of a refused request in its `RRResponse`,
  the session is ended by `monitorUpdates`, with the error logged, so that no replica is left without a value.
  The update poll ends the session in the same way at an error of decoding or of the protocol; at a
  network error, `RPEHTTP2`, it logs the error and polls again after a pause of 1 s, doubled at each repeated error
  up to 32 s; the session is ended at a disconnection, as for the event poll.
- A value of another constructor than its call's, which only a faulty phone sends, aborts the writer's transaction
  with an error that shows the value, and the writer logs it and ends.
- `currentRemoteHost` is read in the writer's transaction, so the writer is woken at a switch of the shown host; at a
  session's end, `currentRemoteHost` is cleared in the transaction in which the session is removed
  (`cancelRemoteHostSession`).

### 10.3 The phone

```haskell
-- src/Simplex/Chat/Remote.hs, handleRemoteCommand: RCSend, RCRecv, RCStoreFile and RCGetFile require an active user
      RCRequest {request = req} -> tryAllErrors (processRemoteRequest observation req) >>= lift . reply . RRResponse . eitherToResult
      RCGet {wait = time} -> lift . replyAfter $ RRUpdate <$> handleGet time pendingValues

processRemoteRequest :: RemoteObservation -> RemoteRequest -> CM RemoteReply
processRemoteRequest observation = \case
  RQObserve call -> do
    cc <- ask
    unlessM (liftIO $ observeCall cc observation call) $ throwError $ ChatErrorRemoteCtrl RCEBadState
    pure RPObserving
  RQDrop call -> RPDropped <$ liftIO (dropCall observation call)

observeCall :: ChatController -> RemoteObservation -> DataCall -> IO Bool
observeCall cc RemoteObservation {observers, pendingValues} call = do
  registered <- newEmptyTMVarIO
  mask_ $ do
    a <- asyncWithUnmask $ \unmask -> atomically (readTMVar registered) >>= observe unmask
    added <-
      atomically . stateTVar' observers $ \case
        Just obs | M.notMember call obs -> (True, Just $ M.insert call a obs)
        obs_ -> (False, obs_)
    added <$ if added then atomically (putTMVar registered a) else uninterruptibleCancel a
  where
    observe unmask a =
      unmask (forever $ followChanges cc (lift $ callLocal cc call) (\v -> atomically $ TM.insert call v pendingValues) `catchAny` restart)
        `finally` atomically (modifyTVar' observers $ fmap $ M.update (\a' -> if a' == a then Nothing else Just a') call)
    restart e = do
      logError $ "remote call observer failed: " <> tshow e
      threadDelay 1000000

dropCall :: RemoteObservation -> DataCall -> IO ()        -- the observer removed and cancelled, its pending value deleted
stopObservers :: RemoteObservation -> IO ()               -- in `finally` of the HTTP/2 server: every observer cancelled
handleGet :: Int -> TM.TMap DataCall DataValue -> IO [(DataCall, DataValue)]   -- every pending value, or none after the wait
```

- An observer evaluates its call with `followChanges` over `callLocal` and keeps the newest value in the pending map,
  one per call; the whole map is taken by an `RCGet` in one transaction. While no `RCGet` is pending, no thread that
  processes messages waits for the desktop.
- After each value an observer waits 100 ms, as the writer does (section 3), so that a burst sends at most 10 updates
  and counts at most 10 times a second: the desktop polls again at once after each update, and a poll is answered as
  soon as a value is pending, so the pending map merges only the changes within one round trip.
- The response of `RCGet` is computed inside the streaming body (`replyAfter`): the worker that runs the body is held
  for the wait, and the HTTP/2 server spawns another worker meanwhile (http2 4.2.2, `Server/Worker.hs:124-146`).
- An observer is started and registered under one mask, and it evaluates its call only after its registration,
  so it is registered before `RQObserve` is answered. At a synchronous exception the observer logs it and evaluates
  its call again after 1 s, from no value, so its first value is sent again and no replica stays stale for the
  session. An observer that stops, at a cancel, unregisters itself, unless another observer of its call replaced it.
- `RQObserve` of a call observed, or after the server's end, is refused with `RCEBadState` in `RRResponse`;
  `RQDrop` of a call not observed is answered with `RPDropped`.
- The first value of an observation is sent through `RCGet`, as every later one.

### 10.4 The apps

The desktop's indicator reads the cell in every zone and sends no command:

```kotlin
// K/views/chatlist/ChatListView.kt
@Composable
fun SubscriptionStatusIndicator(click: (() -> Unit)) {
  val t = SubsTotalModel.observe()
  SimpleButtonFrame(click = click, disabled = chatModel.chatRunning.value != true) {
    SubscriptionStatusIndicatorView(subs = t?.subs ?: SMPServerSubs.newSMPServerSubs, hasSess = t?.hasSession == true)
  }
}
```

- A root keeps the zone of its cell's last read, and its value is read as absent while that zone differs from the
  app's, `currentRemoteHost` or 0 (section 1.6); a view then shows no value, as before the first one. The core
  switches its zone before the app: at the end of `/switch remote host`, at the event of a connected session and at
  the event of a stopped one. So the values of another zone are never shown, and the values of the new zone are
  shown at the first pass after the writer writes them, or at once when they were written before the app's switch.
- `getAgentSubsTotal`, `CC.GetAgentSubsTotal` and `CR.AgentSubsTotal` of `SimpleXAPI.kt` and the indicator's
  polling go. iOS is never a controller, so its roots read every cell of a zone other than 0 as absent.
- A desktop without a local profile never sends `/_start`, so its model does not run, and its indicator shows no
  totals of a phone it controls, until the model's start moves to a call of the library.

### 10.5 Tests

In `tests/RemoteTests.hs`, `describe "Core model"` of the remote session suite; the tests with chat clients run with
the model store open, in `withModelStore`, and with compression on both sides:

| Checks | Test |
|---|---|
| the phone's observation | `remoteObservationTest`: a call observed by `observeCall` once, and a second observation of it refused; its first value, then its newest after two contacts, each taken by a poll; nothing returned by a poll without a change, at the end of its wait; after an exception thrown to the observer, its first value sent again and the observer still registered; a cancelled observer unregisters itself, and the call is observed again; no value kept or produced for a dropped call; after `stopObservers`, an observation refused |
| bytes | `remoteUpdateBytesTest`: a poll, and an update of the totals of two users, each at most 512 bytes encrypted, with and without compression |
| the phone's totals in the desktop's cell | `remoteModelSubsTotalTest`: the phone's totals with the zone of remote host 1 in the cell through a new contact, a switch to the desktop's own profiles and back, a deleted contact, and a switch of the active user to a hidden one and back, and the desktop's own totals with the zone 0 in the cell while its profiles are shown and after the session's stop; the phone's observed calls and the desktop's replicas unchanged across the switches of the zone, and equal to the calls of the current users after each switch of the active user |
| a refused observation | `remoteModelRefusedObservationTest`: a replica deleted from the desktop's session while the phone observes its call; the observation requested again and refused as a repeated one, and the session ended on both sides; the desktop's own totals shown in the cell |
| no `RCGet` pending | `remoteModelNoPollTest`: the desktop's update poll cancelled; after the end of the last `RCGet`, 20 messages received by the desktop through the phone; after a new address, one value kept in the phone's pending map, the newest totals, and the desktop's cell unchanged |
| latency | `remoteModelLatencyTest`: the time from the phone's change, sampled every 100 µs, to the desktop's cell; 20 changes of a hidden user's visibility by commands, each a new observation, and 20 changes of the subscriptions by an address created and deleted, each through an observed call, each made after a quiet second, when no pause of either side runs; a burst of 21 address changes made back to back: the writes to the cell, their intervals, and the time from the burst's end to its last change in the cell; 20 switches of the zone, from the command to the zone's totals in the cell; the session's start, from the desktop's output "connected" to the phone's totals in the cell; median, 95th percentile and maximum printed |
