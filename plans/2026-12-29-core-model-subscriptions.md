# Subscription indicator from the core's model: implementation plan

The subscription indicator is refreshed by each app asking the core every second; each answer reads all users
from the database and passes through JSON. With this change, the core keeps the totals in shared C memory,
updated when the agent's subscriptions change, and the apps read them on their main threads; users see the same
counts, updated as subscriptions change.

The servers summary is a later part; section 8 states the layout rules for nested data that this design keeps open.
The model is core-ui, an internal library on the device that shows the UI: it keeps the state of each zone from the
core's model events and the answers to its requests, and its writer counts the shown zone's totals into the cell.
The core answers the requests and sends the events; neither reads the other's state (section 10).

Paths: `K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, `I` is `apps/ios/`,
`M` is `src/core-ui/Simplex/Core/UI/Model/`. Line numbers are of simplex-chat `e34dc95a4b` and simplexmq `3c607d362b`.
Comments in the code below are for the reader of this plan; the committed code has none.

```mermaid
flowchart LR
  subgraph core["Core, the main library"]
    agent["Agent: currentSubs, smpClients (TVars)"]
    users["usersHidden (TVar), currentUser (TVar)"]
  end
  subgraph ui["core-ui, started by startModel"]
    zones["the state of each zone"]
    writer["the writer of the shown zone's totals"]
  end
  subgraph c["Store, C memory of the core"]
    cell["the totals' cell: state W R C O, its value written in place"]
  end
  subgraph app["App, main thread"]
    pass["a pass per frame: observed cells with C set"]
    root["SubsTotalModel: the decoded value"]
    view["Indicator view, as today"]
  end
  users -->|"model events"| zones
  agent -->|"userSubsTotals, a long poll"| zones
  zones --> writer
  writer -->|"chat_model_put_subs_total: W, write, C, wake if O"| cell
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
    coreUI :: TVar (Maybe CoreUI)                   -- set by startModel

data CoreUI = CoreUI
  { uiController :: UIController,                  -- core-ui's, opaque to the core
    uiRunner :: Async (),                           -- runUI
    ownEvents :: TVar Bool                          -- this device's events go to core-ui, from zone 0's initial data
  }

-- ChatCommand (:393), one new field
  | StartChat {mainApp :: Bool, enableSndFiles :: Bool, serviceRequests :: Bool, model :: Bool}
```

The struct of each entity is defined once, in `chat_model.h` (section 1.3), and only C writes it: a put function per
entity fills the struct and applies it. Haskell calls the function through `capi`: each import is compiled as a C call
under the header's prototype, so a name or a count of parameters that differs from the header fails the build:

```haskell
-- src/core-interface/Simplex/Core/Interface/Types.hs, the interface library (section 10.1)
data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show)

-- src/core-ui/Simplex/Core/UI/Model.hs, core-ui (section 10.1)
data RootType = RTSubsTotal            -- the entities of the model, each with id 0
  deriving (Eq, Show, Enum, Bounded)

rootTypeId :: RootType -> Word32
rootTypeId = \case
  RTSubsTotal -> typeSubsTotal

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_SUBS_TOTAL" typeSubsTotal :: Word32

foreign import capi "chat_model.h value CHAT_MODEL_TYPE_COUNT" rootTypeCount :: Word32
```

- The core-ui library of `simplex-chat.cabal` has `include-dirs: src/core-ui/Simplex/Core/UI/Model`,
  used by the `capi` stubs and by the store's compilation.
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

// core-ui's writer: open and close by runUI; a type's cells written by its one writer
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
  callback queued before the stop can still run a pass, and a write of an observed cell wakes nothing;
  `chat_model_set_rendering(1)` wakes the main thread once when such a write came. The apps call it when they stop
  and resume rendering.
- `chat_model_chunk` returns a chunk's base and size, or NULL; a chunk never moves while the process runs.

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
  bool renderingStopped;               // a seq_cst store by chat_model_set_rendering; a seq_cst load by writers at a wake
  bool wakePending;                    // writers: seq_cst load, then exchange; the pass: STORE, then a seq_cst fence
  lock_t wakeLock;
  cond_t wakeCond;
  int64_t wakeSeq, cancelSeq;          // under wakeLock
  void (*mainQueueWake)(void *);       // under wakeLock; set by the iOS app
  int eventFd;                         // LOAD and STORE, created under wakeLock; Linux, -1 until chat_model_event_fd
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
The JNI functions, in `cpp/chat-model-api.c` of both JNI libraries:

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
wakes nothing (section 2.4); `chat_model_set_rendering(1)` wakes the app once for such writes, and its pass reads the
observed cells with C set.

### 2.4 Wake

`wake()`: if a seq_cst load of `wakePending` is false, a seq_cst exchange of it to true returns false and a seq_cst
load of `renderingStopped` is false, signal the main thread, as now: `wakeSeq` + 1 and a broadcast for the desktop
waiter, the eventfd on Linux, `dispatch_async_f` on Apple. With the writer's seq_cst operation 2 and seq_cst load, and
the pass's store and seq_cst fence, either the writer's load sees the pass's false and it signals, or the pass's loads
see the writer's C. A write of a cell nobody observes never wakes. `chat_model_open`, `chat_model_close` and
`chat_model_observe` do not wake.

While rendering is stopped, a wake leaves `wakePending` set and signals nothing, so an app in the background is not
woken by the writer. `chat_model_set_rendering(1)` stores `renderingStopped` false, then loads `wakePending` and
signals when it is set. These four operations are seq_cst, so the writer's load sees the resume, or the resume's load
sees the writer's `wakePending`, or both: the wake is signalled once or twice, and never lost.

### 2.5 Rules

| Case | Outcome |
|---|---|
| torn read | none: W and R exclude each other |
| writer starved | the C call never waits: a batch stops at a cell being read, and its writer retries from that cell after 1 ms, then 2, 4, 8 and 16 ms; R is held for one decode, or until the next pass after a deferred read, so a write is put off at most about one frame |
| frames stopped with a read deferred: background, screen off, a hidden window | the app's stop of rendering ends the deferred reads, and until it resumes no read waits, also in a frame callback queued before the stop, so writes go on; writes wake nothing until the resume, which wakes once, and its pass reads the changed cells |
| writer cancelled at a stop | the C call never waits, so a cancel never waits for a frame |
| reader starved | a deferred read blocks new writes of its cell, so the cell's update is skipped at most one frame |
| lost change | C is set at a write's end and cleared only by operation 4, while no write can begin; a read left undecoded keeps C |
| lost wake | operation 2 returns O in the step that sets C; a new observer sets O and reads at once; the pass clears `wakePending` with a fence before it loads C; a wake while rendering is stopped keeps `wakePending` set, and the resume signals it |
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
-- src/core-ui/Simplex/Core/UI/Model.hs; E is UnliftIO.Exception; zones and their loops in section 10.3
runUI :: CoreApi m => UIM m ()
runUI = E.bracket (liftIO $ c_chat_model_open rootTypeCount) closeStore $ \case
  0 -> race_ runZones writeShownTotals
  -1 -> logError "chat model is open by another controller"
  r -> logError $ "chat model has another count of types: " <> tshow r
  where
    closeStore r = when (r == 0) $ liftIO c_chat_model_close

writeShownTotals :: MonadUnliftIO m => UIM m ()
writeShownTotals = do
  UIController {zones, shownZone} <- ask
  let shownTotals last_ = do
        zone <- readTVar shownZone
        TM.lookup zone zones >>= maybe retry readTVar >>= \case
          ZoneState {users = ZUKnown d, userSubs = Just totals} -> do
            let shown = (zone, countedSubsTotal d totals)
            when (Just shown == last_) retry
            pure shown
          _ -> retry
      writeNext last_ = do
        shown@(zone, total) <- atomically $ shownTotals last_
        liftIO $ writeSubsTotal 0 zone total
        expired <- registerDelay 100000
        atomically $ (readTVar expired >>= checkSTM) `orElse` (readTVar shownZone >>= checkSTM . (/= zone))
        writeNext (Just shown)
  writeNext Nothing `E.catch` \(e :: E.SomeException) -> logError ("chat model writer stopped: " <> tshow e)

countedSubsTotal :: InitialData -> Map UserId SubsTotal -> SubsTotal
countedSubsTotal InitialData {activeUserId, hiddenUsers} totals =
  M.foldl' addSubsTotal (SubsTotal (SMPServerSubs 0 0) False) $ M.restrictKeys totals $ countedUserIds activeUserId hiddenUsers
  where
    addSubsTotal (SubsTotal (SMPServerSubs a p) s) (SubsTotal (SMPServerSubs a' p') s') = SubsTotal (SMPServerSubs (a + a') (p + p')) (s || s')

countedUserIds :: Maybe UserId -> Map UserId Bool -> Set UserId
countedUserIds activeId = maybe id S.insert activeId . M.keysSet . M.filter not

writeSubsTotal :: Int64 -> Zone -> SubsTotal -> IO ()
writeSubsTotal eid zone SubsTotal {subs = SMPServerSubs {ssActive, ssPending}, hasSession} = tryPut 1000
  where
    tryPut pause = do
      r <- c_chat_model_put_subs_total eid (fromIntegral ssActive) (fromIntegral ssPending) (if hasSession then 1 else 0) (fromMaybe 0 zone)
      when (r < 0) $ E.throwIO $ userError $ "chat_model_put_subs_total returned " <> show r
      when (r == 0) $ threadDelay pause >> tryPut (min 16000 $ 2 * pause)

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt
foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()
foreign import capi safe "chat_model.h chat_model_put_subs_total" c_chat_model_put_subs_total :: Int64 -> Int64 -> Int64 -> CInt -> Int64 -> IO CInt

-- src/Simplex/Chat/Model.hs, the core
startModel :: CM' ()
startModel = do
  ChatController {coreUI, remoteHostSessions, currentRemoteHost} <- ask
  E.mask $ \restore -> do
    uiController <- liftIO newUIController
    ownEvents <- newTVarIO False
    registered <- newEmptyTMVarIO
    uiRunner <- async . restore $ atomically (readTMVar registered) >> runCoreM (runReaderT runUI uiController)
    started <- atomically $
      readTVar coreUI >>= \case
        Just _ -> pure False
        Nothing -> do
          writeTVar coreUI $ Just CoreUI {uiController, uiRunner, ownEvents}
          sessions <- readTVar remoteHostSessions
          forM_ [rhId | (RHId rhId, (_, RHSessionConnected {})) <- M.assocs sessions] $ onZoneStarted uiController . Just
          readTVar currentRemoteHost >>= onShownZone uiController
          True <$ putTMVar registered ()
    unless started $ uninterruptibleCancel uiRunner

stopModel :: ChatController -> IO ()
stopModel ChatController {coreUI} = atomically (swapTVar coreUI Nothing) >>= mapM_ (uninterruptibleCancel . uiRunner)

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)
```

Batches of several writes, in the zone of a remote host or in zone 0, are tested by the store's C program (section 7).

- core-ui owns the store: `runUI` opens it once and, only when the open returned 0, closes it at its end, as the C
  close is unconditional and a controller whose open was refused must not close the store of the controller that
  holds it. The writer only applies. The rule of one controller stays in C: `writerOpen` refuses a second open with
  -1, and that controller's `runUI` ends.
- `startModel` and `stopModel` are in `Simplex.Chat.Model` of the core; `startChatController` calls `startModel`, and
  `stopChatController` calls `stopModel` before it disconnects the agent (section 4.2). `stopModel` cancels the
  runner, and the bracket of `runUI` closes the store.
- The start runs masked, so a cancel during it is raised once `coreUI` holds the runner that the stop cancels; the
  runner runs with the mask of the code that started the model. The runner waits for the transaction that registers
  it, which registers it only while `coreUI` is empty: of two starts at once, one registers its runner, and the other
  cancels its own, which never opened the store. The connected sessions' zones and the shown zone are given to the new
  core-ui in the transaction that registers it, so a session that starts or ends later reaches it through `coreUI`
  (section 10.4).
- One thread, one STM transaction per change. In the transaction, the writer reads the shown zone and its state;
  `retry` is called while the zone lacks its users or its totals, or while the counted totals equal the last ones;
  the STM runtime runs the transaction again after a write of any variable read.
- The writer keeps the totals it wrote last in its loop, starting empty, so its first transaction writes the totals.
  After a restart, a write of the bytes already stored is dropped by `chat_model_apply`, with no change and no wake.
- After each write the writer waits 100 ms before its next transaction, so that a burst of changes, such as the
  subscriptions of thousands of connections at a start, is counted once per 100 ms and not once per change. The wait
  is ended by a change of the shown zone, so that the newly shown zone's totals are written at once, from its state,
  without a request.
- A write refused while the main thread reads the cell, a result of 0, is retried by `writeSubsTotal` until it is done:
  the retry from the busy cell, which for this writer is its one cell. The pause starts at 1 ms and doubles at each
  refusal up to 16 ms, about one frame, so that a read held for a frame costs a few retries. The pause is a
  `threadDelay`, which a cancel interrupts. The 100 ms interval follows the write that is done.
- `runUI` logs a refused open as what it is: -1, the store open by another controller; -2, a store of another
  count of types.
- `chat_model_put_subs_total` zeroes the struct before it fills it, as the store compares values byte for byte,
  padding included; the value is the struct, 24 bytes, in a 32-byte block.
- The writer's value is the zone and its totals: the shown zone, read in the transaction, is the zone of the put,
  0 for the local profiles, so the totals are written again at a switch of the zone even when they are equal, and
  the apps read a cell of another zone as absent (section 1.6).
- On a synchronous exception, such as a negative result of `chat_model_put_subs_total`, the writer logs it and
  ends, and `runUI` ends with it: `race_` cancels the zones' loops, and the bracket closes the store. It stays ended
  until the next stop and start of the chat. A writer that continued after a failed write would retry it at once,
  without an STM wait. The cancel at a stop is an asynchronous exception, which is not caught by the `catch` of
  UnliftIO, and nothing is logged.
- `countedUserIds` is the rule of the removed `/get subs total` (`Commands.hs:3864`): the active user, and every user
  without a view password.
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

Where the C code is built: the store's C file, in the folder of core-ui's module `Simplex.Core.UI.Model` (section 10.1),
is added to that module's compilation with Template Haskell, in place of `c-sources`:

```haskell
{-# LANGUAGE TemplateHaskell #-}
module Simplex.Core.UI.Model (...) where
...
$(do
    addForeignFilePath LangC "src/core-ui/Simplex/Core/UI/Model/chat_model.c"
    mapM_ addDependentFile ["src/core-ui/Simplex/Core/UI/Model/chat_model.c", "src/core-ui/Simplex/Core/UI/Model/chat_model.h"]
    pure [])
```

A file added with `addForeignFilePath` "will be compiled and linked to the object for the current module"
(template-haskell, `addForeignSource`): GHC compiles it to a temporary object within the module's compilation.
The component's options are passed to that compilation, as to every module, and the name of its object is unchanged.
Placements of the C file:

| Placement | Cost |
|---|---|
| `addForeignFilePath` in `Simplex.Core.UI.Model` of core-ui | a Template Haskell splice, as in many modules of the core; the options of `cabal build`'s command line reach core-ui, so the desktop scripts name the final library after the build (section 10.1) |
| `c-sources` of simplex-chat | Cabal compiles each C file in a GHC run with the package's options (`sourcesGhcOptions` from `componentGhcOptions`, whose `ghcOptExtra` is the package's `ghc-options`, Cabal `Distribution/Simple/GHC/Internal.hs`), here `-shared -o libsimplex.so` (`flake.nix:325`, 414-415) and `-shared ... -o libsimplex.dll libsimplex.dll.def` (`flake.nix:242-251`, the flag `windows_dll`): the object is written to the library's name |
| a local package with the C file | the costs of core-ui's placement, and those of a package |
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
        coreUI <- newTVarIO Nothing
        ...
      agentServers :: DB.Connection -> [User] -> ChatConfig -> NonEmpty PresetOperator -> RandomAgentServers -> IO InitialAgentServers
      agentServers db users ChatConfig {...} presetOps as = do   -- its read of users (:302) removed
```

`GetAgentSubsTotal` (`/get subs total`, `Controller.hs:725`), undocumented and no longer sent by the apps, is removed
with `CRAgentSubsTotal` (:987), its handler and parser (`Commands.hs:3867-3870`, :7308), its view (`View.hs:335`) and
its entries in the Bot API docs' lists (`bots/src/API/Docs/Commands.hs:488`, `Responses.hs:137`); its tests test the
model's functions instead (section 7).

The active user and `usersHidden` change together with the model events of section 10, each event in the
transaction of its change, so the events follow the changes in order. The helpers, in the `where` of
`processChatCommand`:

```haskell
    setCurrentUser :: Maybe User -> CM ()
    setCurrentUser user_ = do
      cc@ChatController {currentUser} <- ask
      atomically $ writeTVar currentUser user_ >> onActiveUser (Frontends cc) Nothing (aUserId <$> user_)
    setUserHidden :: User -> CM ()
    setUserHidden user = do
      cc@ChatController {usersHidden} <- ask
      let (uId, hidden) = hiddenEntry user
      atomically $ modifyTVar' usersHidden (M.insert uId hidden) >> onUserHidden (Frontends cc) Nothing uId hidden
    deleteUserHidden :: User -> CM ()
    deleteUserHidden user = do
      cc@ChatController {usersHidden} <- ask
      atomically $ modifyTVar' usersHidden (M.delete $ aUserId user) >> onUserDeleted (Frontends cc) Nothing (aUserId user)
```

| Function of Commands.hs | Change |
|---|---|
| `CreateActiveUser` (:479-502) | `setUserHidden user`, then `setCurrentUser $ Just user` in place of `atomically . writeTVar u $ Just user` (:501) |
| `APISetActiveUser` | `setCurrentUser $ Just user''` in place of `chatWriteVar currentUser $ Just user''` |
| `setUserPrivacy` (:4578-4586): hide, unhide, mute and unmute | `setUserHidden user'` in both branches, after `withFastStore' (`updateUserPrivacy` user')` |
| `deleteChatUser` (:4592-4602) | `deleteUserHidden user` after `withFastStore' (`deleteUserRecord` user)` (:4600); `setCurrentUser Nothing` in place of `chatWriteVar currentUser Nothing` |

The other writes of `currentUser` keep the active user's id: in `SetClientService`, `APISetUserUIThemes`, the profile's
update, `setUserPrivacy` and `presentUserBadgeToContacts`.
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

For a running chat, the result is `CRChatRunning`, and the model is not started. The apps start a stopped chat only
with `model=on` (sections 4.4, 4.5), so a running chat of the apps has its model.

`startChatController` (:253-349), `Bool -> Bool -> Bool -> CM' (Async ())`,
now `Bool -> Bool -> Bool -> Bool -> CM' (Async ())`, its fourth parameter `model`.
In `start` (:273-293), in the `mainApp` branch after `startCleanupManager` (:286):

```haskell
          when model startModel
```

As `startCleanupManager` (:311-317) does, a running model is kept: when `coreUI` holds a core-ui, `startModel`
(section 3) cancels the runner it made, before that runner opens the store. Of two controllers, the one whose open `chat_model_open` refuses has a core-ui whose `runUI` ended.
In `Core.hs:97`, the new argument is `False`.

`stopChatController` (:390-421): `stopModel` (section 3), with the controller bound by an as-pattern, before
`disconnectAgentClient smpAgent` (:394), so that no batch is written while the agent disconnects:
the indicator shows the totals of the time before the stop, as today's apps stop asking when the chat stops
(`ChatListView.kt:702`, `ChatListView.swift:751`). The store is closed by the bracket of `runUI`, before the
runner's cancel is complete (`uninterruptibleCancel`).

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

`bots/src/API/Docs/Commands.hs:219`: `model` is a hidden parameter of `StartChat`, as `server_` is of
`APICreateMyAddress`, so COMMANDS.md and the generated TypeScript and Python types are unchanged, and so are the
Node.js and Python libraries, which build their start command from these types: `model=on` is sent by the apps alone.

`simplex-chat.cabal`: the libraries of section 10.1; the library module `Simplex.Chat.Model`; the two C files in
`extra-source-files`; the test module `ModelTests`.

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

The five functions of section 1.6 are in `cpp/chat-model-api.c`, which both `CMakeLists.txt` add to the sources of
`app-lib`; `cpp/android/simplex-api.c` has `chatModelEventFd`, and `cpp/desktop/simplex-api.c` has `chatModelWait` and
`chatModelWaitCancel`. Both `CMakeLists.txt` add core-ui's `src/core-ui/Simplex/Core/UI/Model` to the include
directories of `app-lib`, so the JNI files include `chat_model.h`:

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

`cpp/chat-model-api.c` includes `<jni.h>` and `chat_model.h`, and allocates nothing with `<stdlib.h>`, which the
Android file avoids (`cpp/android/simplex-api.c:9`).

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
reads the cell in every zone; its body is in section 10.7.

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
#include "../../../src/core-ui/Simplex/Core/UI/Model/chat_model.h"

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
`-I src/core-ui/Simplex/Core/UI/Model`, for the types of these prototypes. The stubs of `chat_model_observe` and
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
a PBXFileReference with the path `../../src/core-ui/Simplex/Core/UI/Model/chat_model.h` from the project's directory,
in the Headers phase of SimpleXChat with the attribute Public, as `SimpleX.h` (:130).

`scripts/ci/packages_release.py:78`: `src/core-ui/Simplex/Core/UI/Model/chat_model.h` joins the "ios" list,
as Swift compiles it, with a case in `scripts/ci/test_packages_release.py` that a change of the header prints the ios
scope.

### 4.6 Exported C functions per platform

| Function | Called by | Android `libsimplex.so` | iOS SimpleXChat | Linux, macOS | Windows `libsimplex.dll` |
|---|---|---|---|---|---|
| `chat_model_observe` | JNI `chatModelObserve`, Swift | `chat_*` of the version script (flake.nix:157) | `_chat_*` (exported_symbols.txt); SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_unobserve` | JNI `chatModelUnobserve`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_pass_begin` | JNI `chatModelPassBegin`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_pass_end` | JNI `chatModelPassEnd`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_set_rendering` | JNI `chatModelSetRendering`, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_chunk` | the JNI functions, Swift | as above | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `chat_model_event_fd` | JNI `chatModelEventFd`, Android | as above | | Linux only, global | |
| `chat_model_wait` | JNI `chatModelWait`, desktop | as above | | all global | libsimplex.dll.def |
| `chat_model_wait_cancel` | JNI `chatModelWaitCancel`, desktop | as above | | all global | libsimplex.dll.def |
| `chat_model_wake_main_queue` | Swift | | `_chat_*`; SimpleX.h; `__APPLE__` only | | |

- The aarch64 library takes the core's objects from archives, whose members are linked only when referenced,
  so the foreign exports of `Mobile.hs`, referenced by nothing, are listed with `-u` (flake.nix:425-461).
  The store needs no such entry: `startChatController` calls `startModel`, which calls `newUIController` and
  `runUI`, so the member of `Simplex.Core.UI.Model` in core-ui's archive, which holds the store's object, is linked,
  and the version script makes `chat_*` global (flake.nix:157), which lld keeps under `--gc-sections`
  (flake.nix:421).
- On Linux and macOS, the desktop's core is a shared library per Haskell library, so the store's functions are
  defined in core-ui's library beside libsimplex, a dependency of it. The JNI library finds them through
  libsimplex's dependencies on Linux, and is linked with core-ui's library on macOS, whose linker requires every
  symbol at the link (`CMakeLists.txt`).
  The JNI files' note to add each new function to libsimplex.dll.def and flake.nix (`cpp/desktop/simplex-api.c:26-31`)
  is followed for the .def file.
- The checks of the desktop build scripts compare the foreign exports of `Mobile.hs` with libsimplex.dll.def and
  flake.nix (`build-lib-windows.sh:20-22`, `build-lib-mac.sh:23-25`, `build-lib-linux.sh:25-27`); the store's functions
  are C functions, outside these checks.

## 5. What stays on today's path

- `GetAgentSubsTotal` is removed (section 4.2): the apps no longer send it, also while a desktop controls a phone
  (section 10.7). `GetAgentServersSummary` and the servers summary are unchanged.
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

The cell's tests are a C program, `tests/cbits/chat_model_test.c`, which includes `chat_model.c` and runs its
internal functions, with blocks of two equal 64-bit values; the store holds no code for tests. CI builds it with
ThreadSanitizer and runs it in build-linux (`scripts/ci/chat-model-test.sh`, step "Test the model store in C"), so a
data race that a run reaches fails it. Each check failed with its rule reversed in a probe in CI, when the tests ran
through FFI (section 9):

| Checks | Test | Suite |
|---|---|---|
| operations 1 to 4 | `test_write_begin_end`: 1 in Free gives W; 2 sets C and returns O; an observe reads the cell at once; 3 in Free opens a read; 1 is refused while R is set; 4 clears R and C | C |
| a read that waits | `test_read_deferred`: a pass meets W: no read, 1 returned, W, R, C and O set; the next pass keeps it deferred; 2 gives Reading, and 1 is refused; the next pass decodes the value, and R and C are cleared | C |
| a batch stops at a busy cell | `test_batch_stops_at_busy_cell`: three cells, the second's read open: a batch of the three returns 1, the first written and the third not; after the read, the batch from the busy cell returns 2 | C |
| stop observing while a read waits | `test_unobserve_deferred`: a second view's observe of a cell being written waits; both views stop; a pass keeps the read deferred while W is set; 2 returns 0, as O is clear; the next pass clears R without a read, and C stays | C |
| stop rendering | `test_stop_rendering`: two deferred reads, one with W still set and one whose write ended: `chat_model_set_rendering(0)` clears R on both and keeps C; a write then begins, and a pass meeting it neither reads nor defers, C kept; after `chat_model_set_rendering(1)`, a pass reads both, and a pass meeting W defers again | C |
| invalid batches | `test_invalid_writes`: a PUT of 0 bytes, of 32 769 bytes, of id 1 or of an unknown type, and a batch whose second write is invalid, each refused with -1 and nothing written; a PUT of 32 768 bytes written | C |
| observe | `test_observe_reads`: a second observe of a cell with C clear reads it; after both stop, a new observe reads it at once | C |
| count of observers | `test_observers_count`: O is kept after one of two views stops; a change is read; after the last stop O is cleared and a change is not read; a stop at a count of 0 returns -1; an unknown cell returns -1 | C |
| observe before the open | `test_observe_before_open`: a stop before the store exists returns -1; an observe creates it and reads an absent value; after `chat_model_open`, the totals' write sets C and O, and a pass reads them | C |
| equal writes and deletes | `test_equal_write_and_delete`: an equal PUT leaves C clear; a DELETE sets C and reads as absent; a DELETE of an absent value leaves C clear; an equal PUT of zone 7 sets C and is read with zone 7, and its repetition leaves C clear; a DELETE of an absent value of zone 7 in zone 0 sets C and is read with zone 0 | C |
| the decode's budget | `test_pass_end_decoded`: three changed cells, `chat_model_pass_end(1)`: the first's C cleared, the others' kept; the next pass opens them first, then the first, changed again | C |
| concurrency | `test_concurrent_writer_and_reader`: a writer thread applies 2 000 values of 32 KiB, each retried after 100 µs while its cell is read; the main thread runs a pass at each return of `chat_model_wait`: every 8-byte word of a value read is equal, and no value is lower than the previous one; the last is read; ThreadSanitizer checks every access of both threads | C |
| wake | `test_wake_event_fd`: an unobserved write and an observe leave the eventfd at 0; an observed change writes it; a second change before a pass does not; after the last view's stop, a change does not | C, Linux |
| wake while rendering is stopped | `test_no_wake_while_rendering_stopped`: two observed changes while rendering is stopped leave the eventfd at 0 and `wakeSeq` unchanged; the resume writes the eventfd once and raises `wakeSeq` by 1; a change after it writes it; a stop and a resume without a change in between write nothing | C, Linux |
| put | `testPutSubsTotal`: the totals' block is 24 bytes, its 7 bytes after `has_session` zero, and reads back as the totals written; an equal put leaves C clear; while the cell is read, `chat_model_put_subs_total` returns 0, and `writeSubsTotal` does not return within 200 ms; once the read ends, it returns, and a pass reads its totals; the same totals put in zone 7 are read with zone 7 | core, `/Core model/put/` |
| fixture | `/Core model/app fixtures/`: three `SubsTotal` values written by `chat_model_put_subs_total` and each read in a pass; `tests/fixtures/api/model/subs-total.json`, an object with `values`, an array of `{"json": ..., "block": base64}`, the JSON built in the test as `J.object ["subs" .= subs, "hasSession" .= hasSession]`, written with `writeApiFixture` | core recording |
| update on a change | `testModelSubsTotal`: alice with `/_start main=on model=on` connects to bob; the `SubsTotal` read as the apps read it (observe, decode, pass end, stop) becomes equal to the totals counted from the core's own data (`agentSubsTotal`: `countedSubsTotal` of `ownInitialData` and `ownSubsTotals`), with `hasSession`; alice deletes bob: the active subscriptions decrease, without a command | core, `/Core model/writer/` |
| one writer | `testOneWriter`: a second `chat_model_open` returns -1; `/_start model=on` on a second controller: its `runUI` ends; after `/_stop` of the first, a restart of the second runs it and writes its totals | core |
| writer error | `testWriterError`: the test calls `chat_model_close`, then connects a contact: the writer's put returns -2, and the writer and `runUI` end, with `coreUI` kept; after `/_stop` and `/_start main=on model=on`, the cell holds the counted totals | core |
| two starts at once | `testConcurrentStart`: two `startModel` at once on a chat started without the model: the cell holds the counted totals and the registered runner runs; after `stopModel`, `chat_model_open` returns 0, as no runner holds the store | core |
| users counted | `testHiddenUserSubsTotal`: two users with contacts; the second hidden: the model excludes its subscriptions; it made active: the model includes them; unhidden, then deleted: the cell and `usersHidden` match `getUsers` after each command, through the model events of zone 0 | core, `/SimpleX chat client/direct tests/multiple users/` |
| users counted | `countedUserIds`: a hidden active user, a hidden other user, a visible user, no active user | core, unit |
| no database read | `testSubsTotalClosedStore`: after `chatCloseStore`, `userSubsTotals` of zone 0 of the core's instance returns the totals of user 1 | core, `/Mobile API Tests/` |
| events before the initial data | `testEventsBeforeInitialData`, core-ui with a fake core: a user hidden and the active user changed while zone 0's initial data is requested are applied after it, as the cell's totals show | core, `/Core model/core-ui/` |
| zone switch | `testShownZoneSwitch`, core-ui with a fake core: a started zone shown, then zone 0, then the zone again: the cell holds each zone's totals with its zone, and each zone's initial data is requested once | core, `/Core model/core-ui/` |
| a failed request | `testRequestRetried`, core-ui with a fake core: the request of zone 0's initial data fails once, is made again after the pause, and the cell holds the zone's totals | core, `/Core model/core-ui/` |
| a zone's end and new start | `testZoneRestart`, core-ui with a fake core: after a zone's end, its loop makes no request while its totals change; at its new start, its initial data is requested again, and the cell holds its new totals | core, `/Core model/core-ui/` |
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
- -3 at the cap: a type of one cell uses one chunk (section 1.4), so this part's store cannot reach it;
- the desktop's resync of a phone's zone after a failed poll of `RCGet` (section 10.5): a poll fails without the
  session's end only through a fault of the network or of the phone, which no test makes without code for tests in
  the core; its parts are tested: the zone's end and new start in core-ui (`testZoneRestart`), and the phone's
  snapshot, which clears its queue of events (`remotePhoneRequestsTest`).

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
withModelStore test = withMVar modelStoreLock $ \_ -> clearModelStore >> test

clearModelStore :: IO ()                                  -- the store opened, the totals' value deleted in zone 0, closed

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
  parallel (`Test.hs:87`) and the store is one per process. `clearModelStore` deletes the totals' value through the
  store's functions, so each test starts with the value absent in zone 0; each test ends the observations and reads
  it opens, and stops its chats inside the lock.
- The tests of the writer start chat clients, so they are a second `describe "Core model"` of `Test.hs`, in its
  bracket of an SMP server per test, with `around_ withModelStore`; the tests of the put, the fixture and core-ui stay
  outside the bracket.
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
      the flag `windows_dll`, which build-lib-windows.sh sets in the build that the internal release runs.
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
   9. the controlled phone's data: the initial data through `RCRequest`, the changed parts through `RCGet`, and the
      indicator reading the cell in every zone; replaced by step 10;
   10. the model's layers (section 10): the interface library and core-ui, the model events and requests, the remote
       protocol's events and long poll, `/get subs total` removed, and the tests of section 10.8; every core built
       again by internal-release.yml, as the libraries change each core's link (section 10.1).
   11. after the owner's review: the store's test functions, delay and counter removed, and its tests in the C
       program under ThreadSanitizer (section 7); no wake while rendering is stopped (section 2.4); the resync of a
       phone's zone after a failed poll (section 10.5); one model of two starts at once (section 3); `model` hidden
       from the Bot API docs (section 4.2); the JNI model functions in one file (section 4.4).

   `ci-tests`: `/Core model/`, `/Remote session/`, `/previews recorded for the apps/`,
   `/SimpleX chat client/direct tests/multiple users/`, `/Mobile API Tests/`, `/start chat recorded for the apps/`,
   `/Bot API docs/`.

## 10. The model's layers: the core and core-ui

| Layer | Compile unit | Computed from | Where, while a desktop controls a phone | Over the remote protocol |
|---|---|---|---|---|
| 1 agent events | the main library | the agent | the phone | no |
| 2 model events, and the answers to core-ui's requests | the main library | database state and events, without access to model state | the phone's core | every event, in `RREvent`; every request, in `RCRequest` |
| 3 model updates | core-ui | model state, model events and the answers to its requests | only the desktop | no |
| 4 protocol over C buffers with native | core-ui | the model updates | only the desktop | no |

- The boundary between the UI and the core moves inside the core and stays a wall, which the compiler enforces:
  core-ui does not depend on the main library, so none of its modules reads the controller's data, the database,
  an entity cache or the agent; the core never reads model state.
- Requests from core-ui to the core are the class `CoreApi`, one method per request, with one instance, on the core's
  monad `CoreM`; core-ui runs in its own reader monad over it. Events from the core are the class `CoreEvents`, which
  the frontends implement: core-ui now, core-api later. Both classes are in the interface library.
- Calls become data only on the remote path: the phone's core puts each event in the controller's queue, and the
  desktop's remote client sends each request as `RCRequest` and turns each event it receives into a call of core-ui.
- core-ui keeps a state per zone: zone 0, the device's own profiles, from its start; each controlled phone, from its
  session's start to its end. One C buffer for the UI: the cell holds the shown zone's totals, tagged with the zone.

```mermaid
flowchart LR
  subgraph MAIN["main library: the core, layers 1 and 2"]
    AG["1 agent: its subscriptions (TVars)"]
    CMD["user commands: the active user, the users hidden"] --> EV["2 model events"]
    RC["remote client of a phone:<br>every RREvent"]
    INST["CoreApi instance: initialData, userSubsTotals,<br>zone 0: the core's functions,<br>a phone's zone: RCRequest"]
    AG -->|"read in STM"| INST
  end
  subgraph CUI["core-ui library: layers 3 and 4"]
    API["instance of CoreEvents:<br>onActiveUser, onUserHidden, onUserDeleted,<br>onZoneStarted, onZoneEnded, onShownZone"]
    ST["UIController: the state of each zone,<br>the shown zone"]
    LOOP["per zone: initialData, then<br>the loop of userSubsTotals"]
    W["3 writer: counts the shown zone's totals"]
    CB["4 C buffers: the cell, tagged with the zone,<br>written when the value differs"]
    API --> ST
    LOOP --> ST
    ST --> W --> CB
  end
  EV -->|"direct calls, zone 0"| API
  RC -->|"the same calls, the phone's zone"| API
  LOOP -->|"class methods"| INST
```

One change, locally:

```mermaid
sequenceDiagram
  participant U as core-ui
  participant C as core instance
  participant S as C store
  U->>C: initialData of zone 0, a direct call
  C-->>U: the snapshot, with zone 0's events started in the same transaction
  U->>C: userSubsTotals of zone 0, with the totals it holds
  C->>C: waits in STM on the agent until the totals differ from those given
  C-->>U: each user's totals
  U->>U: the zone's state changed, and the writer counts the shown zone's totals
  U->>S: writes the cell with its zone, if the value differs
  U->>U: a pause of 100 ms, then the next userSubsTotals
```

One change, from a controlled phone:

```mermaid
sequenceDiagram
  participant C as phone core
  participant I as desktop core instance
  participant U as desktop core-ui
  I->>U: onZoneStarted with the phone's zone, at the session's start
  U->>I: initialData of the phone's zone
  I->>C: RCRequest RQInitialData
  C-->>I: RRResponse RPInitialData, the controller's queue cleared in the same transaction
  I-->>U: the snapshot, then the remote client starts polling RCGet for the zone's events
  U->>I: userSubsTotals of the phone's zone, with the totals it holds
  I->>C: RCRequest RQUserSubs, a long poll of at most 10 s
  C-->>I: RRResponse RPUserSubs, once they differ from those given, or at the end of the wait
  I-->>U: each user's totals
  U->>U: the state changed, the totals counted and written if they differ, then a pause of 100 ms and the next poll
```

The state of a zone in core-ui:

```mermaid
stateDiagram-v2
  [*] --> Starting: core-ui's start for zone 0, onZoneStarted for a phone
  Starting --> Starting: a model event, its change composed
  Starting --> Known: initialData, the composed change applied to it
  Known --> Known: a model event, applied
  Known --> Counted: the first answer of userSubsTotals
  Counted --> Counted: a model event or an answer of userSubsTotals
  Starting --> [*]: onZoneEnded
  Known --> [*]: onZoneEnded
  Counted --> [*]: onZoneEnded
```

| State | `users` | `userSubs` | the writer, while the zone is shown |
|---|---|---|---|
| Starting | `ZUStarting`: the change of the events since the zone's events started | `Nothing` | waits |
| Known | `ZUKnown`: the initial data, with the events applied | `Nothing` | waits |
| Counted | `ZUKnown` | `Just` the last answer of `userSubsTotals` | writes the counted totals when they differ from those it wrote last |

### 10.1 Libraries and builds

| Library of simplex-chat.cabal | Source directory | Module | Depends on |
|---|---|---|---|
| core-interface | `src/core-interface` | `Simplex.Core.Interface.Types` | aeson, base, containers, simplexmq, stm, unliftio-core |
| core-ui | `src/core-ui` | `Simplex.Core.UI.Model`, with `chat_model.c` and `chat_model.h` in its folder `Simplex/Core/UI/Model`, the C file added by Template Haskell, the folder in `include-dirs` | core-interface, base, containers, mtl, simple-logger, simplexmq, stm, template-haskell, unliftio, unliftio-core |
| the main library | `src` | `Simplex.Chat.Model` and the rest of the core | core-interface, core-ui, and its other packages |

- Each library's modules are named by its folder, `Simplex.Core.Interface` and `Simplex.Core.UI`, so that no module
  name of one library is taken by another.
- The directories are in `src`, so the globs and cache keys of CI, which name `src/**`, cover them; a module's path
  has no hyphen, so the main library's search of `src` reaches neither, and GHC does not compile a second copy of
  a library's module as a module of the main library.
- `cabal-version: 2.0`, the first version with internal libraries; the test suite depends on both libraries.
- Both libraries declare `other-extensions: TemplateHaskell`: Cabal adds GHC's own way, dynamic on macOS and Linux,
  to a component's build only when its stanza declares Template Haskell (`Distribution/Simple/GHC/Build.hs`),
  and the main library's splices read the libraries' dynamic interfaces, also in the iOS simulator core,
  which `scripts/ci/ios-sim/build-core.sh` builds with `shared: False`.
- The options of `cabal build`'s command line and of a package's stanza in cabal.project apply to every component
  of the package, so each desktop script applies the final library's link settings to it alone:

| Script | Before | Now |
|---|---|---|
| build-lib-linux.sh | `-optl-Wl,-soname,libsimplex.so` in `--ghc-options` | `patchelf --set-soname libsimplex.so` after the rename |
| build-lib-mac.sh | `-optl-Wl,-install_name,@rpath/libsimplex.dylib` in `--ghc-options` | `install_name_tool -id @rpath/libsimplex.dylib` after the rename |
| build-lib-windows.sh | `-shared -o libsimplex.dll libsimplex.dll.def` in the package's `ghc-options` | the flag `windows_dll`, under which the main library's `ghc-options` have them |
| CMakeLists.txt of the desktop JNI library, macOS | linked with the RTS and libsimplex | also with core-ui's dylib, which defines the store's functions |

- With the package's options, the Windows build linked `libsimplex.dll` with its `.def` at core-interface, and failed:
  https://github.com/evgeny-simplex/simplex-chat/actions/runs/53146612536/job/164576329613
- Nix sets the link options on the main library's component (`flake.nix`) and builds each library in a derivation of
  its own, so the Nix builds are unchanged; Android and iOS link core-ui's archive into their one library.

### 10.2 Types

```haskell
-- src/core-interface/Simplex/Core/Interface/Types.hs
type Zone = Maybe Int64                                   -- Nothing: the device's own profiles; a remote host's id: its phone

class CoreEvents f where
  onActiveUser :: f -> Zone -> Maybe UserId -> STM ()
  onUserHidden :: f -> Zone -> UserId -> Bool -> STM ()    -- a user added, hidden or shown
  onUserDeleted :: f -> Zone -> UserId -> STM ()
  onZoneStarted, onZoneEnded :: f -> Zone -> STM ()       -- a phone's session
  onShownZone :: f -> Zone -> STM ()

class MonadUnliftIO m => CoreApi m where
  initialData :: Zone -> m InitialData                     -- the snapshot; the zone's events start with it
  userSubsTotals :: Zone -> Map UserId SubsTotal -> m (Map UserId SubsTotal)   -- once they differ from those given, or after 10 s

data InitialData = InitialData {activeUserId :: Maybe UserId, hiddenUsers :: Map UserId Bool}

data SubsTotal = SubsTotal {subs :: SMPServerSubs, hasSession :: Bool}

-- src/Simplex/Chat/Remote/API.hs, the remote protocol only
data RemoteRequest = RQInitialData | RQUserSubs {known :: Map UserId SubsTotal}

data RemoteReply = RPInitialData {initialData :: InitialData} | RPUserSubs {userSubs :: Map UserId SubsTotal}

data ModelEvent
  = MEActiveUser {activeUserId :: Maybe UserId}
  | MEUserHidden {userId :: UserId, hidden :: Bool}
  | MEUserDeleted {userId :: UserId}

newtype ControllerQueue = ControllerQueue (TQueue ModelEvent)   -- its CoreEvents instance puts each event in the queue

modelEvent :: CoreEvents f => f -> Zone -> ModelEvent -> STM ()   -- each event as its call

-- src/Simplex/Chat/Remote/Protocol.hs
  | RCRequest {request :: RemoteRequest}                  -- RemoteCommand
  | RCGet {wait :: Int}
  | RRResponse {response :: RRResult RemoteReply}         -- RemoteResponse
  | RREvent {events :: [ModelEvent]}                      -- every queued event, in order

-- src/Simplex/Chat/Remote/Types.hs
    modelEventsStarted :: TVar Bool,                      -- RemoteHostClient: set once the phone's initial data is received
    modelEventsAction :: Async (),                        -- RHSessionConnected: the poll of RCGet

-- src/Simplex/Chat/Controller.hs
    modelEvents :: TQueue ModelEvent,                     -- RCSessionConnected: the phone's events for the desktop
```

- JSON forms, derived with `taggedObjectJSON`: the requests `{"type": "initialData"}` and
  `{"type": "userSubs", "known": {"1": ...}}`, the replies `{"type": "initialData", "initialData": ...}` and
  `{"type": "userSubs", "userSubs": {"1": ...}}`, the events `{"type": "activeUser", "activeUserId": 2}`,
  `{"type": "userHidden", "userId": 2, "hidden": true}` and `{"type": "userDeleted", "userId": 2}`; `InitialData` and
  `SubsTotal` with `defaultJSON`.
- User ids are the agent's, as the agent counts subscriptions by them (`aUserId`).

### 10.3 core-ui

```haskell
-- src/core-ui/Simplex/Core/UI/Model.hs; the writer and runUI in section 3
data UIController = UIController                          -- exported without its constructor
  { zones :: TMap Zone (TVar ZoneState),
    shownZone :: TVar Zone
  }

data ZoneState = ZoneState
  { users :: ZoneUsers,
    userSubs :: Maybe (Map UserId SubsTotal)
  }

data ZoneUsers
  = ZUStarting (InitialData -> InitialData)               -- the change of the events since the zone's events started
  | ZUKnown InitialData

type UIM m = ReaderT UIController m

instance CoreEvents UIController where
  onActiveUser ui zone activeUserId = changeUsers ui zone $ \d -> d {activeUserId}
  onUserHidden ui zone userId hidden = changeUsers ui zone $ \d@InitialData {hiddenUsers} -> d {hiddenUsers = M.insert userId hidden hiddenUsers}
  onUserDeleted ui zone userId = changeUsers ui zone $ \d@InitialData {hiddenUsers} -> d {hiddenUsers = M.delete userId hiddenUsers}
  onZoneStarted UIController {zones} zone = unlessM (TM.member zone zones) $ TM.insertM zone (newTVar newZone) zones
  onZoneEnded UIController {zones} zone = TM.delete zone zones
  onShownZone UIController {shownZone} = writeTVar shownZone

newUIController :: IO UIController                        -- zone 0 Starting and shown

runZone :: CoreApi m => Zone -> TVar ZoneState -> UIM m ()
runZone zone v = do
  d <- retried . lift $ initialData zone
  atomically $ modifyTVar' v $ \s@ZoneState {users} -> s {users = knownUsers d users}
  forever $ do
    known <- fromMaybe M.empty . userSubs <$> readTVarIO v
    totals <- retried . lift $ userSubsTotals zone known
    atomically $ modifyTVar' v $ \s -> s {userSubs = Just totals}
    threadDelay 100000
  where
    knownUsers d = \case
      ZUStarting changes -> ZUKnown (changes d)
      ZUKnown _ -> ZUKnown d
```

- Each zone's loop requests its initial data once, at its start, then its totals in a loop; each answer is put in the
  zone's state, and the writer counts from the state. A switch of the shown zone writes that zone's totals from its
  state, without a request.
- A zone's events that arrive before its initial data are kept as one composed change of its users, applied to the
  initial data when it arrives: the core starts a zone's events with its initial data (section 10.4), so each of
  them is newer than it, and none is lost.
- `runZones` compares the map of zones with its loops in one transaction: it cancels the loop of a zone that ended,
  or whose state is new, as of a phone that connected again, and starts a loop for each new state; at its end it
  cancels every loop. A loop changes only its own state.
- `retried` logs a failed request and repeats it after 1 s, the pause doubled at each failure up to 32 s; a loop
  keeps its zone until the zone ends.
- The writer waits while the shown zone lacks its users or its totals, so the cell keeps the previous zone's value,
  which the apps read as absent, until the new zone's first totals.

### 10.4 The core

```haskell
-- src/Simplex/Chat/Controller.hs
newtype Frontends = Frontends ChatController

instance CoreEvents Frontends where
  onActiveUser fs zone userId_ = ownEvent fs $ \f -> onActiveUser f zone userId_
  onUserHidden fs zone userId hidden = ownEvent fs $ \f -> onUserHidden f zone userId hidden
  onUserDeleted fs zone userId = ownEvent fs $ \f -> onUserDeleted f zone userId
  onZoneStarted (Frontends cc) zone = withCoreUI cc (`onZoneStarted` zone)
  onZoneEnded (Frontends cc) zone = withCoreUI cc (`onZoneEnded` zone)
  onShownZone (Frontends cc) zone = withCoreUI cc (`onShownZone` zone)

ownEvent :: Frontends -> (forall f. CoreEvents f => f -> STM ()) -> STM ()
ownEvent (Frontends ChatController {coreUI, remoteCtrlSession}) event = do
  readTVar coreUI >>= mapM_ (\CoreUI {uiController, ownEvents} -> whenM (readTVar ownEvents) $ event uiController)
  readTVar remoteCtrlSession >>= \case
    Just (_, RCSessionConnected {modelEvents}) -> event $ ControllerQueue modelEvents
    _ -> pure ()

ownInitialData :: ChatController -> STM InitialData             -- currentUser and usersHidden
ownSubsTotals :: ChatController -> STM (Map UserId SubsTotal)     -- getAgentSubsTotal of each user of usersHidden
waitSubsTotals :: ChatController -> Map UserId SubsTotal -> IO (Map UserId SubsTotal)   -- once they differ, or after 10 s

-- src/Simplex/Chat/Model.hs
newtype CoreM a = CoreM {runCoreM :: CM' a}

instance CoreApi CoreM where
  initialData zone = CoreM $ case zone of
    Nothing -> do
      cc@ChatController {coreUI} <- ask
      atomically $
        readTVar coreUI >>= \case
          Just CoreUI {ownEvents} -> ownInitialData cc <* writeTVar ownEvents True
          Nothing -> retry
    Just rhId -> runOrThrow $ do
      c@RemoteHostClient {modelEventsStarted} <- getRemoteHostClient rhId
      remoteReply rhId c RQInitialData >>= \case
        RPInitialData d -> d <$ atomically (writeTVar modelEventsStarted True)
        r -> throwError $ unexpectedReply rhId r
  userSubsTotals zone known = CoreM $ case zone of
    Nothing -> ask >>= \cc -> liftIO $ waitSubsTotals cc known
    Just rhId -> runOrThrow $ do
      c <- getRemoteHostClient rhId
      remoteReply rhId c (RQUserSubs known) >>= \case
        RPUserSubs totals -> pure totals
        r -> throwError $ unexpectedReply rhId r
```

- The core sends each event of its own data in the transaction of the change (section 4.2), through `Frontends`:
  to its core-ui, once zone 0's initial data started its events, and, on a phone, to the connected controller's queue.
- Zone 0's snapshot and the start of its events are one transaction, so no event older than the snapshot follows
  it, and none newer is lost. `initialData` of zone 0 waits until `startModel` registered the core-ui that requests it.
- The core calls the zones' methods: at a session's start, `onZoneStarted` of the phone's zone, then `onShownZone`,
  as it sets `currentRemoteHost` (`setCurrentRemoteHost` of Remote.hs); at its end, in the transaction that removes
  the session, `onZoneEnded`, and `onShownZone Nothing` when the phone was shown; at `/switch remote host`,
  `onShownZone`.
- A failure of the remote path is thrown by the instance as a `ChatError` exception, which core-ui's loop logs before
  it requests again.

### 10.5 The remote protocol

```haskell
-- src/Simplex/Chat/Remote.hs, the phone; RCSend, RCRecv, RCStoreFile and RCGetFile require an active user
      RCRequest {request = req} -> lift . replyAfter $ RRResponse . eitherToResult <$> tryAllErrors' (processRemoteRequest modelEvents req)
      RCGet {wait = time} -> lift . replyAfter $ RREvent <$> liftIO (handleGet modelEvents time)

processRemoteRequest :: TQueue ModelEvent -> RemoteRequest -> CM RemoteReply
processRemoteRequest modelEvents = \case
  RQInitialData -> do
    cc <- ask
    atomically $ RPInitialData <$> ownInitialData cc <* flushTQueue modelEvents
  RQUserSubs {known} -> do
    cc <- ask
    RPUserSubs <$> liftIO (waitSubsTotals cc known)

handleGet :: TQueue ModelEvent -> Int -> IO [ModelEvent]
handleGet modelEvents time = do
  logDebug $ "Get: " <> tshow time
  expired <- registerDelay time
  atomically $ do
    events <- flushTQueue modelEvents
    waited <- readTVar expired
    events <$ checkSTM (not (null events) || waited)

-- the desktop, in startRemoteHost; cancelRemoteHost cancels modelEventsAction after pollAction
    pollModelEvents rhId rhClient@RemoteHostClient {modelEventsStarted} = do
      cc <- ask
      sessions <- asks remoteHostSessions
      forever $ do
        atomically $ readTVar modelEventsStarted >>= checkSTM
        tryAllErrors (liftRH rhId $ remoteGet rhClient 10000000) >>= \case
          Right events -> atomically $ withCoreUI cc $ \ui -> mapM_ (modelEvent ui $ Just rhId) events
          Left e -> do
            logError $ "remote host model events: " <> tshow e
            atomically $ do
              writeTVar modelEventsStarted False
              whenM (TM.member (RHId rhId) sessions) $
                withCoreUI cc $ \ui -> onZoneEnded ui (Just rhId) >> onZoneStarted ui (Just rhId)
```

- The controller's queue is created with its session in `verifyRemoteCtrlSession`; the phone's `Frontends` put each
  event in it while the session is connected. `RQInitialData` clears it in the snapshot's transaction; `RCGet` takes
  every queued event, in order, once one is queued or its wait ends.
- The desktop's poll of `RCGet` runs with the session and starts once the phone's initial data is received, so it
  receives the events that follow the snapshot, and none older.
- A failed poll may lose the events that the phone took from its queue for it, so the desktop then resyncs the zone:
  in one transaction it clears `modelEventsStarted` and, while the session is registered, ends and starts the phone's
  zone in core-ui, whose new loop requests the initial data again; the poll resumes once that is received, with the
  events that follow it.
- The flag is cleared before the zone's new loop exists, so the flag set by that loop's initial data is never cleared
  after it. The zone's end and new start are one step, so core-ui sees the old state or the new one. The session's end
  removes the session and ends the zone in one transaction too (section 10.4), so a poll that fails as the session
  ends never adds the ended phone's zone again.
- The phone computes its answers to `RCRequest` and `RCGet` inside the streaming body (`replyAfter`): the http2 server
  starts 3 workers and adds one for each streaming response (http2 4.2.2, `Server/Run.hs:33`,
  `Server/Worker.hs:124-146`), so a pending long poll leaves the workers that commands need. The long polls wait
  10 s, within the phone's HTTP/2 timeout of 30 s; the desktop's client has no request timeout.
- `RQUserSubs` carries the totals that core-ui holds for the zone, and the phone answers once its own differ from
  them, or after 10 s.

### 10.6 Failures

| Failure | Handling |
|---|---|
| a request of core-ui, of either zone | logged; repeated after 1 s, the pause doubled up to 32 s |
| a poll of `RCGet` | logged; the phone's zone resynced: its initial data requested again, as a request of core-ui, and the poll resumed once it is received |
| a write of the store | the writer logs it and ends, and `runUI` with it (section 3) |
| the session's end | the phone's zone ends in core-ui and its loop is cancelled; the poll is cancelled with the session |
| a phone of an earlier version, without `RCRequest` | its initial data is requested again at each pause, and its zone's totals are not shown; the release that ships this protocol raises the remote minimum versions (section 5) |

### 10.7 The apps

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
  switches its zone, and core-ui's shown zone, before the app: at the end of `/switch remote host`, at the event of a
  connected session and at the event of a stopped one. So the values of another zone are never shown, and the values
  of the new zone are shown at the first pass after the writer writes them, or at once when they were written before
  the app's switch.
- `getAgentSubsTotal`, `CC.GetAgentSubsTotal` and `CR.AgentSubsTotal` of `SimpleXAPI.kt` and the indicator's
  polling go. iOS is never a controller, so its roots read every cell of a zone other than 0 as absent.
- A desktop without a local profile never sends `/_start`, so its model does not run, and its indicator shows no
  totals of a phone it controls, until the model's start moves to a call of the library. A model started while a
  session is connected is given the session's zone and the shown zone when it starts (section 3).

### 10.8 Tests

The tests of core-ui with a fake core are in section 7. In `tests/RemoteTests.hs`, `describe "Core model"` of the
remote session suite; the tests with chat clients run with the model store open, in `withModelStore`, and with
compression on both sides:

| Checks | Test |
|---|---|
| the phone's answers | `remotePhoneRequestsTest`: the initial data of the active user and the hidden users, with the events queued before it cleared; the totals of user 1 at once for empty totals given; a request with the current totals still waiting after 100 ms, and answered once a new contact changes them; events queued by the controller's queue, taken by a poll in their order |
| bytes | `remoteTotalsBytesTest`: a totals request and its reply, with the totals of two users, each at most 512 bytes encrypted, with and without compression |
| the phone's totals in the desktop's cell | `remoteModelSubsTotalTest`: the phone's totals with the zone of remote host 1 in the cell through a new contact, a switch to the desktop's own profiles and back, a deleted contact, and a switch of the active user to a hidden one and back, and the desktop's own totals with the zone 0 in the cell while its profiles are shown and after the session's stop |
| latency | `remoteModelLatencyTest`: the time from the phone's change, sampled every 100 µs, to the desktop's cell; 20 changes of a hidden user's visibility by commands and 20 changes of the subscriptions by an address created and deleted, each made after a quiet second, when no pause of either side runs; a burst of 21 address changes made back to back: the writes to the cell, their intervals, and the time from the burst's end to its last change in the cell; 20 switches of the zone, from the command to the zone's totals in the cell; the session's start, from the desktop's output "connected" to the phone's totals in the cell; median, 95th percentile and maximum printed |
