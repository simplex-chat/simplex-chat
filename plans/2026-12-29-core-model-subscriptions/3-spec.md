# Subscription status from the core's model: specification

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Open questions: [questions.md](questions.md).

Paths: `K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`,
`I` is `apps/ios/`, `M` is `src/Simplex/Chat/Model/`.
Line numbers are of simplex-chat master at `e34dc95a4b` and of simplexmq at `3c607d362b`, the commit of cabal.project.

Step 1 is the indicator (R1, R3, R4, R5, R6). Step 2 is the servers summary (R2, R4, R5, R6),
the recommended answer to Q1; the sections mark what belongs to step 2.

## 1. Types

### simplexmq

```haskell
-- src/Simplex/Messaging/Agent/Client.hs: the IO function of :2687-2705 replaced; the only definition
getAgentSubsTotal :: AgentClient -> [UserId] -> STM (SMPServerSubs, Bool)

data SMPServerSubs = SMPServerSubs {ssActive :: Int, ssPending :: Int}
  deriving (Eq, Show, Generic)          -- Eq and Generic are new

-- step 2: Eq and Generic added to the deriving clauses of ServerSessions (Client.hs:2680-2685) and, in
-- src/Simplex/Messaging/Agent/Stats.hs, of AgentSMPServerStatsData, AgentXFTPServerStatsData,
-- AgentNtfServerStatsData and OptionalInt
```

The body reads, in one transaction, the map of `currentSubs` (`TSessionSubs.hs:54-56`),
the `activeSubs` and `pendingSubs` of each session of a counted user (`TSessionSubs.hs:58-64`, sizes only),
the map of `smpClients` (`Client.hs:357`) and the `sessionVar` of the counted users' clients
until the first connected one, as `hasSession` of :2699-2705 does.
The transaction's read set is therefore every value that the result depends on, and nothing else.

### Core, Haskell

```haskell
-- src/Simplex/Chat/Controller.hs, ChatController (:312-362): new fields
usersHidden :: TVar (Map UserId Bool),        -- agent user id -> the user is hidden; every user of the database
modelAsync :: TVar (Maybe (Async ())),        -- the model's writer, and in step 2 its action thread
userServersVersion :: TVar Int,               -- step 2: incremented when a user's servers are saved

-- ChatCommand, StartChat (:393): new field, parsed as " model=on|off", default off
StartChat {mainApp :: Bool, enableSndFiles :: Bool, serviceRequests :: Bool, model :: Bool}
```

```haskell
-- src/Simplex/Chat/Model.hs, module Simplex.Chat.Model: the roots of the model, each one entity with id 0
data SubsTotal = SubsTotal {subs :: SMPServerSubs, hasSession :: Bool}
  deriving (Eq, Show, Generic)

data Root a where
  RSubsTotal :: Root SubsTotal
  RServersSummary :: Root PresentedServersSummary   -- step 2

data ARoot = forall a. ModelValue a => ARoot (Root a)

roots :: [ARoot]                       -- in type id order: the type id of a root is its position
rootTypeId :: Root a -> Word32

-- step 2: actions of the apps; the apps call one generated function per constructor
data ModelAction
  = ServersSummaryShown Bool
  | AppVisible Bool
  deriving (Show, Generic)

runModel :: CM' ()                     -- the writer; in step 2 with the action thread (concurrently_)
countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
  -- the active user's agent id and the agent ids of the users that are not hidden, as Commands.hs:3864
```

```haskell
-- M/Layout.hs, module Simplex.Chat.Model.Layout: the C layout of a Haskell type, used by the writer at run time
-- and by the generator in the tests, so that the four languages share one layout
data Shape
  = SInt                               -- Haskell Int; C int64_t
  | SInt64                             -- Haskell Int64; C int64_t
  | SBool                              -- C uint8_t, 0 or 1
  | SText                              -- Text, and server addresses by their StrEncoding; C chat_model_text
  | STime                              -- UTCTime; C chat_model_time
  | SMaybe Shape
  | SList Shape
  | SRecord Text [(Text, Shape)]       -- Haskell type name; fields in declaration order
  deriving (Eq, Show)

data Layout = Layout {size :: Int, align :: Int}

shapeLayout :: Shape -> Layout
fieldOffsets :: [(Text, Shape)] -> [(Text, Shape, Int)]

class ModelValue a where
  valueShape :: Proxy a -> Shape
  pokeValue :: BlockWriter -> Int -> a -> IO ()   -- the fixed part at the offset; variable data appended to the block
  peekValue :: BlockReader -> Int -> IO a
  -- defaults through GHC.Generics for types of one constructor with selectors;
  -- a sum type has no instance, so a model type with alternatives fails to compile until its layout is designed

encodeBlock :: ModelValue a => a -> IO ByteString   -- pinned; the root at offset 0, padding bytes zero
decodeBlock :: ModelValue a => Ptr Word8 -> Int -> IO a

class ModelSum a where                 -- step 2, for ModelAction: constructors through GHC.Generics
  sumShapes :: Proxy a -> [(Text, [Shape])]          -- constructor names and their fields, in declaration order
  peekSum :: Word32 -> BlockReader -> IO a           -- the constructor's index and its fields as a record
```

Leaf instances: `Int`, `Int64`, `Bool`, `Text`, `UTCTime`,
`ProtocolServer p` (text by `strEncode`, read by `strDecode`), `OptionalInt` (as `SInt`), `Maybe a`, `[a]`.
A value read back that does not parse, such as a server address, fails with an error naming the type and the field:
the store holds only blocks that the writer encoded.

Laws, checked by property tests (section 6), for values whose times have whole nanoseconds:
`decodeBlock (encodeBlock x) == x`; `encodeBlock x == encodeBlock y` exactly when `x == y`; padding bytes are zero.
A time is stored to the nanosecond, finer than the apps read it today (Kotlin `Instant`, Swift `Date`).

### C, handwritten: `M/chat_model.h`

```c
#define CHAT_MODEL_CHUNK_SIZE 65536u

typedef struct { uint32_t type; uint32_t pad; int64_t id; } chat_model_key;            // 16 bytes

typedef struct {                       // one write of a batch
  uint32_t type;
  uint32_t op;                         // CHAT_MODEL_PUT 1, CHAT_MODEL_DELETE 2
  int64_t id;
  uint32_t off;                        // PUT: block offset in the batch's block buffer, a multiple of 16
  uint32_t size;                       // PUT: block size
} chat_model_write;                    // 24 bytes

typedef struct {                       // an entry of a type's index; read by the apps
  int64_t id;
  uint32_t chunk;                      // chunk number in the version
  uint32_t off;                        // block offset in the chunk, a multiple of 16
  uint32_t size;
  uint32_t used;                       // 0 empty, 1 used
} chat_model_entry;                    // 24 bytes

typedef struct {                       // a type's index; the directory of a version is an array of these
  uint32_t chunk;
  uint32_t off;
  uint32_t mask;                       // index capacity - 1; the capacity is a power of two
  uint32_t count;
} chat_model_table;                    // 16 bytes

typedef struct { uint32_t off; uint32_t len; } chat_model_text;                        // UTF-8 at block offset
typedef struct { uint32_t off; uint32_t count; } chat_model_list;                      // elements at block offset
typedef struct { _Alignas(8) int64_t sec; uint32_t nsec; uint32_t pad; } chat_model_time;
```

The directory of a version is the first block of its chunk 0, at offset 0:
`uint32_t typeCount; uint32_t pad[3]; chat_model_table tables[typeCount];`.

### C, generated: `M/chat_model_types.h`

```c
#define CHAT_MODEL_TYPE_SubsTotal 0
#define CHAT_MODEL_TYPE_PresentedServersSummary 1          // step 2
#define CHAT_MODEL_TYPE_COUNT 2

typedef struct { _Alignas(8) int64_t ssActive; _Alignas(8) int64_t ssPending; } chat_model_SMPServerSubs;
typedef struct { chat_model_SMPServerSubs subs; uint8_t hasSession; } chat_model_SubsTotal;
_Static_assert(offsetof(chat_model_SubsTotal, hasSession) == 16, "chat_model_SubsTotal.hasSession");
_Static_assert(sizeof(chat_model_SubsTotal) == 24, "chat_model_SubsTotal");
```

Each record type reachable from the roots has a struct, an assertion per field offset and one of its size.
`chat_model.c` includes the header, so every target of the core checks the generator's layout against its C compiler.

### Kotlin

```kotlin
// K/model/ModelStore.kt, handwritten
object ModelStore {
  fun startWaiter()                    // the waiter thread, section 2
  fun stopWaiter()
  fun swap()                           // on the main thread only
  fun block(type: Int, id: Long): ModelBlock?       // the front's index, read in place
  fun text(b: ModelBlock, off: Int): String
  fun time(b: ModelBlock, off: Int): Instant
}
class ModelBlock(val buffer: ByteBuffer, val base: Int, val size: Int)
abstract class ModelRoot<T>(val type: Int) {
  internal val version = mutableIntStateOf(0)
  protected fun read(decode: (ModelBlock) -> T): T? // reads version first; decodes once per version
}
expect fun isMainThread(): Boolean     // android: Looper.getMainLooper().isCurrentThread; desktop: EventQueue.isDispatchThread()

// K/model/ModelTypes.kt, generated
object SubsTotalModel : ModelRoot<SubsTotal>(TYPE_SubsTotal) {
  val value: SubsTotal? get() = read { b -> readSubsTotal(b, 0) }
}
internal fun readSubsTotal(b: ModelBlock, off: Int) = SubsTotal(
  subs = readSMPServerSubs(b, off + 0),
  hasSession = b.buffer.get(b.base + off + 16) != 0.toByte()
)
internal fun readSMPServerSubs(b: ModelBlock, off: Int) = SMPServerSubs(
  ssActive = b.buffer.getLong(b.base + off + 0).toInt(),
  ssPending = b.buffer.getLong(b.base + off + 8).toInt()
)
object ServersSummaryModel : ModelRoot<PresentedServersSummary>(TYPE_PresentedServersSummary) { val value ... } // step 2
object ModelActions { fun serversSummaryShown(value: Boolean); fun appVisible(value: Boolean) }       // step 2

// K/model/SimpleXAPI.kt, new beside SMPServerSubs
data class SubsTotal(val subs: SMPServerSubs, val hasSession: Boolean)
```

### Swift

```swift
// I/Shared/Model/ModelStore.swift, handwritten
final class ModelStore {
    static func registerWake()         // chat_model_wake_main_queue, then one swap
    static func swap()                 // on the main thread only
    static func block(_ type: Int, _ id: Int64) -> ModelBlock?
}
struct ModelBlock { let base: UnsafeRawPointer; let size: Int }
@MainActor class ModelRoot<T>: ObservableObject {   // objectWillChange is sent at the swap; decodes once per swap
    var value: T? { get }
}

// I/Shared/Model/ModelTypes.swift, generated
@MainActor final class SubsTotalModel: ModelRoot<SubsTotal> { static let shared = SubsTotalModel() }
@MainActor final class ServersSummaryModel: ModelRoot<PresentedServersSummary> { static let shared = ... } // step 2
enum ModelActions { static func serversSummaryShown(_ value: Bool); static func appVisible(_ value: Bool) } // step 2
func readSubsTotal(_ b: ModelBlock, _ off: Int) -> SubsTotal

// I/Shared/Model/AppAPITypes.swift, new beside SMPServerSubs
struct SubsTotal { var subs: SMPServerSubs; var hasSession: Bool }
```

The generated readers return values of the apps' existing types, built with named arguments:
the field names of the Haskell type, which are the JSON keys that these types decode today,
as `defaultJSON` keeps field names (simplexmq `Parsers.hs:142-143`).
A field of the Haskell type that the app type lacks is a compile error of the generated code.
In step 2, the app types gain the fields they lack today (section 5, Q2).

## 2. State machines

### The store

One store per process, in C memory owned by the core. Its state:

```
versions[2]       chunks, the directory, an index per type, the arena's free lists; version-local
front             0 or 1; the version on screen; changed by the main thread under the lock
written           the version of the writer's last batch; the writer's own
exchanged         a swap was made since the writer's last batch; under the lock
changed           keys written by batches since the last swap; under the lock
copy              keys changed in the front and not yet in the back; under the lock, used by the writer
notified          keys of the last swap; the main thread's own, read after the unlock
wakePending       atomic: a wake was posted and its swap has not started
swapRequested     atomic: the main thread found the lock held
wakeSeq           under the wake mutex: posted wakes, for the Kotlin waiter
writerAttached    under the lock: a writer is open; a second chat_model_open fails
```

Writer, one batch: `chat_model_apply(writes, count, blocks, &version)`, a safe call:

```
1. while swapRequested and less than 16 ms passed: sleep 1 ms       -- the request is honoured (H1 of A2)
   if swapRequested: swapRequested = false                            -- the bounded wait ended without a swap
2. lock
3. if exchanged:
     for each key in copy: the front's block copied into the back (a new block, or the back's block reused
       when its capacity fits); a key absent in the front is deleted in the back
     copy = {}; exchanged = false
4. for each write: PUT copies the block into the back, unless the back holds the same bytes (dropped);
     DELETE removes the key's block and index entry in the back, unless absent (dropped)
   each write not dropped: changed += key
5. written = back; unlock
6. if any write was not dropped and not atomic_exchange(wakePending, true):
     lock the wake mutex; wakeSeq += 1; broadcast; unlock          -- the Kotlin waiter
     if mainQueueSwap: dispatch_async_f(main queue, NULL, mainQueueSwap)   -- iOS
```

Main thread: `chat_model_swap()`, never waits:

```
1. atomic_store(wakePending, false)
2. trylock fails       -> atomic_store(swapRequested, true); return -1
                          -- the batch that holds the lock posts a wake after step 5 above, so a new swap follows
3. changed is empty    -> unlock; return 0
4. front = 1 - front; copy += changed; exchanged = true
   notified = changed; changed = {}
   atomic_store(swapRequested, false); unlock; return 1
```

After 1, in the same main-thread turn: the apps read the new front's chunk table, refresh their chunk cache,
and notify the roots of the keys in `notified` (Kotlin: versions raised in one `Snapshot.withMutableSnapshot`;
Swift: `objectWillChange.send()`, after the unlock).

Rules that follow, each a test in section 6:
- A swap is made only with a non-empty changed set, so an older version is never shown again and no change is lost (F3).
- Two swaps always have a batch between them, so the copy set is empty at every swap.
- Each version allocates its own blocks and index entries; the apps resolve an entity by its id in the front's index,
  so a deleted entity reads as absent, and a block reused for another entity is never read for the deleted one
  (F1, R2-3).
- The writer frees chunks only in the back; a dedicated chunk freed and a new one at the same number have
  different chunk ids, so the apps replace their buffer for that number at the next swap (F7).
- The writer runs no Haskell code under the lock: steps 2 to 5 are C, and its Haskell computation precedes the call.
- The main thread takes no mutex but the trylock; the writer's bounded wait is a sleep, not a wait on the main thread.

### Entity lifecycle in one version

```
absent          --PUT-->     present(block, index entry)
present         --PUT same bytes-->  present                      (dropped: not changed)
present         --PUT other bytes--> present(new block if larger capacity, else in place)
present         --DELETE-->  absent                               (block to its free list; index entry removed)
absent          --DELETE-->  absent                               (dropped)
```

Arena of a version: blocks of 16 B × 2^k up to 32 KiB, carved from 64 KiB chunks by a bump pointer and kept on a free
list per size after a free; a block over 32 KiB has a dedicated chunk, freed with the block.
64 KiB chunks are kept while the store exists; compaction is left to the part with many entities.
Index of a type: open addressing over `chat_model_entry`, slot `(uint32)((uint64)id * 0x9E3779B97F4A7C15 >> 32) & mask`,
linear probing, deletion by backward shift as in the A2 spike's `index_del`; rebuilt into a block of double capacity
when `count + 1 > capacity / 2`, and the directory entry updated.

### Writer (Haskell)

```
start (startChatController, mainApp and model):
  chat_model_open(CHAT_MODEL_TYPE_COUNT) fails  -> no writer; the error sent with eToView' (another writer is open)
  first batch: PUT SubsTotal (computed now); step 2: PUT PresentedServersSummary (servers read from the database)
loop:
  last <- the SubsTotal block of `written`, decoded (no lock: only the writer writes; the version is stable)
  event <- atomically:
             TotalsChanged <$> totalsChanged last                -- retry while equal to last
    `orElse` step 2: SummaryShownChanged <$> shownChanged shown  -- retry while (shown and visible) unchanged
    `orElse` step 2: ServersChanged <$> serversChanged st        -- active user or userServersVersion changed
    `orElse` step 2: Tick <$> (shown and visible: readTVar tickVar >>= check)
  TotalsChanged t      -> batch [PUT SubsTotal t]
  SummaryShownChanged  -> when shown and visible: a new registerDelay of 1 s; batch [PUT summary]
  ServersChanged       -> servers read from the database (active user's SMP and XFTP); when shown: batch [PUT summary]
  Tick                 -> a new registerDelay of 1 s; batch [PUT summary]
stop (stopChatController): uninterruptibleCancel of modelAsync; its finally calls chat_model_close
```

```haskell
totalsChanged :: Maybe SubsTotal -> STM SubsTotal
totalsChanged last = do
  user <- readTVar currentUser
  hidden <- readTVar usersHidden
  t <- uncurry SubsTotal <$> getAgentSubsTotal agent (countedUserIds (aUserId <$> user) hidden)
  if Just t == last then retry else pure t
```

A batch is one `encodeBlock` per write, then one `chat_model_apply`;
the summary of an unchanged second is dropped by the store.
A failed read of the servers, as with the database closed in the background, keeps the servers read before
and is logged; the writer continues. The writer's inputs are TVars: the event queue of the design page,
fed at `toView_`, belongs to the first part that applies events.

### Action thread (step 2)

The page's protocol (F5, R2-4, R3-4):

```
start:    mask_: sp <- newStablePtrPrimMVar mvar; chat_model_actions_begin(sp) frees a pointer left by a stopped thread
loop:     mask_: (when no pointer is held: sp <- newStablePtrPrimMVar mvar)
                 n <- chat_model_take_actions(sp, buf, cap)       -- under the queue's lock:
                        actions queued  -> copied to buf, returned; the thread keeps sp for its next wait
                        none            -> sp stored; 0 returned; the thread holds no pointer
          n == 0 -> takeMVar mvar; loop
          each action: atomically (writeTVar summaryShown / appVisible)
main:     chat_model_action(tag, payload, size): under the queue's lock: appended; a stored pointer taken
          and its slot cleared; after the unlock: hs_try_putmvar(-1, sp) once with it
stop:     chat_model_actions_end(): the queue emptied; actions of this part carry no request ids
```

### Kotlin waiter

```
startWaiter (with startReceiver):  the thread "simplex-model-wake"; it first posts one swap to Dispatchers.Main,
                                   which clears a wake left pending without a receiver (a reloaded desktop UI)
loop:                              chat_model_wait(1 s) == 1  -> one swap launched on Dispatchers.Main
stopWaiter (with stopReceiver):    the stop flag set, chat_model_wait_cancel(), the thread joined
```

`chat_model_wait` returns 1 when `wakeSeq` differs from the value the thread saw at its last return, 0 at the timeout
or after `chat_model_wait_cancel`. iOS has no waiter: `chat_model_wake_main_queue` registers the swap callback
and posts one swap, for the same reason.

## 3. Flows

A change of the totals, Android and desktop:

```mermaid
sequenceDiagram
  participant A as Agent (STM)
  participant W as Writer thread
  participant S as Store (C)
  participant T as Waiter thread
  participant M as Main thread
  participant V as Indicator view
  A->>W: a TVar of currentSubs or smpClients written: the writer thread wakes from its STM wait
  W->>S: chat_model_lookup(written): last SubsTotal block
  W->>W: getAgentSubsTotal differs from last; encodeBlock
  W->>S: chat_model_apply (safe call): lock, catch-up, PUT, unlock
  S->>T: wakePending false -> true: wakeSeq + 1, broadcast
  T->>M: swap launched on Dispatchers.Main
  M->>S: chat_model_swap: wakePending false, trylock, exchange, notified
  M->>M: chunk cache refreshed; SubsTotalModel.version + 1 in one snapshot
  V->>M: recomposed: SubsTotalModel.value read from the front, decoded once
```

iOS: the writer's call posts the swap itself; `objectWillChange` follows the unlock.

```mermaid
sequenceDiagram
  participant W as Writer thread
  participant S as Store (C)
  participant Q as Main queue
  participant R as SubsTotalModel
  participant V as SubsStatusIndicator
  W->>S: chat_model_apply
  S->>Q: dispatch_async_f(main queue, swap)
  Q->>S: chat_model_swap returns 1, after the unlock
  Q->>R: objectWillChange.send()
  V->>R: body evaluated after the turn: value read from the front
```

The lock held at a swap:

```mermaid
sequenceDiagram
  participant W as Writer
  participant S as Store
  participant M as Main thread
  W->>S: batch k: lock
  M->>S: chat_model_swap: wakePending false; trylock fails; swapRequested true; -1
  W->>S: batch k: unlock; wakePending false -> true; wake posted
  M->>S: chat_model_swap: trylock, exchange, swapRequested false; 1
  W->>S: batch k + 1: swapRequested false: no wait; lock; catch-up of copy
```

Step 2, the summary opened while the app is visible:

```mermaid
sequenceDiagram
  participant V as Summary view
  participant Q as Action queue (C)
  participant A as Action thread
  participant W as Writer
  participant D as Database
  V->>Q: ModelActions.serversSummaryShown(true)
  Q->>A: hs_try_putmvar with the stored pointer
  A->>A: takeMVar returns; chat_model_take_actions; summaryShown = True
  A-->>W: the writer thread wakes from its STM wait (orElse)
  W->>W: getAgentServersSummary, toPresentedServersSummary with usersHidden
  W->>Q: batch [PUT summary]; then one per second while shown and visible
  V->>Q: ModelActions.serversSummaryShown(false): summaryShown = False, no more ticks
  Note over W,D: servers read from D at the writer's start, at a change of the active user and of userServersVersion
```

A desktop that controls a phone (R5): `chatModel.remoteHostId() != null`, so the indicator and the summary
send today's commands to the phone through `chat_send_remote_cmd_retry`; the phone answers them from its memory
of users and its agent, with `getAgentSubsTotal` of the same definition.

## 4. Protocol and API

### C functions of the core

| Function | Called by | Thread | FFI |
|---|---|---|---|
| `int chat_model_open(uint32_t typeCount)` | writer start | writer | unsafe |
| `void chat_model_close(void)` | writer end | writer | unsafe |
| `int chat_model_apply(const chat_model_write *ws, uint32_t n, const uint8_t *blocks, uint32_t *version)` | writer | writer | safe |
| `const uint8_t *chat_model_lookup(uint32_t version, uint32_t type, int64_t id, uint32_t *size)` | writer | writer | unsafe |
| `int chat_model_swap(void)` | apps | main | JNI, Swift |
| `int chat_model_front(void)` | apps | main | JNI, Swift |
| `int chat_model_chunk_count(int version)` | apps | main | JNI, Swift |
| `char *chat_model_chunk(int version, int n, int *size, int *id)` | apps | main | JNI, Swift |
| `char *chat_model_notified(int *count)` | apps | main | JNI, Swift |
| `int chat_model_wait(int64_t timeout_ns)`, `void chat_model_wait_cancel(void)` | Kotlin | waiter | JNI |
| `void chat_model_wake_main_queue(void (*swap)(void *))` | iOS | main | Swift; `__APPLE__` only |
| step 2: `int chat_model_action(int tag, char *payload, int size)` | apps | main | JNI, Swift |
| step 2: `void chat_model_actions_begin(void *sp)`, `void chat_model_actions_end(void)` | action thread | action | unsafe |
| step 2: `int chat_model_take_actions(void *sp, uint8_t *buf, uint32_t cap)` | action thread | action | unsafe |

`chat_model_chunk` returns the chunk's address, size and id; `chat_model_notified` returns the main thread's list
of `chat_model_key`, valid until its next swap. The apps' declarations use `int`, `char *` and `void` results,
as SimpleX.h's do today, because `scripts/ci/ios-stub-libs.sh:18-24` writes stubs for these three forms only.
The lock is `pthread_mutex_t` with `pthread_mutex_trylock` on POSIX targets, and `SRWLOCK` with
`TryAcquireSRWLockExclusive` on Windows; the wake mutex and its condition are `pthread_cond_t` or
`CONDITION_VARIABLE`. The flags are C11 atomics.

Exports of the functions the apps call (`chat_model_swap` to `chat_model_action`):

| Platform | Where | Change |
|---|---|---|
| Android | flake.nix `libsimplexExports` (:157), `chat_*` | covered by the glob |
| Android aarch64 | flake.nix `-u` list (:430-461) | each name added, as for the foreign exports |
| iOS | `I/SimpleXChat/exported_symbols.txt`, `_chat_*` | covered by the glob; declarations in `I/SimpleXChat/SimpleX.h` |
| Windows | libsimplex.dll.def | each name added |
| Linux, macOS | cabal's shared library | exported as every global symbol |

The prefix `chat_model_` keeps the core library's `chat_` prefix of its C API,
which the Android version script and the iOS export list match.
The checks of `scripts/desktop/build-lib-*.sh:20-22` cover foreign exports only; these are C functions of `c-sources`.

### JNI, `cpp/android/simplex-api.c` and `cpp/desktop/simplex-api.c`

`Java_chat_simplex_common_platform_CoreKt_` + `chatModelSwap`, `chatModelFront`, `chatModelChunkCount`,
`chatModelChunkId(version, n): Int`, `chatModelChunkBuffer(version, n): ByteBuffer` (`NewDirectByteBuffer` over
the chunk), `chatModelNotified(): ByteBuffer?` (over the list, null when empty), `chatModelWait(timeoutNs): Int`,
`chatModelWaitCancel()`; step 2 `chatModelAction(tag: Int, payload: ByteBuffer): Int`.
They are declared in `K/platform/CoreBindings.kt` with seams, as `chatRecvMsgWait` is (:47).

### Actions, step 2

An action is the index of its constructor in `ModelAction` (`ServersSummaryShown` 0, `AppVisible` 1) and a payload:
its fields as a record of the layout below, `Bool` here. The generated app functions write the payload
into a direct buffer (Kotlin) or a local value (Swift) and call `chat_model_action`; the action thread decodes it
with `peekValue`. Fields of other shapes in actions wait for the first action that needs them.

### The start command

`/_start main=on|off [snd_files=on|off] [service_requests=on|off] [model=on|off]`, model off by default.
The main apps send `model=on` from their main start only: Kotlin `ChatController.startChat` (`SimpleXAPI.kt:761`),
iOS `startChat` (`SimpleXAPI.swift:2470`) and the restart of `DatabaseView.swift:472`.
The migration's temporary controllers (`SimpleXAPI.kt:807`, `SimpleXAPI.swift:2504`), the NSE and the SE send it off.
The CLI, bots and the Node.js library (`Core.hs:97`, `api.ts:138`) start with `mainApp` on and without a model.

### Layout rules

| Shape | C | Size | Align | Apps read |
|---|---|---|---|---|
| `SInt`, `SInt64` | `int64_t`, `_Alignas(8)` | 8 | 8 | Kotlin `getLong`, `.toInt()` for `Int`; Swift `Int`, `Int64` |
| `SBool` | `uint8_t` | 1 | 1 | `!= 0` |
| `SText` | `chat_model_text` | 8 | 4 | UTF-8 bytes at block offset `off`, `len` bytes, no terminator |
| `STime` | `chat_model_time` | 16 | 8 | seconds since 1970 (floor), nanoseconds; Kotlin `Instant`, Swift `Date` |
| `SMaybe s` | `uint8_t present`, then `s` at its alignment | `roundUp(roundUp(1, a) + size s, a)` | `a = align s` | the value's bytes zero when absent |
| `SList s` | `chat_model_list` | 8 | 4 | `count` elements at block offset `off`, stride `size s` |
| `SRecord` | struct, fields in order | rounded up to its alignment | max of fields, at least 1 | |

Haskell `Int` is 32 bits on armeabi-v7a and is written sign-extended. `_Alignas(8)` keeps one layout
on every target, 32-bit ARM and i686 included.

A block: the root record at offset 0, then the variable data appended depth first in field order,
each part at its alignment, padding zero, the block's size a multiple of 16. Offsets in a block are relative to
its start, so a block is copied between versions with `memcpy`.

### Generator

| | |
|---|---|
| Input | `roots` and `ModelAction` of `Simplex.Chat.Model`, through `valueShape` of `Simplex.Chat.Model.Layout` |
| Code | `tests/ModelGenerate.hs`: one function per output, from shapes to text |
| Where it runs | the hspec test `/Core model/generated files/`, with `testGenerate` of `tests/APIDocs.hs:160-165` |
| Output | `M/chat_model_types.h`; `K/model/ModelTypes.kt`; `I/Shared/Model/ModelTypes.swift` |
| Check | a changed file fails the run in `checkGeneratedFiles` (`Test.hs:87`); CI's step "Check generated files" fails and uploads the patch, as for the Bot API docs |

The Haskell write and read functions are not generated text: they are the `ModelValue` instances,
derived through GHC.Generics in the library. A committed Haskell module would stop the library from compiling
after a change of a model type, and the generator, in the test suite that depends on the library, could not run.

## 5. Changes by module

### simplexmq

| File | Change |
|---|---|
| `src/Simplex/Messaging/Agent/Client.hs` | `getAgentSubsTotal` in STM (section 1), replacing :2687-2705; `SMPServerSubs` derives `Eq` and `Generic`; step 2: `ServerSessions` derives `Eq` and `Generic` |
| `src/Simplex/Messaging/Agent/Stats.hs` | step 2: `Eq` and `Generic` for the three stats data types and `OptionalInt` |

`foldSessionSubs` and `mapSubs` (`TSessionSubs.hs:256-263`) stay for `getAgentServersSummary` and
`getAgentSubscriptions` (:2735, :2772).

### Core

| File | Function | Change |
|---|---|---|
| `cabal.project`, `scripts/nix/sha256map.nix` | | the simplexmq commit of the fork, then of simplex-chat/simplexmq after its merge |
| `simplex-chat.cabal` | library | modules `Simplex.Chat.Model`, `Simplex.Chat.Model.Layout`; `c-sources: M/chat_model.c`; `include-dirs: M`; test modules `ModelTests`, `ModelGenerate` |
| `src/Simplex/Chat/Controller.hs` | `ChatController`, `StartChat` | fields of section 1 |
| `src/Simplex/Chat.hs` | `newChatController` (:159-272) | `usersHidden` from the users that `agentServers` reads (:302): `agentServers` takes them as a parameter, read once in the same transaction; `modelAsync` and `userServersVersion` created |
| `src/Simplex/Chat/Library/Commands.hs` | `GetAgentSubsTotal` (:3862-3866) | the users' database read removed: `countedUserIds (Just $ aUserId user) <$> readTVarIO usersHidden`; `atomically $ getAgentSubsTotal a ids` |
| | `GetAgentServersSummary` (:3867-3877) | `usersHidden` in place of `getUsers`; the servers' read kept |
| | `CreateActiveUser` (:479-502) | after :501, `usersHidden` gains `(aUserId user, False)` |
| | `setUserPrivacy` (:4578-4586) | after `updateUserPrivacy`, the entry of `user'` set to `isJust (viewPwdHash user')`; hide, unhide, mute and unmute all pass here |
| | `deleteChatUser` (:4592-4602) | after `deleteUserRecord`, the entry removed |
| | `StartChat` (:619-622), parser (:6920-6925) | `model`; passed to `startChatController` |
| | `startChatController` (:253-349) | a fourth parameter `model`; with `mainApp && model`, `runModel` in an async stored in `modelAsync`, unless one runs |
| | `stopChatController` (:390-421) | `modelAsync` cancelled as `cleanupManagerAsync` is (:396) |
| | `APISetUserServers` (:1884-1898) | step 2: `userServersVersion` incremented after `setProtocolServers` |
| `src/Simplex/Chat/Stats.hs` | `toPresentedServersSummary` (:133-187), `countUserInAllStats` (:322-326) | `[User] -> User` replaced by `Map UserId Bool -> UserId` (hidden flags, active agent user id), the same rule; step 2: `Eq` and `Generic` for the ten types |
| `src/Simplex/Chat/Model.hs` | new | section 1: roots, `SubsTotal`, `ModelAction`, `countedUserIds`, `runModel`, the writer and the action thread of section 2, the FFI imports of section 4 |
| `M/Layout.hs` | new | section 1: shapes, layouts, `ModelValue` with generic defaults, leaf instances, `encodeBlock`, `decodeBlock`; step 2: `ModelSum` |
| `M/chat_model.h`, `M/chat_model.c` | new | the store of section 2 |
| `M/chat_model_types.h` | new, generated | section 1 |
| `bots/src/API/Docs/Commands.hs` (:219) | `StartChat` | `OnOffParam "model" "model" (Just False)`; COMMANDS.md and the TypeScript and Python types regenerated by `/Bot API docs/` (Q3) |

The commands that change the hidden flags are exactly those that write `users.view_pwd_hash` or rows of `users`:
`createUserRecordAt` (Commands.hs:496), `updateUserPrivacy` (:4582, :4585), `deleteUserRecord` (:4600);
the store has no other writer of these rows (`Store/Profiles.hs:139`, :308, :323).
Archive import, storage deletion and re-encryption require a stopped chat (:685-690, :3922-3928) and mark the store
changed, after which the apps create a new controller, which reads the users again.

### Android and desktop

| File | Change |
|---|---|
| `K/model/ModelStore.kt` | new, section 1 and 2: chunk buffers per version keyed by chunk number and id; `swap()` and `ModelRoot.read` assert `isMainThread()` with `assert`, checked in desktopTest (Gradle enables assertions in tests); the waiter thread |
| `K/model/ModelTypes.kt` | new, generated |
| `K/platform/CoreBindings.kt` | external functions and seams of section 4 |
| `K/platform/AppCommon.kt` and actuals | `expect fun isMainThread()` |
| `K/model/SimpleXAPI.kt` | `CC.StartChat(mainApp, model)` (:4120, :4319); `apiStartChat(ctrl, model)` (:1152); `startChat` sends `model = true` (:761); `startReceiver`/`stopReceiver` (:856-916) start and stop the waiter; `data class SubsTotal`; step 2: `PresentedServersSummary` gains `allUsersNtf`, `currentUserNtf`, with new `NtfServersSummary`, `NtfTotals`, `NtfServerSummary`, `AgentNtfServerStatsData`; `AgentSMPServerStatsData` gains `_ntfKey`, `_ntfKeyAttempts`, `_ntfKeyDeleted`, `_ntfKeyDeleteAttempts` (Q2) |
| `K/views/chatlist/ChatListView.kt` | `SubscriptionStatusIndicator` (:695-729): with `chatModel.remoteHostId() == null`, `SubsTotalModel.value` (absent: `newSMPServerSubs`, no session); otherwise the loop of today with the remote host. Step 2: the share button (:669-681) reads `ServersSummaryModel.value` when local |
| `K/views/chatlist/ServersSummaryView.kt` | step 2, `ServersSummaryView` (:691-736): local: `ServersSummaryModel.value`, `serversSummaryShown(true)` in a `DisposableEffect` and `false` at its disposal; remote: the loop of today; `resetStats` re-reads nothing locally, as the next tick writes the reset statistics |
| `android/.../SimplexApp.kt` (:99, :122, :141) | step 2: `ModelActions.appVisible` where `isAppOnForeground` changes |
| `desktopMain/.../DesktopApp.kt` (:235, :240) | step 2: `ModelActions.appVisible` where `windowFocused` changes |
| `cpp/android/simplex-api.c`, `cpp/desktop/simplex-api.c` | declarations and JNI functions of section 4 |

`handOffForReload` (`SimpleXAPI.kt:583-587`) sets the controller to null, which stops the receiver and the waiter;
the new UI's waiter posts one swap at its start.

### iOS

| File | Change |
|---|---|
| `I/SimpleXChat/SimpleX.h` | declarations of section 4 |
| `I/Shared/Model/ModelStore.swift` | new: `registerWake` with `chat_model_wake_main_queue`, whose callback calls `MainActor.assumeIsolated { ModelStore.swap() }`; `swap()` and `ModelRoot.value` assert `Thread.isMainThread` with `assert`, checked in debug builds; chunk pointers of the front |
| `I/Shared/Model/ModelTypes.swift` | new, generated |
| `I/SimpleX.xcodeproj/project.pbxproj` | the two files in the app target; the reader tests in SimpleX Unit Tests |
| `I/Shared/Model/AppAPITypes.swift` | `startChat(mainApp:enableSndFiles:model:)` (:30, :234); `struct SubsTotal`; step 2: `PresentedServersSummary` gains `allUsersNtf`, `currentUserNtf`, with `NtfServersSummary`, `NtfTotals`, `NtfServerSummary` (Q2) |
| `I/Shared/Model/SimpleXAPI.swift` | `apiStartChat(ctrl:model:)` (:340-341); `startChat` (:2457-2497) registers the wake before `apiStartChat(model: true)` |
| `I/Shared/Views/Database/DatabaseView.swift` (:472) | `apiStartChat(model: true)` |
| `I/Shared/Views/ChatList/ChatListView.swift` | `SubsStatusIndicator` (:715-771): `@ObservedObject var model = SubsTotalModel.shared`, the task and `getAgentSubsTotal` polling removed |
| `I/Shared/Views/ChatList/ServersSummaryView.swift` | step 2 (:47-79): `ServersSummaryModel.shared`, `serversSummaryShown(true)` in `onAppear` and `false` in `onDisappear`, the timer removed |
| `I/Shared/SimpleXApp.swift` (:67-69) | step 2: `ModelActions.appVisible(phase == .active)` |

`getAgentSubsTotal` and `getAgentServersSummary` of `SimpleXAPI.swift:2238-2252` are removed with their last callers;
their command cases stay in AppAPITypes.swift, as the core keeps the commands.

### Build, CI and docs

| File | Change |
|---|---|
| `flake.nix` (:430-461), `libsimplex.dll.def` | section 4 |
| `docs/contributing/TESTS.md`, "Checks against committed files" | a row: `/Core model/generated files/`, the three generated files, source `roots` in `Simplex.Chat.Model` |
| `scripts/ci/README.md`, core | `/Core model/app fixtures/` among the recording patterns, writing `tests/fixtures/api/model` |
| `scripts/ci/desktop-linux/jni-test.java` | after the chat starts with `model=on`: `chatModelWait`, `chatModelSwap`, `chatModelChunkBuffer` and the `SubsTotal` block read under `-Xcheck:jni` |

## 6. Tests

| Rule | Test | Suite |
|---|---|---|
| R1 | `testModelSubsTotal`: alice with `model=on` connects to bob; the `SubsTotal` read as the apps read it (`chat_model_swap`, the front's index, `decodeBlock`) equals the response to `/get subs total`, with `hasSession`; alice deletes bob: the model's active subscriptions decrease without a command of the apps | core, `/Core model/` |
| R1 | `testModelWritesOnChange`: after the totals settle, no swap for 2 s (`chat_model_swap` returns 0); a new contact: one swap | core |
| R3 | `testHiddenUserSubsTotal`: two users with contacts; the second hidden: `/get subs total` and the model exclude its subscriptions; the hidden user activated: both include them; unhidden, then deleted: excluded again, as today's database rule | core, `/SimpleX chat client/profile tests/` |
| R3 | `countedUserIds` and `toPresentedServersSummary` with a hidden active user, a hidden other user and a visible one | core, unit |
| R4 | `testSubsTotalClosedStore`: after `chatCloseStore`, `/get subs total 1` returns the totals; on master it returns a database error, as it reads the users (Commands.hs:3863) | core, `/Mobile API Tests/` |
| R4 | step 2, `testSummaryServersRead`: two users; the active user's server rows deleted with SQL (`withCCTransaction`): `known` of the summary's servers stays true over three ticks; after `/user` of the other user and back, false | core |
| R5 | `SubscriptionIndicatorRemoteTest`: with `currentRemoteHost` set and recorded responses, the indicator sends `/get subs total` to the host; without it, sends none and reads `SubsTotalModel` (seams) | Kotlin desktopTest |
| R6 | `testStoreSwapSchedules`, each failing without its rule: a swap without changes returns 0 and keeps the front (F3); two writes, a swap, a third write, a swap: both versions hold all three (catch-up); delete A, insert B, a swap: A absent, B read by B's id, also when B's block reuses A's (F1, R2-3); a swap while the writer holds the lock returns -1 and sets the request, and the batch posts a wake (R2-1); after a timed-out request the writer proceeds within 16 ms (R2-1); the notified list is unchanged by a following batch (F4); a block over 32 KiB replaced: its chunk number keeps, its id changes (F7) | core, `/Core model/store/` |
| R6 | `testStoreNoStarvation`: a writer thread making 100 000 batches with `performMinorGC` and `yield` between them, a bound thread swapping on every wake: at most one batch between a requested swap and its success, as the writer waits for it (A2's H1, deterministic) | core |
| R6 | `testStoreConsistentReads`: a record of two equal counters written in each batch; the reader thread reads the front after each swap: always equal | core |
| R6 | `testOneWriter`: a second `chat_model_open` fails; `/_start model=on` on a second controller sends the error event and starts no writer; after `/_stop` of the first, a restart of the second starts its writer | core |
| R6 | layout laws: QuickCheck with `genericArbitrary` (generic-random) for `SubsTotal` and `PresentedServersSummary`: decode after encode is the identity; equal values give equal bytes; padding zero; the generated C assertions compile on every target in the core's builds | core, `/Core model/layout/` |
| R6 | `/Core model/generated files/`: the three files equal the committed ones | core |
| R6 | `/Core model/app fixtures/`: `tests/fixtures/api/model/subs-total.json` and, step 2, `servers-summary.json`: a value covering each shape (absent and present Maybe, empty and long lists, non-ASCII text, a time with nanoseconds), as `{"json": the core's JSON, "block": base64}` | core recording |
| R6 | `ModelReadersTest`: the block of each fixture read by the generated readers equals the JSON decoded into the app type | Kotlin desktopTest |
| R6 | `ModelReadersTests`: the same with `JSONDecoder` | iOS SimpleX Unit Tests |
| R6 | `ModelStoreTest`: with the JNI seams answering from fixture blocks: a swap raises the version of notified roots only; `value` decoded once per version; `swap()` off the main thread fails its assertion | Kotlin desktopTest |
| R6 | `ModelStoreTests`: the same; `objectWillChange` after `chat_model_swap` returns | iOS SimpleX Unit Tests |
| R6 | `testModelSubsTotal` in SnapshotTests: after `waitUntilChatActive`, `SubsTotalModel.shared.value` is set within 10 s | iOS, macOS job with the core |
| R6 | jni-test.java: the model's JNI functions under `-Xcheck:jni` | desktop-linux |
| R2 | step 2, `testModelServersSummary`: `chat_model_action` of `ServersSummaryShown True` and `AppVisible True` from the test: a summary within 1 s, a new block within 2 s after a message; `AppVisible False`: no write for 3 s | core |
| R2 | step 2, `testActionsAcrossStop`: an action queued, the chat stopped and started: the action is not applied by the new thread | core |

The model tests run `sequential`, as the suite runs in parallel (`Test.hs:87`) and the store is one per process.
`testSubsTotalClosedStore` fails on master's handler. The command part of `testHiddenUserSubsTotal` passes on master,
as master's rule is kept; its model part, as every model test, is committed with the interfaces it calls.

## 7. Order of work

Two pull requests: simplexmq, then simplex-chat with both steps (Q1 A).
The simplex-chat one starts as a draft titled `DO NOT MERGE` while cabal.project references the simplexmq fork.

```mermaid
flowchart LR
  Q["simplexmq: STM getAgentSubsTotal,<br>Eq, Generic"] --> C1
  C1["1 users in memory,<br>commands from memory"] --> C2["2 C store, FFI,<br>store tests"]
  C2 --> C3["3 layout, generator,<br>fixtures"]
  C3 --> C4["4 writer, model=on,<br>core tests"]
  C4 --> C5["5 apps: indicator,<br>exports, JNI test"]
  C5 --> C6["6 step 2: actions,<br>summary, apps"]
  C6 --> C7["7 docs, app workflows"]
```

1. simplexmq: `getAgentSubsTotal` in STM; `Eq` and `Generic` derivings. Its CI: the agent tests, unchanged.
2. Core, commit 1: the simplexmq pin; `usersHidden` and its three writers; both commands from memory;
   R3 and R4 tests. `ci-tests`: `/SimpleX chat client/profile tests/`, `/Core model/`.
3. Commit 2: `chat_model.c`, `chat_model.h`, the FFI of the writer's side; the store tests.
4. Commit 3: `Simplex.Chat.Model.Layout`, `ModelGenerate`, the generated files and fixtures from the CI patch;
   the layout laws.
5. Commit 4: the writer, `model=on`, R1 and the one-writer tests; Bot API docs regenerated.
6. Commit 5: Kotlin and iOS indicator, JNI, SimpleX.h, exports, generated app code, app tests, jni-test.java;
   a dispatch of build.yml for the Nix iOS cores and the A7 check of the new C code.
7. Commit 6: step 2 in the core and both apps, with its tests and fixtures.
8. Commit 7: TESTS.md and the CI guide; one run each of ios-sim, desktop-linux and android-emu with `armv7a`,
   the apps uploaded for the owner.
