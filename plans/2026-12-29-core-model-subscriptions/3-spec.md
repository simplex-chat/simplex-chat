# Subscription indicator from the core's model: implementation

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Open questions: [questions.md](questions.md).

This pull request moves the subscription indicator only: R1, R3, R4 and R5 for the indicator, and R6.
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
-- src/Simplex/Chat/Model.hs, new module Simplex.Chat.Model
data SubsTotal = SubsTotal
  { subs :: SMPServerSubs,
    hasSession :: Bool
  }
  deriving (Eq, Show, Generic)

instance ModelValue SMPServerSubs
instance ModelValue SubsTotal

data Root a where                      -- an entity of the model with id 0; its type id is rootTypeId
  RSubsTotal :: Root SubsTotal

data ARoot = forall a. ModelValue a => ARoot (Root a)

roots :: [ARoot]
roots = [ARoot RSubsTotal]

rootTypeId :: Root a -> Word32
rootTypeId = \case
  RSubsTotal -> 0

data ModelWrite
  = MWPut Word32 Int64 ByteString      -- type id, entity id, block
  | MWDelete Word32 Int64
```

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
  default valueShape :: (Generic a, GRecord (Rep a)) => Proxy a -> Shape
  default pokeValue :: (Generic a, GRecord (Rep a)) => BlockWriter -> Int -> a -> IO ()
  default peekValue :: (Generic a, GRecord (Rep a)) => BlockReader -> Int -> IO a

class GRecord f where                  -- GHC.Generics: one constructor with selectors
  gName :: Text
  gFields :: [(Text, Shape)]
  gPoke :: BlockWriter -> [Int] -> f p -> IO ()     -- field offsets from fieldOffsets
  gPeek :: BlockReader -> [Int] -> IO (f p)

shapeLayout :: Shape -> Layout
fieldOffsets :: [(Text, Shape)] -> [Int]
encodeBlock :: ModelValue a => a -> IO ByteString  -- pinned, zero-filled, size a multiple of 16
decodeBlock :: ModelValue a => Ptr Word8 -> IO a
```

A sum type has no `GRecord` instance, so a model type with alternatives does not compile until its layout is designed.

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
  uint32_t pad;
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

// the writer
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

// the Kotlin waiter thread
int chat_model_wait(int64_t timeout_ns);
void chat_model_wait_cancel(void);

#ifdef __APPLE__
void chat_model_wake_main_queue(void (*swap)(void *));
#endif

#endif
```

The Haskell side writes `chat_model_write` and reads `chat_model_entry` at the offsets these assertions fix.

### 1.4 C, inside `M/chat_model.c`

```c
#define CLASS_COUNT 12                 // blocks of 16 B << k, k < 12: 16 B to 32 KiB
#define NO_CHUNK UINT32_MAX

typedef struct { uint8_t *base; uint32_t size; uint32_t id; } chunk;   // id 0: a free entry of the table
typedef struct { uint32_t chunk; uint32_t off; } loc;

typedef struct {
  chunk *chunks; uint32_t nchunks, capchunks;   // by chunk number; chunk 0 holds the directory first
  loc free[CLASS_COUNT];                         // free lists; the link is in the freed block's first 8 bytes
  uint32_t bumpChunk, bumpOff;                   // the 64 KiB chunk being carved
} version;

typedef struct { chat_model_key *keys; uint8_t *used; uint32_t count, mask; } keyset;

static struct {
  lock_t lock;                         // the swap lock: pthread_mutex_t, SRWLOCK on Windows
  lock_t wakeLock;                     // the waiter's mutex
  cond_t wakeCond;                     // pthread_cond_t, CONDITION_VARIABLE on Windows
  version v[2];
  uint32_t typeCount;                  // 0 until the first chat_model_open
  uint32_t front;                      // changed by the main thread under lock
  uint32_t written;                    // the version of the writer's last batch; the writer's own
  bool exchanged;                      // under lock
  bool writerOpen;                     // under lock
  keyset changed, copy;                // under lock
  chat_model_key *notified; uint32_t notifiedCount, notifiedCap;   // the main thread's own
  atomic_bool wakePending;
  atomic_bool swapRequested;
  uint64_t wakeSeq;                    // under wakeLock
  void (*mainQueueSwap)(void *);       // under wakeLock; set by the iOS app
  uint32_t nextChunkId;                // the writer's own; 0 is never given
} store;
```

### 1.5 Generated code, as committed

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

object SubsTotalModel : ModelRoot<SubsTotal>(MODEL_TYPE_SubsTotal) {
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
    static let shared = SubsTotalModel(MODEL_TYPE_SubsTotal) { readSubsTotal($0, 0) }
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

### 1.6 The apps' runtime, handwritten

```kotlin
// K/model/ModelStore.kt
class ModelBlock(private val buffer: ByteBuffer, private val base: Int, val size: Int) {
  fun long(off: Int): Long = buffer.getLong(base + off)
  fun byte(off: Int): Byte = buffer.get(base + off)
}

abstract class ModelRoot<T : Any>(val type: Int) {
  internal val version = mutableIntStateOf(0)
  private var cachedVersion = -1
  private var cached: T? = null
  init { ModelStore.roots[type] = this }
  protected fun read(decode: (ModelBlock) -> T): T? {
    assert(isMainThread())
    val v = version.intValue
    if (v != cachedVersion) { cached = ModelStore.block(type, 0)?.let(decode); cachedVersion = v }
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

@MainActor class ModelRoot<T>: ObservableObject {
    let type: Int
    private let decode: (ModelBlock) -> T
    private var version = 0
    private var cachedVersion = -1
    private var cached: T?
    init(_ type: Int, _ decode: @escaping (ModelBlock) -> T) { ... ; ModelStore.roots[type] = self }
    var value: T? { ... }              // as the Kotlin read: decoded once per version
    func changed() { objectWillChange.send(); version += 1 }
}

// I/Shared/Model/AppAPITypes.swift, beside SMPServerSubs
struct SubsTotal: Codable { var subs: SMPServerSubs; var hasSession: Bool }
```

## 2. The store and its swap

One store per process, created by the first `chat_model_open`. Each version has its own chunks, its own directory,
its own index per type and its own blocks; a block's offsets are relative to the block, so a block is copied
between versions byte for byte. Chunks never move; a chunk is freed only in the back version.

### 2.1 Writer: `chat_model_apply(writes, count, blocks)`, a safe call

1. While `swapRequested` is set and less than 16 ms have passed, sleep 1 ms. Then clear `swapRequested`:
   a requested swap is waited for at most one frame period per request, and a burst of batches never keeps
   the old version on screen.
2. Lock.
3. If `exchanged`: for each key in `copy`, copy the front's block into the back, or delete it in the back
   when the front has none; empty `copy`; clear `exchanged`.
4. For each write: a PUT whose bytes equal the back's block is dropped; any other PUT replaces the block
   (in place when its size class is the same, otherwise in a new block, the old one freed);
   a DELETE of an absent key is dropped; any other DELETE frees the block and removes its index entry.
   The key of each write not dropped is added to `changed`.
5. `written = back`. Unlock.
6. If a write was not dropped and `atomic_exchange(wakePending, true)` returned false:
   lock `wakeLock`; `wakeSeq += 1`; broadcast `wakeCond`; with `mainQueueSwap` set,
   `dispatch_async_f(dispatch_get_main_queue(), NULL, mainQueueSwap)`; unlock `wakeLock`.

### 2.2 Main thread: `chat_model_swap()`, never waits

1. `atomic_store(wakePending, false)`.
2. Try the lock. When it is held: `atomic_store(swapRequested, true)`, return -1.
   The batch holding it posts a wake at its step 6, as the pending wake was cleared at step 1, so a new swap follows.
3. When `changed` is empty: unlock, return 0.
4. `front = 1 - front`; add `changed` to `copy`; `exchanged = true`; copy `changed` into `notified`; empty `changed`;
   `atomic_store(swapRequested, false)`; unlock; return 1.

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
  W->>S: batch k: unlock; wakePending false -> true: wake posted
  M->>S: swap: trylock; exchange; swapRequested false; 1
  W->>S: batch k + 1: no wait; lock; catch-up of copy
```

### 2.3 Rules, each with a test in section 7

- A swap is made only with a non-empty `changed`, so an older version is never shown again.
- Between two swaps there is always a batch, which empties `copy`; no change is lost in either version.
- The apps resolve an entity by its id in the front's index; a deleted entity reads as absent,
  and a block reused for another entity is never read for the deleted one.
- `notified` is written only by the swap; the next batch does not touch it.
- A chunk freed in the back and a new chunk at its number have different ids; the apps replace that buffer
  at the next swap.
- No Haskell code runs under the lock: steps 2 to 5 are C, and the writer's Haskell work precedes the call.
- The main thread takes no mutex but its trylock.

### 2.4 Memory of a version

- Chunk 0 starts with the directory: `typeCount` tables, written when the store is created.
- Blocks of `16 << k` bytes, `k < 12`, are carved from 64 KiB chunks and kept on a free list per size after a free;
  a block of more than 32 KiB has a chunk of its own, freed with the block. 64 KiB chunks stay while the store exists.
- Index of a type: open addressing over `chat_model_entry`; slot
  `(uint32_t)(((uint64_t)id * 0x9E3779B97F4A7C15ull) >> 32) & mask`, linear probing, deletion by backward shift;
  when `count + 1 > (mask + 1) / 2`, rebuilt into a block of double capacity and its table in the directory updated.
  A new index has capacity 16.

### 2.5 The other functions

```c
int chat_model_open(uint32_t typeCount);
// lock; a writer open -> -1; typeCount differs from the store's -> -2;
// no store yet -> both versions created with their directories, front 0, written 1; writerOpen = true; 0
void chat_model_close(void);                      // lock; writerOpen = false; unlock
const uint8_t *chat_model_lookup(uint32_t type, int64_t id, uint32_t *size);
// the writer only: the block in version `written`, without the lock, as only the writer writes it; NULL if absent
char *chat_model_front_block(int type, long long id, int *size);   // the main thread only: the block in the front
int chat_model_front(void);                       // the main thread only
int chat_model_chunk_count(int version);          // the main thread only, for the front
char *chat_model_chunk(int version, int n, int *size, int *id);    // base, size and id; NULL for a free number
char *chat_model_notified(int *count);            // the keys of the last swap, valid until the next swap
int chat_model_wait(int64_t timeout_ns);
// lock wakeLock; unless wakeSeq differs from the value seen at its last return, one timed wait on wakeCond;
// returns 1 when wakeSeq changed, and remembers it; 0 otherwise (timeout or chat_model_wait_cancel)
void chat_model_wait_cancel(void);                // lock wakeLock; broadcast; unlock
void chat_model_wake_main_queue(void (*swap)(void *));
// lock wakeLock; mainQueueSwap = swap; unlock; dispatch_async_f(main queue, NULL, swap) once,
// so a wake left pending before the registration is cleared
```

The flags are C11 atomics; the locks are `pthread_mutex_t` and `pthread_cond_t` on POSIX targets,
`SRWLOCK` with `TryAcquireSRWLockExclusive` and `CONDITION_VARIABLE` on Windows, in a few lines of the file.

## 3. The writer

```haskell
-- src/Simplex/Chat/Model.hs
runModelWriter :: CM' ()
runModelWriter = do
  ChatController {smpAgent, currentUser, usersHidden} <- ask
  liftIO (c_chat_model_open $ fromIntegral $ length roots) >>= \case
    0 -> liftIO $ forever (writeChange smpAgent currentUser usersHidden) `E.finally` c_chat_model_close
    r -> logError $ "chat model is open by another writer: " <> tshow r
  where
    writeChange a currentUser usersHidden = do
      last_ <- lookupRoot RSubsTotal
      t <- atomically $ do
        u <- readTVar currentUser
        t <- currentSubsTotal a usersHidden (aUserId <$> u)
        if Just t == last_ then retry else pure t
      applyWrites . (: []) . MWPut (rootTypeId RSubsTotal) 0 =<< encodeBlock t

currentSubsTotal :: AgentClient -> TVar (Map UserId Bool) -> Maybe UserId -> STM SubsTotal
currentSubsTotal a hiddenVar activeId = do
  hidden <- readTVar hiddenVar
  uncurry SubsTotal <$> getAgentSubsTotal a (countedUserIds activeId hidden)

countedUserIds :: Maybe UserId -> Map UserId Bool -> [UserId]
countedUserIds activeId hidden = maybe id (:) activeId [uId | (uId, False) <- M.assocs hidden, Just uId /= activeId]

hiddenEntry :: User -> (UserId, Bool)
hiddenEntry u@User {viewPwdHash} = (aUserId u, isJust viewPwdHash)

lookupRoot :: ModelValue a => Root a -> IO (Maybe a)
lookupRoot r = alloca $ \sizePtr -> do
  p <- c_chat_model_lookup (rootTypeId r) 0 sizePtr
  if p == nullPtr then pure Nothing else Just <$> decodeBlock p

applyWrites :: [ModelWrite] -> IO ()   -- the array of chat_model_write and one buffer of the blocks, 16-aligned;
                                       -- one call; a result other than 0 is an error naming it

foreign import ccall unsafe "chat_model_open" c_chat_model_open :: Word32 -> IO CInt
foreign import ccall unsafe "chat_model_close" c_chat_model_close :: IO ()
foreign import ccall safe "chat_model_apply" c_chat_model_apply :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "chat_model_lookup" c_chat_model_lookup :: Word32 -> Int64 -> Ptr Word32 -> IO (Ptr Word8)
```

- One thread, one STM transaction per change. The transaction reads `currentUser`, `usersHidden` and the agent's
  `currentSubs` and `smpClients` (section 4.1), so a write of any of them runs it again; it retries while the totals
  equal the stored ones. The first transaction finds nothing stored and writes at once.
- The stored totals are read back from C each time (`lookupRoot`), not kept in the Haskell heap.
- The block is encoded before the C call; the call copies it under the lock (section 2.1).
- `countedUserIds` is the rule of `Commands.hs:3864`: the active user, and every user without a view password.
- The writer starts with the chat when the main app asks for the model, and stops with it (section 4.2).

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
    SubsTotal {subs, hasSession} <- atomically $ currentSubsTotal smpAgent usersHidden (Just $ aUserId user)
    pure $ CRAgentSubsTotal user subs hasSession
```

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

These are the only writers of `users` rows: `createUserRecordAt` (:496), `updateUserPrivacy` (:4582, :4585),
`deleteUserRecord` (:4600); the store has no other (`Store/Profiles.hs:139`, :308, :323). Archive import, storage
deletion and re-encryption require a stopped chat (:685-690, :3922-3928) and make the apps create a new controller,
which reads the users again.

`StartChat` (:619-622):

```haskell
  StartChat {mainApp, enableSndFiles, serviceRequests, model} -> withUser' $ \_ ->
    asks agentAsync >>= readTVarIO >>= \case
      Just _ -> pure CRChatRunning
      _ -> checkStoreNotChanged . lift $ startChatController mainApp enableSndFiles serviceRequests model $> CRChatStarted
```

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

as `startCleanupManager` (:311-317). `Core.hs:97` passes `False`.

`stopChatController` (:390-421): `modelWriterAsync` added to its pattern, and `cancelAsync modelWriterAsync`
after `cancelAsync cleanupManagerAsync` (:396). The cancel waits for the writer's `finally`, which closes the store.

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
Python types are regenerated by `/Bot API docs/` (Q3).

`simplex-chat.cabal`: library modules `Simplex.Chat.Model` and `Simplex.Chat.Model.Layout`;
`c-sources: src/Simplex/Chat/Model/chat_model.c`; `include-dirs: src/Simplex/Chat/Model`;
test modules `ModelTests` and `ModelGenerate`. The C file is under `src`, which the CI's core scope already matches
(`packages_release.py:52-76`).

### 4.3 Layout, `M/Layout.hs`

```haskell
shapeLayout :: Shape -> Layout
shapeLayout = \case
  SInt -> Layout 8 8
  SBool -> Layout 1 1
  SRecord _ fs -> let offs = fieldOffsets fs; al = maximum (1 : map (align . shapeLayout . snd) fs)
                   in Layout (roundUp al $ maybe 0 (\(o, (_, s)) -> o + size (shapeLayout s)) (lastMay $ zip offs fs)) al

fieldOffsets :: [(Text, Shape)] -> [Int]          -- each field at the next multiple of its alignment

instance ModelValue Int where
  valueShape _ = SInt
  pokeValue (BlockWriter p) off v = pokeByteOff p off (fromIntegral v :: Int64)
  peekValue (BlockReader p) off = fromIntegral <$> (peekByteOff p off :: IO Int64)

instance ModelValue Bool where
  valueShape _ = SBool
  pokeValue (BlockWriter p) off v = pokeByteOff p off (if v then 1 else 0 :: Word8)
  peekValue (BlockReader p) off = (/= (0 :: Word8)) <$> peekByteOff p off

encodeBlock :: forall a. ModelValue a => a -> IO ByteString
encodeBlock v = create (roundUp 16 $ size $ shapeLayout $ valueShape (Proxy @a)) $ \p -> pokeValue (BlockWriter p) 0 v
-- create allocates pinned memory; the bytes are zero-filled before the poke
```

Haskell `Int` is 32 bits on armeabi-v7a and is stored sign-extended in 64 bits.

### 4.4 Android and desktop

`K/platform/CoreBindings.kt`: externals and the seams that tests replace, as `chatRecvMsgWait` is (:47):

```kotlin
@JvmName("chatModelSwap") external fun nativeChatModelSwap(): Int
@JvmName("chatModelFront") external fun nativeChatModelFront(): Int
@JvmName("chatModelChunkCount") external fun nativeChatModelChunkCount(version: Int): Int
@JvmName("chatModelChunkId") external fun nativeChatModelChunkId(version: Int, n: Int): Int
@JvmName("chatModelChunkBuffer") external fun nativeChatModelChunkBuffer(version: Int, n: Int): ByteBuffer?
@JvmName("chatModelNotified") external fun nativeChatModelNotified(): ByteBuffer?
@JvmName("chatModelWait") external fun nativeChatModelWait(timeoutNs: Long): Int
@JvmName("chatModelWaitCancel") external fun nativeChatModelWaitCancel()

var chatModelSwap: () -> Int = ::nativeChatModelSwap
// one var for each of the other seven
```

`cpp/android/simplex-api.c` and `cpp/desktop/simplex-api.c`, the same functions in both:

```c
extern int chat_model_swap(void);
extern int chat_model_front(void);
extern int chat_model_chunk_count(int version);
extern char *chat_model_chunk(int version, int n, int *size, int *id);
extern char *chat_model_notified(int *count);
extern int chat_model_wait(int64_t timeout_ns);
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
Java_chat_simplex_common_platform_CoreKt_chatModelWait(JNIEnv *env, jclass clazz, jlong timeoutNs) {
    return chat_model_wait(timeoutNs);
}
// chatModelFront, chatModelChunkCount and chatModelWaitCancel call their functions as chatModelSwap does
```

`K/model/ModelStore.kt`, new:

```kotlin
object ModelStore {
  internal val roots = HashMap<Int, ModelRoot<*>>()
  private class Chunk(val id: Int, val buffer: ByteBuffer)
  private val chunks = arrayOf(ArrayList<Chunk?>(), ArrayList<Chunk?>())
  private var front = -1
  private val main = CoroutineScope(Dispatchers.Main)
  private var waiter: AtomicBoolean? = null          // the stop flag of the running waiter

  fun startWaiter() {
    if (waiter != null) return
    val stop = AtomicBoolean(false)
    waiter = stop
    Thread({
      main.launch { attach() }
      while (!stop.get()) if (chatModelWait(1_000_000_000L) == 1) main.launch { swap() }
    }, "simplex-model-wake").apply { isDaemon = true; start() }
  }

  fun stopWaiter() {                                 // never joins: the main thread does not wait
    val stop = waiter ?: return
    waiter = null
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

`-7046029254386353131L` is `0x9E3779B97F4A7C15` as a signed `Long`, so the slot equals C's.
Direct buffers are big-endian by default; `order(ByteOrder.nativeOrder())` reads them little-endian,
as the core writes them on every target.

`K/platform/AppCommon.kt`: `expect fun isMainThread(): Boolean`; androidMain `Looper.getMainLooper().isCurrentThread`;
desktopMain `java.awt.EventQueue.isDispatchThread()`, the thread of desktop's `Dispatchers.Main`.
`assert` is checked in desktopTest, as Gradle enables assertions in tests, and nowhere in release builds.

`K/model/SimpleXAPI.kt`:

```kotlin
  class StartChat(val mainApp: Boolean, val model: Boolean = false): CC()                     // :4120
    is StartChat -> "/_start main=${onOff(mainApp)}" + if (model) " model=on" else ""          // :4319

  suspend fun apiStartChat(ctrl: ChatCtrl? = null, model: Boolean = false): Boolean {          // :1152
    val r = sendCmd(null, CC.StartChat(mainApp = true, model = model), ctrl)
    ...
  }
```

`startChat(user)` (:734-773): `apiStartChat(model = true)` (:761), then `ModelStore.startWaiter()`.
`stopReceiver()` (:909-916), which `setChatCtrl` and `handOffForReload` (:576-587) reach: `ModelStore.stopWaiter()`.
`startChatWithTemporaryDatabase` (:807) keeps `apiStartChat(ctrl)`, without the model.

`K/views/chatlist/ChatListView.kt`, `SubscriptionStatusIndicator(click: (() -> Unit))` (:695-729), the same signature;
today's body moves unchanged into the `else` branch:

```kotlin
@Composable
fun SubscriptionStatusIndicator(click: (() -> Unit)) {
  if (chatModel.currentRemoteHost.value == null) {
    val t = SubsTotalModel.value
    SimpleButtonFrame(click = click, disabled = chatModel.chatRunning.value != true) {
      SubscriptionStatusIndicatorView(subs = t?.subs ?: SMPServerSubs.newSMPServerSubs, hasSess = t?.hasSession == true)
    }
  } else {
    // :697-728 of today: the request every second to the controlled phone (R5)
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

`AnyModelRoot` is a protocol with `changed()`, to which `ModelRoot` conforms. iOS resolves the block in C,
as a call from Swift into C costs no JNI transition; the swap callback runs on the main queue.

`I/Shared/Model/AppAPITypes.swift`:

```swift
    case startChat(mainApp: Bool, enableSndFiles: Bool, model: Bool)                            // :30
            case let .startChat(mainApp, enableSndFiles, model):                                // :234
                return "/_start main=\(onOff(mainApp)) snd_files=\(onOff(enableSndFiles))" + (model ? " model=on" : "")
```

`I/Shared/Model/SimpleXAPI.swift`: `apiStartChat(ctrl: chat_ctrl? = nil, model: Bool = false)` (:340-347) sends
`.startChat(mainApp: true, enableSndFiles: true, model: model)`; `startChat` (:2457-2497) calls
`ModelStore.registerWake()` before `apiStartChat(model: true)` (:2470); `DatabaseView.swift:472` passes `model: true`;
`startChatWithTemporaryDatabase` (:2504) passes none.
`getAgentSubsTotal()` (:2238-2244) is removed with its last caller.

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
| `int chat_model_swap(void)` | Kotlin, Swift | `chat_*` of the version script (flake.nix:157); `-u` | `_chat_*` (exported_symbols.txt); SimpleX.h | all global | libsimplex.dll.def |
| `int chat_model_front(void)` | Kotlin | as above; `-u` | | all global | libsimplex.dll.def |
| `int chat_model_chunk_count(int version)` | Kotlin | as above; `-u` | | all global | libsimplex.dll.def |
| `char *chat_model_chunk(int version, int n, int *size, int *id)` | Kotlin | as above; `-u` | | all global | libsimplex.dll.def |
| `char *chat_model_notified(int *count)` | Kotlin, Swift | as above; `-u` | `_chat_*`; SimpleX.h | all global | libsimplex.dll.def |
| `int chat_model_wait(int64_t timeout_ns)` | Kotlin | as above; `-u` | | all global | libsimplex.dll.def |
| `void chat_model_wait_cancel(void)` | Kotlin | as above; `-u` | | all global | libsimplex.dll.def |
| `char *chat_model_front_block(int type, long long id, int *size)` | Swift | | `_chat_*`; SimpleX.h | | |
| `void chat_model_wake_main_queue(void (*swap)(void *))` | Swift | | `_chat_*`; SimpleX.h; `__APPLE__` only | | |

`-u` is the list of the aarch64 Android link (flake.nix:430-461). The writer's functions are called by Haskell
in the same library and need no export. The checks of `scripts/desktop/build-lib-*.sh:20-22` read foreign exports,
which these functions are not.

## 5. What stays on today's path

- While a desktop controls a phone, `chatModel.currentRemoteHost.value != null`, and the desktop's indicator sends
  `/get subs total` to the phone every second through `chat_send_remote_cmd_retry`, as today (R5). The phone answers
  with the same `currentSubsTotal`, from its memory of users.
- `GetAgentSubsTotal` stays for that path and for bots; `GetAgentServersSummary` and the servers summary are unchanged.

## 6. Generator

| | |
|---|---|
| Input | `roots` of `Simplex.Chat.Model`, through `valueShape`; the records reachable from them, depth first, each once |
| Code | `tests/ModelGenerate.hs`: `cHeader`, `kotlinTypes`, `swiftTypes :: [ARoot] -> Text` |
| Runs | the hspec test `/Core model/generated files/`, with `testGenerate` of `tests/APIDocs.hs:160-165` |
| Output | `M/chat_model_types.h`, `K/model/ModelTypes.kt`, `I/Shared/Model/ModelTypes.swift` |
| Check | a changed file fails the run in `checkGeneratedFiles` (`Test.hs:87`); CI's step "Check generated files" fails and uploads the patch, as for the Bot API docs |

Per shape, a field at offset `o` is read as:

| Shape | C | Kotlin | Swift |
|---|---|---|---|
| `SInt` | `_Alignas(8) int64_t` | `b.long(off + o).toInt()` | `Int(b.int64(off + o))` |
| `SBool` | `uint8_t` | `b.byte(off + o) != 0.toByte()` | `b.uint8(off + o) != 0` |
| `SRecord n` | `chat_model_n` | `readn(b, off + o)` | `readn(b, off + o)` |

The Haskell side is not generated text: `ModelValue` instances derive from GHC.Generics in the library,
as a committed generated module would stop the library compiling after a type change,
before the generator, in the test suite that depends on the library (simplex-chat.cabal:930), could run.

## 7. Tests

| Rule | Test | Suite |
|---|---|---|
| R1 | `testModelSubsTotal`: alice with `/_start main=on model=on` connects to bob; the `SubsTotal` read as the apps read it (swap, then the front's block, `decodeBlock`) equals the response to `/get subs total 1`, with `hasSession`; alice deletes bob: the front's active subscriptions decrease, without a command | core, `/Core model/` |
| R1 | `testModelWritesOnChange`: after the totals settle and one swap, `chat_model_swap` returns 0 for 2 s; a new contact: it returns 1 | core |
| R3 | `testHiddenUserSubsTotal`: two users with contacts; the second hidden: `/get subs total` and the model exclude its subscriptions; it made active: both include them; unhidden, then deleted: the totals and `usersHidden` match `getUsers` after each command | core, `/SimpleX chat client/direct tests/multiple users/`, beside `testUserPrivacy` (`ChatTests/Direct.hs:164`) |
| R3 | `countedUserIds`: a hidden active user, a hidden other user, a visible user, no active user | core, unit |
| R4 | `testSubsTotalClosedStore`: after `chatCloseStore`, `/get subs total 1` returns the totals; on master it returns a database error, as it reads the users (Commands.hs:3863) | core, `/Mobile API Tests/` |
| R5 | `SubscriptionIndicatorTest`: with `currentRemoteHost` set, the indicator sends `/get subs total` to that host (recorded responses); without it, sends nothing and shows `SubsTotalModel.value` (seams) | Kotlin desktopTest |
| R6 | `testStoreSchedules`, through the C functions with blocks of type 0 and ids above 0: a swap without changes returns 0 and keeps the front; write x, swap, write y, swap: both versions hold x and y (catch-up); delete id 1, insert id 2, swap: 1 absent, 2 read by its id, also when its block took 1's; `notified` unchanged by a later batch; a block over 32 KiB replaced: the same chunk number, another id; an equal PUT: no change, `chat_model_swap` returns 0 | core, `/Core model/store/` |
| R6 | `testStoreConcurrent`: a writer thread puts 50 000 blocks of `SubsTotal` with `ssActive = ssPending = n`, with `performMinorGC` and `yield` between batches; a bound thread swaps on each `chat_model_wait`: every front read has `ssActive == ssPending`, never lower than the previous front's, the last front has the last `n`, and at least one swap in each 100 batches succeeds | core |
| R6 | `testOneWriter`: a second `chat_model_open` returns -1; `/_start model=on` on a second controller leaves its writer ended; after `/_stop` of the first, a restart of the second starts its writer | core |
| R6 | layout laws, QuickCheck with `genericArbitrary`: `decodeBlock` after `encodeBlock` is the identity on `SubsTotal`; equal values give equal bytes; the padding bytes are zero; `fieldOffsets` agree with the generated C assertions, compiled on every target of the core's builds | core, `/Core model/layout/` |
| R6 | `/Core model/generated files/`: the three files equal the committed ones | core |
| R6 | `/Core model/app fixtures/`: `tests/fixtures/api/model/subs-total.json`, `{"json": ..., "block": base64}` of `SubsTotal {SMPServerSubs 3 1, True}` and `SubsTotal {SMPServerSubs 0 0, False}`, written with `writeApiFixture` (`ChatTests/Utils.hs:1033`) | core recording |
| R6 | `ModelReadersTest`: `readSubsTotal` of each fixture block equals the fixture's JSON decoded as `SubsTotal` | Kotlin desktopTest |
| R6 | `ModelReadersTests`: the same with `JSONDecoder` | iOS SimpleX Unit Tests |
| R6 | `ModelStoreTest`: with the seams returning fixture chunks and keys: a swap raises the version of `SubsTotalModel` only when its key is notified; `value` is decoded once per version; `swap()` off the main thread fails its assertion; `block` finds the entry after a probe past a used slot | Kotlin desktopTest |
| R6 | `testModelSubsTotal` in SnapshotTests: after `waitUntilChatActive`, `SubsTotalModel.shared.value` is set within 10 s | iOS, the macOS job with the core |
| R6 | jni-test.java: after `/_start main=on model=on`, `chatModelWait`, `chatModelSwap` and `chatModelChunkBuffer` under `-Xcheck:jni`, and the `SubsTotal` block read from the buffer | desktop-linux |

- Every test that opens the store or starts a chat with `model=on` takes one lock of the test suite,
  `withModelStore` in `ChatTests/Utils.hs`,
  as the suite runs in parallel (`Test.hs:87`) and the store is one per process.
- `testStartChatFixture` (`ChatTests/Direct.hs:1784-1787`) records `/_start main=on snd_files=on model=on` and
  `/_start main=on model=on` in place of today's two start commands, under that lock; `DatabaseBackupsTest.kt:51-54` and
  `DatabaseBackupsTests.swift:80-83` expect the new texts.
- `testSubsTotalClosedStore` fails on master. The command part of `testHiddenUserSubsTotal` passes on master, whose
  rule is kept; the model's tests are committed with the interfaces they call.

## 8. A later part: nested data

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

## 9. Order of work

```mermaid
flowchart LR
  Q["simplexmq:<br>STM getAgentSubsTotal"] --> C1
  C1["1 users in memory,<br>the command from memory"] --> C2["2 store in C,<br>store tests"]
  C2 --> C3["3 layout, generator,<br>fixtures"]
  C3 --> C4["4 writer, model=on"]
  C4 --> C5["5 apps, exports,<br>app tests"]
  C5 --> C6["6 app workflows"]
```

1. simplexmq: `getAgentSubsTotal` in STM, `Eq` and `Generic` of `SMPServerSubs`; a pull request of its own.
2. simplex-chat, a draft titled `DO NOT MERGE` while cabal.project references the simplexmq fork; commits:
   1. the simplexmq pin; `usersHidden` and its three writers; `GetAgentSubsTotal` from memory;
      `testHiddenUserSubsTotal`, `countedUserIds`, `testSubsTotalClosedStore`;
   2. `chat_model.h`, `chat_model.c`, the writer's FFI; `testStoreSchedules`, `testStoreConcurrent`;
   3. `Simplex.Chat.Model.Layout`, `ModelGenerate`, the generated files and the fixture from CI's patch;
      the layout laws;
   4. the writer, `model=on`, the Bot API docs; `testModelSubsTotal`, `testModelWritesOnChange`, `testOneWriter`,
      the start fixture;
   5. Kotlin, iOS, JNI, SimpleX.h, flake.nix and libsimplex.dll.def; the app tests and jni-test.java;
      a dispatch of build.yml for the Nix iOS cores, whose A7 check covers the new C code;
   6. one run each of android-emu with `armv7a`, desktop-linux and ios-sim, with the apps uploaded.
   `ci-tests`: `/Core model/`, `/SimpleX chat client/direct tests/multiple users/`, `/Mobile API Tests/`,
   `/start chat recorded for the apps/`, `/Bot API docs/`.
