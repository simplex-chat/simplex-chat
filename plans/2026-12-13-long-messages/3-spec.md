# Long messages: specification

Part 3, for the agents who implement the work and for code reviewers. It follows [1-people.md](1-people.md) and [2-decisions.md](2-decisions.md); open matters are in [questions.md](questions.md), and this part is written for their recommended options: Q7 A, Q8 A. The text file of D12 waits for Q10. Paths and lines as in part 1, master e574221e1.

## 1. Types

### 1.1. Protocol, `Protocol.hs`

```haskell
-- the head of a long message: how many continuations follow, and how many characters
-- at the end of its text are the lines for older apps (D10), removed when it is joined
data MsgContinues = MsgContinues
  { count :: Int,           -- 1 to maxRcvContinuations; parsed with this check
    olderAppsLength :: Int  -- 0 to the length of the head's text
  }

data MsgContainer = MsgContainer {..., continues :: Maybe MsgContinues} -- :759-776; Nothing in mcSimple :787-802

data ChatMsgEvent (e :: MsgEncoding) where -- :484
  ...
  XMsgUpdate :: {..., continues :: Maybe MsgContinues} -> ChatMsgEvent 'Json
  XMsgCont :: {msgId :: SharedMsgId, part :: Int, text :: Text} -> ChatMsgEvent 'Json
  -- msgId: the item's (of x.msg.new, its envelope msgId; of x.msg.update, its msgId); part: 1 to count

data CMEventTag (e :: MsgEncoding) where -- :1147
  ...
  XMsgCont_ :: CMEventTag 'Json -- "x.msg.cont"

maxSndContinuations :: Int
maxSndContinuations = 3 -- 4 blocks (D2)

maxRcvContinuations :: Int
maxRcvContinuations = 7 -- 8 blocks (Q8)

maxMsgTextLength :: Int
maxMsgTextLength = 20000 -- Unicode code points (D8, Q7)

maxQuotedTextLength :: Int
maxQuotedTextLength = 1000

msgContVersion :: VersionChat
msgContVersion = VersionChat 23 -- unreleased: v7.1.6 has 22 (D11); currentChatVersion (:98-99) is 23
```

`MsgContinues` is a record, as the line for older apps is removed by its length: a new core does not parse the head's text to find it.

### 1.2. Sending, `Library/Internal.hs`

```haskell
-- the signature prefix of encodeBatchElement (Messages/Batch.hs:46-49) with one Ed25519 signature:
-- '/', the binding, the count, the key reference and the signature with its length
maxSignaturePrefix :: Int
maxSignaturePrefix = 69

-- the room of one block for its JSON: one message, less a signature, signed or not
maxBlockLength :: Int
maxBlockLength = maxEncodedMsgLength - maxSignaturePrefix -- 15,533

-- the head with the start of the text, `continues` and the line for older apps, and the texts of
-- its continuations; the event unchanged and [] when it fits one block; SELargeMsg over n continuations
splitLongMsg :: VersionRangeChat -> Int -> ChatMsgEvent 'Json -> Either StoreError (ChatMsgEvent 'Json, [Text])

contEvents :: SharedMsgId -> [Text] -> [ChatMsgEvent 'Json] -- XMsgCont, numbered from 1
```

### 1.3. Receiving, `Store/Messages.hs` and `Library/Subscriber.hs`

```haskell
-- who a kept head belongs to; one kept head for each
data HeadAuthor = HeadAuthor
  { chat :: ConnOrGroupId,                  -- the contact's connection, or the group
    author :: Maybe GroupMemberId,          -- Nothing: a contact, or a channel post without a member
    supportScope :: Maybe GroupMemberId     -- the member of a support chat; Nothing: the main chat
  }

data KeptHead = KeptHead
  { headMsg :: RcvMessage,                  -- rebuilt from its `messages` row
    itemMsgId :: SharedMsgId,
    continues :: MsgContinues,
    received :: [Text]                      -- the continuations received, in order
  }

keepMsgHead :: DB.Connection -> HeadAuthor -> RcvMessage -> SharedMsgId -> MsgContinues -> IO ()
getKeptHead :: DB.Connection -> HeadAuthor -> IO (Maybe KeptHead)
addContinuation :: DB.Connection -> MessageId -> Text -> IO ()
deleteKeptHead :: DB.Connection -> MessageId -> IO ()

-- the head's event with the continuations appended to its text and the line for older apps removed
joinLongMsg :: ChatMsgEvent 'Json -> MsgContinues -> [Text] -> ChatMsgEvent 'Json

-- the head's event with the continuations received appended and the lines for older apps replaced by the line of D9
lostContinuationMsg :: ChatMsgEvent 'Json -> MsgContinues -> [Text] -> ChatMsgEvent 'Json
```

### 1.4. Signed items and errors

```haskell
-- Store/Messages.hs: the signed continuations of a signed item, for history
addChatItemSignedCont :: DB.Connection -> ChatItemId -> Int -> SignedMsg -> IO ()
getGroupHistoryItems :: ... -> IO [Either StoreError (CChatItem 'CTGroup, (Maybe SignedMsg, [SignedMsg], Maybe GroupMemberId))] -- :3809

-- Controller.hs, ChatErrorType :1551
  | CELargeMsgRelays {relays :: NonEmpty GroupMember} -- relays below msgContVersion (D5, D6)
```

## 2. State machines

### 2.1. A kept head, for one `HeadAuthor`

```
state                    event                                            next
none                     head with continues = n, 1 <= n <= 7             kept {n, received = []}
none                     head with continues > 7                          none; the head is shown as it is, as older apps show it
none                     x.msg.cont                                       none; dropped
kept {n, rs}             x.msg.cont msgId == itemMsgId, part == |rs| + 1
                           and part < n                                   kept {n, rs ++ [t]}
kept {n, rs}             x.msg.cont msgId == itemMsgId, part == n
                           and |rs| == n - 1                              none; joinLongMsg: one item, one notification
kept {n, rs}             x.msg.cont of another item, or another part      kept {n, rs}; dropped
kept {n, rs}             another event of the author                      none; lostContinuationMsg is shown (D9), then the event
kept {n, rs}             the head's messages row deleted (cleanup)        none; by the foreign key
```

A head is placed in the state for its `HeadAuthor`; a second head of the same author, while one is kept, is "another event" of the last row but one.

In a signed group or channel, a kept head that is verified takes only verified continuations, as `requireVerifiedEdit` does for edits (`Library/Subscriber.hs:2439-2446`): an unsigned one creates the item "message rejected: bad signature" (`RGEMsgBadSignature`) and is dropped; a signed one without a key to verify it is dropped with a log.

### 2.2. The sender

```
text over maxMsgTextLength (new message, edit)               SELargeMsg
blocks: 1                                                     sent as today
blocks: 2 to 4 (new message, edit), 2 to 8 (forward, history)
  channel, a relay below msgContVersion                       CELargeMsgRelays
  otherwise                                                   head and continuations, in one agent call
blocks: more                                                  SELargeMsg
```

## 3. Flows

### 3.1. Sending

```mermaid
sequenceDiagram
  participant C as Library/Commands.hs
  participant I as Library/Internal.hs
  participant S as Store
  participant A as Agent
  C->>C: assertAllowedContent: text up to 20,000 characters
  C->>I: splitLongMsg vr 3 for each new item or edit
  I-->>C: heads and continuation texts, or SELargeMsg
  C->>C: a channel: every relay at msgContVersion, or CELargeMsgRelays
  C->>S: createSndMessages: the heads
  C->>S: createSndMessages: contEvents of each head's item ID
  C->>A: one call: each head, then its continuations; notification with the last continuation
  C->>S: saveSndChatItems: one item for each head; its continuations linked
```

### 3.2. Receiving

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant S as Store
  N->>R: the head, continues = 2
  R->>S: saveRcvMSG as now; keepMsgHead
  N->>R: x.msg.cont part 1
  R->>S: addContinuation
  N->>R: x.msg.cont part 2
  R->>S: getKeptHead, deleteKeptHead
  R->>R: joinLongMsg; newContentMessage, messageUpdate, newGroupContentMessage or groupMessageUpdate, as now
  Note over R: a relay or an admin also creates a delivery task for each block, as received
```

### 3.3. A lost continuation (D9)

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  N->>R: the head, continues = 1
  N->>R: another message of the author in the same chat and scope
  R->>R: lostContinuationMsg: the text received and "... (the rest was not received)"; processed as a message
  R->>R: then the other message, as now
```

## 4. Protocol and API

`x.msg.new` and `x.msg.update` with a continuation:

```json
{"v":"9-24","msgId":"<item>","event":"x.msg.new","params":{"content":{"type":"text","text":"<start>\n!- ... (long message, upgrade the app)!"},"continues":{"count":1,"olderAppsLength":40}}}
{"v":"9-24","msgId":"<own>","event":"x.msg.cont","params":{"msgId":"<item>","part":1,"text":"<rest>"}}
```

- `continues` is omitted for a message of one block, so such messages are encoded as now.
- The line for older apps (D10) is a newline and `!- ... (long message, upgrade the app)!`, the small-text markdown of `Markdown.hs`; when the head's text ends inside a code block (`fenceP`, `Markdown.hs:674-679`), a line with the block's fence precedes it.
- Properties of `XMsgCont_` (`Protocol.hs`): `hasNotification` False (:1408-1417); `hasDeliveryReceipt` False (:1434-1439); `isForwardedGroupMsg` True (:552-573); `signableContent` True (:1459-1464). The head's notification is not requested; the last continuation's is (3.1).
- The API: the item is unchanged, with the whole text. New error `CELargeMsgRelays`. `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: `continues` and `x.msg.cont`. The bot API types are regenerated by CI.

## 5. Database

Migration `M2026MMDD_long_messages`, SQLite and PostgreSQL, registered in both `Migrations.hs`:

```sql
CREATE TABLE kept_msg_heads (
  head_message_id INTEGER PRIMARY KEY REFERENCES messages ON DELETE CASCADE,
  connection_id INTEGER REFERENCES connections ON DELETE CASCADE,
  group_id INTEGER REFERENCES groups ON DELETE CASCADE,
  author_group_member_id INTEGER REFERENCES group_members ON DELETE CASCADE,
  support_scope_group_member_id INTEGER REFERENCES group_members ON DELETE CASCADE,
  item_shared_msg_id BLOB NOT NULL,
  continues_count INTEGER NOT NULL,
  older_apps_length INTEGER NOT NULL,
  received_texts TEXT NOT NULL,             -- JSON list of texts
  created_at TEXT NOT NULL
);
CREATE INDEX idx_kept_msg_heads_connection_id ON kept_msg_heads(connection_id);
CREATE INDEX idx_kept_msg_heads_group_id ON kept_msg_heads(group_id, author_group_member_id, support_scope_group_member_id);

CREATE TABLE chat_item_signed_continuations (
  chat_item_id INTEGER NOT NULL REFERENCES chat_items ON DELETE CASCADE,
  part INTEGER NOT NULL,
  msg_body BLOB NOT NULL,
  msg_chat_binding BLOB NOT NULL,
  msg_signatures BLOB NOT NULL,
  PRIMARY KEY (chat_item_id, part)
);
```

A kept head is removed with its head's `messages` row (`deleteOldMessages`, `Store/Messages.hs:399-401`). `chat_schema.sql` and the query plans are regenerated by CI.

## 6. Changes by module

| Module | Function | Change |
|---|---|---|
| `Protocol.hs` | types, tags, `appJsonToCM` (:1492), `chatToAppMessage` (:1596-1601), properties (:552, :1408-1464), versions (:71-99) | 1.1 and section 4 |
| `Library/Commands.hs` | `assertAllowedContent` (:5053-5056) | text over `maxMsgTextLength`: `SELargeMsg`; it is applied to `APISendMessages` (:775), `APIUpdateChatItem` (:824) and note items (:812), not to forwards |
| `Library/Commands.hs` | `sendContactContentMessages` (:5063-5124), `sendGroupContentMessages_` (:5134-5198) | split each item's event with 3 continuations, or 7 for a forward (`itemForwarded`); in a channel, the relay check of 2.2; create heads, then continuations, and deliver them in one call (3.1) |
| `Library/Commands.hs` | `APIUpdateChatItem` (:824-903) | as above for `XMsgUpdate`, with 3 continuations |
| `Library/Internal.hs` | `sendDirectContactMessages` (:2306-2314), `sendGroupSignedMessages_` (:2811-2894) | each split into creating the messages and delivering created messages, so that the content paths deliver heads and continuations together; other callers unchanged |
| `Library/Internal.hs` | `batchSendConnMessagesB` (:2531-2552), `sendGroupSignedMessages_` | a notification flag for each batch, from its messages, in place of one flag for the call (:2310, :2809) |
| `Library/Internal.hs` | `quoteContent` (:374-400) | the quoted text cut to `maxQuotedTextLength` |
| `Library/Internal.hs` | `saveSndChatItems` (:3067-3093), `NewSndChatItemData` (:3056-3065) | continuations' messages linked to the item (`chat_item_messages`); signed continuations stored with `addChatItemSignedCont` |
| `Library/Internal.hs` | `sendHistory`, `processContentItem` (:1421-1567) | an unsigned long item is split again with 7 continuations; a signed one is sent as its signed head and stored signed continuations; all as forward elements, in order |
| `Library/Subscriber.hs` | direct dispatch (:595-617), group dispatch (:1092-1142), forwarded dispatch (:4152-4175) | before an event of an author with a kept head: release it (2.1); a head with `continues`: keep it; `XMsgCont`: 2.1, then the joined head to the existing handler; in groups, a delivery task for each block |
| `Library/Subscriber.hs` | `newGroupContentMessage`, `groupMessageUpdate` (:2282, :2373) | the joined head's continuations' signed messages stored with the item |
| `Store/Messages.hs` | 1.3, 1.4 | new functions; `getGroupHistoryItems` with signed continuations |
| `Controller.hs`, `View.hs` | `ChatErrorType` | `CELargeMsgRelays`; terminal text "long message not sent: relay <name> of this channel uses an older version" |
| Kotlin `model/SimpleXAPI.kt` (:1282-1312, :1362-1379) | `processSendMessageCmd`, `apiUpdateChatItem` | the alert of D6 for `CELargeMsgRelays`; the error type in the model |
| iOS `Shared/Model/SimpleXAPI.swift` (:565-604), `SimpleXChat/APITypes.swift` | `processSendMessageCmd`, `apiUpdateChatItem` | the same |

## 7. Tests

| Rule | Test |
|---|---|
| R1, D8 | `Direct.hs`: 20,000 Latin characters arrive as one item in 2 blocks; 20,001 are refused with `SELargeMsg`; 15,000 emoji in 4 blocks; 16,000 emoji refused |
| R1 | `Direct.hs`: 20,000 Cyrillic characters beside an image arrive as one item in 4 blocks |
| R2 | `ProtocolTests.hs`: `x.msg.cont` and `continues` encode and parse; a head with `count` 8 parses as a message of one block |
| R3 | `Direct.hs`: one `newChatItems` event for a message of 4 blocks; the item's text is the whole text without the line for older apps |
| R4 | `Direct.hs`, `Groups.hs`: an edit of a long item sends the whole text; the recipient's item has the new text |
| R5 | `Groups.hs`: a long item forwarded to a channel with a forward link uses a fifth block; history gives a new member the whole item |
| R6 | `ChatRelays.hs`: a long post through two relays arrives whole; a relay at version 23: `CELargeMsgRelays` with its name |
| R7 | `Groups.hs`: in a group that signs messages, a long item is verified; an unsigned continuation of a signed head creates the bad-signature item |
| R8 | `Direct.hs`: a reply to a long item has a quote of 1,000 characters |
| R9, D9 | `Groups.hs`: a continuation without a kept head is dropped; another message of the author before the continuation shows the text received with the line of D9 |
| D10 | `Groups.hs`: a member at version 22 receives the head with the line for older apps |
| apps | Kotlin and iOS: the alert of D6 on a recorded `CELargeMsgRelays` response |

## 8. Order of work

One pull request: the protocol, the core, the relay alert in both apps, the tests, and the protocol docs. Its CI runs the core tests `Direct`, `Groups`, `ChatRelays` and `ProtocolTests`, and the app tests of the alert.
