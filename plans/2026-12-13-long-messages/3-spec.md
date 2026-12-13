# Long messages: specification

Part 3, for the agents who implement the work and for code reviewers. It follows [1-people.md](1-people.md) and [2-decisions.md](2-decisions.md); the open matter is in [questions.md](questions.md). The text file of D12 and D15 is built with option A of Q11. Paths as in part 1; this part describes the code as built on `ep/long-messages-2x`.

## 1. Types

### 1.1. Protocol, `Protocol.hs`

```haskell
data MsgContinues = MsgContinues
  { continuations :: Int,    -- 1 to maxContinuations, or the head is processed as one block
    olderAppsLength :: Int   -- the characters at the end of the head's text for older apps (D10)
  }

data MsgContainer = MsgContainer {..., continues :: Maybe MsgContinues}

data ChatMsgEvent (e :: MsgEncoding) where
  ...
  XMsgUpdate :: {..., continues :: Maybe MsgContinues} -> ChatMsgEvent 'Json
  XMsgCont :: {msgId :: SharedMsgId, contPart :: Int, contText :: Text} -> ChatMsgEvent 'Json
  -- JSON: "msgId", "part", "text"; msgId is the item's: the head's envelope msgId of x.msg.new, the msgId of x.msg.update

XMsgCont_ :: CMEventTag 'Json -- "x.msg.cont"

msgContVersion = VersionChat 23   -- unreleased (D11)
maxContinuations = 3              -- 4 blocks, sent and received (D2, D14)
maxMsgTextLength = 16000          -- code points (D8, D13)
maxQuotedTextLength = 1000
maxSignaturePrefix = 69           -- '/', the binding and one Ed25519 signature
maxBlockLength = maxEncodedMsgLength - maxSignaturePrefix   -- 15,533

-- the event unchanged when it fits one block; otherwise the head and the texts of its continuations;
-- Nothing over maxContinuations, or for content without a text that can be split
splitLongMsg :: VersionRangeChat -> ChatMsgEvent 'Json -> Maybe (ChatMsgEvent 'Json, [Text])
fitsOneBlock :: VersionRangeChat -> ChatMsgEvent 'Json -> Bool
contEvents :: SharedMsgId -> [Text] -> [ChatMsgEvent 'Json]
contItemMsgId :: ChatMsgEvent 'Json -> SharedMsgId -> SharedMsgId
joinLongMsg :: ChatMsgEvent 'Json -> [Text] -> ChatMsgEvent 'Json          -- the line for older apps removed
lostContinuationMsg :: ChatMsgEvent 'Json -> [Text] -> ChatMsgEvent 'Json  -- ends with the line of D9
```

### 1.2. Messages, `Messages.hs`

```haskell
data SndMessage = SndMessage {..., signedConts :: [SignedMsg]}  -- of a signed head: its signed continuations
data RcvMessage = RcvMessage {..., signedConts :: [SignedMsg]}  -- of a joined signed head: all continuations, or []
```

### 1.3. Store, `Store/Messages.hs`

```haskell
-- one kept head for each connection of a contact, or for each author in a group (Nothing: a channel post without a member)
data KeptHead = KeptHead {headMsg :: RcvMessage, headEvent :: ChatMsgEvent 'Json, headContinues :: MsgContinues, keptConts :: [KeptCont]}
data KeptCont = KeptCont {keptMsgId :: MessageId, keptText :: Text, keptSignedMsg :: Maybe SignedMsg}

keepMsgHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> RcvMessage -> IO ()
getKeptHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> IO (Maybe KeptHead)
addKeptContinuation :: DB.Connection -> MessageId -> Int -> MessageId -> Text -> IO ()
deleteKeptHead :: DB.Connection -> MessageId -> IO ()

updateChatItemSignedMsg :: DB.Connection -> ChatItemId -> Maybe SignedMsg -> [SignedMsg] -> Maybe GroupMemberId -> IO ()
getGroupHistoryItems :: ... -> IO [Either StoreError (CChatItem 'CTGroup, (Maybe SignedMsg, [SignedMsg], Maybe GroupMemberId))]
```

### 1.4. Sending, receiving and errors

```haskell
-- Library/Internal.hs: each event split; its head, then its continuations with the head's signing,
-- in one transaction, so that message IDs follow the order of the blocks; an event over 4 blocks: SELargeMsg for that event
createSndLongMessages :: MsgEncodingI e => NonEmpty (ConnOrGroupId, Maybe MsgSigning, ChatMsgEvent e) -> CM' (NonEmpty (Either ChatError (SndMessage, [SndMessage])))

-- Library/Subscriber.hs: the messages to process for one received message, each with its continuations' message IDs
receiveBlock :: ConnOrGroupId -> Maybe GroupMemberId -> CM () -> RcvMessage -> CM [(RcvMessage, [MessageId])]

-- Controller.hs
  | CELargeMsgRelays {olderRelays :: NonEmpty GroupMember}
```

### 1.5. Apps, the text as a file (D12, D15)

```kotlin
// views/chat/ComposeView.kt
const val MAX_MSG_TEXT_LENGTH = 16_000
fun showSendTextAsFileAlert(preview: ComposePreview, sendAsFile: () -> Unit)
suspend fun sendMessageAsync(..., textFile: CryptoFile? = null): List<ChatItem>?  // the composed message without its text, then textFile
// views/helpers/Utils.kt
fun saveTextFile(text: String): CryptoFile?  // message.md: app files, encrypted as set; tmpDir for a remote host
```

```swift
// Shared/Views/Chat/ComposeMessage/ComposeView.swift
let MAX_MSG_TEXT_LENGTH = 16_000
func sendTextAsFileAlert(_ preview: ComposePreview, _ sendAsFile: @escaping () -> Void) -> Alert
private func sendMessageAsync(..., textFile: CryptoFile? = nil) async -> ChatItem?
// SimpleXChat/ImageUtils.swift
public func saveTextFile(_ text: String) -> CryptoFile?  // message.md, encrypted as set
```

## 2. State machines

### 2.1. A kept head, for one connection or group author

```
state                    event                                            next
none                     head with continuations n, 1 <= n <= 3           kept {n, received = []}
none                     head with continuations > 3                      none; the head is shown as it is, as older apps show it
none                     x.msg.cont                                       none; dropped with a log
kept {n, rs}             x.msg.cont of the item, part == |rs| + 1 < n     kept {n, rs ++ [t]}
kept {n, rs}             x.msg.cont of the item, part == n == |rs| + 1    none; joinLongMsg: one item, one notification
kept {n, rs}             x.msg.cont of another item, or another part      kept {n, rs}; dropped with a log
kept {n, rs}             another event of the author, not a forward       none; lostContinuationMsg is processed (D9), then the event
kept {n, rs}             the head's messages row deleted (cleanup)        none; by the foreign key
```

A second head of the same author, while one is kept, is "another event" of the last row but one.

A kept head that is verified takes only verified continuations, as `requireVerifiedEdit` does for edits (`Library/Subscriber.hs`): an unsigned one creates the item "message rejected: bad signature" (`RGEMsgBadSignature`) and is dropped; a signed one without a key to verify it is dropped with a log. The joined item stores the signed continuations when the head and all of them are signed.

### 2.2. The sender

```
text over maxMsgTextLength (new message, edit, note)          SELargeMsg
blocks: 1                                                     sent as today
blocks: 2 to 4
  channel, a relay below msgContVersion                       CELargeMsgRelays
  otherwise                                                   head and continuations, in one agent call
blocks: more                                                  SELargeMsg; history: the item is sent as one block, as today
```

### 2.3. Send in the apps

```
compose state                                                        Send
new or quoted message, no live message,
  no attachment, a link, images, videos or a file,
  text over MAX_MSG_TEXT_LENGTH code points                          the alert; nothing is sent
    Cancel                                                           the composed message stays
    Send as file                                                     saveTextFile; sendMessageAsync with text "" and textFile
otherwise                                                            sendMessageAsync, as today
```

## 3. Flows

### 3.1. Sending

```mermaid
sequenceDiagram
  participant C as Library/Commands.hs
  participant I as Library/Internal.hs
  participant S as Store
  participant A as Agent
  C->>C: assertAllowedContent: text up to 16,000 characters
  C->>C: a group edit: splitLongMsg, or SELargeMsg
  C->>C: a channel: assertRelaysLongMsgs, or CELargeMsgRelays
  C->>I: sendDirectContactMessages, sendGroupSignedMessages_
  I->>S: createSndLongMessages: each head, then contEvents of its item; over 4 blocks: SELargeMsg for that event
  I->>A: one call: each head, then its continuations, with the call's notification flag
  C->>S: saveSndChatItems: one item for each head; its signed continuations stored
```

### 3.2. Receiving

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant S as Store
  N->>R: the head, continuations = 2
  R->>S: saveRcvMSG as now; keepMsgHead
  N->>R: x.msg.cont part 1
  R->>S: addKeptContinuation
  N->>R: x.msg.cont part 2
  R->>S: getKeptHead, deleteKeptHead
  R->>R: joinLongMsg; newContentMessage, messageUpdate, newGroupContentMessage or groupMessageUpdate, as now
  Note over R: a relay or an admin creates a delivery task for the head and for each continuation, with the head's notification
```

### 3.3. A lost continuation (D9)

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  N->>R: the head, continuations = 1
  N->>R: another message of the author
  R->>R: lostContinuationMsg: the text received and "... (the rest was not received)"; processed as a message
  R->>R: then the other message, as now
```

### 3.4. The text as a file (D15)

```mermaid
flowchart LR
  S["Send"] --> C{"new or quoted, text over 16,000 code points?"}
  C -- no --> M["sendMessageAsync, as today"]
  C -- yes --> A["the alert"]
  A -- Cancel --> K["the composed message stays"]
  A -- "Send as file" --> F["saveTextFile: message.md"]
  F --> T["sendMessageAsync: the attachment without its text, then message.md"]
```

## 4. Protocol and API

```json
{"v":"9-23","msgId":"<item>","event":"x.msg.new","params":{"content":{"type":"text","text":"<start>\n!- ... (long message, upgrade the app)!"},"continues":{"continuations":1,"olderAppsLength":40}}}
{"v":"9-23","msgId":"<own>","event":"x.msg.cont","params":{"msgId":"<item>","part":1,"text":"<rest>"}}
```

- `continues` is omitted for a message of one block, so such messages are encoded as now.
- The line for older apps (D10) is a newline and `!- ... (long message, upgrade the app)!`; when the head's text ends inside a code block, a line with the block's fence precedes it.
- `XMsgCont_`: `isForwardedGroupMsg` True, `signableContent` True; no notification or delivery receipt of its own. Each block is sent with the notification flag of the call, and relays forward each continuation with the head's notification.
- The API: the item is unchanged, with the whole text. New error `CELargeMsgRelays`. `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: `continues` and `x.msg.cont`. The bot API types are regenerated by CI.

## 5. Database

Migration `M20261213_long_messages`, SQLite and PostgreSQL:

```sql
CREATE TABLE kept_msg_heads(
  message_id INTEGER PRIMARY KEY REFERENCES messages ON DELETE CASCADE,
  connection_id INTEGER REFERENCES connections ON DELETE CASCADE,
  group_id INTEGER REFERENCES groups ON DELETE CASCADE,
  author_group_member_id INTEGER REFERENCES group_members ON DELETE CASCADE,
  msg_signed TEXT,
  created_at TEXT NOT NULL
);
CREATE TABLE kept_msg_continuations(
  message_id INTEGER NOT NULL REFERENCES kept_msg_heads ON DELETE CASCADE,
  cont_part INTEGER NOT NULL,
  cont_message_id INTEGER NOT NULL REFERENCES messages ON DELETE CASCADE,
  cont_text TEXT NOT NULL,
  PRIMARY KEY (message_id, cont_part)
);
CREATE TABLE chat_item_continuations(
  chat_item_id INTEGER NOT NULL REFERENCES chat_items ON DELETE CASCADE,
  cont_part INTEGER NOT NULL,
  msg_body BLOB NOT NULL,
  msg_chat_binding TEXT NOT NULL,
  msg_signatures BLOB NOT NULL,
  PRIMARY KEY (chat_item_id, cont_part)
);
```

The head's event and signature are read from its `messages` row. `chat_schema.sql` and the query plans are regenerated by CI.

## 6. Changes by module

| Module | Function | Change |
|---|---|---|
| `Protocol.hs` | types, tags, parse and encode, the functions of 1.1 | 1.1 and section 4 |
| `Messages.hs` | `SndMessage`, `RcvMessage` | `signedConts` |
| `Library/Commands.hs` | `assertAllowedContent` | text over `maxMsgTextLength`: `SELargeMsg`, for sent messages, edits and notes, not forwards |
| `Library/Commands.hs` | `sendGroupContentMessages_`, `APIUpdateChatItem` | `assertRelaysLongMsgs` in groups; the group edit checks `splitLongMsg` before it is sent; the direct edit is sent with `sendDirectContactMessages` |
| `Library/Internal.hs` | `sendDirectContactMessages`, `sendGroupSignedMessages_` | `createSndLongMessages`; heads and continuations delivered together; the heads returned |
| `Library/Internal.hs` | `quoteContent` | the quoted text cut to `maxQuotedTextLength` |
| `Library/Internal.hs` | `sendHistory` | a signed item: its head and stored signed continuations; otherwise the content split again with new message IDs |
| `Library/Subscriber.hs` | direct dispatch, group `processEvent`, `processForwardedMsg` | `receiveBlock`, then each message to process through the existing dispatch; delivery tasks for the head and each continuation |
| `Library/Subscriber.hs` | `groupMessageUpdate` | the signed continuations stored with the item |
| `Store/Messages.hs` | 1.3 | kept heads; `createNewSndChatItem`, `createNewRcvChatItem` and `updateChatItemSignedMsg` store `signedConts` |
| `Controller.hs`, `View.hs` | `ChatErrorType` | `CELargeMsgRelays`; "long message not sent: relay <name> of this channel uses an older version" |
| Kotlin `model/SimpleXAPI.kt` | `processSendMessageCmd`, `apiUpdateChatItem`, `ChatErrorType` | the alert of D6 |
| iOS `Shared/Model/SimpleXAPI.swift`, `ComposeView.swift`, `SimpleXChat/APITypes.swift` | `sendMessageErrorAlert`, `updateMessage`, `ChatErrorType` | the alert of D6 |
| Kotlin `views/chat/ComposeView.kt`, `views/helpers/Utils.kt` | `sendMessage`, `sendMessageAsync` | 1.5 and 2.3: the check on Send; with `textFile`, no text message, the attachment without its text, then `MCFile("")` with message.md; a quote goes with the first message |
| iOS `ComposeView.swift`, `SimpleXChat/ImageUtils.swift` | `sendMessage`, `sendMessageAsync` | as Kotlin |

## 7. Tests

| Rule | Test |
|---|---|
| R1, R3, D13 | `ProtocolTests.hs`, "Long messages": 16,000 characters in 2 blocks, 12,000 Chinese characters beside an image in 4, 15,000 emoji in 4 and 16,000 refused, each joined into the original text |
| D10 | `ProtocolTests.hs`: a code block open at the cut is closed before the line for older apps |
| R2 | `ProtocolTests.hs`: `continues` in `x.msg.new` and `x.msg.update`, and `x.msg.cont`, encode and parse |
| R1, R3, R4, R8, R10 | `Direct.hs`, "send, quote and edit long message": 15,999 characters received whole; 17,000 refused with `SELargeMsg`; a reply quotes 1,000 characters; an edit sends the whole new text |
| R3 | `Groups.hs`, "send long message": two members receive 15,999 characters whole |
| R9, D9 | `Groups.hs`, "show the received text of a long message when the rest is lost": a head without its continuation, then another message |
| R5, R6 | `Groups.hs`, "should send long channel post and its history": through a relay, and to a member who joins later |
| R5, R6, R7 | `Groups.hs`, "should send signed long channel post and its history": verified, and served signed in history |
| R6, D5 | `Groups.hs`, "should refuse long channel post with an older relay": `CELargeMsgRelays` names the relay; the response is recorded for the app tests |
| D6 | Kotlin `LongMessageAlertTest` (send and edit), iOS `LongMessageTests` (send): the alert on the recorded response |
| R11, D15 | Kotlin `LongMessageAlertTest.imageWithTextOverLimit`, iOS `LongMessageTests.testImageWithTextOverLimit`: the alert's texts for an image, and Send as file calls its action |

## 8. Order of work

One pull request: the protocol, the core, the relay alert and the text file offer in both apps, the tests, and the protocol docs.
