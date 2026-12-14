# Long messages: specification

Part 3, for the agents who implement the work and for code reviewers. It follows [1-people.md](1-people.md) and [2-decisions.md](2-decisions.md); [questions.md](questions.md) has no open question. The text file of D12, D15 and D16 is built with the texts of Q11 C. Paths as in part 1; this part describes the code as built on `ep/long-messages-2x`.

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
  -- JSON: "msgId", "part", "text"; msgId is the envelope msgId of the head it continues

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
contEvents :: SharedMsgId -> [Text] -> [ChatMsgEvent 'Json]                -- the head's msgId
headStart :: ChatMsgEvent 'Json -> ChatMsgEvent 'Json                     -- the line for older apps removed, continues kept
joinLongMsg :: ChatMsgEvent 'Json -> [Text] -> ChatMsgEvent 'Json          -- the line for older apps removed, the texts appended
lostContinuationMsg :: ChatMsgEvent 'Json -> [Text] -> ChatMsgEvent 'Json  -- a code block open in the text received closed, then the line of D9
setHeadText :: Maybe MsgContinues -> ChatMsgEvent 'Json -> (Text -> Text) -> ChatMsgEvent 'Json
cmRestExpected :: AChatMsgEvent -> Bool                                     -- a head with valid continuations
eventHasNotification :: ChatMsgEvent e -> Bool                             -- as on master: a head notifies (D17)
```

### 1.2. Messages, `Messages.hs`

```haskell
data SndMessage = SndMessage {..., signedConts :: [SignedMsg]}  -- of a signed head: its signed continuations
data RcvMessage = RcvMessage {..., signedConts :: [SignedMsg]}  -- of a joined signed head: all continuations, or []
data CIMeta c d = CIMeta {..., restExpected :: Maybe Bool}      -- Just True while the rest of a long message is expected; omitted otherwise (D20)
```

### 1.3. Store, `Store/Messages.hs`

```haskell
-- one kept head for each connection of a contact, for each author in a group,
-- or for each forwarding relay of a channel post without an author (Nothing)
data KeptHead = KeptHead {headMsg :: RcvMessage, headEvent :: ChatMsgEvent 'Json, headContinues :: MsgContinues, keptConts :: [KeptCont]}
data KeptCont = KeptCont {keptMsgId :: MessageId, keptText :: Text, keptSignedMsg :: Maybe SignedMsg}  -- text read from the message body

keepMsgHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> RcvMessage -> IO ()
getKeptHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> Maybe GroupMemberId -> IO (Maybe KeptHead)  -- the head that another message releases; the last: the forwarding relay
getContinuedHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> SharedMsgId -> IO (Maybe KeptHead)    -- the head that a continuation names
addKeptContinuation :: DB.Connection -> MessageId -> Int -> MessageId -> IO ()
deleteKeptHead :: DB.Connection -> MessageId -> IO ()

-- an item's restExpected: a kept head exists for the message that created it,
-- EXISTS (SELECT 1 FROM kept_msg_heads kh WHERE kh.message_id = i.created_by_msg_id) in the queries of one item
updateChatItemSignedMsg :: DB.Connection -> ChatItemId -> Maybe SignedMsg -> [SignedMsg] -> Maybe GroupMemberId -> IO ()
updateCIHasLink :: DB.Connection -> Bool -> ChatItem c d -> IO (ChatItem c d)  -- has_link of the text so far
getGroupHistoryItems :: ... -> IO [Either StoreError (CChatItem 'CTGroup, (Maybe SignedMsg, [SignedMsg], Maybe GroupMemberId))]
```

### 1.4. Sending, receiving and errors

```haskell
-- Library/Internal.hs: each event split; its head, then its continuations with the head's signing,
-- in one transaction, so that message IDs follow the order of the blocks; an event over 4 blocks: SELargeMsg for that event
createSndLongMessages :: MsgEncodingI e => NonEmpty (ConnOrGroupId, Maybe MsgSigning, ChatMsgEvent e) -> CM' (NonEmpty (Either ChatError (SndMessage, [SndMessage])))
-- the flags of one agent message: a notification only when it contains a block that is not a continuation before the last (D17)
blockFlags :: MsgFlags -> NonEmpty (Either ChatError (SndMessage, [SndMessage])) -> [MessageId] -> MsgFlags

-- Library/Subscriber.hs
data MsgRest = MRExpected | MRReceived | MRLost  -- the rest of a long message after a block
-- for one received message: the item of a new long message to complete in place, with the head's text so far,
-- and the kept head's update for that block; then the messages to process, each with its continuations' message IDs (a joined or a lost edit)
receiveBlock :: ConnOrGroupId -> Maybe GroupMemberId -> CM () -> RcvMessage -> CM (Maybe (RcvMessage, MsgRest, DB.Connection -> IO ()), [(RcvMessage, [MessageId])])
-- the broker time: of the continuation, checked with the item's time against the edit time limit (D21), except for MRLost;
-- the item updated in place, with its reactions and has_link, without "edited", versions or a notification, in one transaction with the kept head's update;
-- restExpected set from MsgRest
continueDirectMessage :: Contact -> UTCTime -> (RcvMessage, MsgRest, DB.Connection -> IO ()) -> CM ()
-- the same in a group, with the mentions of the whole text; the signed continuations stored when received;
-- the delivery context of the continuation: the message's notification for the last one
continueGroupMessage :: GroupInfo -> Maybe GroupMember -> UTCTime -> (RcvMessage, MsgRest, DB.Connection -> IO ()) -> CM (Maybe DeliveryTaskContext)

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
func showSendTextAsFileAlert(_ preview: ComposePreview, _ sendAsFile: @escaping () -> Void)  // UIAlertController: Cancel, Send as file as preferredAction
private func sendMessageAsync(..., textFile: CryptoFile? = nil) async -> ChatItem?
// SimpleXChat/ImageUtils.swift
public func saveTextFile(_ text: String) -> CryptoFile?  // message.md, encrypted as set
```

## 2. State machines

### 2.1. A kept head, for one connection, group author, or forwarding relay of a channel post without an author

```
state                    event                                            next
none                     x.msg.new with continuations n, 1 <= n <= 3      kept {n, []}; headStart: the item created, restExpected; a relay forwards the head
none                     x.msg.update with continuations n, 1 <= n <= 3   kept {n, []}
none                     head with continuations > 3                      none; the head is shown as it is, with a notification, as older apps show it
none                     x.msg.cont                                       none; dropped with a log
kept {n, rs}             x.msg.cont naming the head, part == |rs| + 1 < n  kept {n, rs ++ [t]}; x.msg.new: the item's text joinLongMsg, MRExpected; a relay forwards the block without a notification
kept {n, rs}             x.msg.cont naming the head, part == n == |rs| + 1 none; x.msg.new: the item's text joinLongMsg, MRReceived, a relay forwards the block with the message's notification; x.msg.update: joinLongMsg applied as an edit, a relay forwards all its blocks
kept {n, rs}             x.msg.cont naming another head, or another part  kept {n, rs}; dropped with a log
kept {n, rs}             x.msg.cont of x.msg.new after the edit time limit, or not applied to the item
                                                                          kept {n, rs}; dropped, an error for the time limit (D21)
kept {n, rs}             another event of the author, not a forward       none; lostContinuationMsg: x.msg.new: the item's text, MRLost; x.msg.update: applied as an edit, a relay forwards its blocks without a notification; then the event
kept {n, rs}             the head's messages row deleted (cleanup)        none; by the foreign key; the item stays as it is
```

A second head of the same author, while one is kept, is "another event" of the last row but one. For a channel post without an author, "another event" is one of the same relay; a continuation finds its head by the head's msgId, from any relay. In the terminal, the head is printed at once, as any message, and each continuation prints only its added text, as lines under the message without the time and the sender, with the message's marks ([>>], (signed)).

A kept head that is verified takes only verified continuations, as `requireVerifiedEdit` does for edits (`Library/Subscriber.hs`): an unsigned one creates the item "message rejected: bad signature" (`RGEMsgBadSignature`) and is dropped; a signed one without a key to verify it is dropped with a log. The item stores the signed continuations when the head and all of them are signed and received.

### 2.2. The sender

```
text over maxMsgTextLength (new message, edit; not a note)    SELargeMsg
blocks: 1                                                     sent as today
blocks: 2 to 4
  channel, a relay below msgContVersion                       CELargeMsgRelays
  otherwise                                                   head and continuations, in one agent call
blocks: more                                                  SELargeMsg; history: the item is sent as one block, as today
```

### 2.3. Send in the apps

```
compose state                                                        Send
new or quoted message to a contact or a group, no live message,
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
  C->>C: assertMsgTextLength: text up to 16,000 characters, except notes
  C->>C: a channel: assertRelaysLongMsgs, or CELargeMsgRelays
  C->>I: sendDirectContactMessages, sendGroupSignedMessages_
  I->>S: createSndLongMessages: each head, then contEvents with the head's msgId; over 4 blocks: SELargeMsg for that event
  I->>A: one call: each head, then its continuations; blockFlags: the notification only with the last block
  C->>S: saveSndChatItems: one item for each head; its signed continuations stored with a signed head in history
```

### 3.2. Receiving

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant S as Store
  N->>R: x.msg.new, continuations = 2
  R->>S: saveRcvMSG as now; keepMsgHead
  R->>R: headStart; newContentMessage or newGroupContentMessage, as now: the item with restExpected
  N->>R: x.msg.cont part 1
  R->>S: getContinuedHead
  R->>R: joinLongMsg so far; continueDirectMessage or continueGroupMessage, MRExpected, within the edit time limit (D21)
  R->>S: one transaction: addKeptContinuation, the item updated
  N->>R: x.msg.cont part 2
  R->>S: getContinuedHead
  R->>R: joinLongMsg; continueDirectMessage or continueGroupMessage, MRReceived: restExpected removed
  R->>S: one transaction: deleteKeptHead, the item updated
  Note over R: a relay or an admin creates a delivery task for each block when it arrives: the head and the last with the message's notification, the others without. An edit's blocks are joined first and applied by messageUpdate or groupMessageUpdate, as now.
```

### 3.3. A lost continuation (D9)

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  N->>R: x.msg.new, continuations = 1
  R->>R: the item with the start of the text, restExpected
  N->>R: another message of the author
  R->>R: lostContinuationMsg: the text received and "... (the rest was not received)"; the item updated in place, MRLost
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
{"v":"9-23","msgId":"<head>","event":"x.msg.new","params":{"content":{"type":"text","text":"<start>\n!- ... (long message, upgrade the app)!"},"continues":{"continuations":1,"olderAppsLength":40}}}
{"v":"9-23","msgId":"<own>","event":"x.msg.cont","params":{"msgId":"<head>","part":1,"text":"<rest>"}}
```

- `continues` is omitted for a message of one block, so such messages are encoded as now.
- The line for older apps (D10) is a newline and `!- ... (long message, upgrade the app)!`; when the head's text ends inside a code block, a line with the block's fence precedes it.
- `msgId` of `x.msg.cont` is the envelope msgId of its head, also for `x.msg.update`, so continuations are bound to the message they continue.
- `XMsgCont_`: no notification or delivery receipt of its own; continuations are signed with the head's signing. The head and the last continuation request the message's notification, from the sender and from relays; the continuations between them do not (D17). A relay forwards the blocks of an edit released as lost without a notification.
- The API: `restExpected` in the item's meta while the rest of a new long message is expected; the item's text grows in `chatItemUpdated` events, and the last one has no `restExpected`.
- Bots:
  - The Claude plugin holds live items until an update ends them (`packages/simplex-chat-mcp/src/hub.ts:793, 802-803`). `isLive` (`src/messages.ts`) also returns true for `meta.restExpected === true`, so that the plugin holds the start and passes the whole text; its filters use the same function (`src/messages.ts:389, 397, 441`, `src/tools.ts:1131, 1281`). The plugin builds against the published `@simplex-chat/types` (`package.json`), so `isLive` reads the field through a local type. It takes effect when the plugin's `simplex-chat` package, 7.2.0 in `package-lock.json`, includes this core.
  - The support bot holds a customer's item with `restExpected` in Grok's profile, and Grok answers its `chatItemUpdated` without `restExpected`, with the whole text (`apps/simplex-support-bot/src/bot.ts`, `onGrokNewChatItems`, `onGrokChatItemUpdated`). The field is read through a local type, as in the plugin. The bot pins `simplex-chat` 7.1.0-beta.10.2 (`package-lock.json`), whose core has no `restExpected`; with a core that has it, `chatItemUpdated` carries `chatItemUpdate` (#8219), so both of its update handlers change with that upgrade.
  - The directory bot reads a new item as a command (`apps/simplex-directory-service/src/Directory/Events.hs:106-110`) and ignores updates (`:104`). Its commands fit one block, so it answers the start of a long message as it answers any text that is not a command.
- The API: the item is unchanged, with the whole text. New error `CELargeMsgRelays`. `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: `continues` and `x.msg.cont`. The bot API types are regenerated by CI.

## 5. Database

Migration `M20261213_long_messages`, SQLite and PostgreSQL:

```sql
CREATE TABLE kept_msg_heads(
  message_id INTEGER PRIMARY KEY REFERENCES messages ON DELETE CASCADE,
  connection_id INTEGER REFERENCES connections ON DELETE CASCADE,
  group_id INTEGER REFERENCES groups ON DELETE CASCADE,
  author_group_member_id INTEGER REFERENCES group_members ON DELETE CASCADE,
  msg_signed TEXT
);
CREATE TABLE kept_msg_continuations(
  message_id INTEGER NOT NULL REFERENCES kept_msg_heads ON DELETE CASCADE,
  cont_part INTEGER NOT NULL,
  cont_message_id INTEGER NOT NULL REFERENCES messages ON DELETE CASCADE,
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

The events and signatures of the head and its continuations are read from their `messages` rows; the forwarding relay of a channel post without an author is `messages.forwarded_by_group_member_id`. `chat_schema.sql` and the query plans are regenerated by CI.

## 6. Changes by module

| Module | Function | Change |
|---|---|---|
| `Protocol.hs` | types, tags, parse and encode, the functions of 1.1 | 1.1 and section 4 |
| `Messages.hs` | `SndMessage`, `RcvMessage` | `signedConts` |
| `Library/Commands.hs` | `assertMsgTextLength` | text over `maxMsgTextLength`: `SELargeMsg`, for sent messages and edits to contacts and groups; not notes or forwards |
| `Library/Commands.hs` | `sendGroupContentMessages_`, `APIUpdateChatItem` | `assertRelaysLongMsgs` in groups; the direct edit is sent with `sendDirectContactMessages` |
| `Library/Internal.hs` | `sendDirectContactMessages`, `sendGroupSignedMessages_` | `createSndLongMessages`; heads and continuations delivered together, with `blockFlags`; a direct message fails when any of its blocks fails |
| `Library/Internal.hs` | `sendGroupMessageFlags` | the error of the one message is thrown as it is |
| `Library/Internal.hs` | `quoteContent` | the quoted text cut to `maxQuotedTextLength` |
| `Library/Internal.hs` | `sendHistory` | a signed item: its head and stored signed continuations; otherwise the content split again with new message IDs; all batches in one agent call |
| `Library/Subscriber.hs` | direct dispatch, group `processEvent`, `processForwardedMsg` | `receiveBlock`; the item to continue through `continueDirectMessage` or `continueGroupMessage`, then each message to process through the existing dispatch; a relay's delivery task for each block as it arrives |
| `View.hs` | `CEvtChatItemUpdated`, `viewItemContinued` | an update of an item with `restExpected` prints the added text only, under the message |
| `Messages.hs`, `Library/Internal.hs` | `CIMeta`, `mkCIMeta`, `mkChatItem_`, `saveRcvChatItem'` | `restExpected`: set for an item created from a head with continuations |
| `Library/Subscriber.hs` | `groupMessageUpdate` | the signed continuations stored with the item |
| `Store/Messages.hs` | 1.3 | kept heads; `createNewChatItem_` stores `signedConts` with a signed head stored for history; `updateChatItemSignedMsg` replaces them; the item queries read `restExpected` from kept heads |
| `Controller.hs`, `View.hs` | `ChatErrorType` | `CELargeMsgRelays`; "long message not sent: relay <name> of this channel uses an older version" |
| Kotlin `model/SimpleXAPI.kt` | `processSendMessageCmd`, `apiUpdateChatItem`, `ChatErrorType` | the alert of D6 |
| iOS `Shared/Model/SimpleXAPI.swift`, `ComposeView.swift`, `SimpleXChat/APITypes.swift` | `sendMessageErrorAlert`, `updateMessage`, `ChatErrorType` | the alert of D6 |
| Kotlin `views/chat/ComposeView.kt`, `views/helpers/Utils.kt` | `sendMessage`, `sendMessageAsync` | 1.5 and 2.3: the check on Send; with `textFile`, no text message, the attachment without its text, then `MCFile("")` with message.md; a quote goes with the first message |
| iOS `ComposeView.swift`, `SimpleXChat/ImageUtils.swift` | `sendMessage`, `sendMessageAsync` | as Kotlin |
| plugin `src/messages.ts` | `isLive` | true for `restExpected` (section 4) |
| support bot `src/bot.ts`, `src/index.ts` | `onGrokNewChatItems`, `onGrokChatItemUpdated` | Grok's items with `restExpected` held until their update without it (section 4) |
| `bots/src/API/Docs/Types.hs` | `CIMeta` | the description of `restExpected` |

## 7. Tests

| Rule | Test |
|---|---|
| R1, R3, D13 | `ProtocolTests.hs`, "Long messages": 16,000 characters in 2 blocks, 12,000 Chinese characters beside an image in 4, 15,000 emoji in 4 and 16,000 refused, each joined into the original text |
| D10, D9 | `ProtocolTests.hs`: a code block open at the cut is closed before the line for older apps, and before the line of the lost rest |
| R2 | `ProtocolTests.hs`: `continues` in `x.msg.new` and `x.msg.update`, and `x.msg.cont`, encode and parse; `blockFlags` and `eventHasNotification`: the notification with the first and the last block |
| R1, R3, R4, R8, R10 | `Direct.hs`, "send, quote and edit long message": 15,999 characters received whole; 17,000 refused with `SELargeMsg`; a reply quotes 1,000 characters; an edit sends the whole new text |
| R5 | `Direct.hs`, "forward long message": received whole after a forward |
| R3, D20 | `Direct.hs`, "complete long message with its reactions and links": the update of a continuation keeps the reaction to the start, and a link in the continuation is found by the link filter |
| R10 | `Local.hs`, "notes have no length limit": a note of 16,999 characters is created and edited |
| R2, R3, R4 | `Groups.hs`, "send long message": two members receive 15,999 characters whole, the notification with the first and the last block, then an edit of 15,999 characters |
| R9, D9 | `Groups.hs`, "show the received text of a long message when the rest is lost": a head without its continuation, then another message |
| R3, R9 | `Groups.hs`, "drop continuations that do not continue the kept long message": a continuation without a head, of another part, naming another head; a head announcing 4 continuations shown as received |
| R3, R4, D9 | `Groups.hs`, "apply an edit of a long message whose rest is not received": the edit's head adds the line of D9 to the start, and the joined edit is applied |
| R5, R6 | `Groups.hs`, "should send long channel post and its history": through a relay, and to a member who joins later |
| R2, R5, R6, R7 | `Groups.hs`, "should send signed long channel post and its history": 15,000 emoji in 4 blocks, verified, the notification with the first and the last block from the owner and from the relay, and served signed in history |
| R6, R9 | `Groups.hs`, "should show the received text of long channel post when the rest is lost": the relay and the member show the text received |
| R2, R3, R6, D20 | `Groups.hs`, "should show long channel post at once and complete it with each block": the member has the item with the start and `restExpected` after the head, its text grows with the next block, and the last one completes it without "edited" and without `restExpected`; the relay forwards each block as it arrives, the first and the last with a notification |
| R9 | `Groups.hs`, "should complete long channel post with the continuation from another relay": a post without an author kept from one relay is not released by another relay's message, and that relay's continuation completes it |
| R7 | `Groups.hs`, "should reject unsigned continuation of signed long channel post": the relay records a bad signature |
| D21 | `Groups.hs`, "should take continuations of long channel post within the edit time limit of its head": a post whose blocks have broker times 5 days before it is received completes; a continuation 4 days after its head is dropped, and the author's next post adds the line of D9 |
| R6 | `Groups.hs`, "should send the received start of long channel post in history": a member who joins while the rest is expected gets the start, and keeps it when the rest arrives |
| U4, D20 | plugin `sessions.test.ts`, "passes a long message once, with its whole text"; support bot `bot.test.ts`, "long message: Grok answers once, at the update with its whole text" |
| R6, D5 | `Groups.hs`, "should refuse long channel post with an older relay": `CELargeMsgRelays` names the relay; the response is recorded for the app tests |
| D6 | Kotlin `LongMessageAlertTest` (send and edit), iOS `LongMessageTests` (send): the alert on the recorded response |
| R11, D15, D16 | Kotlin `LongMessageAlertTest.imageWithTextOverLimit`, iOS `LongMessageTests.testImageWithTextOverLimit`: the same title, text and buttons for an image in both apps, and Send as file calls its action |
| R11, D15 | Kotlin `LongMessageAlertTest.imageWithTextOverLimitSentAsFile`: in `ComposeView`, Send shows the alert; Send as file sends the image without its text, then message.md, in this order |
| R11, D15 | Kotlin `LongMessageAlertTest.imageWithTextOverLimitCancelled`: in `ComposeView`, Cancel sends nothing and keeps the text and the image |

Device test plan, for what the unit tests do not reach:

| Rule | Device | Check |
|---|---|---|
| R11, D15 | iPhone | A text over 16,000 characters with an image: Send shows the alert; Send as file sends the image without its text, then message.md; Cancel keeps the text and the image. Not a unit test: the send button has no label of its own (`SendMessageView.swift`, `sendMessageButton`), and the unit-test build links the core as stubs (`scripts/ci/ios-stub-libs.sh`), so images are not resized there. |
| R2, R3, D17, D20 | iPhone, with the app in the background | A long message from a contact and a long channel post: one notification each, with the start of the text; the message is whole when opened. |

## 8. Order of work

One pull request: the protocol, the core, the relay alert and the text file offer in both apps, the tests, and the protocol docs.
