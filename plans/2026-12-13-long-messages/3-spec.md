# Long messages: specification

Part 3, for the agents who implement the work and for code reviewers.
It follows [1-people.md](1-people.md) and [2-decisions.md](2-decisions.md).
[questions.md](questions.md) lists the answered questions; none is open.
The text file of D12, D15 and D16 is built with the alert texts of D16.
Paths are as in part 1; this part describes the code as built on `ep/long-messages-2x`.

## 1. Types

### 1.1. Protocol, `Protocol.hs`

```haskell
-- a continuation, as the head lists it (D22)
data MsgPart = MsgPart
  { partLength :: Int, -- the continuation's text, in Unicode code points
    partHash :: B64UrlByteString -- SHA-256 of the continuation's text in UTF-8
  }

data MsgContainer = MsgContainer {..., moreParts :: Maybe (NonEmpty MsgPart)}

data ChatMsgEvent (e :: MsgEncoding) where
  ...
  XMsgUpdate :: {..., moreParts :: Maybe (NonEmpty MsgPart)} -> ChatMsgEvent 'Json
  XMsgCont :: {msgId :: SharedMsgId, contText :: Text} -> ChatMsgEvent 'Json
  -- JSON: "msgId", "text"; msgId is the item's: the head's for x.msg.new, the msgId of x.msg.update

XMsgCont_ :: CMEventTag 'Json -- "x.msg.cont"

msgContVersion = VersionChat 23 -- unreleased (D11)
maxMoreParts = 3 -- 4 blocks, sent and received (D2, D14)
olderAppsLine = "\n!- ... (long message, upgrade the app)!" -- the end of every head (D10)

-- the length and SHA-256 of a continuation's text
msgPart :: Text -> MsgPart
-- the text and the continuations of x.msg.new and x.msg.update, with the setter of both
eventText ::
  ChatMsgEvent e -> Maybe (Text, Maybe (NonEmpty MsgPart), Text -> Maybe (NonEmpty MsgPart) -> ChatMsgEvent e)
-- moreParts of x.msg.new or x.msg.update: a pattern match, checked before eventText
eventMoreParts :: ChatMsgEvent e -> Maybe (NonEmpty MsgPart)
-- in the parser of x.msg.new and x.msg.update: parts kept only within maxMoreParts and on content with text
validMoreParts :: MsgContent -> Maybe (NonEmpty MsgPart) -> Maybe (NonEmpty MsgPart)
-- the texts after the start that match the parts, in order, up to the first that does not match
partsAfter :: Text -> NonEmpty MsgPart -> Text -> [Text]
-- an update differs from the item: its start and the item's texts that match its parts against the item's content
updateChanged :: Maybe (NonEmpty MsgPart) -> MsgContent -> MsgContent -> Bool
-- the head without olderAppsLine
headStart :: ChatMsgEvent e -> ChatMsgEvent e
-- the UTF-8 size of the text, the preview image and the quoted text: the encoded event is at least this long (D41)
minEncodedSize :: ChatMsgEvent e -> Int
-- a link, image, video or chat link: content with a preview (D31)
hasPreview :: MsgContent -> Bool
-- for an event too large for one block (D27, D41): the head with the start of the text and moreParts,
-- and the texts of the continuations; Nothing without text to split or over the given number of continuations
splitLongMsg :: VersionRangeChat -> Int -> ChatMsgEvent 'Json -> Maybe (ChatMsgEvent 'Json, NonEmpty Text)
-- for an event too large for one block: the event to send and its continuations, up to the given number;
-- a reply with its own preview has its quote's text cut first (D31), any other event is split
fitLongMsg :: VersionRangeChat -> Int -> ChatMsgEvent 'Json -> Maybe (ChatMsgEvent 'Json, [Text])
-- the bytes that the event leaves in one block, with a msgId of 16 bytes
blockRoom :: VersionRangeChat -> ChatMsgEvent 'Json -> Int
-- the longest start of the text within n bytes in a JSON string, and the rest;
-- a text of up to n / 6 characters is whole without a scan, as a character takes at most 6 bytes in JSON
splitAtJsonSize :: Int -> Text -> (Text, Text)
splittableText :: MsgContent -> Maybe Text
```

`fitLongMsg` for a reply with a quote and a preview of its own, as D31 lists them:
1. When the reply fits one block with an empty quote text, the quote's text is cut to the room left; one block.
2. Otherwise the quote's text is cut to the room in a head with an empty start, and the reply is split.
3. When that split needs more than 4 blocks, the quote's text is empty, and the reply is split.

`splitLongMsg` in one pass:
- each block has `maxEncodedMsgLength` bytes, signed or not (D28);
- the head's room is reserved for 3 entries, whatever the number of continuations;
- the size of a character is its size in the JSON string, from aeson (`splitAtJsonSize`);
- the head's text is the longest start that fits (D45);
- each continuation is the longest next piece that fits.

### 1.2. Messages, `Messages.hs`

```haskell
-- Just True while more parts of the text are expected; omitted otherwise (D20)
data CIMeta c d = CIMeta {..., itemPartial :: Maybe Bool}

-- the continuations of a message that its encode found too large; empty for any other message;
-- the quote as sent, for such a message (D31)
data SndMessage = SndMessage {..., msgConts :: [SndMessage], sentQuote :: Maybe MsgContent}

-- pending messages with their event tags, in order: each x.msg.cont joins the message before it (D17)
attachMsgConts :: [(ACMEventTag, SndMessage)] -> [SndMessage]
```

`RcvMessage` is as on master.

```haskell
-- the item after a text-only update; for now only continuations send it (D44)
data ChatItemText (c :: ChatType) = ChatItemText
  { chatInfo :: ChatInfo c,
    chatItemId :: ChatItemId,
    chatDir :: CIDirection c 'MDRcv,
    forwardedByMember :: Maybe GroupMemberId, -- the forwarder of the message that delivered it: the NSE's entity
    text :: Text,
    formattedText :: Maybe MarkdownList,
    markdownBlocks :: Maybe (NonEmpty MarkdownBlock),
    mentions :: Map MemberName CIMention,
    userMention :: Bool, -- the item's flag after the update
    mentionAdded :: Bool, -- the user's mention turned on in an unread item
    notify :: Bool, -- mentionAdded, the chat notifies on mentions only, the item not deleted or silent (D37)
    itemPartial :: Maybe Bool,
    addedText :: Maybe Text
  }
data AChatItemText = forall c. ChatTypeI c => AChatItemText (SChatType c) (ChatItemText c)
-- Controller.hs; the JSON of AChatItemText is that of the record
CEvtChatItemTextUpdated {user :: User, chatItemText :: AChatItemText}
```

### 1.3. Store, `Store/Messages.hs`

```haskell
-- Messages.hs: the parts still expected, the head's mentions and whether it is an edit, the JSON of parts_expected
data ExpectedParts = ExpectedParts
  {nextParts :: NonEmpty MsgPart, headMentions :: Map MemberName MsgMention, headEdit :: Bool}
-- Store/Messages.hs: Nothing when the item is complete; no write when both are Nothing
setItemParts :: DB.Connection -> Maybe ExpectedParts -> ChatItem c d -> IO (ChatItem c d)
-- the columns of the item that expects a continuation, read by one query:
-- by shared message id, with parts_expected IS NOT NULL;
-- in a group, of the member or of the group (group_member_id NULL)
data ItemCont = ItemCont
  { itemId :: ChatItemId,
    groupId :: Maybe GroupId,
    msgContent :: Maybe MsgContent, -- Nothing for an item without message content
    expectedParts :: ExpectedParts,
    userMention :: Bool,
    unread :: Bool,
    deleted :: Bool,
    priority :: MsgPriority,
    hasMentions :: Bool,
    hasVersions :: Bool
  }
getDirectItemCont :: DB.Connection -> User -> ContactId -> SharedMsgId -> IO (Maybe ItemCont)
-- with the item's member and its scope
getGroupItemCont ::
  DB.Connection -> User -> GroupInfo -> Maybe GroupMemberId -> SharedMsgId ->
  IO (Maybe (ItemCont, Maybe GroupMemberId, Maybe GroupChatScope))
data ItemContUpdate = ItemContUpdate
  { msgContent :: MsgContent,
    hasLink :: Bool,
    userMention :: Bool,
    mentions :: Map MemberName CIMention,
    nextParts :: Maybe ExpectedParts -- Nothing when complete
  }
-- one UPDATE of the row; the mention rows replaced when the item had or has mentions;
-- the last version's text when the item has versions
updateItemCont :: DB.Connection -> ItemCont -> ItemContUpdate -> IO ()
-- the scope of a row's group_scope_tag and group_scope_group_member_id; master's two copies use it too
toGroupChatScope :: (Maybe GroupChatScopeTag, Maybe GroupMemberId) -> Maybe GroupChatScope
```

`itemPartial` is `parts_expected IS NOT NULL` in the queries of one item.
A continuation is one transaction: the lookup and the UPDATE, in a contact chat and in a group's main scope.
An item with versions adds the version's UPDATE; mentions add their resolution and rows;
a member support scope adds its scope's member and, for an added mention, its unread count.
A continuation that is not expected or does not match costs the lookup only.
The new text is parsed once, by `parsedMsgContent`.
A continuation does not change the item's status: an item read before its rest arrives stays read (D43).
The mention rows are replaced, not added to: a cut inside a mention can make the set lose a name (D45).

### 1.4. Sending and receiving

```haskell
-- Messages/Batch.hs: a forward element and the length of its message body,
-- without the forward and signature prefixes (D28)
encodeFwdElementBodyLen :: GrpMsgForward -> VerifiedMsg 'Json -> (ByteString, Int)
-- history elements with the lengths of their message bodies; the batches, and the count dropped
batchElements :: Int -> [(ByteString, Int)] -> ([ByteString], Int)

-- Library/Internal.hs: the messages with the continuations of each one after it, batched as messages;
-- True marks a continuation
withMsgConts :: NonEmpty (Either ChatError SndMessage) -> NonEmpty (Bool, Either ChatError SndMessage)
-- the continuations sent without a notification: all but the last of each message (D17)
silentMsgConts :: [Either ChatError SndMessage] -> Set MessageId
-- the agent request of a batch, for one connection; silent when all its messages are silent continuations
msgBatchReq :: Connection -> MsgFlags -> Set MessageId -> (MsgBody -> ValueOrRef MsgBody) -> MsgBatch -> ChatMsgReq

-- Library/Subscriber.hs, local in processAgentMessageConn; the result Bool: a new message completed, for its receipt
continueDirectMessage :: Contact -> SharedMsgId -> Text -> CM Bool
-- the Bool argument: the notification that the sender requested for the block
continueGroupMessage ::
  GroupInfo -> Maybe GroupMember -> RcvMessage -> Bool -> SharedMsgId -> Text -> CM (Maybe DeliveryTaskContext, Bool)
-- the next part matched and the text appended, or the log of a continuation dropped
continuedItem :: Text -> ItemCont -> Either (CM ()) (MsgContent, ParsedMarkdown, Maybe ExpectedParts)
```

### 1.5. Apps, the text as a file (D12, D15)

```kotlin
// views/chat/ComposeView.kt
const val MAX_MSG_TEXT_LENGTH = 16_000
// the second line MR.strings.text_file_saved_unencrypted while files are not encrypted (D30):
// RemoteHostSessionState.Connected.hostEncryptsFiles of a linked phone, else appPrefs.privacyEncryptLocalFiles
fun showSendTextAsFileAlert(sendAsFile: () -> Unit)
// the composed message without its text, then textFile
suspend fun sendMessageAsync(..., textFile: CryptoFile? = null): List<ChatItem>?
// views/helpers/Utils.kt: generateNewFileName("message", "md", dir), message_<yyyyMMdd_HHmmss>.md (D29);
// dir: app files, encrypted as set; tmpDir for a remote host, always encrypted with writeCryptoFile (D36)
fun saveTextFile(text: String): CryptoFile?
// model/SimpleXAPI.kt: the file with its key and nonce (D36)
suspend fun storeRemoteFile(rhId: Long, storeEncrypted: Boolean?, localFile: CryptoFile): CryptoFile?
```

```haskell
-- Controller.hs: /store remote file <rhId>[ encrypt=on|off][ key=<key> nonce=<nonce>] <path> (D36)
StoreRemoteFile {remoteHostId :: RemoteHostId, storeEncrypted :: Maybe Bool, localFile :: CryptoFile}
-- Remote/Types.hs: the phone's file encryption, for the alert (D30)
RHSConnected {sessionCode :: Text, hostEncryptsFiles :: Bool}
-- Remote.hs: an encrypted file to a phone that does not encrypt is uploaded decrypted, then deleted;
-- to a phone that encrypts, it is uploaded as it is and kept encrypted (D36)
storeRemoteFile :: RemoteHostId -> Maybe Bool -> CryptoFile -> CM CryptoFile
-- Remote/Protocol.hs, Remote/Transport.hs: the upload reads the file through CryptoFileHandle
remoteStoreFile :: RemoteHostClient -> CryptoFile -> FilePath -> ExceptT RemoteProtocolError IO FilePath
type EncryptedFile = ((CryptoFileHandle, Word32), LC.SbState)
```

```swift
// Shared/Views/Chat/ComposeMessage/ComposeView.swift
let MAX_MSG_TEXT_LENGTH = 16_000
// UIAlertController: Cancel, Send as file as preferredAction;
// the second line while privacyEncryptLocalFilesGroupDefault is off (D30)
func showSendTextAsFileAlert(_ sendAsFile: @escaping () -> Void)
private func sendMessageAsync(..., textFile: CryptoFile? = nil) async -> ChatItem?
// SimpleXChat/ImageUtils.swift: generateNewFileName("message", "md"), message_<yyyyMMdd_HHmmss>.md (D29);
// app files, encrypted as set
public func saveTextFile(_ text: String) -> CryptoFile?
```

### 1.6. Apps, an added mention (D37)

```kotlin
// model/ChatModel.kt: mode Mentions, the mention turned on, ci.isRcvNew
fun ChatInfo.ntfsMentionAdded(prevItem: ChatItem, ci: ChatItem): Boolean
// model/SimpleXAPI.kt, chatItemUpdateNotify: notify = raised || as new || ntfsMentionAdded
```

```swift
// SimpleXChat/ChatTypes.swift
public func ChatInfo.ntfsMentionAdded(_ prevItem: ChatItem, _ chatItem: ChatItem) -> Bool
// AChatItemUpdate.showNotification (the NSE) and chatItemUpdate (the app): raised || as new || ntfsMentionAdded
```

A continuation, `chatItemTextUpdated` (D44):

```kotlin
// model/ChatModel.kt
class ChatItemText(...) // the record of section 1.2
fun MsgContent.withText(text: String): MsgContent
// the received item with the record's text, markdown, mentions and userMention
fun ChatItem.withText(itemText: ChatItemText): ChatItem
// the loaded item and the chat preview's item replaced; mentionAdded adds 1 to unreadMentions in the main scope
suspend fun ChatsContext.updateChatItemText(rhId: Long?, itemText: ChatItemText)
// model/SimpleXAPI.kt: an inactive user's unread count + 1 for mentionAdded in a mentions-only chat;
// notify: NtfManager.notifyTextUpdated, from the record's chat, markdown and text
```

```swift
// SimpleXChat/ChatTypes.swift: ChatItemText, MsgContent.withText, ChatItem.withText, as Kotlin
// Shared/Model/ChatModel.swift
func updateChatItemText(_ itemText: ChatItemText)
// SimpleXChat/Notifications.swift: the notification from the chat, the sender and the text; the item form wraps it
public func createTextUpdatedNtf(_ user: any UserLike, _ itemText: ChatItemText, _ badgeCount: Int)
  -> UNMutableNotificationContent
// SimpleX NSE: NSENotificationData.textUpdated for notify, by the entity of forwardedByMember or the sender
```

### 1.7. The delivery status of the blocks (D40)

```haskell
-- Messages.hs: the role of a block of a new long message, in chat_item_messages.msg_part
data MsgPartRole = MPRFirst | MPRMiddle | MPRLast -- "first", "middle", "last"
data GroupSndStatus = ... | GSSSent {sndProgress :: SndCIStatusProgress}
  | GSSRcvd {msgRcptStatus :: MsgReceiptStatus, sndProgress :: SndCIStatusProgress} | ...
-- Store/Messages.hs: the rows of a new long message's blocks, with their roles
insertChatItemParts :: DB.Connection -> ChatItemId -> MessageId -> NonEmpty SndMessage -> UTCTime -> IO ()
-- the rows of an edit's continuations, without roles
insertChatItemConts :: DB.Connection -> ChatItemId -> [SndMessage] -> UTCTime -> IO ()
getChatItemIdsByAgentMsgId :: DB.Connection -> Int64 -> AgentMsgId -> IO [(ChatItemId, Maybe MsgPartRole)]
```

`updateDirectItemsStatus'` and `updateGroupMemSndStatus'` in Subscriber.hs: a report of a block without a role is as on master.
A report of a block with a role is first mapped by the role:

| Role | "sent" | "received" | warning | error |
|---|---|---|---|---|
| first | partially sent | partially received | warning | error |
| middle | no change | no change | no change | error |
| last | sent | received | warning | error |

Then it replaces the current status:

| Current | Mapped report | Replaced |
|---|---|---|
| received | any | no |
| partially sent or partially received | an error of the first block | no |
| any other | an error | yes |
| an error | any other | no |
| partially received | received | yes |
| partially received | any other | no |
| any other | any other | yes |

An equal status is no change.
`membersGroupItemStatus` counts partial member statuses: "received" when every member's status is "received",
"partially received" when any member's is "received" or "partially received"; "sent" in the same way.

## 2. State machines

### 2.1. A received item

```
state: complete (parts_expected NULL)
  event: x.msg.new or x.msg.update with moreParts, at most 3 entries
    the item created or edited with the start of the text (headStart)
    next: partial {moreParts}
  event: a head with more than 3 entries
    the head shown as it is, with olderAppsLine, as older apps show it
    next: complete
  event: a head whose item has no message content, as one rejected, blocked or moderated
    no parts kept
    next: complete
  event: x.msg.cont
    dropped with a log

state: partial {p : ps}
  event: x.msg.cont of the item, its text matches p, at any time (2.3)
    its text appended in place; mentions, has_link and the last version updated
    next: partial {ps}, or complete when ps is empty
    a relay forwards it; the last one with the notification of D17
  event: x.msg.cont as above, in the main scope, the joined text against the group's rule on SimpleX links
    dropped with a warning, as such an edit
  event: x.msg.cont as above, of an item without text, such as a rejected head, or one moderated with full deletion
    dropped with a log, not forwarded
  event: x.msg.cont whose text does not match p
    dropped with a log
  event: x.msg.update of the item, within the edit time limit
    the item edited with its start (headStart)
    next: partial {its moreParts}, or complete without them
  event: any other message of the author, or the author's leaving or removal
    processed as now; parts_expected is not changed (D26)
    next: partial {p : ps}
```

A partial item ends only by its rest or by an edit without continuations.
When the rest never comes, the item keeps the text received and `itemPartial`.

An update is unchanged (`updateChanged`) when every part it lists matches the item's text after its start,
and its start with those texts makes the item's content.
It is not marked "edited" and adds no version.
An update without parts of a partial item ends it, also with the same text.

### 2.2. The sender

```
text over 16,000 characters (a new message or an edit; not a note)
  SELargeMsg
createSndMessages: the event encoded once, as on master
  the limit: maxEncodedMsgLength, for a signed event too; no limit lowered for post-quantum encryption (D28)
  it fits
    stored and sent as on master
    a signed element over its batch limit by its signature
      a batch of its own; deliverMessagesB compresses its body to the connection's limit (3.6)
      the delivery fails with today's error when the compressed body does not fit
  too large, a reply with its own preview and a quote (D31)
    fitLongMsg cuts the quote's text: one block, or a head and continuations (1.1)
    the item's quote is the quote as sent
  too large, fitLongMsg: Nothing
    SELargeMsg, as on master
  too large, fitLongMsg: a head and continuations
    the head and its continuations stored in the same transaction
    a channel with a relay below msgContVersion
      SELargeMsg for the whole send; the stored rows stay until the cleanup of messages after 30 days
    a batched send
      the continuations are batched as messages after their head, in one agent call (withMsgConts)
      a batch of continuations before the last requests no notification (D17)
      a continuation refused at send time is reported as a chat error; the results are of the heads
      the item's status follows the reports of all its messages (1.7, D40)
    rows pending for a member
      the rows of the continuations follow the head's row; they are sent in the order of the rows
      read back, each x.msg.cont row joins the message before it as a continuation (attachMsgConts)
      so only the head and the last continuation request a notification (D17)
    an edit to a contact
      sent by sendDirectContactMessages, as the batched send above
      the head's failure is thrown, as on master; a continuation's is reported as a chat error
```

The first message of `x.grp.direct.inv` and of `x.contact` is not split, as on master.
A text between one block and 16,000 characters is refused there by the core, while the apps allow it.

### 2.3. Continuations at any time (D25)

- A continuation is accepted whenever it arrives; the edit time limit does not apply to it.
- An item stays partial until its rest arrives (2.1, D26).

### 2.4. Send in the apps

```
compose state: a new or quoted message to a contact or a group
  conditions:
    no live message
    the text over MAX_MSG_TEXT_LENGTH code points
    the attachment, one of:
      none
      a link
      images
      videos
      a file
  Send: the alert; nothing is sent
    Encrypt local files off: the alert's second line, "It will be saved unencrypted: Encrypt local files is off."
    Cancel: the composed message stays
    Send as file: saveTextFile; sendMessageAsync with text "" and textFile
otherwise
  Send: sendMessageAsync, as today
```

## 3. Flows

### 3.1. Sending

```mermaid
sequenceDiagram
  participant C as Library/Commands.hs
  participant I as Library/Internal.hs
  participant B as Messages/Batch.hs
  participant A as Agent
  C->>C: assertMsgTextLength: text up to 16,000 characters, except notes
  C->>I: the items in one call, as on master
  I->>I: createSndMessages: each event encoded once, as on master
  I->>I: too large: fitLongMsg; the head and its continuations stored in one transaction
  I->>I: a reply with its own preview: its quote's text cut first (D31)
  I->>I: a channel with continuations and a relay below msgContVersion: SELargeMsg
  I->>I: withMsgConts: each head followed by its continuations, as messages
  I->>B: batchMessages, as on master: a signed element over the limit by its signature in its own batch
  I->>I: deliverMessagesB: a body over the limit compressed to it, as on master
  I->>A: the batches in one call; a batch of continuations before the last without a notification
  C->>C: saveSndChatItems: one item for each head, with the whole text and the quote as sent
```

An edit to a contact is sent by `sendDirectContactMessages`: its continuations are batched as messages after its head.

### 3.2. Receiving

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant S as Store
  N->>R: x.msg.new with moreParts [p1, p2]
  R->>R: headStart; newContentMessage or newGroupContentMessage, as now
  R->>S: saveRcvChatItem': the item, then setItemParts [p1, p2] with the head's mentions
  N->>R: x.msg.cont, text t1
  R->>S: one transaction: getDirectItemCont or getGroupItemCont, the item that expects it
  R->>R: msgPart t1 == p1, at any time; the text appended and parsed; the mentions resolved
  R->>S: updateItemCont: the text appended, parts [p2]
  R->>R: chatItemTextUpdated, with the text added
  N->>R: x.msg.cont, text t2
  R->>S: updateItemCont: parts Nothing, complete
  Note over R: a relay or an admin creates a delivery task for each block when it arrives
  Note over R: the head and the last block with the message's notification, the others without
```

### 3.3. A lost continuation (D9, D26)

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant B as Plugin
  N->>R: x.msg.new with moreParts [p1]
  R->>B: the item with the start of the text, itemPartial
  B->>B: the item held in memory
  N->>R: the author's next message
  R->>B: the next item; the partial item unchanged
  B->>B: the held item passed as it is, then the next one
```

### 3.4. History

```mermaid
flowchart LR
  I["A history item"] --> S{"A stored signed body?"}
  S -- yes --> H["the stored head, as the author signed it"]
  H --> P["the item's text after the head's start, cut by the head's lengths, while each piece matches"]
  S -- no --> U["the current content as a new event, encoded once"]
  U --> F{"Over the batch limit?"}
  F -- no --> E["sent as on master"]
  F -- yes --> L["fitLongMsg: a new head and its continuations, or one block with its quote cut"]
  H --> B["batchElements, then each batch over the limit compressed to it (3.6)"]
  P --> B
  E --> B
  L --> B
```

An unsigned item whose rest is expected goes into history with the text received (D26).

The continuations in history have no envelope msgId, as file descriptions there.

### 3.5. The text as a file (D15)

```mermaid
flowchart LR
  S["Send"] --> C{"new or quoted, text over 16,000 code points?"}
  C -- no --> M["sendMessageAsync, as today"]
  C -- yes --> A["the alert; a second line while Encrypt local files is off (D30)"]
  A -- Cancel --> K["the composed message stays"]
  A -- "Send as file" --> F["saveTextFile: message_yyyyMMdd_HHmmss.md, UTC (D29)"]
  F --> T["sendMessageAsync: the attachment without its text, then the text file"]
```

### 3.6. An element over its batch limit (D28)

```mermaid
flowchart LR
  E["An element"] --> F{"Over the batch limit alone?"}
  F -- no --> B["batched as on master; the first element of the next batch when the open one is full"]
  F -- yes --> S{"Its message body over 15,602 bytes?"}
  S -- yes --> X["refused as on master"]
  S -- no --> A["a batch of its own"]
  A --> C{"Its body compressed fits the limit?"}
  C -- yes --> D["sent compressed"]
  C -- no --> Y["fails with today's error"]
```

The sender's encode keeps every message body within 15,602 bytes.
So an element over its batch limit is over it by its signature or forward header,
and only a body that does not compress, such as random binary data, can fail.

| Path | Batching | Compression | Limit |
|---|---|---|---|
| Sends and edits | `batchMessages` | `deliverMessagesB` | 15,602; 13,380 to a contact with post-quantum encryption |
| Forwarding | `batchDeliveryTasks1` | the delivery job, once per job | `maxForwardBatchLength`, 15,763 |
| History | `batchElements` | `sendHistory`, for each batch | `maxForwardBatchLength`, 15,763 |

Agent limits for the body of a message, from `e2eEncAgentMsgLength` less 45 bytes of agent envelope and padding:
- 15,795 bytes without post-quantum encryption;
- 13,573 bytes with it.

Relays and hosts accept members' connections without post-quantum encryption (`Library/Internal.hs:1093-1219`).
So forwarding and history send on connections whose agent limit is 15,795 bytes, over 15,763.
Sends compress to 13,380 bytes when the chat's connection has post-quantum support, as on master.

## 4. Protocol and API

```json
{
  "v": "9-23",
  "msgId": "<item>",
  "event": "x.msg.new",
  "params": {
    "content": {"type": "text", "text": "<start>\n!- ... (long message, upgrade the app)!"},
    "moreParts": [{"partLength": 800, "partHash": "<SHA-256 of the rest, base64url>"}]
  }
}
{"v": "9-23", "msgId": "<own>", "event": "x.msg.cont", "params": {"msgId": "<item>", "text": "<rest>"}}
```

- `moreParts` is omitted for a message of one block, so such messages are encoded as now.
- The line for older apps (D10) is a newline and `!- ... (long message, upgrade the app)!`.
- `msgId` of `x.msg.cont` is the item's: the envelope msgId of `x.msg.new`, or `msgId` of `x.msg.update`.
- `x.msg.cont` is not signable content, so it is never signed (D22).
- `XMsgCont_` has no notification of its own (D17).
- Delivery receipts (D40): the recipient decides after processing a message.
  It sends one for `x.msg.new`, as on master, and for the `x.msg.cont` that completes its message
  (`continueDirectMessage` and `continueGroupMessage` return whether they completed it).
  The continuations of an edit get none, as edits on master (`headEdit`).
- The head and the last continuation request the message's notification, from the sender and from relays.
  The continuations between them do not (D17).
- Relays and admins forward `x.msg.cont` as `x.msg.update`: `isForwardedGroupMsg`.
- The API:
  - `itemPartial` is in the item's meta while the rest is expected, also when the rest never comes (D26);
  - the item's text grows in `chatItemTextUpdated` events, and the last one has no `itemPartial` (D44);
  - each of them has the item's whole text, its markdown and mentions, and the text the continuation added;
  - the completed item is unchanged, with the whole text.
- Docs:
  - `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: `moreParts` and `x.msg.cont`;
  - the bot API types are regenerated by CI.

Bots:

- The Claude plugin holds live items until an update ends them (`packages/simplex-chat-mcp/src/hub.ts`).
  - `isLive` (`src/messages.ts`) also returns true for `meta.itemPartial === true`.
    So the plugin holds the start and passes the whole text.
  - `passLive` passes the member's held items, as they are, before that member's next message.
    So a start whose rest never comes reaches Claude with the next message (D26).
  - `onTextUpdate` replaces the text of a held item, and passes it when the rest has arrived.
    A continuation of an item not held, as one passed before its rest arrived, is ignored.
  - A held item that Claude already has, as an edit of a long message, is passed as an edit (`release`).
  - The tools' watch replaces the text of a collected item (`ChatItemsWatch.updateText`).
  - The tools leave out a partial item only until a later item of its sender arrives (`withoutPending`, D26);
    history returns it as it is.
  - The plugin reads the event through a local type, `ChatItemText` (`src/messages.ts`).
  - The plugin builds against the published `@simplex-chat/types` (`package.json`).
    So `isLive` reads the field through a local type.
- The directory bot reads a new item as a command (`apps/simplex-directory-service/src/Directory/Events.hs`).
  - It ignores updates, and text updates.
  - Its commands fit one block.
- The support bot needs no change: its cards cut each message at 200 characters.

## 5. Database

Migration `M20261213_long_messages`, SQLite and PostgreSQL:

```sql
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;
ALTER TABLE chat_item_messages ADD COLUMN msg_part TEXT;
```

- `parts_expected`: the JSON of the parts still expected and the head's mentions; NULL on a complete item.
- It is read with the item's shared message id, by the existing indexes of that lookup, so it needs no index (D26).
- `msg_part`: "first", "middle" or "last" on the rows of a sent long message's blocks;
  NULL on every other row, edits' continuations included, with no backfill (D40).
- It is read with the row by the existing lookup of a delivery report, so it needs no index.
- The signed head for history is the item's stored signed body, as on master (`item_msg_body`).
- `chat_schema.sql` and the query plans are regenerated by CI.

## 6. Changes by module

Design choices of the build:
1. `x.msg.cont` names the item: an edit's own envelope msgId is not on the item, so the lookup by item needs it.
2. `x.msg.cont` has no part number: the next part is the first entry still expected.
   A continuation that matches a later entry arrived out of order and is dropped with a log.
3. The JSON keys of `MsgPart` are derived from its fields, `partLength` and `partHash`.
   `len` and `hash` as field names would clash under `-Werror=name-shadowing` (`Types.hs` has `hash`).
4. `fitLongMsg` runs only where `minEncodedSize`, or the existing encode after it, found the event too large (D27, D41).
   An event that needs over 4 blocks gets `Nothing`, so it is refused with `SELargeMsg`, as on master.
   So the quote of a reply that fits costs nothing more (D31).
5. A continuation that does not match is dropped with a log, as any other; no "bad signature" item is created.
6. The mentions of a continuation are resolved with the head's mentions, stored with the parts expected.
   A blocked sender's continuation has no mentions, as master's new message of a blocked member.
   The mention flag turns on only by a new mention: a reply to the user and high priority were applied to the head.
7. A continuation of an item with versions also updates its last version,
   so an edited item's history has the whole text.
   A live update makes versions without the edited mark, so the lookup reads whether versions exist.
8. A continuation finds its item among the sender's items, or as a channel post without a member, in one query.
   A channel post is continued by an owner, or by a relay's forward without an author (`validSender`).
   So its rest from any relay completes it.
9. A partial item is found only by the continuation that names it (D26).
   No query looks for an author's partial items, so other messages cost nothing more.
10. `createSndMessages` creates the continuations without signing: `x.msg.cont` is never signed.
11. History sends each batch in its own agent call, as on master.
12. Continuations are batched as messages, after their head, in the agent call of the send.
    A continuation before the last fills its block, so its batch has no other message;
    the last can share a batch with the next message.
    The rows pending for a member keep that order by their order in the table.
    A continuation refused at send time is reported as a chat error; later reports set the item's status (D40).
13. An edit of a partial item replaces its start and its parts (2.1).
    The continuations of the earlier text then match no part and are dropped.
14. A relay requests a notification for the last continuation only when its sender requested one.
    The relay's item does not show whether the head was an edit "as new" or one that raised the priority.
    The relay also requires the last block (D17).
15. A continuation of an item without text, such as a rejected head, or one moderated with full deletion,
    is dropped and not forwarded.
    A head moderated without full deletion keeps its content, so its continuations complete it and are forwarded,
    as master applies an edit of such an item.
16. The relay version check of D5 is in `sendGroupSignedMessages_`, where the recipients are known.
    It refuses the whole send before its messages are delivered.
    The rows of that send are already stored; the cleanup of messages deletes them after 30 days.
17. A send splits a message that is too large only where its caller allows continuations:
    `createSndMessagesMaxConts maxMoreParts` in `sendDirectContactMessages` (sends and direct edits),
    and `sendGroupSignedMessages_` (group sends and edits).
    `createSndMessages`, `sendDirectContactMessage` and `sendGroupMessage'` allow none, so these keep one block,
    as on master (D35):
    - address auto-replies;
    - business chat auto-replies;
    - the first message to a contact connected by invitation;
    - `/feed`, which fails at once when its first message is too large.
18. A signed event is encoded with the limit of any event (D28).
    An element whose message body is within that limit and that is over its batch limit is a batch of its own.
    It is compressed when sent; on master a signed message in that band was not delivered by its sender.
    Relays and history allow 161 bytes over that limit for the forward and signature prefixes and the framing.
    They compress only an element whose prefixes are longer, such as a forward with a long member name.
    An element that does not fit alone and whose message body is over the limit is refused there, as on master.
    The batchers read the body's length only for an element that does not fit alone.
    `encodeFwdElementBodyLen` yields a forward element and its body's length from one encode.
19. `assertMsgTextLength` counts characters only for a text over 16,000 bytes in UTF-8.
20. `headStart` calls `eventText` only for an event with `moreParts`, which the parser keeps only within 3 parts
    and on content with text (`validMoreParts`).
    For a received message without them, both return at a pattern match and build nothing.
21. A continuation reads and writes only the columns it changes, in one transaction, and loads no item (D44).
    The sender of the event is the message's sender: the query matched the item by that member, or it is a channel post.
22. The commands that take a file read `key=<key> nonce=<nonce> <path>` with one parser, `cryptoFileP` (D46).

`Protocol.hs` (section 1.1 and section 4):
- the types and tags;
- parse and encode;
- the functions of section 1.1;
- `isForwardedGroupMsg`: `x.msg.cont`.

`Messages.hs`:
- `CIMeta`, `mkCIMeta`: `itemPartial`.
- `SndMessage`: `msgConts`.
- `MsgPartRole`; `GroupSndStatus` with `sndProgress`; `membersGroupItemStatus` counts partial statuses (1.7).

`Messages/Batch.hs`:
- an element over the limit, with its message body within the raw limit, is a batch of its own (D28), in:
  - `batchMessages`;
  - `batchDeliveryTasks1`;
  - `batchElements`;
- `encodeFwdElementBodyLen`; `encodeFwdElement` is its element.

`Library/Commands.hs`:
- `assertMsgTextLength`: a text over 16,000 characters gives `SELargeMsg`.
  - It applies to messages sent, forwarded or edited to contacts and groups (D42):
    in `sendContactContentMessages`, `sendGroupContentMessages` and the edits.
  - It does not apply to notes.
- The send and group edit call sites are as on master: the split is in `createSndMessagesMaxConts` (D27).
- A direct edit is sent by `sendDirectContactMessages`, which allows continuations.
- `SendMessageBroadcast`: `SELargeMsg` when the first contact's message is too large (D35).
- `prepareSndItemsData`: the item's quote is the message's `sentQuote` when the send cut it (D31).

`Library/Internal.hs`:
- `createSndMessagesMaxConts maxConts`: when `minEncodedSize` of the event is over one block, or its encode fails
  with `SELargeMsg`, `fitLongMsg` with up to `maxConts` continuations, then the head and its continuations (D27, D41);
  `sentQuote` is the head's quote; `createSndMessages` allows none;
- `sendGroupSignedMessagesMaxConts_ maxConts`: as `sendGroupSignedMessages_`, which allows `maxMoreParts`;
  `sendGroupMessageMaxLen'` allows none;
- `batchSendConnMessagesB`:
  - the continuations batched as messages after their head (`withMsgConts`), requests by `msgBatchReq`;
  - the results of the heads returned; the continuations that fail are reported as chat errors;
- `sendGroupSignedMessages_`:
  - the continuations batched as messages after their head, requests by `msgBatchReq`;
  - the relay version check (D5);
  - pending rows for the continuations, after their head;
  - the continuations that fail are reported as chat errors;
- `sendPendingGroupMessages`: the continuations batched after their head (D17); the rows of all of them deleted;
- `sendGroupMessageFlags`: the error of the one message is thrown as it is, "too large" for an edit over 4 blocks (D38);
- `quoteContent`: the quoted text cut by `splitAtJsonSize` (D31):
  - to 500 bytes when the reply's content is replaced by plain text, or the quote keeps an image;
  - to 14,000 bytes otherwise;
- `sendHistory`: section 3.4, with `fitLongMsg`, without the whole encode when `minEncodedSize` is over the limit (D41);
  each batch over the limit compressed to it (D28);
- `saveRcvChatItem'`: `setItemParts` for an item created from a head.

`Library/Subscriber.hs`:
- the dispatch of received messages:
  - direct messages;
  - group `processEvent`;
  - `processForwardedMsg`.
- In each of them:
  - `x.msg.cont` goes to `continueDirectMessage` or `continueGroupMessage`;
  - `x.msg.new` and `x.msg.update` are processed with `headStart`.
- `continueGroupMessage`: the group's rule on SimpleX links in the main scope, as for the head.
- `messageUpdate`, `groupMessageUpdate`: `setItemParts` from the update; `updateChanged`.
- `runDeliveryJobWorker`: the job's body over the limit compressed to it, once per job (D28).
- `checkSendRcpt`: a receipt also for the continuation that completes a new message (section 4, D40).
- `updateDirectItemsStatus'`, `updateGroupMemSndStatus'`: the reports of blocks by their roles (1.7, D40).

`View.hs`:
- `CEvtChatItemTextUpdated`: the added text only, without the marks of the item;
  muted by the item's `userMention`, as an update of the item is.
- `Terminal/Output.hs`: `notify` of the event sets the active chat, as a new message does.
- `CEvtChatItemUpdated` is as on master, so an edit of a partial item shows as an edit.

`Library/Commands.hs`, D46:
- `cryptoFileP` reads `key=<key> nonce=<nonce> <path>`, as `Remote.hs` writes it;
  `/file`, `/image`, `/_upload`, `/_download` and `/store remote file` use it.

`Store/Messages.hs` (section 1.3):
- `getPendingGroupMessages`: also reads `chat_msg_event`, and returns the rows through `attachMsgConts`.
- `createGroupCIMentions` writes its rows by `insertCIMentions`, which `updateItemCont` uses too.

`Library/Subscriber.hs`, continuations (D44):
- `continueDirectMessage`, `continueGroupMessage`: one transaction, then `CEvtChatItemTextUpdated`.
- `notify` of the event: the user's mention added to an unread item, in a chat that notifies on mentions only,
  of an item neither deleted nor silent (D37).

Plugin `src/messages.ts`:
- `isLive`: true for `itemPartial` (section 4).

Kotlin `views/chat/ComposeView.kt`, `views/helpers/Utils.kt`:
- `showSendTextAsFileAlert`: the second line while Encrypt local files is off (D30);
- `sendMessage`, `sendMessageAsync` (sections 1.5 and 2.4):
  - the check on Send;
  - with `textFile`, no text message: the attachment without its text, then `MCFile("")` with the text file;
  - a quote goes with the first message.

iOS `ComposeView.swift`, `SimpleXChat/ImageUtils.swift`:
- `sendMessage`, `sendMessageAsync`: as Kotlin.

Kotlin `model/ChatModel.kt`, `views/chat/ChatItemInfoView.kt`; iOS `SimpleXChat/ChatTypes.swift`, `ChatItemInfoView.swift`:
- `GroupSndStatus` sent and received with `sndProgress`; a partial one shows the pale icon of a partial message status
  in the Delivery tab (D40).

## 7. Tests

`ProtocolTests.hs`:
- "Long messages" (R1, R3, D13, D22):
  - 16,000 characters in 2 blocks;
  - 12,000 Chinese characters beside an image in 4 blocks;
  - 15,000 emoji in 4 blocks;
  - 16,000 emoji not split, so refused with `SELargeMsg`;
  - a message of one block not split;
  - "fills the first block of a text with lines" (D45): the head's text is all that fits, not cut back to a line end.
  - In each: the head lists the length and hash of each continuation;
    every block fits `maxEncodedMsgLength`; the start and the continuations join into the text.
- "shows a group message partially received while a member received only its first block" (D40):
  - `membersGroupItemStatus` of one member received and one partially received;
  - a member status partially received, and one stored as master stores it, read back.
- "counts the JSON size of each character as aeson encodes it" (D31):
  `jsonCharSize` equals the encoded size for every ASCII character and a sample of others.
- `moreParts` in `x.msg.new` and `x.msg.update`, and `x.msg.cont`, encode and parse.
- "parses a signed forward element in a compressed batch" (D28): the forward and the signed body.
- `updateChanged`: the whole text of the item is unchanged; an extension at a part boundary is a change.
- "quotes 500 bytes of JSON text in an image reply" (D31): 1,000 newlines quoted as 250.
- "splits a group text reply with 3 mentions that quotes an image with a full preview" (D31):
  - a 16,000-character reply, 3 mentions of 50-character names, a 500-byte quote and a 14,000-byte preview;
  - the room left in the head is pinned in bytes; every block fits; the text joins whole.
- "cuts the quote of an image reply with a long caption to the room its split leaves" (D31),
  and the same for a link reply:
  - every block fits; the caption joins whole; the quote is shorter and not empty.

`MessageBatching.hs`:
- "sends continuations right after their message, the last one with the notification" (D17 and D27):
  - a long message between two short ones, in JSON batches and in binary batches;
  - the continuations are batched as messages after their head;
  - the batch of the continuation before the last requests no notification;
  - the last continuation shares a batch with the next message.
- "sends pending continuations after their message, only the last one with the notification" (D17):
  - pending rows with their event tags give the same batches as a message with its continuations.
- "batches a task that fits raw but not as a framed singleton alone" (D28), master's test of a large task:
  - the task is the only element of the delivery body.
- "does not create a relay delivery body when every task is oversized": its tasks are now over the raw limit.
- "keeps a task over the raw limit that fits alone for the next batch" (D28): it is not marked large.
- "batches a history element alone when it does not fit, and drops one over both limits" (D28):
  - an element over the raw limit that fits alone, after another one, is a batch of its own;
  - an element over the batch limit alone, within the raw limit, is a batch of its own;
  - an element over both is dropped and counted.

`Direct.hs`:
- "send, quote and edit long message" (R1, R3, R4, R8, R10):
  - 8 lines of 999 Cyrillic characters received whole, in 2 blocks;
  - 17,000 refused with `SELargeMsg`;
  - a text reply quotes 14,000 bytes of JSON: 7 lines, read from the API response (D31);
  - an edit sends the whole new text;
  - an edit of 17,000 characters refused with `SELargeMsg`.
- "link reply quotes what fits beside its preview" (D31):
  - a link reply with a full preview and a 900-character text quotes less than 500 characters;
  - the sender's item and the recipient's item have the same quote.
- "send long message in a batch of several" (R2 and D27):
  - three messages in one send arrive in order, the long one between two short ones;
  - the long one arrives whole.
- "forward long message" (R5): received whole after a forward.
- "first message by invitation over one block fails as too large" (D35):
  - `SELargeMsg` for a message 1 byte over one block, and the contacts still connect, as on master.
- "feed post over one block fails as too large" (D35):
  - `SELargeMsg` for a post 1 byte over one block; the contact receives nothing.
- "show a long message received at its last block, and a continuation's error before it" (R12, D40):
  - with receipts: received; the receipts are of the first and the last block, the middle one is sent;
  - then a middle block's injected error: still received;
  - then its edit of two blocks: no receipt of either block, as edits on master;
  - a message of one block, received, then its edit's injected error: still received, as on master;
  - without receipts: sent; then a middle block's injected error: error.
- "edit of a message without parts does not write its parts" (D26), SQLite only:
  - the recipient's query stats have no write of `parts_expected` after the edit of an ordinary message.
- "complete long message with its reactions and links" (R3, D20, D22, D44):
  - a continuation that does not match is dropped without an error event;
  - the text update has the whole text and the added text, and the item keeps the reaction to the start;
  - a link in the continuation is found by the link filter.
- "forward of a note over 16,000 characters fails as too large" (D42).

`Local.hs`:
- "notes have no length limit" (R10): a note of 16,999 characters is created and edited.

`Groups.hs`:
- "send long message" (R2, R3, R4, D24):
  - two members receive 15,999 characters whole;
  - the notification with the first and the last block;
  - then an edit of 15,999 characters;
  - then an edit of 16,000 emoji, over 4 blocks, refused with `SELargeMsg` (D38).
- "keep a long message partial with its start when the rest is lost" (R9, D9, D26):
  - a head without its continuation, then another message;
  - the start keeps its text, without "edited", with `itemPartial`.
- "drop continuations with SimpleX links where the group prohibits them, in the main scope only" (R6, 2.1):
  - in the main scope the continuation is dropped, and the item keeps its start;
  - in a member support scope it completes the item.
- "drop continuations that do not match the next part of the long message" (R3, R9, D22):
  - a continuation without a head;
  - a continuation of a later part;
  - a continuation naming another item;
  - a continuation that matches no part;
  - a head announcing 4 continuations, shown as received;
  - no "bad signature" in a group without signatures.
- "show an edit of a long message at once and complete it in place" (R3, R4, D24):
  - an edit of a partial item;
  - the edit's start is shown at once, and its continuation completes it.
- "complete long messages of two members whose blocks are interleaved" (R3, R9):
  - the heads of two members, then their continuations;
  - each continuation completes the item of its author.
- "complete long messages of two members whose blocks are interleaved by forwarding" (R3, R9):
  - the same, with one member's blocks forwarded by the host.
- "mention the user in a continuation" (R3, D37, D44), recorded as fixture `updates/group-continued-mention`:
  - mode mentions only: a head without the mention, then its continuation with it, shown unmuted;
  - the same with the item read before its continuation, shown unmuted;
  - mode all: the same;
  - mode mentions only: a head with the mention, then its continuation without one, shown unmuted.
- "show a long message received by each member at its last block" (R12, D40):
  - both members' statuses are received, and so is the message.
- "send signed message over one block only by its signature whole" (R1, D28):
  - a signed group message of about 15,560 bytes of JSON reaches a member without continuations.
- "should send long channel post and its history" (R5, R6):
  - through a relay;
  - to a member who joins later: the history of an unsigned item.
- "should send signed long channel post and its history" (R2, R5, R6, R7, D22):
  - 15,000 emoji in 4 blocks, with the signed head;
  - the notification with the first and the last block, from the owner and from the relay;
  - the history of a signed item: the stored head and the continuations cut from the text.
- "should send signed channel post over one block only by its signature whole" (R1, R7, D28):
  - a post of about 15,560 bytes of JSON reaches a subscriber through the relay without continuations.
- "should send signed channel post over one block only by its signature whole in history" (R1, R6, D28):
  - the same post reaches a member who joins later, without continuations.
- "should notify the last block of an as-new edit of long channel post" (R2, D17, choice 14):
  - the relay forwards the head and the last block of the edit with a notification.
- "should refuse long channel post with an older relay" (R6, D5): `SELargeMsg`.
- "should show long channel post at once and complete it with each block" (R2, R3, R6, D20):
  - after the head, the member has the item with the start and `itemPartial`;
  - its text grows with the next block;
  - the last block completes it without "edited" and without `itemPartial`;
  - the relay forwards each block as it arrives.
- "should complete long channel post with the continuation from another relay" (R9):
  - a post without an author from one relay, then another relay's message;
  - that relay's continuation completes it.
- "should reject continuation that does not match signed long channel post" (R7, D22):
  - the relay drops it, and the matching continuation completes the item.
- "should complete long channel post with a continuation after the edit time limit" (R3, 2.3, D25):
  - a continuation 4 days after its head completes the item.
- "should send the received start of long channel post in history" (R6, R9, D26):
  - a member who joins while the rest is expected gets the start;
  - the member keeps it when the rest arrives.

Bots (U4, D20, D26):
- plugin `sessions.test.ts`:
  - "passes a long message once, with its whole text";
  - "passes an edit of a long message as an edit, with its whole text";
  - "passes the start of a member's long message whose rest never comes before that member's next message".
- plugin `messages.test.ts`:
  - "leaves out a long message until a later message of its sender";
  - "mentions the agent when the rest of a long message does".

Apps:
- R11, D15, D16: the same title, text and buttons in both apps; Send as file calls its action.
  - Kotlin `LongMessageAlertTest.textOverLimitAlert`.
  - iOS `LongMessageTests.testTextOverLimitAlert`.
- R11, D30: with Encrypt local files off, the alert's text has the second line.
  - Kotlin `LongMessageAlertTest.textOverLimitAlertUnencrypted`.
  - iOS `LongMessageTests.testTextOverLimitAlertUnencrypted`.
- R11, D15, D16, D29, D30: Kotlin `LongMessageAlertTest.imageWithTextOverLimitSentAsFile`, in `ComposeView`:
  - Send shows the alert, with the same text as without an image, and the second line, as encryption is off;
  - Send as file sends the image without its text, then the text file, in this order;
  - the text file is named `message_<yyyyMMdd_HHmmss>.md`.
- R11, D39: Kotlin `LongMessageAlertTest.linkWithTextOverLimitSentAsFile`, in `ComposeView`:
  - Send as file of a text with a link preview sends only the text file.
- R11, D15: Kotlin `LongMessageAlertTest.imageWithTextOverLimitCancelled`, in `ComposeView`:
  - Cancel sends nothing and keeps the text and the image.
- R11, D30: on a linked desktop, the second line follows the phone's setting, not the desktop's.
  - Kotlin `LongMessageAlertTest.textOverLimitAlertLinkedPhoneEncrypts`: no second line.
  - Kotlin `LongMessageAlertTest.textOverLimitAlertLinkedPhoneUnencrypted`: the second line.
- R11, D36: `RemoteTests` "stores a locally encrypted file without a plain copy on the desktop":
  - to a phone that does not encrypt: the phone has the plain text; the desktop has no file left;
  - stored encrypted: the phone's file and the desktop's copy read with the same key;
  - an encrypted file over 1 MB to a phone that does not encrypt: the phone has the plain text.
- R3, D37, D44: on the recorded events, Kotlin `ChatItemUpdateTest` and iOS `ChatItemUpdateTests`:
  - `mentionInContinuationNotifiesInModeMentions`: one notification with the whole text;
    the loaded item and the preview with the whole text; one unread mention;
  - `mentionInContinuationOfReadItemDoesNotNotify`;
  - `mentionInContinuationDoesNotNotifyAgainInModeAll`: only the head's notification;
  - `mentionAddedByEditNotifiesInModeMentions`, on `updates/group-mention`;
  - `mentionEditsInAnotherProfileChangeItsUnreadCount`: the added mention also notifies in another profile.
- R3, D37: iOS `ChatItemUpdateTests.testExtensionShowsAddedMention`, for the NSE: `notify` of the text updates.
- D46: `RemoteTests` "should send files from CLI to a host that encrypts files": `/f` from the desktop arrives whole.

Device test plan, for what the unit tests do not reach:

- R11, D15, on an iPhone: a text over 16,000 characters with an image.
  - Send shows the alert.
  - Send as file sends the image without its text, then the text file, named `message_<yyyyMMdd_HHmmss>.md`.
  - Cancel keeps the text and the image.
  - It is not a unit test:
    - the send button has no label of its own (`SendMessageView.swift`, `sendMessageButton`);
    - the unit-test build links the core as stubs (`scripts/ci/ios-stub-libs.sh`), so images are not resized there.
- R2, R3, D17, D20, on an iPhone, with the app in the background: a long message from a contact and a long channel post.
  - One notification each, with the start of the text.
  - The message is whole when opened.

## 8. Order of work

One pull request:
- the protocol;
- the core;
- the text file offer in both apps;
- the tests;
- the protocol docs.
