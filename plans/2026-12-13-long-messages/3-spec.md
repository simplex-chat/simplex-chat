# Long messages: specification

Part 3, for the agents who implement the work and for code reviewers.
It follows [1-people.md](1-people.md) and [2-decisions.md](2-decisions.md).
[questions.md](questions.md) has one open question, Q14, on section 2.3.
The text file of D12, D15 and D16 is built with the texts of Q11 C.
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
-- the text and the continuations of x.msg.new and x.msg.update, with the setter of both;
-- the continuations only when there are at most maxMoreParts
eventText ::
  ChatMsgEvent e -> Maybe (Text, Maybe (NonEmpty MsgPart), Text -> Maybe (NonEmpty MsgPart) -> ChatMsgEvent e)
eventMoreParts :: ChatMsgEvent e -> Maybe (NonEmpty MsgPart)
-- the texts after the start that match the parts, in order, up to the first that does not match
partsAfter :: Text -> NonEmpty MsgPart -> Text -> [Text]
-- an update differs from the item: its start and the item's texts that match its parts against the item's content
updateChanged :: Maybe (NonEmpty MsgPart) -> MsgContent -> MsgContent -> Bool
-- the content with the line of D9
withLostRest :: MsgContent -> Maybe MsgContent
-- the events after which the author's partial item gets the line of D9 (2.1)
releasesPartialItem :: CMEventTag e -> Bool
-- the head without olderAppsLine
headStart :: ChatMsgEvent e -> ChatMsgEvent e
-- the event as it is when it fits one block, or when it needs more than maxMoreParts continuations;
-- otherwise the head with the start of the text and moreParts, and the texts of the continuations
splitLongMsg :: VersionRangeChat -> ChatMsgEvent 'Json -> (ChatMsgEvent 'Json, [Text])
splittableText :: MsgContent -> Maybe Text
```

`splitLongMsg` in one pass:
- each block leaves room for a signature: `maxEncodedMsgLength - 69` bytes;
- the head's room is reserved for 3 entries, whatever the number of continuations;
- the size of a character is its size in the JSON string, from aeson;
- the head's text is the longest start that fits, moved back to a line end within 1,000 characters;
- each continuation is the longest next piece that fits.

### 1.2. Messages, `Messages.hs`

```haskell
-- Just True while more parts of the text are expected; omitted otherwise (D20)
data CIMeta c d = CIMeta {..., itemPartial :: Maybe Bool}
```

`SndMessage` and `RcvMessage` are as on master.

### 1.3. Store, `Store/Messages.hs`

```haskell
-- the parts still expected; Nothing when the item is complete
setItemParts :: DB.Connection -> Maybe (NonEmpty MsgPart) -> ChatItem c d -> IO (ChatItem c d)
getItemParts :: DB.Connection -> ChatItemId -> IO (Maybe (NonEmpty MsgPart))
-- the partial item of a contact
getDirectPartialItem :: DB.Connection -> User -> Contact -> ExceptT StoreError IO (Maybe (CChatItem 'CTDirect))
-- the partial item of a member, or of a channel post the member signed;
-- without a member, of a channel post forwarded by this relay
getGroupPartialItem ::
  DB.Connection -> User -> GroupInfo -> Maybe GroupMemberId -> Maybe GroupMemberId ->
  ExceptT StoreError IO (Maybe (CChatItem 'CTGroup))
-- the mentions of the item's latest message, its head
getItemHeadMentions :: DB.Connection -> ChatItemId -> IO (Map MemberName MsgMention)
-- the text of the item's latest version, for an edited item
updateLastChatItemVersion :: DB.Connection -> ChatItemId -> MsgContent -> IO ()
-- has_link of the text so far
updateCIHasLink :: DB.Connection -> Bool -> ChatItem c d -> IO (ChatItem c d)
```

`itemPartial` is `parts_expected IS NOT NULL` in the queries of one item.

### 1.4. Sending and receiving

```haskell
-- Library/Internal.hs: the continuations of a sent head, each sent on its own, in order;
-- the last with the head's notification, the others silent (D17)
sendContactMsgConts :: Contact -> Bool -> SharedMsgId -> [Text] -> CM ()
sendGroupMsgConts :: GroupInfo -> [GroupMember] -> Bool -> SharedMsgId -> [Text] -> CM ()
-- the results of sends to the same members, one after the other
instance Semigroup GroupSndResult

-- Library/Subscriber.hs, local in processAgentMessageConn
continueDirectMessage :: Contact -> MsgMeta -> SharedMsgId -> Text -> CM ()
-- the Bool: the notification that the sender requested for the block
continueGroupMessage ::
  GroupInfo -> Maybe GroupMember -> RcvMessage -> UTCTime -> Bool -> SharedMsgId -> Text ->
  CM (Maybe DeliveryTaskContext)
-- before an event of releasesPartialItem from an author, or the author's removal (2.1):
-- that author's partial item gets the line of D9 and is complete
releaseDirectPartialItem :: Contact -> CM ()
-- Library/Internal.hs, also called by APIRemoveMembers
releaseGroupPartialItem :: User -> GroupInfo -> Maybe GroupMemberId -> Maybe GroupMemberId -> CM ()
```

### 1.5. Apps, the text as a file (D12, D15)

```kotlin
// views/chat/ComposeView.kt
const val MAX_MSG_TEXT_LENGTH = 16_000
fun showSendTextAsFileAlert(preview: ComposePreview, sendAsFile: () -> Unit)
// the composed message without its text, then textFile
suspend fun sendMessageAsync(..., textFile: CryptoFile? = null): List<ChatItem>?
// views/helpers/Utils.kt
fun saveTextFile(text: String): CryptoFile?  // message.md: app files, encrypted as set; tmpDir for a remote host
```

```swift
// Shared/Views/Chat/ComposeMessage/ComposeView.swift
let MAX_MSG_TEXT_LENGTH = 16_000
// UIAlertController: Cancel, Send as file as preferredAction
func showSendTextAsFileAlert(_ preview: ComposePreview, _ sendAsFile: @escaping () -> Void)
private func sendMessageAsync(..., textFile: CryptoFile? = nil) async -> ChatItem?
// SimpleXChat/ImageUtils.swift
public func saveTextFile(_ text: String) -> CryptoFile?  // message.md, encrypted as set
```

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
  event: x.msg.cont
    dropped with a log

state: partial {p : ps}
  event: x.msg.cont of the item, its text matches p, within the time limit (2.3)
    its text appended in place; mentions, has_link and the last version updated
    next: partial {ps}, or complete when ps is empty
    a relay forwards it; the last one with the notification of D17
  event: x.msg.cont as above, in the main scope, the joined text against the group's rule on SimpleX links
    dropped with a warning, as such an edit
  event: x.msg.cont as above, of an item without text, such as a rejected or moderated head
    dropped with a log, not forwarded
  event: x.msg.cont whose text matches another entry of ps
    dropped with a log
  event: x.msg.cont that matches no entry
    a member or a relay receiving it from the author, on a verified signed item: "bad signature"
    otherwise dropped with a log
  event: x.msg.cont after the time limit
    dropped with an error
  event: x.msg.new, x.msg.update, x.msg.del, x.grp.leave or x.direct.del of the author;
         the author's removal: x.grp.mem.del from another member, or the user's own command
    the line of D9 appended; a failure is reported, and the message is still processed
    next: complete
    then the message is processed
```

The author is:
- a contact;
- a group member;
- for a signed channel post, also its signer;
- for an unsigned channel post, the relay that forwarded it.

A post sent as the group and received straight from its owner has no author on its item.
On a relay, its parts are applied when they arrive.
The owner's next post releases it only when it is signed.

An edit while the item is partial: the edit is another message of the author, so the item is released first.

An update is unchanged (`updateChanged`) when every part it lists matches the item's text after its start,
and its start with those texts makes the item's content.
It is not marked "edited" and adds no version; its parts are still set, as for a change of priority.

### 2.2. The sender

```
text over 16,000 characters (a new message or an edit; not a note)
  SELargeMsg
splitLongMsg: no continuations
  sent as today: an event over one block fails with SELargeMsg, as on master
splitLongMsg: continuations
  a channel with a relay below msgContVersion
    SELargeMsg
  otherwise
    each item in turn: its head, then its continuations, each on its own
```

### 2.3. Continuations within the edit time limit (Q14)

A technical decision, for the owner's approval (Q14):
- a continuation is accepted only within the edit time limit of its message;
- the limit is the receiver's limit for an edit: `withinEditTimeLimit` with `receiverEditTimeLimit`;
- the time is counted from the item's time to the continuation's broker time;
- a later continuation is dropped with an error, and the item stays partial;
- so the start stays, and the line of D9 follows the author's next message.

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
  participant A as Agent
  C->>C: assertMsgTextLength: text up to 16,000 characters, except notes
  C->>C: splitLongMsg for each event
  C->>C: a channel with continuations: assertRelaysMsgConts, or SELargeMsg
  C->>I: without continuations: the items in one call, as today
  C->>I: with continuations: for each item, its head with today's call
  I->>A: the head
  C->>I: sendContactMsgConts or sendGroupMsgConts
  I->>A: each continuation on its own; the last with the head's notification
  C->>C: saveSndChatItems: one item for each head, with the whole text
```

### 3.2. Receiving

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  participant S as Store
  N->>R: x.msg.new with moreParts [p1, p2]
  R->>S: releaseDirectPartialItem or releaseGroupPartialItem: none
  R->>R: headStart; newContentMessage or newGroupContentMessage, as now
  R->>S: saveRcvChatItem': the item, then setItemParts [p1, p2]
  N->>R: x.msg.cont, text t1
  R->>S: the item by its shared msg id and author; getItemParts
  R->>R: msgPart t1 == p1, within the edit time limit
  R->>S: the text appended; setItemParts [p2]
  N->>R: x.msg.cont, text t2
  R->>S: the text appended; setItemParts Nothing: complete
  Note over R: a relay or an admin creates a delivery task for each block when it arrives
  Note over R: the head and the last block with the message's notification, the others without
```

### 3.3. A lost continuation (D9)

```mermaid
sequenceDiagram
  participant N as Agent
  participant R as Library/Subscriber.hs
  N->>R: x.msg.new with moreParts [p1]
  R->>R: the item with the start of the text, itemPartial
  N->>R: an event of the author that releases (2.1)
  R->>R: the author's partial item: the line of D9 appended, complete
  R->>R: then the other message, as now
```

### 3.4. History

```mermaid
flowchart LR
  I["A history item"] --> S{"A stored signed body?"}
  S -- yes --> H["the stored head, as the author signed it"]
  H --> P["the item's text after the head's start, cut by the head's lengths, while each piece matches"]
  S -- no --> U["the current content as a new event"]
  U --> R{"Its rest expected?"}
  R -- yes --> D["the text with the line of D9"]
  R -- no --> L["splitLongMsg: a new head and its continuations"]
  D --> L
```

The continuations in history have no envelope msgId, as file descriptions there.

### 3.5. The text as a file (D15)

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
- `XMsgCont_` has no notification or delivery receipt of its own.
- The head and the last continuation request the message's notification, from the sender and from relays.
  The continuations between them do not (D17).
- Relays and admins forward `x.msg.cont` as `x.msg.update`: `isForwardedGroupMsg`.
- The API:
  - `itemPartial` is in the item's meta while the rest is expected;
  - the item's text grows in `chatItemUpdated` events, and the last one has no `itemPartial`;
  - the completed item is unchanged, with the whole text.
- Docs:
  - `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: `moreParts` and `x.msg.cont`;
  - the bot API types are regenerated by CI.

Bots:

- The Claude plugin holds live items until an update ends them (`packages/simplex-chat-mcp/src/hub.ts`).
  - `isLive` (`src/messages.ts`) also returns true for `meta.itemPartial === true`.
    So the plugin holds the start and passes the whole text.
  - The plugin builds against the published `@simplex-chat/types` (`package.json`).
    So `isLive` reads the field through a local type.
- The support bot holds a customer's item with `itemPartial` in Grok's profile.
  - Grok answers its `chatItemUpdated` without `itemPartial`, with the whole text.
  - Code: `apps/simplex-support-bot/src/bot.ts`, `onGrokNewChatItems` and `onGrokChatItemUpdated`.
  - The field is read through a local type, as in the plugin.
- The directory bot reads a new item as a command (`apps/simplex-directory-service/src/Directory/Events.hs`).
  - It ignores updates.
  - Its commands fit one block.

## 5. Database

Migration `M20261213_long_messages`, SQLite and PostgreSQL:

```sql
ALTER TABLE chat_items ADD COLUMN parts_expected TEXT;
CREATE INDEX idx_chat_items_contacts_parts_expected ON chat_items(user_id, contact_id)
  WHERE parts_expected IS NOT NULL;
CREATE INDEX idx_chat_items_groups_parts_expected
  ON chat_items(user_id, group_id, group_member_id, forwarded_by_group_member_id)
  WHERE parts_expected IS NOT NULL;
```

- `parts_expected`: the JSON of the parts still expected; NULL on a complete item.
- The indexes hold only partial items; they serve the query for an author's partial item.
- The signed head for history is the item's stored signed body, as on master (`item_msg_body`).
- `chat_schema.sql` and the query plans are regenerated by CI.

## 6. Changes by module

Design choices of the build:
1. `x.msg.cont` names the item: an edit's own envelope msgId is not on the item, so the lookup by item needs it.
2. `x.msg.cont` has no part number: the next part is the first entry still expected.
   A continuation that matches a later entry arrived out of order and is dropped with a log.
3. The JSON keys of `MsgPart` are derived from its fields, `partLength` and `partHash`.
   `len` and `hash` as field names would clash under `-Werror=name-shadowing` (`Types.hs` has `hash`).
4. `splitLongMsg` is total: an event that fits one block, or needs over 4, is returned as it is.
   The existing path then refuses an event over one block with `SELargeMsg`, as on master.
5. "Bad signature" is recorded only for a continuation that:
   - comes from its author, not forwarded;
   - continues a verified signed item;
   - matches no part still expected.
   History from two relays repeats continuations without envelope ids; groups without signatures have none to check.
6. The mentions of a continuation are resolved with the mentions of the item's latest message, its head.
7. Each continuation also updates the item's last version, so an edited item's history has the whole text.
8. On a relay, a post sent as the group and received from its owner has no author on its item.
   A signed one keeps its signer for history, so the signer's next post releases it, on the relay and at subscribers.
   The owner's next message does not release an unsigned one; its continuations are applied whenever they arrive.
   Subscribers release an unsigned copy at the relay's next post; it stays partial if that relay is removed first.
   Releasing it at any owner's next post could drop a valid rest when two owners post at once.
   History sends an unsigned post whose rest is expected with the line of D9.
9. The store reads a partial item by contact, or by member, or by the forwarding relay (section 1.3).
   `CDChannelRcv` has no relay, so a chat direction cannot select it.
10. `sendContactMsgConts` and `sendGroupMsgConts` take no signing: `x.msg.cont` is never signed.
11. History sends each batch in its own agent call, as on master.
12. A group send of several items, one of them long, sends one item at a time.
    The results are joined by `Semigroup GroupSndResult`, so the item statuses are created as on master.
13. Only these events release (`releasesPartialItem`; `xGrpMemDel` and `APIRemoveMembers` for removed members):
    - `x.msg.new`, `x.msg.update` and `x.msg.del`;
    - `x.grp.leave`, `x.direct.del` and a removal, after which the author sends nothing more.
    A profile update is sent outside the contact's lock, so it can arrive between a head and its continuations.
14. A relay requests a notification for the last continuation only when its sender requested one.
    The relay's item does not show whether the head was an edit "as new" or one that raised the priority.
    The relay also requires the last block of a message that is neither live nor silent.
15. A continuation of an item without text, such as a rejected or moderated head, is dropped and not forwarded.

`Protocol.hs` (section 1.1 and section 4):
- the types and tags;
- parse and encode;
- the functions of section 1.1;
- `isForwardedGroupMsg`: `x.msg.cont`.

`Messages.hs`:
- `CIMeta`, `mkCIMeta`: `itemPartial`.

`Library/Commands.hs`:
- `assertMsgTextLength`: a text over 16,000 characters gives `SELargeMsg`.
  - It applies to sent messages and edits to contacts and groups.
  - It does not apply to notes or forwards.
- `sendContactContentMessages`, `sendGroupContentMessages_`: section 2.2.
- `APIUpdateChatItem`: the head with today's call, then its continuations.
- `assertRelaysMsgConts`: a channel with a relay below `msgContVersion` gives `SELargeMsg`.
- `APIRemoveMembers`: the partial item of each removed member is released first.

`Library/Internal.hs`:
- `sendContactMsgConts`, `sendGroupMsgConts`;
- `sendGroupMessageFlags`: the error of the one message is thrown as it is;
- `quoteContent`: the quoted text cut to 1,000 characters;
- `sendHistory`: section 3.4;
- `saveRcvChatItem'`: `setItemParts` for an item created from a head;
- `releaseGroupPartialItem`, `lostRestContent`.

`Library/Subscriber.hs`:
- the dispatch of received messages:
  - direct messages;
  - group `processEvent`;
  - `processForwardedMsg`.
- In each of them:
  - `x.msg.cont` goes to `continueDirectMessage` or `continueGroupMessage`;
  - the events of `releasesPartialItem` first release the author's partial item, with errors reported;
  - `x.msg.new` and `x.msg.update` are processed with `headStart`.
- `xGrpMemDel`: the removed member's partial item is released first.
- `continueGroupMessage`: the group's rule on SimpleX links in the main scope, as for the head.
- `messageUpdate`, `groupMessageUpdate`: `setItemParts` from the update; `updateChanged`.

`View.hs`:
- `CEvtChatItemUpdated` of an item with `itemPartial`: the added text only.

`Store/Messages.hs` (section 1.3).

Plugin `src/messages.ts`:
- `isLive`: true for `itemPartial` (section 4).

Support bot `src/bot.ts`, `src/index.ts`:
- `onGrokNewChatItems`, `onGrokChatItemUpdated`: Grok's items with `itemPartial` held until their update without it.

`bots/src/API/Docs/Types.hs`:
- `CIMeta`: the description of `itemPartial`.

Kotlin `views/chat/ComposeView.kt`, `views/helpers/Utils.kt`:
- `sendMessage`, `sendMessageAsync` (sections 1.5 and 2.4):
  - the check on Send;
  - with `textFile`, no text message: the attachment without its text, then `MCFile("")` with message.md;
  - a quote goes with the first message.

iOS `ComposeView.swift`, `SimpleXChat/ImageUtils.swift`:
- `sendMessage`, `sendMessageAsync`: as Kotlin.

## 7. Tests

`ProtocolTests.hs`:
- "Long messages" (R1, R3, D13, D22):
  - 16,000 characters in 2 blocks;
  - 12,000 Chinese characters beside an image in 4 blocks;
  - 15,000 emoji in 4 blocks;
  - 16,000 emoji left as they are, for `SELargeMsg`;
  - a message of one block left as it is.
  - In each: the head lists the length and hash of each continuation;
    every block fits with room for a signature; the start and the continuations join into the text.
- `moreParts` in `x.msg.new` and `x.msg.update`, and `x.msg.cont`, encode and parse.
- `updateChanged`: the whole text of the item is unchanged; an extension at a part boundary is a change.

`Direct.hs`:
- "send, quote and edit long message" (R1, R3, R4, R8, R10):
  - 15,999 characters received whole;
  - 17,000 refused with `SELargeMsg`;
  - a reply quotes 1,000 characters;
  - an edit sends the whole new text.
- "forward long message" (R5): received whole after a forward.
- "complete long message with its reactions and links" (R3, D20):
  - the update of a continuation keeps the reaction to the start;
  - a link in the continuation is found by the link filter.

`Local.hs`:
- "notes have no length limit" (R10): a note of 16,999 characters is created and edited.

`Groups.hs`:
- "send long message" (R2, R3, R4, D24):
  - two members receive 15,999 characters whole;
  - the notification with the first and the last block;
  - then an edit of 15,999 characters.
- "show the received text of a long message when the rest is lost" (R9, D9):
  - a head without its continuation, then another message.
- "show the received text of a long message when its author leaves" (R9, D9):
  - a head without its continuation, then its author leaves.
- "show the received text of a long message when the user removes its author" (R9, D9):
  - a head without its continuation, then the user removes its author.
- "keep a long message open for its rest after a reaction of its author" (R9, 2.1):
  - a reaction between the head and its continuation; the continuation completes the item.
- "drop continuations with SimpleX links where the group prohibits them, in the main scope only" (R6, 2.1):
  - in the main scope the continuation is dropped, and the next message adds the line of D9;
  - in a member support scope it completes the item.
- "drop continuations that do not match the next part of the long message" (R3, R9, D22):
  - a continuation without a head;
  - a continuation of a later part;
  - a continuation naming another item;
  - a continuation that matches no part;
  - a head announcing 4 continuations, shown as received;
  - no "bad signature" in a group without signatures.
- "show an edit of a long message at once and complete it in place" (R3, R4, D9, D24):
  - the edit releases the earlier start with the line of D9;
  - the edit's start is shown at once, and its continuation completes it.
- "should send long channel post and its history" (R5, R6):
  - through a relay;
  - to a member who joins later: the history of an unsigned item.
- "should send signed long channel post and its history" (R2, R5, R6, R7, D22):
  - 15,000 emoji in 4 blocks, with the signed head;
  - the notification with the first and the last block, from the owner and from the relay;
  - the history of a signed item: the stored head and the continuations cut from the text.
- "should notify the last block of an as-new edit of long channel post" (R2, D17, choice 14):
  - the relay forwards the head and the last block of the edit with a notification.
- "should refuse long channel post with an older relay" (R6, D5): `SELargeMsg`.
- "should show the received text of long channel post when the rest is lost" (R6, R9):
  - the member shows the text received and the line of D9;
  - the relay shows the start only (2.1).
- "should show the received text of signed long channel post at the owner's next post" (R9):
  - a signed post without its continuation, then the owner's next signed post;
  - the relay and the member show the text received and the line of D9.
- "should show long channel post at once and complete it with each block" (R2, R3, R6, D20):
  - after the head, the member has the item with the start and `itemPartial`;
  - its text grows with the next block;
  - the last block completes it without "edited" and without `itemPartial`;
  - the relay forwards each block as it arrives.
- "should complete long channel post with the continuation from another relay" (R9):
  - a post without an author from one relay is not released by another relay's message;
  - that relay's continuation completes it.
- "should reject continuation that does not match signed long channel post" (R7, D22):
  - the relay records a bad signature, and keeps the start.
- "should take continuations of long channel post within the edit time limit of its head" (2.3):
  - a post whose blocks have broker times 5 days before it is received completes;
  - a continuation 4 days after its head is dropped;
  - the relay's next post adds the line of D9.
- "should send the received start of long channel post in history with the line of a lost rest" (R6, R9):
  - a member who joins while the rest is expected gets the start with the line of D9;
  - the member keeps it when the rest arrives.

Bots (U4, D20):
- plugin `sessions.test.ts`: "passes a long message once, with its whole text";
- support bot `bot.test.ts`: "long message: Grok answers once, at the update with its whole text".

Apps:
- R11, D15, D16: the same title, text and buttons for an image in both apps; Send as file calls its action.
  - Kotlin `LongMessageAlertTest.imageWithTextOverLimit`.
  - iOS `LongMessageTests.testImageWithTextOverLimit`.
- R11, D15: Kotlin `LongMessageAlertTest.imageWithTextOverLimitSentAsFile`, in `ComposeView`:
  - Send shows the alert;
  - Send as file sends the image without its text, then message.md, in this order.
- R11, D15: Kotlin `LongMessageAlertTest.imageWithTextOverLimitCancelled`, in `ComposeView`:
  - Cancel sends nothing and keeps the text and the image.

Device test plan, for what the unit tests do not reach:

- R11, D15, on an iPhone: a text over 16,000 characters with an image.
  - Send shows the alert.
  - Send as file sends the image without its text, then message.md.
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
