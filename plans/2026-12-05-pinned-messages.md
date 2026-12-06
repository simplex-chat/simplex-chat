# Pinned messages

Code references: master `569c95310`.

The request:

> implement pinning single or multiple messages to any chat by an owner, admin or moderator

Feature requests: #3749, #6263, #1684, #3724.

## 1. What users see

Before: a message cannot be kept visible. An announcement in a group or channel scrolls away, and a member who joins later receives it only among the last 100 messages of the history.

After:

| Chat | Who pins and unpins | Who sees the pin |
|---|---|---|
| 1:1 chat | either contact | both contacts |
| group | owners, admins, moderators | all members |
| channel | owners, admins, moderators | all subscribers |
| business chat | owners, admins, moderators of the business | all participants |
| member support chat | owners, admins, moderators | the member and the moderators of that chat |
| private notes | the user | the user |

- Messages with content can be pinned: text, link, image, video, voice, file, chat link. Reports, deleted, moderated and blocked messages, events and calls cannot be pinned.
- In groups, a moderator pins any message, also one of an owner.
- Several messages are pinned at once from the selection toolbar.
- The pinned bar at the top of the chat shows the latest pin: "Pinned message" with one pin, "Pinned message 2 of 3" with more, and one line of its text. With a tap on the bar, the chat is scrolled to the message, and the bar then shows the next older pin. With the list button, all pins are listed, newest first.
- A pinned message has a pin mark next to its time.
- A pin or unpin adds an event line to the chat, such as "alice pinned a message" or "you unpinned a message"; with a tap on the line, the chat is scrolled to the message. The line has no notification and no unread count. Private notes have no event lines.
- In a channel, a pin by an owner in the main chat is shown as by the channel, as the owner's posts are: its event line names no member.
- A deleted, moderated or blocked message is not shown as pinned; a message removed by the chat's message retention or by its disappearing timer loses its pin. An edited message is shown with its current text.
- When two people pin and unpin one message at the same time, every participant ends with the action of the later time.
- A member who joins a group or channel with "Recent history" on receives the 100 most recent pins of current owners, admins and moderators, with their messages, also when the messages are older than the 100 most recent ones.
- A member who joined after a message had left the 100-message history, and before the message was pinned, does not see that pin. The pin is applied if the message is received later.
- A core of an earlier release ignores pins. A forwarding admin or a relay of an earlier release does not forward pins, so its members do not receive them. An earlier desktop app linked to a mobile of this release shows the pin event lines as invalid items.
- The public web page of a channel is unchanged.

```
┌──────────────────────────────────────┐
│ <  Team                           ⓘ  │
├──────────────────────────────────────┤
│ 📌 Pinned message 2 of 3          ☰  │
│    Meeting moved to Friday 10:00     │
├──────────────────────────────────────┤
│ alice                                │
│ ┌──────────────────────────────┐     │
│ │ Meeting moved to Friday 10:00│     │
│ │                  📌 10:02    │     │
│ └──────────────────────────────┘     │
│         alice pinned a message       │
│ bob                                  │
│ ┌────────────┐                       │
│ │ ok, thanks │                       │
│ └────────────┘                       │
└──────────────────────────────────────┘
```

## 2. Protocol

```
x.msg.pin params
  msgId      base64url    shared ID of the pinned message
  memberId   base64url    optional: member ID of the author of the message; absent in 1:1 chats and for channel posts
  scope      msgScope     optional: member support scope of the message
  asGroup    boolean      optional: sent only as true, by an owner pinning as the channel
  pin        boolean      true: pin, false: unpin
  pinTs      timestamp    time of the action, set by the sender
```

```
Protocol.hs
  ChatMsgEvent          XMsgPin {msgId, memberId, scope, asGroup, pin :: Bool, pinTs :: UTCTime}, after XMsgReact (:490)
  CMEventTag            XMsgPin_ "x.msg.pin": strEncode (:1209), strP (:1270), toCMEventTag (:1333)
  appJsonToCM           XMsgPin <$> p "msgId" <*> opt "memberId" <*> opt "scope" <*> opt "asGroup" <*> p "pin" <*> p "pinTs" (:1519)
  chatToAppMessage      "memberId" .=? , "scope" .=? , "asGroup" .=? , "msgId", "pin", "pinTs" (:1604)
  isForwardedGroupMsg   True (:552)
  requiresSignature     True (:1442): signed by groupMsgSigning (Internal.hs:2424), required in channels (withVerifiedMsg, Subscriber.hs:4201)
```

- The chat protocol version is unchanged.
- A core of an earlier release parses the event as XUnknown and emits a logged error event only: 1:1 chats Subscriber.hs:617, groups :1142, which neither app decodes. As a forwarding admin of a group (`isUserGrpFwdRelay`, :3911) or as a relay it creates no delivery task for the event (:1143).
- A forwarded x.msg.pin requires an author (`withAuthor`, Subscriber.hs:4177): a pin forwarded as the channel (`FwdChannel`, :4139) is rejected.
- `pinTs` more than one day after the broker time of the event: the event is rejected.
- `docs/protocol/simplex-chat.md`, `docs/protocol/simplex-chat.schema.json`: the event and its receiver rules; `docs/protocol/channels-protocol.md` (:111-127): x.msg.pin in the table of signed events.

## 3. Database

Migration `M20261205_chat_item_pins`, SQLite (STRICT) and Postgres.

```
chat_item_pins
  chat_item_pin_id      INTEGER PRIMARY KEY
  contact_id            INTEGER REFERENCES contacts ON DELETE CASCADE
  group_id              INTEGER REFERENCES groups ON DELETE CASCADE
  note_folder_id        INTEGER REFERENCES note_folders ON DELETE CASCADE
  chat_item_id          INTEGER REFERENCES chat_items ON DELETE CASCADE             NULL while the message is not received
  item_member_id        BLOB                                                        pending rows: member ID of the author, NULL for channel posts
  shared_msg_id         BLOB                                                        pending rows: shared ID of the message
  pinned                INTEGER NOT NULL                                            1: pinned, 0: unpinned
  pin_ts                TEXT NOT NULL                                               pinTs of the last applied action
  pin_group_member_id   INTEGER REFERENCES group_members ON DELETE SET NULL         group member of the last applied action
  pin_as_group          INTEGER NOT NULL DEFAULT 0                                  pending action sent as the channel
  pin_msg_body          BLOB                                                        signed x.msg.pin of the last applied action
  pin_chat_binding      TEXT
  pin_signatures        BLOB
  created_at            TEXT NOT NULL
  updated_at            TEXT NOT NULL
```

```
indexes
  idx_chat_item_pins_chat_item_id         UNIQUE (chat_item_id) WHERE chat_item_id IS NOT NULL
  idx_chat_item_pins_contact_id           (contact_id)
  idx_chat_item_pins_group_id             (group_id, item_member_id, shared_msg_id)
  idx_chat_item_pins_note_folder_id       (note_folder_id)
  idx_chat_item_pins_pin_group_member_id  (pin_group_member_id)
```

- One row per message: the last applied pin or unpin, by `pin_ts`. An action with an earlier `pin_ts` is not applied; at an equal `pin_ts` only an unpin over a pin is applied, so that every member ends in the same state (upsert with `WHERE excluded.pin_ts > chat_item_pins.pin_ts OR (excluded.pin_ts = chat_item_pins.pin_ts AND excluded.pinned < chat_item_pins.pinned)`).
- The unique index on `chat_item_id` is partial, so that the lookups of pending rows use `idx_chat_item_pins_group_id`: on SQLite by group, author and message ID; on PostgreSQL by group, as `IS NOT DISTINCT FROM` is not an index condition there.
- A row with `chat_item_id` NULL is an action received before its message (pending). A pending action replaces an older one in the same transaction; when the message is received, the newest pending action is linked and the others are deleted. Pending rows older than 30 days are deleted with old messages (`cleanupManager`, Commands.hs:6808).
- A deleted chat item deletes its row by the cascade.

```mermaid
stateDiagram-v2
  [*] --> Pending: action received before its message
  [*] --> Applied: action on a received message
  Pending --> Pending: newer action
  Pending --> Applied: message received
  Pending --> [*]: 30 days without the message
  Applied --> Applied: newer pin or unpin
  Applied --> [*]: chat item deleted
```

## 4. Core

### 4.1 Types

```
Messages.hs
  CIMeta.pinnedAt :: Maybe UTCTime         new field (:546), pin_ts of a pinned row; JSON omitted when Nothing
  mkCIMeta                                 new parameter; pinnedAt = Nothing when itemDeleted is set (:555)
  dummyMeta                                pinnedAt = Nothing (:617)
  deletedCIMeta                            itemDeleted, editable, deletable and pinnedAt of a deleted item,
                                           used by the six functions of Store/Messages.hs that mark items deleted (:2709, :2929, :3000, :3029, :3067, :3080)
  ciPinAllowed, ciContentPinAllowed        message content other than a report, not deleted
  ciPinChanged pin                         ciPinAllowed and the pinned state differs from pin
  ChatItemPin {pinned, pinTs, pinMember :: Maybe GroupMemberId, pinMsg :: Maybe SignedMsg}
Store/Messages.hs
  ChatItemModeRow                          + Maybe UTCTime (:2314)
  item queries                             LEFT JOIN chat_item_pins cip ON cip.chat_item_id = i.chat_item_id AND cip.pinned = 1
                                           direct (:2750), group (:3169), local (:3282)
Internal.hs
  saveRcvChatItem'                         links the pending action of a received group item with message content (:3132)
CIContent.hs
  CIMsgPin {pinned :: Bool, pinnedItemId :: Int64}
  CISndMsgPin :: CIMsgPin -> CIContent 'MDSnd           "pinned a message" / "unpinned a message"
  CIRcvMsgPin :: CIMsgPin -> CIContent 'MDRcv
  JSON, DB JSON, toCIContentTag "sndMsgPin" / "rcvMsgPin"; ciRequiresAttention False, so created read (CIContent.hs:215)
```

### 4.2 API

```
commands
  APIPinChatItems {chatRef :: ChatRef, chatItemIds :: NonEmpty ChatItemId, pin :: Bool}
    /_pin <chatRef> <chatItemIds> on|off
  APIGetPinnedChatItems {chatRef :: ChatRef}
    /_get pinned <chatRef>
  PinMessage {pin :: Bool, chatName :: ChatName, pinnedMessage :: Text}
    /pin <chatName> <text>
    /unpin <chatName> <text>
responses
  CRChatItemsPinned {user :: User, chatItems :: [AChatItem]}       the requested items after the action
  CRChatItems                                                       for APIGetPinnedChatItems, newest pin first
events
  CEvtChatItemsPinned {user :: User, chatItems :: [AChatItem]}     an item whose pin or order changed
  CEvtNewChatItems                                                  event lines, also of the user's own actions (createInternalChatItem, Internal.hs:3425)
```

- `bots/src/API/Docs`: APIPinChatItems, CRChatItemsPinned, CEvtChatItemsPinned and CIMsgPin documented; APIGetPinnedChatItems undocumented, as APIGetChatItems; PinMessage among the CLI commands. Generated `bots/api`, TypeScript and Python types.
- `View.hs`: one line per item, `<chat> pinned: <text>` or `<chat> unpinned: <text>`.

### 4.3 Sending

`APIPinChatItems`, next to `APIChatItemReaction` (Commands.hs:1018):

```
each chat       items whose pinned state changes (ciPinChanged)
                pinTs = the current time in whole seconds, or 1 s after the stored pin_ts when that is later;
                whole seconds, as the item times sent in quotes, so that pinTs reveals no finer device clock offset
1:1 chat        contact lock; items with a shared ID; x.msg.pin per item, one batch (sendDirectContactMessages)
group           group lock; user role >= moderator and active (assertUserGroupRole, Commands.hs:4344)
                each item in the scope of the chat reference
                recipients of getGroupRecipients (as for reactions, :1045)
                asGroup = sendAsGroup' (Messages.hs:122)
                memberId of each item: chatItemMember (Messages.hs:374), as for reactions (:1052)
                x.msg.pin per item, signed, one batch (sendGroupMessages)
notes           no event, no event line
stored          the action with its signed message; event lines; CRChatItemsPinned
```

### 4.4 Receiving

```mermaid
flowchart TD
  E["x.msg.pin"] --> T{"pinTs within one day<br>of the broker time"}
  T -->|no| X["error event, not forwarded"]
  T -->|yes| C{chat}
  C -->|1:1| D["message by shared ID, either direction"]
  D -->|found, pinnable, pinTs newer| DA["apply; event line when pinned state changed"]
  D -->|otherwise| DI["ignore"]
  C -->|group| R{"sender role >= moderator,<br>asGroup only by an owner"}
  R -->|no| X
  R -->|yes| F["message by memberId and shared ID,<br>or channel post"]
  F -->|found, pinnable, pinTs newer| GA["apply; event line when pinned state changed;<br>forward in the message's scope"]
  F -->|found, otherwise| GN["forward only"]
  F -->|not found| P["pending action, forward in the event's scope"]
  P --> A["message received: newest pending action linked;<br>event line when it is a pin"]
```

- 1:1 chats: `processEvent` (Subscriber.hs:595).
- Groups: `processEvent` (:1092) and `processForwardedMsg` (:4152), next to `groupMsgReaction` (:2226). The role is the sender's role at receipt; in channels the signature is required (`withVerifiedMsg`, :4182).
- An applied action is reported by `CEvtChatItemsPinned` when the item is or was pinned; the event line `CIRcvMsgPin` is by the sender (`CDGroupRcv`) or by the channel for `asGroup` (`CDChannelRcv`), at the broker time of the event. A pending action is linked only when its pinner is a current moderator, admin or owner, and an owner for `pin_as_group`. A linked pending pin adds its event line after the message, also when the message is received as an update, at the broker time of the message, by the pinner or by the channel.
- Relays apply pins as members and forward them.

```mermaid
sequenceDiagram
  participant O as Owner app and core
  participant R as Relay core
  participant S as Subscriber core
  participant A as Subscriber app
  O->>O: chat_item_pins row, event line
  O->>R: x.msg.pin with pinTs, signed
  R->>R: verify, role >= moderator, row
  R->>S: forward with the signature
  S->>S: verify, role >= moderator, row when pinTs is newer, event line
  S->>A: chatItemsPinned, newChatItems
  A->>A: pinned bar, pin mark, event line
```

### 4.5 History

`sendHistory` (Internal.hs:1421), when "Recent history" is on:

```
pins      the 100 newest pinned rows of main-scope items in the history (include_in_history, not deleted)
items     getGroupHistoryItems (Store/Messages.hs:3812): the 100 most recent items,
          preceded by the items of those pins that are older, in time order
forwards  after the items: each pin whose pinner is a current member with role >= moderator,
          its stored signed x.msg.pin forwarded as by the pinner (FwdMember), msgTs = pin_ts
receiver  applies each pin as received (4.4), event line at pin_ts
```

```mermaid
sequenceDiagram
  participant H as Host or relay core
  participant N as New member core
  H->>N: history: older pinned items, then the last 100 items
  H->>N: x.msg.pin of each pin, signed by its pinner
  N->>N: items, pins, event lines at their times
```

### 4.6 Threat model

| Party | Can | Cannot |
|---|---|---|
| member below moderator | nothing | pin: rejected by every receiver |
| moderator, admin, owner | pin and unpin any message of the chat's scope, with a time up to one day ahead; add an event line at every member with each pin or unpin; store pending pins of unknown message IDs at every member for 30 days | pin as the channel unless owner; pin after demotion |
| relay | withhold, delay or replay a signed pin or unpin; serve a stale pin to a new subscriber | forge or alter a pin: the signature is required; override a newer action by a replay: `pinTs` is signed |
| forwarding admin of a group | as a relay, without the signature requirement | |
| contact in a 1:1 chat | pin and unpin any message of the chat; add an event line with each pin or unpin | |
| client of an earlier release | ignore pins; as a forwarding admin or relay, not forward them | |

## 5. Apps

Both apps, iOS (`apps/ios`) and Android/desktop (`apps/multiplatform`):

```
types            CIMeta.pinnedAt; CIContent sndMsgPin, rcvMsgPin with CIMsgPin; showNotification false for both
API              apiPinChatItems, apiGetPinnedChatItems; response chatItemsPinned; event chatItemsPinned
model            pinned items of the open chat or member support scope, newest pin first:
                   cleared when a chat opens, then loaded (apiGetPinnedChatItems) and kept only while that chat is open;
                   an error is ignored without an alert (older core of a remote host)
                   updated by the items of newChatItems, chatItemsPinned, chatItemUpdated and chatItemsDeleted
                   items of a removed member dropped; cleared with the chat
can pin          1:1 chats: messages can be sent to the contact (sndReady); notes: always; groups: user role >= moderator, member active
                 the core refuses items without a shared ID in 1:1 chats and groups
item menu        Pin / Unpin, after Forward
selection        Pin / Unpin in the toolbar: Unpin when all selected are pinned
pinned bar       below the chat toolbar, above the items, also in member support chats
                 pin icon, "Pinned message" or "Pinned message n of N", one line of the item text (ChatItem.text: text, voice message with duration, or file name)
                 tap: scroll to the item (loaded around it when not loaded), then the next older pin
                 list button with 2 or more pins
pinned list      iOS: sheet, newest pin first; tap: scroll to the item; swipe: Unpin for users who can pin
                 Kotlin: dropdown on the bar, newest pin first; click: scroll to the item
pin mark         pin icon in the item's meta, before the time
event line       CIEventView text, "you pinned a message" for the user's own action; tap: scroll to pinnedItemId
strings          base strings.xml; iOS NSLocalizedString keys
```

## 6. Tests and docs

```
core                 Direct.hs: pin and unpin by either contact, pinned list, event lines, concurrent actions by time
                     Groups.hs: moderator pins, member refused, several at once, order of pins, unpin,
                                deleted message hidden, pin of a message not received yet, history beyond 100 messages,
                                history without pins of a removed moderator, receivers reject pins of members,
                                as group from non-owners and from the future
                                channels: owner pins as the channel, subscriber refused,
                                forged pins of a relay rejected
                     Local.hs: pins in notes
                     ProtocolTests.hs: x.msg.pin encoding
app fixtures         tests/fixtures/api/pins: responses of /_pin and /_get pinned; events of a 1:1 pin of a reacted message,
                     of a group pin, unpin and edit, and of a message that arrives after its pin;
                     the recording tests listed in scripts/ci/README.md, "App test fixtures"
Kotlin desktopTest   model updates from the fixtures; snapshot of the pinned bar
iOS unit tests       the same model updates; snapshot of the pinned bar
```

Generated and docs: schema dumps, query plans, bot API docs, `docs/guide` (pinning messages), app specs and product docs (`apps/ios/spec`, `apps/ios/product`, `apps/multiplatform/spec`, `apps/multiplatform/product`).
