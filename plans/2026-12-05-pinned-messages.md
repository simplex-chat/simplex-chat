# Pinned messages

Status: plan; principles P1-P4 decided by the user on 2026-12-05. Code references: master `569c95310`.

The request:

> implement pinning single or multiple messages to any chat by an owner, admin or moderator

Feature requests: #3749, #6263, #8337 (closed as a duplicate of #4349, itself a duplicate of #3749), #3527.

Decisions:

| ID | Decision |
|---|---|
| P1 | 1:1 chats: either contact pins or unpins any message; the pin is sent to the other contact. |
| P2 | Members who join later receive the pinned messages and their pins with the group history, also beyond the 100 most recent messages; nothing without history. |
| P3 | A pin or unpin adds an event line to the chat, without a notification. |
| P4 | No limit on the number of pins in a chat. |

## 1. What users see

Before: a message cannot be kept visible; an announcement in a group or channel scrolls away, and a new member sees it only among the last 100 messages of the history.

After:

| Chat | Who pins and unpins | Who sees the pin |
|---|---|---|
| 1:1 chat | either contact | both contacts |
| group | owners, admins, moderators | all members |
| channel | owners, admins, moderators | all subscribers |
| business chat | business owners, admins, moderators | all participants |
| member support chat | owners, admins, moderators | the member and the moderators of that chat |
| private notes | the user | the user |

- Any message with content can be pinned: text, link, image, video, voice, file, chat link. Reports, deleted, moderated and blocked messages, events and calls cannot be pinned.
- In groups, a moderator pins any message, also one of an owner.
- Several messages are pinned at once from the selection toolbar.
- The pinned bar at the top of the chat shows the latest pin: "Pinned message" with one pin, "Pinned message 2 of 3" with more, and one line of its text. A tap scrolls to the message and shows the next older pin. A list button shows all pins, newest first.
- A pinned message has a pin mark next to its time.
- A pin or unpin adds an event line, "alice pinned a message", "you unpinned a message"; a tap on it scrolls to the message. No notification and no unread count. Private notes have no event line.
- In a channel, a pin by an owner in the main chat is shown as by the channel, as the owner's posts are.
- A deleted, moderated or blocked message is not shown as pinned. An edited message is shown with its current text.
- A member who joins a group or channel with "Recent history" on receives each pinned message with the history, and its pin.
- An app or a core of an earlier release ignores pins; a pin reaches members who receive messages through such a forwarding admin or relay only after it is upgraded.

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
```

```
Protocol.hs
  ChatMsgEvent          XMsgPin {msgId :: SharedMsgId, memberId :: Maybe MemberId, scope :: Maybe MsgScope, asGroup :: Maybe Bool, pin :: Bool}, after XMsgReact (:490)
  CMEventTag            XMsgPin_ "x.msg.pin": strEncode (:1209), strP (:1270), toCMEventTag (:1333)
  appJsonToCM           XMsgPin <$> p "msgId" <*> opt "memberId" <*> opt "scope" <*> opt "asGroup" <*> p "pin" (:1519)
  chatToAppMessage      "memberId" .=? , "scope" .=? , "asGroup" .=? , "msgId", "pin" (:1604)
  isForwardedGroupMsg   True (:552)
  requiresSignature     True (:1442): always signed by groupMsgSigning (Internal.hs:2424), required in channels (withVerifiedMsg, Subscriber.hs:4201)
  hasNotification       False (:1408)
  hasDeliveryReceipt    False (:1434)
```

- The chat protocol version is unchanged.
- A core of an earlier release parses the event as XUnknown and emits a logged error event only: 1:1 chats Subscriber.hs:617, groups :1142, which neither app decodes. As a forwarding admin of a group (`isUserGrpFwdRelay`, :3911) or as a relay it creates no delivery task for the event (:1143).
- `docs/protocol/simplex-chat.md` and `docs/protocol/simplex-chat.schema.json`: the event and its receiver rules.

## 3. Database

Migration `M20261205_pinned_items`, SQLite and Postgres.

```
chat_item_pins
  chat_item_pin_id            INTEGER PRIMARY KEY
  user_id                     INTEGER NOT NULL REFERENCES users ON DELETE CASCADE
  contact_id                  INTEGER REFERENCES contacts ON DELETE CASCADE
  group_id                    INTEGER REFERENCES groups ON DELETE CASCADE
  note_folder_id              INTEGER REFERENCES note_folders ON DELETE CASCADE
  chat_item_id                INTEGER UNIQUE REFERENCES chat_items ON DELETE CASCADE      NULL until the message is received
  item_member_id              BLOB                                                        member ID of the author; NULL in 1:1 chats, notes, channel posts
  shared_msg_id               BLOB                                                        NULL in notes
  pin_sent                    INTEGER NOT NULL                                            1: pinned by the user
  pinned_by_group_member_id   INTEGER REFERENCES group_members ON DELETE SET NULL         group member who pinned
  pinned_as_group             INTEGER NOT NULL DEFAULT 0
  pinned_at                   TEXT NOT NULL                                               broker time of the event; local time of the user's pin
  pin_msg_body                BLOB                                                        signed x.msg.pin
  pin_chat_binding            TEXT
  pin_signatures              BLOB
  created_at                  TEXT NOT NULL
  updated_at                  TEXT NOT NULL
```

```
indexes
  idx_chat_item_pins_user_id                    (user_id)
  idx_chat_item_pins_contact_id                 (contact_id)
  idx_chat_item_pins_note_folder_id             (note_folder_id)
  idx_chat_item_pins_pinned_by_group_member_id  (pinned_by_group_member_id)
  idx_chat_item_pins_group_shared_msg_id        (group_id, item_member_id, shared_msg_id)
```

- One row per pinned message; an unpin deletes the row; a deleted chat item deletes it by the cascade.
- A row with `chat_item_id` NULL is a pin received before its message (pending).
- The pin of a message that is deleted, moderated or blocked is kept and not shown (section 4.1).
- Postgres: `BIGINT`/`BYTEA`/`TIMESTAMPTZ`/`SMALLINT`, as in `M20261113_item_priority`.

```mermaid
stateDiagram-v2
  [*] --> Pending: x.msg.pin pin, message not received
  [*] --> Pinned: pin of a received message
  Pending --> Pinned: message received
  Pending --> [*]: x.msg.pin unpin
  Pinned --> Pinned: pin again, new pinned_at
  Pinned --> Hidden: message deleted, moderated or blocked
  Pinned --> [*]: unpin, or chat item deleted
  Hidden --> [*]: chat item deleted
```

## 4. Core

### 4.1 Types

```
Messages.hs
  CIMeta.pinnedAt :: Maybe UTCTime                      new field (:546); JSON omitted when Nothing
  mkCIMeta                                              new parameter pinnedAt_; pinnedAt = pinnedAt_ when itemDeleted is Nothing (:555)
  ChatItemModeRow                                       + Maybe UTCTime, p.pinned_at (Store/Messages.hs:2314)
  item queries                                          LEFT JOIN chat_item_pins p ON p.chat_item_id = i.chat_item_id
                                                        direct (Store/Messages.hs:2750), group (:3169), local (:3282)
  meta of a deleted, moderated or blocked item          pinnedAt = Nothing, with editable and deletable:
                                                        Store/Messages.hs :2709, :2929, :3000, :3029, :3067, :3080
  created items                                         Internal.hs:3177 pinnedAt of a resolved pending pin, else Nothing

CIContent.hs
  CIMsgPin {pinned :: Bool, pinnedItemId :: Maybe ChatItemId}
  CISndMsgPin :: CIMsgPin -> CIContent 'MDSnd           "pinned a message" / "unpinned a message"
  CIRcvMsgPin :: CIMsgPin -> CIContent 'MDRcv
  JSON, DB JSON, toCIContentTag "sndMsgPin" / "rcvMsgPin"; ciRequiresAttention False (created read, CIContent.hs:215)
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
  CRChatItemsPinned {user :: User, pinned :: Bool, chatItems :: [AChatItem]}
  CRChatItems for APIGetPinnedChatItems, newest pin first
events
  CEvtChatItemsPinned {user :: User, pinned :: Bool, chatItems :: [AChatItem]}
```

- `bots/src/API/Docs`: the commands, the response and the event; generated `bots/api`, TypeScript and Python types.
- `View.hs`: CLI lines of the response, the event and the event lines.

### 4.3 Sending

`APIPinChatItems`, next to `APIChatItemReaction` (Commands.hs:1018):

```
1:1 chat        contact lock; items of the contact; each item pinnable (content, shared ID, not deleted, not a report)
                items whose state changes: x.msg.pin per item, one batch (sendDirectContactMessages)
group           group lock; user role >= moderator and active (assertUserGroupRole, Commands.hs:4344)
                scope of the chat reference; recipients of getGroupRecipients (as for reactions, :1045)
                asGroup = useRelays && user role = owner && no scope
                memberId of each item: author, own member ID, or none for channel posts (as itemsMsgMemIds, :4370)
                x.msg.pin per item, signed, one batch (sendGroupSignedMessages)
notes           no event
each chat       store the pins with the signed message, the event lines (except notes), CRChatItemsPinned
```

### 4.4 Receiving

```mermaid
flowchart TD
  E["x.msg.pin"] --> C{chat}
  C -->|1:1| D["message by shared ID, either direction"]
  D -->|found, pinnable, state changes| DA["apply, event line"]
  D -->|otherwise| DI["ignore"]
  C -->|group| R{"sender role >= moderator,<br>asGroup only by an owner,<br>sender not blocked"}
  R -->|no| GI["error event, not forwarded"]
  R -->|yes| F["message by memberId and shared ID,<br>or channel post"]
  F -->|found, pinnable, state changes| GA["apply, event line, forward in the message's scope"]
  F -->|found, no change| GN["forward only"]
  F -->|not found| P["pending row, forward in the event's scope"]
  P --> A["message received: row linked,<br>item shown pinned"]
```

- 1:1 chats: in `processEvent` (Subscriber.hs:595); a message not found is ignored.
- Groups: in `processEvent` (:1092) and `processForwardedMsg` (:4152), next to `groupMsgReaction` (:2226). The role is the sender's role at receipt; channels require the signature (`withVerifiedMsg`, :4182).
- Pending pins: as pending moderation (:2515-2535); linked when the item is created (`newGroupContentMessage`, :2282), and the item event shows it pinned.
- Event line: `CIRcvMsgPin`, by the pinner (`CDGroupRcv`) or by the channel for `asGroup` (`CDChannelRcv`), at the broker time of the event; none for a pending pin.
- Relays apply pins as members and forward them; delivery context of the item's scope (`infoToDeliveryContext`), or of the event's scope for a pending pin.

```mermaid
sequenceDiagram
  participant O as Owner app and core
  participant R as Relay core
  participant S as Subscriber core
  participant A as Subscriber app
  O->>O: chat_item_pins row, event line
  O->>R: x.msg.pin, signed
  R->>R: verify, role >= moderator, row
  R->>S: forward with the signature
  S->>S: verify, role >= moderator, row, event line
  S->>A: chatItemsPinned, newChatItems
  A->>A: pinned bar, pin mark, event line
```

### 4.5 History

`sendHistory` (Internal.hs:1421), when "Recent history" is on:

```
items     getGroupHistoryItems (Store/Messages.hs:3812): the 100 most recent items
          and every pinned item of the main scope (include_in_history, not deleted), ordered by time
pins      after the items: each pin of those items, the stored signed x.msg.pin forwarded as by its pinner
          (FwdMember of the pinner, own membership for the user's pins), msgTs = pinned_at
receiver  applies each pin as received (4.4), event line at pinned_at
```

```mermaid
sequenceDiagram
  participant H as Host or relay core
  participant N as New member core
  H->>N: history items: last 100 and pinned, oldest first
  H->>N: x.msg.pin of each pinned item, signed by its pinner
  N->>N: items, pins, event lines at their times
```

## 5. Apps

Both apps, iOS (`apps/ios`) and Android/desktop (`apps/multiplatform`):

```
types            CIMeta.pinnedAt; CIContent sndMsgPin, rcvMsgPin with CIMsgPin
API              apiPinChatItems, apiGetPinnedChatItems; response chatItemsPinned; event chatItemsPinned
model            pinned items of the open chat, newest pin first:
                   loaded with the chat (apiGetPinnedChatItems)
                   updated by chatItemsPinned, chatItemUpdated, chatItemsDeleted, newChatItems with a pinned item
can pin          1:1 chats and notes: content items with a shared ID
                 groups: user role >= moderator, member active
item menu        Pin / Unpin, after Forward
selection        Pin / Unpin in the toolbar: Unpin when all selected are pinned
pinned bar       below the chat toolbar, above the items (iOS ChatView.swift:229, Kotlin ChatView.kt:1197, topPaddingToContent :2926)
                 pin icon, "Pinned message" or "Pinned message n of N", one line of text or the media type
                 tap: scroll to the item (load around it when not loaded), then show the next older pin
                 list button with 2 or more pins
pinned list      sheet: pinned items newest first; tap scrolls; Unpin for users who can pin
pin mark         pin icon in the item's meta, before the time
event line       CIEventView text; tap scrolls to pinnedItemId
strings          base strings.xml; iOS Localizable
```

## 6. Tests

```
core                 Direct.hs: pin, unpin, pin by either contact, ignored when the message is missing
                     Groups.hs: moderator pins, member refused, owner's message pinned by a moderator, several at once,
                                order of pins, unpin, deleted message hidden, pending pin, history beyond 100 messages,
                                member support scope, previous version member
                     channel tests: owner pins as the channel, subscriber refused, relay forwards with the signature,
                                    forged unsigned pin rejected, history to a new subscriber
                     Local.hs: pins in notes
                     ProtocolTests.hs: x.msg.pin encoding
app fixtures         tests/fixtures/api/pins: responses of /_pin and /_get pinned, events chatItemsPinned and newChatItems
Kotlin desktopTest   model updates from the fixtures; snapshots of the pinned bar, the pinned list, the pin mark, the event line
iOS unit tests       the same model updates; snapshots of the same views
app workflows        a case in android-emu, desktop-linux and ios-sim: pin from the menu, bar, list, unpin
```

Generated and docs: schema dumps, query plans, bot API docs, `docs/guide` (pinning messages), app specs (`apps/ios/spec`, `apps/multiplatform/spec`).
