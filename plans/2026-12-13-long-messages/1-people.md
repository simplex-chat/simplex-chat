# Long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Part 3 follows the approval of part 1.

It replaces `plans/2026-12-05-message-parts/` of the branch `ep/message-parts` (D1). Read more has its own plan, `plans/2026-12-07-read-more/` of the branch `ep/read-more-ui`.

Paths: core `src/Simplex/Chat/`, Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`. Lines are of master e574221e1.

## 1. Problem

A message contains at most 15,602 bytes of JSON (`Protocol.hs:997-1000`); a longer one is refused (`Store/Messages.hs:245-249`). Beside an image preview of up to 14,000 bytes (`Library/Commands.hs:179-180`), about 1,300 Latin characters fit, 750 Cyrillic or 500 Chinese. An image with a long text is the main case (D4).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone posting an image with a long text, in a channel, a group or a contact chat | Sends it as one message |
| U2 | Anyone sending a long text, such as a log or an article, up to two times today's size | Sends it as one message |
| U3 | The author of a long message | Edits it; recipients get the new text |
| U4 | A recipient | Gets one message with one notification; bots and Claude get the whole text |
| U5 | Anyone replying to a long message | The reply is sent |
| U6 | A channel owner whose relay has an older version | Is told which relay prevents a long post |
| U7 | Anyone forwarding a long message to another chat; a new member getting it in history | It is received whole |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Compose, a message over one message | Refused: "Message is too large!" on Android and desktop (Kotlin `model/SimpleXAPI.kt:1286-1296`), "Error sending message" on iOS (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`) | Sent as a head and one continuation; over two messages refused as today |
| Edit, live message | As compose | The whole text again, as a head and a continuation (D3) |
| Forward to another chat | As compose | Up to a head and three continuations |
| Reply | The quote contains the whole quoted text (`Library/Internal.hs:374-400`) | The quote contains its first 1,000 characters |
| The recipient | One message, one notification | The same, when the continuation is received |
| A lost continuation | — | Q4 |
| Older apps | — | Q5 |
| A long post to a channel with an older relay | Refused as above | Refused with the alert of D6 |

What fits:

![Characters in a long message](images/1-01-what-fits.svg)

The alert of D6, decided for the earlier plan:

![The relay alert](images/1-03-relay-alert.svg)

## 4. Flows

### 4.1. A long message (U1, U2, U4)

```mermaid
sequenceDiagram
  participant A as Sender's app
  participant SC as Sender's core
  participant N as SMP server, channel relay
  participant RC as Recipient's core
  participant B as Recipient's app, bot or Claude
  A->>SC: a message over one message, new or edited
  SC->>SC: the head: attachment, quote, start of the text, 1 continuation; the continuation: the rest
  SC->>N: the head, then the continuation, in one agent call; notification with the continuation
  N->>RC: the head
  RC->>RC: the head is kept
  N->>RC: the continuation; a relay forwards each as received
  RC->>B: one item with the whole text, one notification
```

### 4.2. The sender's check (R1, R6)

```mermaid
flowchart LR
  M["Encoded message"] --> S{"Size"}
  S -->|"one message"| T["Sent as today"]
  S -->|"two messages"| C{"To a channel?"}
  S -->|"more"| E["Refused, today's alert"]
  C -->|"no"| H["Head and continuation"]
  C -->|"yes"| R{"Every relay of the new version?"}
  R -->|"yes"| H
  R -->|"no"| AL["Refused, alert of D6"]
```

A forward to another chat and history allow three continuations in place of one.

### 4.3. The recipient (R3, R9, Q4)

```mermaid
stateDiagram-v2
  [*] --> Held: a head with continuations
  [*] --> Shown: a message without continuations
  Held --> Held: a continuation, not the last
  Held --> Shown: the last continuation, one item with the whole text
  Held --> Lost: another message of the same author in the same chat
  Lost --> Shown: as Q4 decides
```

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | A message longer than one message is a head and continuations, sent in order and joined by the recipient's core into one message. | D2, D3, D7 |

| | Rule | Source |
|---|---|---|
| R1 (U1, U2) | A message over one message is sent as a head and one continuation. Each fits one message as today: 15,602 bytes with room for a signature; the forward header of relays and admins fits in the 161 bytes kept for it (`Protocol.hs:997-1003`). To a contact with post-quantum encryption, a message over 13,380 bytes is compressed on delivery, as today (`Library/Internal.hs:2557-2563, 2639-2649`). A message over two messages is refused with today's alert. | D2, D7 |
| R2 | The head is today's `x.msg.new` or `x.msg.update`, with the attachment, the quote, the start of the text and the number of continuations. A continuation, `x.msg.cont`, contains the message ID of the item, its number and the next text. The head and its continuations are sent in order in one agent call; the push notification is requested with the last continuation. | D3, D7 |
| R3 (U4) | The recipient's core keeps the head, and creates or updates the item when the last continuation is received, as for one message today: one item, one notification, the whole text. It accepts up to three continuations. | D2, D7 |
| R4 (U3) | An edit and a live message update send the whole text, as a new head and continuation. | D3 |
| R5 (U7) | A forward to another chat and history may use up to three continuations, so that a forward link or a signature added in another chat does not make them fail. | D2 |
| R6 (U1, U6) | Relays and admins forward the head and each continuation as received, and send them in history. A long post to a channel with a relay of an older version is refused with the alert of D6. | D5, D6 |
| R7 | In a chat whose messages are signed, the head and each continuation are signed; the item shows as signed when all of them are verified. | — |
| R8 (U5) | A quote contains the first 1,000 characters of the quoted text. | D2 |
| R9 | A continuation is placed only after the head kept for its author, and in its number's order; otherwise it is dropped. | D3 |

## 6. System design

```mermaid
flowchart LR
  subgraph S["Sender's device"]
    SA["App: the alert of D6"] --> SC["Core: splits a message over one message; refuses one over two"]
  end
  SC -->|"head, then continuation"| N["SMP servers"]
  N --> F["Channel relay, group admin: forward each as received; history"]
  N --> RC["Recipient's core: keeps the head until its last continuation"]
  F --> RC
  RC --> RA["App, bot, Claude: one message with the whole text"]
```

The paths:

![The paths](images/1-02-paths.svg)

Older apps and relays:

| Who | Receives |
|---|---|
| Older apps | The head, as a message. The continuation is an unknown event: master reports such an event as an error event and creates no item (`Library/Subscriber.hs:617, 1142, 1977-1978`). What the head shows: Q5. |
| Older relays and admins | Forward the head; an unknown event creates no delivery task (`Library/Subscriber.hs:1142`), so the continuation is dropped. Channels: refused before sending (D5, D6). |

What fits, in characters, a head and one continuation, with room for a signature. Texts: blog posts (Latin), a CI log, the website and app translations (Cyrillic, Arabic, Chinese, Japanese), emoji of 4 bytes.

| Text | Today | Today, image | Two messages | Two messages, image | Two messages, image of 10,000 bytes (Q3 B) |
|---|---|---|---|---|---|
| Latin | 15,100 | 1,300 | 30,200 | 16,300 | 20,200 |
| CI log | 13,900 | 1,200 | 27,800 | 14,900 | 18,600 |
| Cyrillic | 9,000 | 750 | 18,100 | 9,600 | 11,900 |
| Arabic | 9,200 | 740 | 18,600 | 9,800 | 12,300 |
| Chinese | 7,200 | 510 | 13,900 | 7,800 | 9,900 |
| Japanese | 6,600 | 540 | 13,400 | 7,100 | 8,800 |
| Emoji | 3,900 | 340 | 7,700 | 4,200 | 5,200 |

## 7. Core types and signatures

For confirmation (D7). Names follow the code beside them.

```haskell
-- Protocol.hs
newtype Continuations = Continuations Int -- 1 to maxRcvContinuations, checked when parsed

maxSndContinuations :: Int
maxSndContinuations = 1 -- a new message, an edit (D2)

maxRcvContinuations :: Int
maxRcvContinuations = 3 -- received; a forward to another chat; history

msgContVersion :: VersionChat
msgContVersion = VersionChat 24

maxQuotedTextLength :: Int
maxQuotedTextLength = 1000 -- characters

data MsgContainer = MsgContainer {..., continues :: Maybe Continuations}

data ChatMsgEvent (e :: MsgEncoding) where
  ...
  XMsgUpdate :: {..., continues :: Maybe Continuations} -> ChatMsgEvent 'Json
  XMsgCont :: {msgId :: SharedMsgId, part :: Int, text :: Text} -> ChatMsgEvent 'Json -- "x.msg.cont"; msgId: the item's

-- Library/Internal.hs, the sender
-- the event with the start of its text and `continues`, and the texts of its continuations;
-- the event as it is and [] when it fits one message; SELargeMsg over the given number of continuations
splitLongMsg :: VersionRangeChat -> Int -> ChatMsgEvent 'Json -> Either StoreError (ChatMsgEvent 'Json, [Text])

contEvents :: SharedMsgId -> [Text] -> [ChatMsgEvent 'Json] -- XMsgCont, numbered from 1

-- Store/Messages.hs, the recipient: one kept head for each author in a chat
data KeptHead = KeptHead
  { headMessageId :: MessageId,
    itemMsgId :: SharedMsgId,
    continues :: Continuations,
    received :: [Text]
  }

keepMsgHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> MessageId -> SharedMsgId -> Continuations -> IO ()
getKeptHead :: DB.Connection -> ConnOrGroupId -> Maybe GroupMemberId -> IO (Maybe KeptHead)
addContinuation :: DB.Connection -> MessageId -> Text -> IO ()
deleteKeptHead :: DB.Connection -> MessageId -> IO ()

-- Library/Subscriber.hs
-- the head's event with the continuations' text appended
joinLongMsg :: ChatMsgEvent 'Json -> [Text] -> ChatMsgEvent 'Json

-- Controller.hs
data ChatErrorType
  = ...
  | CELargeMsgRelays {relays :: NonEmpty GroupMember} -- relays below msgContVersion
```

`Maybe GroupMemberId` is the author: `Nothing` for a contact and for a channel post without a member. A kept head is stored in a new table and keeps the head's message row, so that it outlasts a restart. Unchanged: `maxEncodedMsgLength`, the API types, but the error.
