# Long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Specification: [3-spec.md](3-spec.md). Open questions: [questions.md](questions.md).

It replaces `plans/2026-12-05-message-parts/` of the branch `ep/message-parts` (D1). Read more has its own plan, `plans/2026-12-07-read-more/` of the branch `ep/read-more-ui`.

Paths: core `src/Simplex/Chat/`, Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`. Lines are of master e574221e1. A block is one SMP message, of up to 15,602 bytes of JSON (`Protocol.hs:997-1000`).

## 1. Problem

A message is one block; a longer one is refused (`Store/Messages.hs:245-249`). Beside an image preview of up to 14,000 bytes (`Library/Commands.hs:179-180`), about 1,300 Latin characters fit, 750 Cyrillic or 500 Chinese. An image with a long text is the main case (D4).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone posting an image with a text of up to 16,000 characters, in a channel, a group or a contact chat | Sends it as one message |
| U2 | Anyone sending a text of up to 16,000 characters, such as a log or an article | Sends it as one message |
| U3 | The author of a long message | Edits it; recipients get the new text |
| U4 | A recipient | Sees the message as soon as its first block arrives, completed as the rest arrives, with one notification; bots and Claude act on the whole text |
| U5 | Anyone replying to a long message | The reply is sent |
| U6 | A channel owner whose relay has an older version | Is told which relay prevents a long post |
| U7 | Anyone forwarding a long message to another chat; a new member getting it in history | It is received whole |
| U8 | Anyone sending a text over the limit, with an image or without | Is offered to send the text as a file; with an image, the file follows the image |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Compose, a message over one block | Refused: "Message is too large!" on Android and desktop (Kotlin `model/SimpleXAPI.kt:1286-1296`), "Error sending message" on iOS (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`) | Sent in up to 4 blocks, with up to 16,000 characters of text; more is refused as today |
| Edit, live message | As compose | The whole text again, in up to 4 blocks (D3) |
| Forward to another chat | As compose | Up to 4 blocks, as a recipient accepts (D14) |
| Reply | The quote contains the whole quoted text (`Library/Internal.hs:374-400`) | The quote contains its first 1,000 characters |
| The recipient | One message, one notification | One message, shown with its first block and completed in place by the others, without "edited" (D20); one notification, with the start of the text; push notifications with the first and the last block, the last completing the message silently (D17) |
| A lost continuation | — | The text received, then "... (the rest was not received)" in small font (D9) |
| Older apps | — | The head, then "... (long message, upgrade the app)" in small font (D10) |
| A long post to a channel with an older relay | Refused as above | Refused with the alert of D6 |
| A text over the limit | Refused as above; the app offers nothing more | Over 16,000 characters: an alert on Send offers to send it as a text file, after the image if there is one (D12, D15); its texts and buttons the same in both apps (D16) |

16,000 characters in 4 blocks:

![Blocks for 16,000 characters](images/1-01-what-fits.svg)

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
  A->>SC: a text of up to 16,000 characters, new or edited
  SC->>SC: the head: attachment, quote, start of the text, the number of continuations; continuations: the rest
  SC->>N: the head, then up to 3 continuations, in one agent call
  N->>RC: the head, with a notification (D17); a relay forwards each block as it arrives
  RC->>B: one item with the start of the text, marked as continued; one notification
  N->>RC: the continuations; only the last one with a notification
  RC->>B: the same item completed in place, without "edited" and without a notification; the mark removed
```

### 4.2. The sender's check (R1, R6, R10)

```mermaid
flowchart LR
  M["Message"] --> X{"Text over 16,000 characters?"}
  X -->|"yes"| E["Refused, today's alert"]
  X -->|"no"| S{"Blocks"}
  S -->|"1"| T["Sent as today"]
  S -->|"2 to 4"| C{"To a channel?"}
  S -->|"more"| E
  C -->|"no"| H["Head and continuations"]
  C -->|"yes"| R{"Every relay of the new version?"}
  R -->|"yes"| H
  R -->|"no"| AL["Refused, alert of D6"]
```

A forward to another chat and history check blocks only, up to the 4 that a recipient accepts (D14).

### 4.3. The recipient (R3, R9, D9, D20)

```mermaid
stateDiagram-v2
  [*] --> Continued: a new message with continuations, shown at once with the start of the text, marked as continued
  [*] --> Shown: a message of one block
  Continued --> Continued: a continuation, not the last, added in place
  Continued --> Shown: the last continuation, added in place, the mark removed
  Continued --> Lost: another message of the same author in the same chat
  Lost --> Shown: "... (the rest was not received)" added, the mark removed
```

An edit with continuations is applied when its last continuation arrives, and with the line of D9 when another message of the author arrives first; until then the item keeps its text.

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | A message longer than one block is a head and continuations, sent in order and joined by the recipient's core into one message. | D2, D3, D7 |

| | Rule | Source |
|---|---|---|
| R1 (U1, U2) | A message is sent in up to 4 blocks: a head and up to 3 continuations. Each block fits one message as today, with room for a signature; the forward header of relays and admins fits in the 161 bytes kept for it (`Protocol.hs:997-1003`). To a contact with post-quantum encryption, a block over 13,380 bytes is compressed on delivery, as today (`Library/Internal.hs:2557-2563, 2639-2649`). A message over 4 blocks is refused with today's alert. | D2, D7 |
| R10 (U1, U2) | The text of a new or edited message to a contact or a group has at most 16,000 characters, counted as code points, whatever its attachment; a longer text is refused. Notes keep no limit, as today. Where 16,000 characters need over 4 blocks, as emoji alone or Han-only Chinese beside an image, R1 refuses them: such a text fits up to the numbers of section 6. | D8, D13, D19 |
| R2 | The head is today's `x.msg.new` or `x.msg.update`, with the attachment, the quote, the start of the text and the number of continuations. A continuation, `x.msg.cont`, contains the message ID of the head it continues, its number and the next text. The blocks are sent in order in one agent call; the head and the last block of a message request a push notification, from the sender and from relays, and the blocks between them do not. | D3, D7, D17 |
| R3 (U4) | The recipient's core creates the item from the head at once, as an ordinary message with the start of the text, and adds each continuation to it in place, without "edited" and without a notification, within the edit time limit of the message. While the rest is expected, the item carries the mark `restExpected` in the API, so that bots and Claude act on the whole text. An edit is applied when its last continuation is received. It accepts up to 4 blocks, as sent; a head that announces more is shown as its head, as older apps show it. | D7, D14, D20, D21 |
| R4 (U3) | An edit and a live message update send the whole text, as a new head and continuations. | D3 |
| R5 (U7) | A forward to another chat and history use up to 4 blocks; a forward that a forward link makes longer than 4 blocks is refused as today. | D14 |
| R6 (U1, U6) | Relays and admins forward each block of a new message as it arrives, and the blocks of an edit together when its last continuation arrives; they send long items in history in one agent call. A long post to a channel with a relay of an older version is refused with the alert of D6. | D5, D6, D20 |
| R7 | In a chat whose messages are signed, the head and each continuation are signed; a signed head takes only signed continuations, and an unsigned one is rejected as a bad signature. An item whose continuations were lost shows as signed, with the line of D9. | D18 |
| R8 (U5) | A quote contains the first 1,000 characters of the quoted text. | D2 |
| R9 | A continuation is placed only after the head it names, kept for its author, and in its number's order; otherwise it is dropped. When another message of the author in the same chat arrives first, the text received is shown, then "... (the rest was not received)" in small font. With several relays, a channel post is completed by its rest from any relay; it shows that line only when the relay that delivered its start then delivers the channel's next post, and no relay delivered the rest. When nothing more comes, the start stays as it is. | D3, D9, D20 |
| R11 (U8) | A new message to a contact or a group with a text over 16,000 characters (R10) is not sent; an alert on Send, before anything is sent, offers to send the text as a file, message.md, instead; with an image, a video or a file, the attachment is sent first without a caption, then message.md; Cancel keeps the composed message. A text of 16,000 characters or fewer that is over 4 blocks (R1) is refused as today: "Message is too large!" (Kotlin `model/SimpleXAPI.kt:1286-1296`), "Error sending message" (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`). The alert, the same in both apps: "Message is too long", "Over 16,000 characters. Send the text as a file?", the attachment named when there is one; Cancel on the left, Send as file on the right as the default action. | D12, D15, D16 |

Threat model:

| Party | Trusted with | The design |
|---|---|---|
| A relay or an admin | Delivery and order, not the content of signed messages | A continuation names the message ID of its head; for a signed message, the signatures cover these IDs, so continuations are bound to the message they continue. A signed head takes only signed continuations. |
| Relays of one channel | Delivery of their own copies | A channel post without an author is kept per relay, so a message from another relay does not release it. |
| Any sender | Nothing beyond their own messages | One head is kept for each author in a chat, or for each relay for a channel post without an author; at most 2 continuations are kept, as the third completes the message; a head that announces more is shown as received; rows are deleted with the message, member, connection or group. |

## 6. System design

```mermaid
flowchart LR
  subgraph S["Sender's device"]
    SA["App: the alert of D6"] --> SC["Core: checks 16,000 characters; splits into up to 4 blocks"]
  end
  SC -->|"head, then continuations"| N["SMP servers"]
  N --> F["Channel relay, group admin: forward each block as received; history"]
  N --> RC["Recipient's core: shows the head at once, adds each continuation in place"]
  F --> RC
  RC --> RA["App: one message, completed in place; bot, Claude: act when the rest is no longer expected"]
```

The paths:

![The paths](images/1-02-paths.svg)

Older apps and relays:

| Who | Receives |
|---|---|
| Older apps | The head, as a message. A continuation is an unknown event: master reports such an event as an error event and creates no item (`Library/Subscriber.hs:617, 1142, 1977-1978`). The head ends with "... (long message, upgrade the app)" in small font (D10). |
| Older relays and admins | Forward the head; an unknown event creates no delivery task (`Library/Subscriber.hs:1142`), so continuations are dropped. Channels: refused before sending (D5, D6). |

16,000 characters, in bytes of JSON and in blocks; room for text in 4 blocks: 61,661 bytes alone, 47,506 beside a full preview, each block leaving room for a signature. Texts: blog posts (Latin), a CI log, the website and app translations (Cyrillic, Arabic, Chinese, Japanese), scaled to 16,000 characters; Han only: the Chinese characters of those translations.

| Text | Bytes | Blocks, alone | Blocks, beside an image | Up to, over 4 blocks |
|---|---|---|---|---|
| Latin | 16,400 | 2 | 2 | |
| CI log | 17,800 | 2 | 3 | |
| Cyrillic | 27,300 | 2 | 3 | |
| Arabic | 26,500 | 2 | 3 | |
| Chinese, mixed | 37,900 | 3 | 4 | |
| Japanese, mixed | 39,100 | 3 | 4 | |
| Chinese, Han only | 48,000 | 4 | 5 | 15,800 beside an image |
| Emoji of 4 bytes | 64,000 | 5 | 6 | 15,400 alone, 11,800 beside an image |

## 7. Core types

The types and signatures are in part 3, section 1, confirmed (D11); the owner reviews them in the committed code (Q9). In short:

```haskell
data MsgContinues = MsgContinues {continuations :: Int, olderAppsLength :: Int} -- in x.msg.new and x.msg.update
XMsgCont :: {msgId :: SharedMsgId, contPart :: Int, contText :: Text} -> ChatMsgEvent 'Json -- "x.msg.cont": msgId, part, text
maxContinuations = 3 -- 4 blocks, sent and received (D2, D14)
maxMsgTextLength = 16000 -- code points (D13)
msgContVersion = VersionChat 23 -- unreleased (D11)
CELargeMsgRelays {olderRelays :: NonEmpty GroupMember}
```
