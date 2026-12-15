# Long messages

Part 1 of the plan, for people.

- Decisions: [2-decisions.md](2-decisions.md).
- Specification: [3-spec.md](3-spec.md).
- Open questions: [questions.md](questions.md).

It replaces `plans/2026-12-05-message-parts/` of the branch `ep/message-parts` (D1).
Read more has its own plan, `plans/2026-12-07-read-more/` of the branch `ep/read-more-ui`.

Paths:
- core: `src/Simplex/Chat/`;
- Kotlin: `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS: `apps/ios/`.

Lines are of master e574221e1.
A block is one SMP message, of up to 15,602 bytes of JSON (`Protocol.hs:997-1000`).

## 1. Problem

A message is one block; a longer one is refused (`Store/Messages.hs:245-249`).
Beside an image preview of up to 14,000 bytes (`Library/Commands.hs:179-180`), this much text fits:
- Latin: about 1,300 characters;
- Cyrillic: about 750 characters;
- Chinese: about 500 characters.

An image with a long text is the main case (D4).

## 2. User stories

- U1: anyone posting an image with a text of up to 16,000 characters, in any chat.
  - Outcome: sends it as one message.
- U2: anyone sending a text of up to 16,000 characters, such as a log or an article.
  - Outcome: sends it as one message.
- U3: the author of a long message.
  - Outcome: edits it; recipients get the new text.
- U4: a recipient.
  - Outcome: sees the message as soon as its first block arrives.
  - The message is completed as the rest arrives, with one notification.
  - Bots and Claude act on the whole text.
- U5: anyone replying to a long message.
  - Outcome: the reply is sent.
- U6: a channel owner whose relay has an older version.
  - Outcome: is told that a long post is too large.
- U7: anyone forwarding a long message to another chat; a new member getting it in history.
  - Outcome: it is received whole.
- U8: anyone sending a text over the limit, with an image or without.
  - Outcome: is offered to send the text as a file.
  - With an image, the file follows the image.

## 3. Product surface

Compose, a message over one block:
- Today: refused.
  - Android and desktop: "Message is too large!" (Kotlin `model/SimpleXAPI.kt:1286-1296`).
  - iOS: "Error sending message" (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`).
- After: sent in up to 4 blocks, with up to 16,000 characters of text; more is refused as today.

Edit, live message:
- Today: as compose.
- After: the whole text again, in up to 4 blocks (D3).
  Recipients see the new start at once, completed in place by the other blocks (D24).

Forward to another chat:
- Today: as compose.
- After: up to 4 blocks, as a recipient accepts (D14).

Reply:
- Today: the quote contains the whole quoted text (`Library/Internal.hs:374-400`).
- After: the quote contains its first 1,000 characters.

The recipient:
- Today: one message, one notification.
- After:
  - one message, shown with its first block;
  - completed in place by the other blocks, without "edited" (D20);
  - one notification, with the start of the text;
  - push notifications with the first and the last block; the last completes the message silently (D17).

A lost continuation:
- After: the text received, then "... (the rest was not received)" in small font (D9).

Older apps:
- After: the head, then "... (long message, upgrade the app)" in small font (D10).

A long post to a channel with an older relay:
- Today: refused as above.
- After: refused as above (D5).

A text over the limit:
- Today: refused as above; the app offers nothing more.
- After, over 16,000 characters:
  - an alert on Send offers to send the text as a file, after the image if there is one (D12, D15);
  - its texts and buttons are the same in both apps (D16).

16,000 characters in 4 blocks:

![Blocks for 16,000 characters](images/1-01-what-fits.svg)

## 4. Flows

### 4.1. A long message (U1, U2, U4)

```mermaid
sequenceDiagram
  participant A as Sender's app
  participant SC as Sender's core
  participant N as SMP server, channel relay
  participant RC as Recipient's core
  participant B as Recipient's app or bot
  A->>SC: a text of up to 16,000 characters, new or edited
  SC->>SC: the head: the start of the text, the length and hash of each continuation (D22)
  SC->>N: the head, then up to 3 continuations, in order, each sent on its own
  N->>RC: the head, with a notification (D17); a relay forwards each block as it arrives
  RC->>B: the item with the start of the text, marked as partial; for an edit, its new start (D24)
  N->>RC: the continuations; only the last one with a notification
  RC->>B: each continuation that matches the head, added in place without "edited"; the last removes the mark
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
  R -->|"no"| E
```

A forward to another chat and history check blocks only, up to the 4 that a recipient accepts (D14).

### 4.3. The recipient (R3, R9, D9, D20)

```mermaid
stateDiagram-v2
  [*] --> Partial: a message or an edit with continuations, its start shown at once, marked as partial
  [*] --> Shown: a message of one block
  Partial --> Partial: the next continuation, matching the head, added in place
  Partial --> Shown: the last continuation, added in place, the mark removed
  Partial --> Lost: a new message, an edit or a deletion of the same author in the same chat, or the author left
  Lost --> Shown: "... (the rest was not received)" added, the mark removed
```

A continuation that does not match the next part of the head is dropped (D22).
An edit replaces the start at once, and its continuations complete it in place (D24).

## 5. Principles and rules

P1: a message longer than one block is a head and continuations.
They are sent in order and joined by the recipient's core into one message.
Source: D2, D3 and D7.

### R1 (U1, U2)

- A message is sent in up to 4 blocks: a head and up to 3 continuations.
- Each block fits one message as today, with room for a signature.
- The forward header of relays and admins fits in the 161 bytes kept for it (`Protocol.hs:997-1003`).
- To a contact with post-quantum encryption, a block over 13,380 bytes is compressed on delivery, as today
  (`Library/Internal.hs:2557-2563, 2639-2649`).
- A message over 4 blocks is refused with today's alert.
- Source: D2 and D7.

### R10 (U1, U2)

- The text of a new or edited message to a contact or a group has at most 16,000 characters.
- The characters are counted as code points, whatever the attachment.
- A longer text is refused.
- Notes keep no limit, as today.
- Where 16,000 characters need over 4 blocks, R1 refuses them.
  This happens with emoji alone or with Han-only Chinese beside an image.
  Such a text fits up to the numbers of section 6.
- Source: D8, D13 and D19.

### R2

- The head is today's `x.msg.new` or `x.msg.update`. It contains:
  - the attachment;
  - the quote;
  - the start of the text;
  - the length and hash of each continuation's text.
- A continuation, `x.msg.cont`, contains:
  - the message ID of the item it continues;
  - the next text.
- The blocks are sent in order, each on its own.
- The head and the last block of a message request a push notification, from the sender and from relays.
  The blocks between them do not.
- Source: D3, D7, D17 and D22.

### R3 (U4)

- The recipient's core creates the item from the head at once, as an ordinary message with the start of the text.
- It adds each continuation to the item in place, without "edited" and without a notification.
- It accepts a continuation only when it matches the next part that the head lists.
- It accepts a continuation only within the edit time limit of the message.
- While the rest is expected, the item carries the mark `itemPartial` in the API.
  So bots and Claude act on the whole text.
- An edit's start replaces the item's text at once, and its continuations complete it in place.
- An update with the same whole text, such as a change of priority, is not marked "edited" and adds no version.
- It accepts up to 4 blocks, as sent.
- A head that announces more is shown as its head, as older apps show it.
- Source: D7, D14, D20, D22 and D24; the edit time limit: Q14.

### R4 (U3)

- An edit and a live message update send the whole text, as a new head and continuations.
- Source: D3 and D24.

### R5 (U7)

- A forward to another chat and history use up to 4 blocks.
- A forward that a forward link makes longer than 4 blocks is refused as today.
- Source: D14.

### R6 (U1, U6)

- Relays and admins forward each block of a new message or an edit as it arrives.
- They forward only the continuations that match the head.
- They check the text with each continuation by the group's rule on SimpleX links, as an edit's text.
- History sends a long item as its head and continuations.
- A long post to a channel with a relay of an older version is refused as a message that is too large.
- Source: D5, D20, D22 and D24.

### R7

- In a chat whose messages are signed, the head is signed; it lists the length and hash of each continuation.
- So the signature of the head covers the whole text.
- A continuation that does not match is dropped.
  A relay records it as a bad signature when it comes from the author.
- An item whose continuations were lost shows as signed, with the line of D9.
- Source: D18 and D22.

### R8 (U5)

- A quote contains the first 1,000 characters of the quoted text.
- Source: D2.

### R9

- A continuation is added only to the item it names, of its author, as the next part that the head lists.
  Otherwise it is dropped.
- When a new message, an edit or a deletion of the author in the same chat arrives first:
  - the text received is shown;
  - then "... (the rest was not received)" in small font.
- The same happens when the author leaves, deletes the contact or is removed by another member.
  A partial item of a member whom the user removes stays partial.
- A signed channel post ends so at its owner's next post, at subscribers and at the relay.
- With several relays, an unsigned channel post is completed by its rest from any relay.
  It shows that line only when two things happen:
  - the relay that delivered its start then delivers the channel's next post;
  - no relay delivered the rest.
- An unsigned channel post carries no owner for subscribers.
  In a channel with two owners, the other owner's post can reach the relay between a post's start and its rest.
  Then subscribers show that line, and drop the rest that the relay delivers next.
  The relay's own item is complete.
- The relay itself keeps an unsigned post sent as the group open for its rest:
  - the owner's next message does not end it;
  - its rest is added whenever it arrives, within the edit time limit;
  - while its rest is expected, history sends it with that line.
- When nothing more comes, the start stays as it is.
- Source: D3, D9 and D20.

### R11 (U8)

- A new message to a contact or a group with a text over 16,000 characters (R10) is not sent.
- An alert on Send, before anything is sent, offers to send the text as a file, message.md, instead.
- With an image, a video or a file, the attachment is sent first without a caption, then message.md.
- Cancel keeps the composed message.
- A text of 16,000 characters or fewer that is over 4 blocks (R1) is refused as today:
  - "Message is too large!" (Kotlin `model/SimpleXAPI.kt:1286-1296`);
  - "Error sending message" (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`).
- The alert is the same in both apps:
  - the title: "Message is too long";
  - the text: "Over 16,000 characters. Send the text as a file?", with the attachment named when there is one;
  - Cancel on the left;
  - Send as file on the right, as the default action.
- Source: D12, D15 and D16.

Threat model:

- A relay or an admin.
  - Trusted with: delivery and order, not the content of signed messages.
  - The head lists the length and hash of each continuation.
  - For a signed message, its signature covers that list, so a changed continuation does not match it.
- Relays of one channel.
  - Trusted with: delivery of their own copies.
  - A channel post without an author waits for its rest from any relay.
    Only the next post of the relay that delivered its start releases it.
  - A signed channel post is released by its owner's next post.
- Any sender.
  - Trusted with: nothing beyond their own messages.
  - An item keeps at most 3 parts still expected, in its own row.
  - A head that announces more is shown as received.

## 6. System design

```mermaid
flowchart LR
  subgraph S["Sender's device"]
    SA["App: the alert of R11"] --> SC["Core: checks 16,000 characters; splits into up to 4 blocks"]
  end
  SC -->|"head, then continuations"| N["SMP servers"]
  N --> F["Relays and admins: forward each block as received; history"]
  N --> RC["Recipient's core: shows the head at once, adds each continuation in place"]
  F --> RC
  RC --> RA["Apps: one message, completed in place. Bots and Claude: act on the whole text"]
```

The paths:

![The paths](images/1-02-paths.svg)

Older apps and relays:

- Older apps receive the head, as a message.
  - A continuation is an unknown event.
    Master reports such an event as an error event and creates no item (`Library/Subscriber.hs:617, 1142, 1977-1978`).
  - The head ends with "... (long message, upgrade the app)" in small font (D10).
- Older relays and admins forward the head.
  - An unknown event creates no delivery task (`Library/Subscriber.hs:1142`), so continuations are dropped.
  - Channels: refused before sending (D5).

16,000 characters, in bytes of JSON and in blocks.
Room for text in 4 blocks, each block leaving room for a signature, and the head for the list of 3 parts:
- alone: about 61,490 bytes;
- beside a full preview: about 47,330 bytes.

The texts, scaled to 16,000 characters:
- Latin: blog posts;
- CI log: a log of CI;
- the other languages: the website and app translations;
- Han only: the Chinese characters of those translations.

| Text | Bytes | Blocks, alone | Blocks, beside an image | Up to, over 4 blocks |
|---|---|---|---|---|
| Latin | 16,400 | 2 | 2 | |
| CI log | 17,800 | 2 | 3 | |
| Cyrillic | 27,300 | 2 | 3 | |
| Arabic | 26,500 | 2 | 3 | |
| Chinese, mixed | 37,900 | 3 | 4 | |
| Japanese, mixed | 39,100 | 3 | 4 | |
| Chinese, Han only | 48,000 | 4 | 5 | about 15,700 beside an image |
| Emoji of 4 bytes | 64,000 | 5 | 6 | about 15,300 alone; about 11,800 beside an image |

## 7. Core types

The types and signatures are in part 3, section 1.
The owner reviews them in the committed code (Q9).
In short:

```haskell
data MsgPart = MsgPart {partLength :: Int, partHash :: B64UrlByteString} -- a continuation, as the head lists it
MsgContainer {..., moreParts :: Maybe (NonEmpty MsgPart)} -- also in x.msg.update (D22)
XMsgCont :: {msgId :: SharedMsgId, contText :: Text} -> ChatMsgEvent 'Json -- "x.msg.cont"
maxMoreParts = 3 -- 4 blocks, sent and received (D2, D14)
msgContVersion = VersionChat 23 -- unreleased (D11)
CIMeta {..., itemPartial :: Maybe Bool} -- the rest is expected (D20)
```
