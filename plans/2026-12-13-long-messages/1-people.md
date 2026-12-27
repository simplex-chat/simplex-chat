# Long messages

Part 1 of the plan, for people.

- Decisions: [2-decisions.md](2-decisions.md).
- Specification: [3-spec.md](3-spec.md).
- Questions and their answers: [questions.md](questions.md).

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
  - Claude acts on the whole text.
  - Other bots act on its start, and its rest arrives as updates of the message (D44).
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
- After: the quote contains its start, cut so that the reply fits in one message (D31).

The sender:
- Today: a sent message shows the latest report of its delivery, also of an edit; "received" stays.
- After, for a long message: "partially sent" and "partially received" with the first block,
  "sent" and "received" with the last; an error of any block shows (D40).
  - In a group, for each member's delivery status, and for the message as all members' statuses count.
  - Messages of one block and edits are as today.

The recipient:
- Today: one message, one notification.
- After:
  - one message, shown with its first block;
  - completed in place by the other blocks, without "edited" (D20);
  - one notification, with the start of the text;
  - push notifications with the first and the last block; the last completes the message silently (D17);
  - a block that adds a mention of the user notifies, in a chat with notifications for mentions only (D37).

A lost continuation:
- After: the text received, still marked as partial in the API (D9, D26).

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

### 4.3. The recipient (R3, R9, D9, D20, D26)

```mermaid
stateDiagram-v2
  [*] --> Partial: a message or an edit with continuations, its start shown at once, marked as partial
  [*] --> Shown: a message of one block
  Partial --> Partial: the next continuation, matching the head, added in place
  Partial --> Shown: the last continuation, added in place, the mark removed
```

A partial item whose rest never comes stays partial: other messages do not end it (D26).

A continuation that does not match the next part of the head is dropped (D22).
An edit replaces the start at once, and its continuations complete it in place (D24).

## 5. Principles and rules

P1: a message longer than one block is a head and continuations.
They are sent in order and joined by the recipient's core into one message.
Source: D2, D3 and D7.

### R1 (U1, U2)

- A message is sent in up to 4 blocks: a head and up to 3 continuations.
- Each block fits one message as today, signed or not, with the same limit.
  No limit is lowered for a signature or for post-quantum encryption.
- A message over its batch limit only by its signature or forward header goes alone, compressed to the limit (D28):
  - when it is sent or edited;
  - when relays and admins forward it;
  - in history.
- The forward header of relays and admins fits in the 161 bytes kept for it (`Protocol.hs:997-1003`).
  With a signature and a body at the limit, it fits for a 16-byte member ID and a name of up to 60 bytes in UTF-8.
  A longer name, such as 16 emoji, makes the element compressed (D28).
- To a contact with post-quantum encryption, a block over 13,380 bytes is compressed on delivery, as today
  (`Library/Internal.hs:2557-2563, 2639-2649`).
- A message over 4 blocks is refused with today's alert.
- Source: D2, D7 and D28.

### R10 (U1, U2)

- The text of a new, forwarded or edited message to a contact or a group has at most 16,000 characters.
- The characters are counted as code points, whatever the attachment.
- A longer text is refused.
- Notes keep no limit, as today.
- Where 16,000 characters need over 4 blocks, R1 refuses them.
  This happens with emoji alone or with Han-only Chinese beside an image.
  Such a text fits up to the numbers of section 6.
- These keep one block, as today, and a longer one is refused as too large:
  - address and business chat auto-replies;
  - the first message to a contact connected by invitation;
  - `/feed` posts.
- Source: D8, D13, D19 and D35.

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
  So do messages kept for a member until it connects.
  The blocks between them do not.
- Source: D3, D7, D17 and D22.

### R3 (U4)

- The recipient's core creates the item from the head at once, as an ordinary message with the start of the text.
- It adds each continuation to the item in place, without "edited" and without a notification.
  The item's read status does not change (D43).
- The apps notify once when an update adds a mention of the user, a continuation or an edit (D37):
  - only in a chat with notifications for mentions only;
  - only while the item is unread.
- It accepts a continuation only when it matches the next part that the head lists.
- It accepts a continuation whenever it arrives, with no edit time limit.
- While the rest is expected, the item carries the mark `itemPartial` in the API.
  So Claude's plugin acts on the whole text.
  Other bots act on the start, and the rest arrives as updates of the message, as edits do (D44).
  The mark stays when the rest never comes (D26).
  Claude's plugin stops waiting for it at the author's next message.
- An edit's start replaces the item's text at once, and its continuations complete it in place.
- An update with the same whole text, such as a change of priority, is not marked "edited" and adds no version.
- It accepts up to 4 blocks, as sent.
- A head that announces more is shown as its head, as older apps show it.
- Source: D7, D14, D20, D22, D24, D25, D26, D37, D43 and D44.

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
- They check the text with each continuation by the group's rule on SimpleX links in the main scope,
  as a new message's text.
- History sends a long item as its head and continuations.
- A long post to a channel with a relay of an older version is refused as a message that is too large.
- Source: D5, D20, D22 and D24.

### R7

- In a chat whose messages are signed, the head is signed; it lists the length and hash of each continuation.
- So the signature of the head covers the whole text.
- A continuation that does not match is dropped.
- An item whose continuations were lost shows as signed, with the text received.
- Source: D18, D22 and D26.

### R8 (U5)

- The quoted text is cut at a character boundary, so that the reply fits in one message:
  - to 500 bytes when the reply includes an image, its own or the quoted message's,
    or its content type is unknown to the sender's app;
  - to 14,000 bytes otherwise.
- A reply with a preview of its own that does not fit one block quotes less, down to an empty text.
  Its own text is not cut.
- The bytes are counted as the text is encoded in the message.
- The sender's item shows the quote as sent.
- A reply with its own image quotes plain text, as today.
  Otherwise the quote keeps the image of the quoted message, as today.
- Source: D31.

### R9

- A continuation is added only to the item it names, of its author, as the next part that the head lists.
  Otherwise it is dropped.
- When the rest never comes, the text received is shown, and the item stays partial.
  Later messages of the author, and the author's leaving or removal, do not end it.
- With several relays, a channel post is completed by its rest from any relay.
- History sends an unsigned item whose rest is expected as a complete message with the text received.
  A signed one goes as its signed head and the continuations received, so it stays partial.
- Source: D3, D9, D20 and D26.

### R11 (U8)

- A new message to a contact or a group with a text over 16,000 characters (R10) is not sent.
- An alert on Send, before anything is sent, offers to send the text as a file instead.
- The file is named `message_<yyyyMMdd_HHmmss>.md`, with the time of sending in UTC, as images are named.
- With an image, a video or a file, the attachment is sent first without a caption, then the text file.
- The link preview of the composed message is not sent.
- Cancel keeps the composed message.
- A text of 16,000 characters or fewer that is over 4 blocks (R1) is refused as today:
  - "Message is too large!" (Kotlin `model/SimpleXAPI.kt:1286-1296`);
  - "Error sending message" (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`).
- The alert is the same in both apps:
  - the title: "Message is too long";
  - the text: "Over 16,000 characters. Send the text as a file?", also with an attachment;
  - while "Encrypt local files" is off, a second line: "It will be saved unencrypted: Encrypt local files is off.";
  - Cancel on the left;
  - Send as file on the right, as the default action.
- The second line follows the setting of the device that stores the file: on a linked desktop, the phone's.
- A linked desktop never writes the text in plain.
  - It encrypts the text file from memory and uploads it.
  - A phone that encrypts files stores it encrypted, and the desktop keeps its encrypted copy.
  - A phone that does not stores it plain, and the desktop keeps no copy.
- Source: D12, D15, D16, D29, D30, D36 and D39.

### R12 (U1, U2, U3)

- The recipient sends a delivery receipt for the first block and for the block that completes the message.
- The sender's long message is "partially sent" and "partially received" with its first block,
  and "sent" and "received" with its last block.
- An error of any block replaces the status, except "received" of the last block.
  The first block's error does not replace its own partial status.
- In a group, each member's delivery status follows these rules;
  the message is "received" when every member received every block.
- Messages of one block and edits are as today.
- Source: D40.

Threat model:

- A relay or an admin.
  - Trusted with: delivery and order, not the content of signed messages.
  - The head lists the length and hash of each continuation.
  - For a signed message, its signature covers that list, so a changed continuation does not match it.
- Relays of one channel.
  - Trusted with: delivery of their own copies.
  - A channel post waits for its rest from any relay.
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
  RC --> RA["Apps: one message, completed in place. Claude: acts on the whole text. Other bots: act on its start"]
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
Room for text in 4 blocks, the head leaving room for the list of 3 parts:
- alone: about 61,770 bytes;
- beside a full preview: about 47,610 bytes.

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
| Chinese, Han only | 48,000 | 4 | 5 | about 15,800 beside an image |
| Emoji of 4 bytes | 64,000 | 5 | 6 | about 15,400 alone; about 11,900 beside an image |

## 7. Core types

The types and signatures are in part 3, section 1.
The owner reviews them in the committed code (Q9).
In short:

```haskell
data MsgPart = MsgPart {partLength :: Int, partHash :: B64UrlByteString} -- a continuation, as the head lists it
MsgContainer {..., moreParts :: Maybe (NonEmpty MsgPart)} -- also in x.msg.update (D22)
XMsgCont :: {msgId :: SharedMsgId, contText :: Text} -> ChatMsgEvent 'Json -- "x.msg.cont"
maxMoreParts = 3 -- 4 blocks, sent and received (D2, D14)
msgContVersion = VersionChat 24 -- unreleased (D11)
CIMeta {..., itemPartial :: Maybe Bool} -- the rest is expected (D20)
```
