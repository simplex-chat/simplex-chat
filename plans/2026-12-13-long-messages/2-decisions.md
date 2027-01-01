# Long messages: decisions

The owner's decisions.
D1 to D4, D7 to D20 and D22 to D49 were made for this plan.
D5 was made for `plans/2026-12-05-message-parts/` of the branch `ep/message-parts`, as its D9.
It covers a case that this plan has too: a channel relay of an older version.

A block is one SMP message, of up to 15,602 bytes of JSON.

## The design

### D1. The simplest version
- Decision: the earlier design is not built. It had:
  - parts in any order;
  - edits as splices;
  - numbered versions;
  - a store of parts received early;
  - folding in the core.
- The simplest version that works is built in its place.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: P1 and the whole plan.

### D7 (Q1). Continuations
- Decision: a message longer than one block is sent as a head and continuations, in order.
- One compressed message, option A of Q1, is not used.
- Date: 2026-12-13.
- Place: the decision page of this plan, a note on Q1.
- Shapes:
  - P1;
  - R1 to R3, R6 and R7;
  - part 3.

### D22. Continuations checked by the signed head
- Decision: the head lists each continuation's length and the SHA-256 hash of its text.
- Continuations are not signed.
- Each continuation is checked on arrival against its entry in the head.
  One that does not match is dropped.
- A signed message is verified by the signature of its head.
- Date: 2026-12-15.
- Place: the SimpleX group of the session, the redesign after the review of #8555.
- Shapes:
  - R2, R7 and R9;
  - D18;
  - part 3.

### D23. The rest expected, kept on the item
- Decision: an item whose rest is expected keeps the list of the parts still expected.
- The separate tables of the first build are not used.
- History sends the head's signed body, kept on the item as for any signed message.
  The rest of the item's text follows it, cut by the head's lengths.
- Date: 2026-12-15.
- Place: the SimpleX group of the session, the redesign after the review of #8555.
- Shapes: part 3, sections 2 and 5.

### D27. Split only where the message is too large
- Decision: a message is split only where its single existing encode finds it too large for one block.
- This holds for:
  - sent messages;
  - edits;
  - items sent in history.
- A message that fits one block is encoded once, as before.
- Continuations stay in the chat protocol.
  - An SMP extension that sends a large body as several SMP messages was considered and declined.
- Date: 2026-12-19.
- Place: the SimpleX group of the session, the owner's review of the cost of #8555.
- Shapes:
  - part 3, sections 1.4 and 2.2;
  - part 3, flows 3.1 and 3.4.

### D28. One limit for every message, and compression for the rest
- Decision: every message is encoded with the same limit, 15,602 bytes.
- No limit is lowered for a signature or for post-quantum encryption.
- A message within that limit, over its batch limit by its signature or forward header, goes in a batch of its own.
  - Its body is compressed to the limit of the connection when it is sent.
  - It fails only when the compressed body does not fit either, with today's error.
- This holds for:
  - sends and edits;
  - relays and admins forwarding a message;
  - history.
- A message that fits its batch is sent as before, without compression.
- Date: 2026-12-20.
- Place: the SimpleX group of the session, the owner's question on the limit of signed messages.
  - Its note: a lower limit for signed messages would drop from history the messages close to the limit.
  - The owner's next note: compression makes any text fit, even random base64; only a random binary body fails.
- Shapes:
  - R1;
  - part 3, sections 1.1, 1.4 and 2.2;
  - part 3, flows 3.4 and 3.6.

### D2. Blocks: four sent
- Decision: a message is sent in at most 4 blocks: a head and up to 3 continuations.
- How many a recipient accepts: D14.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes:
  - R1, R3 and R5;
  - part 3.

### D14 (Q8). Four blocks received
- Decision: a recipient accepts 4 blocks, as many as are sent.
- Forwards and history are limited to 4 blocks too.
- A later increase of the limit shows only the heads in the apps of this release until they update.
- Date: 2026-12-13.
- Place: the decision page, Q8, option C.
- Shapes:
  - R3 and R5;
  - part 3.

### D8. A character limit
- Decision: the text of a message is limited in characters, in addition to the limit of blocks.
- The limit holds whether the message has an image or a file or not.
- The number: D13.
- Date: 2026-12-13.
- Place:
  - the SimpleX group of the session;
  - Q3 of the decision page, with the note that it is closed by this decision.
- Shapes:
  - R1 and R10;
  - part 3.

### D13 (Q7). 16,000 code points
- Decision: the limit is 16,000 characters, counted as Unicode code points.
- The table of what fits is recomputed for it.
- Date: 2026-12-13.
- Place: the decision page, Q7, option A, with a note that sets the number.
- Shapes:
  - R10;
  - part 1, section 6;
  - part 3.

### D11 (Q6). Types and signatures
- Decision: the types and signatures of part 3 are confirmed, to be checked in the code.
- The protocol version of continuations is chat version 24, a version of their own:
  a beta is released with version 23 without continuations.
- The owner reviews the types again in the committed code (Q9).
- Date: 2026-12-13; changed 2026-12-27.
- Place:
  - the decision page, Q6, option A, with a note;
  - Q9, with a note;
  - the change: the SimpleX group of the session, the owner's answer on the beta release.
- Shapes: part 3, section 1.

### D12. A text over the limit as a file
- Decision: when a text is over the limit, the app offers to send it as a text file instead.
- With an image, the file is sent after the image.
- The look: D15.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: U8 and R11.

### D15 (Q10). An alert on Send
- Decision: the offer is an alert on Send, with Cancel and Send as file.
  - The file is a markdown file named with the time of sending (D29).
  - An image or another attachment goes first, without a caption.
  - Cancel keeps the composed message.
- Its texts are plain spoken English, of at most two lines: D16.
- Date: 2026-12-13.
- Place: the decision page, Q10, option A, with a note on the texts.
- Shapes: U8 and R11.

### D16 (Q11). The alert's texts, the same in both apps
- Decision:
  - the title is "Message is too large!";
  - the text asks: "Send the text as a file?";
  - the text is the same with an image, a video or a file.
- Both apps show the same title, text and buttons:
  - Cancel on the left closes the alert;
  - Send as file on the right is the default action.
- Date: 2026-12-13; changed 2026-12-20 and 2026-12-28 (D49).
- Place:
  - the decision page, Q11, option C, with a note that the apps must show the same alert, as Android does;
  - the change: the owner's review of #8555.
    - Its note: one text needs less translation, and it is correct with an attachment too.
- Shapes:
  - R11;
  - images/1-09-file-alert-decided.svg.

### D29. The text file named with the time
- Decision: the text file is named as images and voice messages are, `message_<yyyyMMdd_HHmmss>.md`.
  - The time is the time of sending, in UTC.
  - A name that is already taken gets `_1`, `_2` and so on.
- Both apps name it the same way.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's review of #8555, option A.
  - Its note: `message.md` with a number showed how many text files were sent before.
- Shapes:
  - R11;
  - part 3, sections 1.5 and 3.5.

### D30. The alert names an unencrypted file
- Decision: while "Encrypt local files" is off, the alert has a second line:
  "It will be saved unencrypted: Encrypt local files is off."
- While it is on, the alert is as D16 states.
- The setting is that of the device that stores the file: on a linked desktop, the phone's.
- Date: 2026-12-25.
- Place:
  - the SimpleX group of the session, the owner's review of #8555, option A;
  - the setting of the storing device: the owner's answer to item 10 of the behaviour changes of #8555.
- Shapes:
  - R11;
  - images/1-09-file-alert-decided.svg;
  - part 3, sections 1.5, 2.4 and 3.5.

### D36. No plain text file on a linked desktop
- Decision: a linked desktop never writes the text of R11 to disk in plain.
- The desktop encrypts the text file from memory.
- `/store remote file` takes the file's key and nonce, and uploads the encrypted file without a plain copy.
- The phone stores the file by its own setting:
  - a phone that encrypts files stores it encrypted, and the desktop keeps its encrypted copy;
  - a phone that does not stores it plain, decrypted as it is uploaded, and the desktop keeps no copy.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to item 10 of the behaviour changes of #8555.
- Shapes:
  - R11;
  - part 3, sections 1.5 and 6.

### D31. Quotes cut to fit the reply in one message
- Decision: the quoted text is cut so that the reply fits in one message.
- A reply that includes an image quotes up to 500 bytes of text.
  The image is one of these:
  - the reply's own image;
  - the reply's video thumbnail;
  - the reply's link preview;
  - the profile image of the reply's chat link;
  - the image of the quoted message, which the quote keeps.
- A reply of a content type unknown to the sender's app also quotes up to 500 bytes.
- Any other reply quotes up to 14,000 bytes of text.
- A reply with its own preview quotes less when it does not fit one block, down to an empty text:
  - when its own text fits one block beside an empty quote, the quote keeps the room left there;
  - otherwise the quote is cut first, to the room of the first block without either text;
    its own text fills what is left of the first block, and the continuations;
  - when its own text does not fit there, the quote is empty, and its own text is split from the first block.
- Its own preview is one of the first four images above.
- The bytes are counted as the text is encoded in the message, as a message is counted.
  The cut is at a character boundary.
- The list of images and the handling of the edge cases were chosen under this decision.
  The owner confirms them before the merge.
- A quote is not split: it is the start of the text.
- The quote's content follows master:
  - a reply with its own image, as listed above, or of an unknown content type quotes plain text;
  - otherwise the quote keeps the image of the quoted message.
- The sender's item shows the quote as sent.
- 500 bytes leave a text reply that quotes an image with a full preview room to split, so its quote does not yield.
  - With 3 mentions of long non-Latin names, such as 50 CJK characters each, no room is left.
    A reply that needs more than one block then fails as too large, as any reply over one block fails on master.
    Kept as is, to be confirmed by the owner before the merge.
- Date: 2026-12-25; changed 2026-12-25, from 1,000 to 500 bytes.
- Place: the SimpleX group of the session, the owner's answers to item 1 of the behaviour changes of #8555:
  - option A, the fixed limits;
  - the bytes counted as encoded;
  - option B, the quote of a reply with its own preview yields to it;
  - the change: the owner's answer to finding L5 of the review of #8555, a correct size when an image is present.
- Shapes:
  - R8;
  - part 3, sections 1.1, 1.2, 6 and 7.

## What recipients see

### D9 (Q4). A lost continuation
- Decision: when a continuation is lost, the recipient sees the text received.
- The line in small font after it is not shown (D26).
- Date: 2026-12-13; changed 2026-12-18.
- Place: the decision page, Q4, option A; the change: D26.
- Shapes:
  - R9;
  - part 3, section 2.1.

### D10 (Q5). Older apps
- Decision: in every chat, the head ends with a line in small font: "... (long message, upgrade the app)".
- New apps remove it.
- No code block is closed before it.
- Anything else for older apps is decided by their version.
- Date: 2026-12-13; changed 2026-12-14.
- Place:
  - the decision page, Q5, option A;
  - the change: the SimpleX group of the session.
- Shapes:
  - R2;
  - part 3, section 4.

### D17 (Q12). Notifications with the first and the last block
- Decision: the head and the last continuation of a message request a push notification.
- This holds from the sender and from relays.
- It holds for messages kept for a member until it connects too.
- The continuations between them do not.
- Date: 2026-12-13; changed 2026-12-25.
- Place:
  - the SimpleX group of the session, the answer to Q12 on R2;
  - the change: the owner's answer to item 4 of the behaviour changes of #8555.
- Shapes:
  - R2;
  - images/1-13-ios-notifications.svg;
  - part 3, sections 3.1 and 6.

### D18 (Q12). Signed parts
- Decision: a signed message whose rest was lost shows as signed, with the text received.
- Its head is signed, and lists its continuations (D22).
- Date: 2026-12-13; changed 2026-12-15 and 2026-12-18 (D26).
- Place: the SimpleX group of the session, the answer to Q12 on R7.
- Shapes:
  - R7;
  - images/1-10-signed-lost.svg.

### D19 (Q12). Notes
- Decision: notes keep no length limit, as today.
- The alert of R11 is not shown in notes.
- Date: 2026-12-13.
- Place: the SimpleX group of the session, the answer to Q12 on R10.
- Shapes: R10 and R11.

### D20 (Q13). Shown at once, completed in place
- Decision: the head of a new message is shown at once as an ordinary message.
  - It has no LIVE mark and no typing dots.
- Each continuation completes the same item in place, with no "edited" mark and no notification.
  - Exception: an update that adds a mention of the user (D37).
- When the rest never comes, the start stays as it is (D26).
- Relays forward each block as it arrives.
- While the rest is expected, the item carries a mark in the API, so that bots and Claude act on the whole text.
- Date: 2026-12-13; changed 2026-12-18 (D26).
- Place: the decision page, Q13, option A.
  - Its note: a LIVE mark misleads, and a message is shown before it is complete.
- Shapes:
  - U4;
  - R3, R6 and R9;
  - flows 4.1 and 4.3;
  - images/1-11-r9-at-once.svg.

### D24. An edit shown at once, completed in place
- Decision: the start of an edit of a long message replaces the item's text at once.
- Its continuations complete it in place, as for a new message (D20).
- Relays forward each block of an edit as it arrives.
- Date: 2026-12-15; kept 2026-12-27 over a delayed text and a delayed whole edit.
- Place: the SimpleX group of the session, the redesign after the review of #8555;
  kept in the owner's review of the block roles of #8555.
- Shapes:
  - R3, R4 and R6;
  - flows 4.1 and 4.3;
  - part 3.

### D25 (Q14). Continuations whenever they arrive
- Decision: a continuation is accepted whenever it arrives, with no edit time limit.
- A recipient who was offline for a long time still gets the whole message.
- Date: 2026-12-15.
- Place: the SimpleX group of the session, the answer to Q14, option B.
  - Its note: refusing continuations after a long downtime gains nothing.
- Shapes:
  - R3 and R9;
  - part 3, sections 2.1 and 2.3.

### D26. A lost rest is not told apart
- Decision: an item whose rest is still expected and an item whose rest was lost are the same.
  - Only its rest, or an edit of it, ends a partial item.
  - The item keeps the mark of D20 for as long as its rest has not arrived.
  - No line follows the text received, at the author's next message or at any other event.
- Claude's plugin holds a partial item in memory.
  It passes it as it is at its author's next message, or whole when it completes.
- Other bots are not changed by this decision.
- Date: 2026-12-18.
- Place: #8555, the owner's review of the cost of finding a partial item at each received message.
  - Its note: telling the two apart is worth little, and a lost rest is very rare.
- Shapes:
  - R3, R7 and R9;
  - part 3, sections 2.1, 3.3, 3.4 and 6;
  - images/1-10-signed-lost.svg and images/1-11-r9-at-once.svg.

### D32. The terminal app shows what a continuation adds
- Decision: the terminal app shows each continuation as the text it adds to its item.
- An edit of a partial item shows as an edit.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to item 5 of the behaviour changes of #8555.
- Shapes: part 3, section 6.

### D33. History with the text received
- Decision: an item whose rest is still expected goes into a new member's history with the text received.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to item 8 of the behaviour changes of #8555.
- Shapes: part 3, section 3.4.

### D34. The API name of the mark
- Decision: the mark of D20 in the API is `itemPartial` of `CIMeta`.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to item 9 of the behaviour changes of #8555.
- Shapes: part 3, sections 1.2 and 6.

### D35. One block where splitting does not fit
- Decision: these messages keep one block, as on master; a longer one fails as too large and is not split:
  - address auto-replies;
  - business chat auto-replies;
  - the first message to a contact connected by invitation;
  - `/feed` posts.
- A `/feed` post over one block fails at once as too large; master reports it as failed for each contact.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answers to item 7 of the behaviour changes of #8555.
- Shapes:
  - R10;
  - part 3, sections 6 and 7.

### D37. An added mention notifies
- Decision: the apps notify once when an update adds a mention of the user, a continuation or an edit.
- It applies only:
  - to an unread item;
  - in a chat with notifications for mentions only, as set when the update arrives.
- Muted chats and chats that notify of all messages get no further notification.
- Accepted:
  - the notification shows the item's text from its start, so the mention may lie beyond the preview;
  - on iOS in the background, a middle block has no push of its own;
    its notification is shown at the next push, or when the app next receives messages.
- Date: 2026-12-25; changed 2026-12-25, from continuations only to any update.
- Place: the SimpleX group of the session, the owner's answers to item 3 of the behaviour changes of #8555:
  - option B, continuations only;
  - the change: any change of the mention notifies by the chat's setting, as better and simpler.
- Shapes:
  - R3;
  - part 3, sections 1.6 and 7.

### D38. A group edit over 4 blocks fails as too large
- Decision: a group edit over 4 blocks fails with "too large", as a new message does.
- Master fails a group edit over one block with an internal error.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to finding L2 of the review of #8555.
- Shapes: part 3, section 6.

### D39. A text sent as a file has no link preview
- Decision: when the text is sent as a file (R11), the link preview of the composed message is not sent.
- Date: 2026-12-25.
- Place: the SimpleX group of the session, the owner's answer to finding L7 of the review of #8555.
- Shapes: R11.

### D40. The delivery status of a long message
- Decision: a long message is "sent" and "received" when its last block is.
  - Its first block makes it "partially sent" and "partially received".
  - A middle block changes the status only by its error.
- The recipient sends a delivery receipt for the first block, as for any new message,
  and for the continuation that completes the message; middle continuations get none.
- An error of a block replaces any status except "received" of the last block.
  The first block's error does not replace its own partial status.
- In groups the same holds for each member's delivery status, which gets "partially sent" and "partially received".
  The group message is "received" when every member received every block, and "partially received" before.
- Messages of one block and edits are as on master.
- A failure at send time stays a chat error.
- Date: 2026-12-25; changed 2026-12-26.
- Place: the SimpleX group of the session:
  - the owner's answers to item 6 of the behaviour changes of #8555, option A;
  - the change: the owner's review of #8555, continuations with their own receipts and partial statuses.
- Shapes:
  - R12;
  - part 3, sections 1.7, 2.2, 5 and 7.

### D41. A message too large by its strings alone is split without a whole encode
- Decision: when the UTF-8 sizes of a message's text, preview image and quoted text together are over one block,
  the message is split without being encoded whole first.
- Below that, the message is encoded whole, as D27 states; when it is still too large, it is split.
  So only a message within its escapes and other fields of the limit is encoded twice.
- This holds for sent messages, edits and items sent in history.
- Date: 2026-12-26.
- Place: the SimpleX group of the session, the owner's review of the encodes of #8555.
- Shapes: part 3, sections 1.1 and 4.

### D42. Forwards have the same 16,000-character limit
- Decision: a forwarded message to a contact or a group is refused when its text is over 16,000 characters,
  as a sent one is; notes keep no limit.
- Date: 2026-12-26.
- Place: the SimpleX group of the session, the owner's answer to choice 2 of the part 3 choices of #8555.
- Shapes: R10; part 3, section 6.

### D43. A continuation keeps the status of the item
- Decision: a continuation does not change the status of the received item it completes;
  an item read before its rest arrives stays read, as an edited item stays read.
- Date: 2026-12-26.
- Place: the SimpleX group of the session, the owner's review of how continuations reach the apps in #8555.
- Shapes: R3; part 3, section 1.3.

### D44. A continuation reaches apps and bots as an update of the item
- Decision: a continuation reaches the apps and bots as `chatItemUpdated`, with the item before and after it,
  as an edit does.
- The apps and bots handle it as any update: counters and notifications from the two items.
- The core finds the item's parts, loads the item as master does, and writes it in one update, in one transaction.
- A separate event for text-only updates is left to separate work, as an optimisation.
- Date: 2026-12-26; changed 2026-12-27.
- Place:
  - the SimpleX group of the session, the owner's review of how continuations reach the apps in #8555;
  - the change: the owner's review of the separate event's record and its processing.
- Shapes: U4 and R3; part 3, sections 1.3, 4 and 6.

### D45. Each block is cut where it is full
- Decision: the text of each block of a long message ends where the block is full,
  not at an earlier line end.
- So a long message takes no more blocks than its text needs.
- Date: 2026-12-26.
- Place: the SimpleX group of the session, the owner's review of the encodes of #8555, which led to D41.
- Shapes: part 3, section 1.1.

### D46. One parser of a file with its key and nonce
- Decision: the commands that take a file read its key and nonce in the form the core writes,
  `key=<key> nonce=<nonce> <path>`, with one parser:
  - `/file` and `/image`;
  - `/_upload` and `/_download`;
  - `/store remote file`.
- It fixes `/file` and `/image` from a linked desktop to a phone that encrypts its files, which fail on master.
- Date: 2026-12-26.
- Place: the SimpleX group of the session, the owner's answer to choice 7 of the part 3 choices of #8555.
- Shapes: part 3, sections 6 and 7.

### D47. One column of continuations, by the item's direction
- Decision: an item's continuations are stored in one column, `item_continuations`, as JSON by the item's direction:
  - a received item: the parts still expected and the mentions of the whole text;
  - a sent long message: the message ids of its blocks, the head first.
- The delivery status of a block (D40) is decided from its place in the sent item's list, with no type in between.
- Date: 2026-12-27.
- Place: the SimpleX group of the session, the owner's review of the block roles of #8555.
- Shapes: part 3, sections 1.3, 1.7 and 5.

### D48. A continuation of an update says so
- Decision: `x.msg.cont` has the property `"update": true` when it continues `x.msg.update`;
  it is omitted when it continues `x.msg.new`.
- The recipient reads it from the continuation, for the delivery receipt of D40, instead of storing it on the item.
- Date: 2026-12-28.
- Place: the SimpleX group of the session, the owner's review of #8555.
- Shapes: part 3, sections 1.1, 1.3 and 4.

### D49. The text as a file, in a pull request of its own
- Decision: the offer to send the text as a file (D12) is built in #8685, from master, and merged first.
  - It comes whenever the core refuses a new message as too large, not at a count of characters.
  - The alert's title is "Message is too large!" and its text "Send the text as a file?", in both apps;
    D16 is changed by it.
  - The encrypted upload from a linked desktop (D36) and the parser of D46 go with it.
- Date: 2026-12-28.
- Place: the SimpleX group of the session, the owner's review of #8555, option A of the alert's text.
- Shapes: R11; part 3, sections 1.5, 2.4, 3.5 and 8.

### D3. An update sends the whole message
- Decision: an edit or another update sends the whole message.
- Edits of the changes only are not built.
- Delivery out of order is not built.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes:
  - P1;
  - R2, R4 and R9.

### D4. An image with text first
- Decision: an image with a long text is the main case of long messages.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: U1 and D8.

## Channels

### D5. A channel relay of an older version
- Decision: a long post to a channel is refused while a relay of the channel has an older version.
- It is refused as any message that is too large, with the same alert.
- Date: 2026-12-05; changed 2026-12-15.
- Place:
  - the SimpleX group of the session, item 35366;
  - D9 of the earlier plan;
  - the change: the owner's question on #8555, and the redesign after its review.
- Shapes: U6 and R6.
