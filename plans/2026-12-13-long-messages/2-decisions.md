# Long messages: decisions

The owner's decisions.
D1 to D4 and D7 to D16 were made for this plan.
D5 and D6 were made for `plans/2026-12-05-message-parts/` of the branch `ep/message-parts`, as its D9 and D38.
They cover a case that this plan has too: a channel relay of an older version.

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
- The protocol version of continuations is chat version 23, as it is not released yet.
- The owner reviews the types again in the committed code (Q9).
- Date: 2026-12-13.
- Place:
  - the decision page, Q6, option A, with a note;
  - Q9, with a note.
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
  - The file is message.md.
  - An image or another attachment goes first, without a caption.
  - Cancel keeps the composed message.
- Its texts are plain spoken English, of at most two lines: D16.
- Date: 2026-12-13.
- Place: the decision page, Q10, option A, with a note on the texts.
- Shapes: U8 and R11.

### D16 (Q11). The alert's texts, the same in both apps
- Decision:
  - the title is "Message is too long";
  - the text names the limit, then asks: "Over 16,000 characters. Send the text as a file?";
  - with an attachment, the text names it: "Send the image, and the text as a file?", or the video or the file.
- Both apps show the same title, text and buttons:
  - Cancel on the left closes the alert;
  - Send as file on the right is the default action.
- Date: 2026-12-13.
- Place: the decision page, Q11, option C, with a note that the apps must show the same alert, as Android does.
- Shapes:
  - R11;
  - images/1-09-file-alert-decided.svg.

## What recipients see

### D9 (Q4). A lost continuation
- Decision: when a continuation is lost, the recipient sees the text received.
- Then a line in small font: "... (the rest was not received)".
- Date: 2026-12-13.
- Place: the decision page, Q4, option A.
- Shapes:
  - R9;
  - part 3, section 2.1.

### D10 (Q5). Older apps
- Decision: in every chat, the head ends with a line in small font: "... (long message, upgrade the app)".
- A code block open at the cut is closed before it.
- New apps remove both lines.
- Date: 2026-12-13.
- Place: the decision page, Q5, option A.
- Shapes:
  - R2;
  - part 3, section 4.

### D17 (Q12). Notifications with the first and the last block
- Decision: the head and the last continuation of a message request a push notification.
- This holds from the sender and from relays.
- The continuations between them do not.
- Date: 2026-12-13.
- Place: the SimpleX group of the session, the answer to Q12 on R2.
- Shapes:
  - R2;
  - images/1-13-ios-notifications.svg.

### D18 (Q12). Signed parts
- Decision: a signed message whose rest was lost shows as signed, with the line of D9.
- Each block is signed separately.
- Date: 2026-12-13.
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
- When the rest never comes, the start stays as it is.
- The line of D9 follows the author's next message.
- Relays forward each block as it arrives.
- While the rest is expected, the item carries a mark in the API, so that bots and Claude act on the whole text.
- Date: 2026-12-13.
- Place: the decision page, Q13, option A.
  - Its note: a LIVE mark misleads, and a message is shown before it is complete.
- Shapes:
  - U4;
  - R3, R6 and R9;
  - flows 4.1 and 4.3;
  - images/1-11-r9-at-once.svg without its LIVE mark.

### D21. Continuations within the edit time limit
- Decision: a continuation is accepted only within the edit time limit of its message.
- The limit is counted from the head's broker time to the continuation's broker time, as for an edit.
- A later continuation is dropped, and the start stays.
- The line of D9 follows the author's next message.
- Date: 2026-12-14.
- Place: the lead's decisions on review 3, G1.
- Shapes: R3.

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
- The alert names the relay.
- Date: 2026-12-05.
- Place:
  - the SimpleX group of the session, item 35366;
  - D9 of the earlier plan.
- Shapes: U6 and R6.

### D6. The alert
- Decision: the alert:
  - the title: "Long message not sent";
  - the text: "Relay <name> of this channel uses an older version.";
  - the button: OK.
- Date: 2026-12-08.
- Place:
  - the decision page of the earlier plan, Q26, option A;
  - D38 of the earlier plan.
- Shapes:
  - U6 and R6;
  - images/1-03-relay-alert.svg.
