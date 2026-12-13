# Long messages: decisions

The owner's decisions. D1 to D4, D7 and D8 were made for this plan. D5 and D6 were made for `plans/2026-12-05-message-parts/` of the branch `ep/message-parts`, as its D9 and D38, for the case that this plan has too: a channel relay of an older version.

A block is one SMP message, of up to 15,602 bytes of JSON.

## The design

### D1. The simplest version
- Decision: the earlier design is not built: parts in any order, edits as splices, numbered versions, a store of parts received early, folding in the core. The simplest version that works is built in its place.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: P1, the whole plan.

### D7 (Q1). Continuations
- Decision: a message longer than one block is sent as a head and continuations, in order. One compressed message, option A of Q1, is not used.
- Date: 2026-12-13.
- Place: the decision page of this plan, a note on Q1.
- Shapes: P1, R1, R2, R3, R6, R7, part 3.

### D2. Blocks: four sent, more received
- Decision: a message is sent in at most 4 blocks: a head and up to 3 continuations. A recipient accepts more blocks than a sender sends, so that the sending limit can be raised later; the number: Q8.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: R1, R3, R5, part 3.

### D8. 20,000 characters
- Decision: the text of a message is limited to 20,000 characters, in addition to the limit of blocks, whether the message has an image or a file or not. How characters are counted: Q7.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: R1, R10, part 3.

### D3. An update sends the whole message
- Decision: an edit or another update sends the whole message. Edits of the changes only, and delivery out of order, are not built.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: P1, R2, R4, R9.

### D4. An image with text first
- Decision: an image with a long text is the main case of long messages.
- Date: 2026-12-13.
- Place: the SimpleX group of the session.
- Shapes: U1, D8.

## Channels

### D5. A channel relay of an older version
- Decision: a long post to a channel is refused while a relay of the channel has an older version, and the alert names the relay.
- Date: 2026-12-05.
- Place: the SimpleX group of the session, item 35366; D9 of the earlier plan.
- Shapes: U6, R6.

### D6. The alert
- Decision: the alert "Long message not sent", "Relay <name> of this channel uses an older version.", with OK.
- Date: 2026-12-08.
- Place: the decision page of the earlier plan, Q26, option A; D38 of the earlier plan.
- Shapes: U6, R6, images/1-03-relay-alert.svg.
