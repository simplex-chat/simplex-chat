# Read more for long messages: decisions

The owner's decisions, each with its date and place. D1 and D2 were made in the SimpleX group of the Claude Code session, for the plan of long messages: `plans/2026-12-05-message-parts/2-decisions.md` on the branch `ep/message-parts` of `evgeny-simplex/simplex-chat`.

## The fold

### D1. Read more
- Decision: long messages are folded in the chat, against abuse.
- Date: 2026-12-06
- Place: the SimpleX group of the Claude Code session; D15 of the plan of long messages.
- Shapes: P1, R1, R2, R3

### D2. Thresholds
- Decision: a message over 24 lines is folded to its first 16 lines; a line counts as 32 characters on phones and 80 on desktop. In the terminal layout, a message over 500 lines is folded to its first 400. Chat previews, quotes, the compose context and notifications use the first 1,000 characters of a message. A live message is folded while it is updated. The numbers are adjusted after a trial.
- Date: 2026-12-06
- Place: the SimpleX group of the Claude Code session; option A of Q9 of the plan of long messages, recorded there as D21.
- Shapes: P1, P2, R1, R2, R4, R5
- Note: option A also proposed a viewer for the whole message; the viewer was the plan author's proposal, and D4 and D6 replace it.

### D3 (Q1). The control on a line of its own
- Decision: the control of the fold is drawn on a line of its own below the 16th line, in the style of links, as "Read more" after a profile description; the time is on that line.
- Date: 2026-12-07
- Place: the decision page of this plan, Q1, option A.
- Shapes: R1, R2
- Note: the control on that line is "Read more" (D7).

### D5 (Q3). The mark of the cut
- Decision: the 16th line ends with "…" only when the cut falls inside a line. A long line wrapped over many lines counts as many lines, of 32 or 80 characters each, so a message of one such line is folded.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, item 40725; Q3, option A.
- Shapes: R1, R2

## Extending and the full-screen view

### D4. The fold extends in place
- Decision: the default control of a folded message shows the message in place in the chat, not on another screen.
- Date: 2026-12-07
- Place: the decision page of this plan, on Q2 and Q4; the SimpleX group of the Claude Code session, item 40725.
- Shapes: P1, R3
- Note: the whole message is shown, and it is folded again when the chat is opened again (D7).

### D6. A full-screen view as the second control
- Decision: a folded message can also be opened in a full-screen view, with the whole message and Copy, for large messages and Markdown. The view is opened by a control of its own, an icon, as the second option; it is never the default of the fold.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, items 40725 and 40748.
- Shapes: R6
- Note: the control is the expand icon beside the time (D7); on desktop the view is shown over the chat (D8). Copy is also in the message menu, as now (Kotlin `views/chat/item/ChatItemView.kt:450-455`; iOS `Shared/Views/Chat/ChatView.swift:2666-2678`).

### D7 (Q5). "Read more", and an expand icon beside the time
- Decision: the fold line has "Read more", which shows the whole message in place. An expand icon beside the time opens the full-screen view; it is shown on folded messages and on messages extended in place. An extended message is folded again only when the chat is opened again. The icon is diagonal, the common expand symbol, not a vertical arrow.
- Date: 2026-12-07
- Place: the decision page of this plan, Q5, option B, with the note on the diagonal icon.
- Shapes: R1, R2, R3, R6

### D8 (Q6). The full-screen view over the chat on desktop
- Decision: on desktop, the full-screen view is shown over the chat, as a Markdown file is.
- Date: 2026-12-07
- Place: the decision page of this plan, Q6, option A.
- Shapes: R6
