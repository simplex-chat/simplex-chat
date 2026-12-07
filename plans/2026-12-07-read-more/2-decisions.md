# Read more for long messages: decisions

The owner's decisions, each with the words it follows. D1 and D2 were made in the SimpleX group of the Claude Code session, in the plan of long messages: `plans/2026-12-05-message-parts/2-decisions.md` on the branch `ep/message-parts` of `evgeny-simplex/simplex-chat`. The place of D3 to D6 is in each entry.

## The fold

### D1. Read more
- Decision: long messages are folded with "Read more", against abuse.
- Source: D15 of the plan of long messages.
- Date: 2026-12-06
- Words: "Read more is needed I think - 120k text is a recipe for abuse."
- Shapes: P1, R1, R2, R3

### D2. Thresholds
- Decision: option A of Q9 of the plan of long messages, except its clause on a viewer, which D4 and D6 replace: "A message over 24 lines is shown as its first 16 lines and "Read more"; a line is 32 characters on phones and 80 on desktop. In the terminal layout: over 500 lines, shown as 400. A tap opens a viewer with the whole message and Copy. Chat previews, quotes, the compose context and notifications use the first 1,000 characters. A live message is folded while it is updated. Thresholds adjusted after a trial."
- Source: D21 (Q9) of the plan of long messages. In the wireframe of that question, "Read more" is drawn on a line of its own below the text.
- Date: 2026-12-06
- Words: "q9 looks ok, not convinced about numbers but we'll see."
- Shapes: P1, P2, R1, R2, R4, R5
- Note: the viewer was the plan author's proposal inside option A, not the owner's.

### D3 (Q1). Read more on a line of its own
- Decision: "Read more" is drawn on a line of its own below the 16th line, in the style of links, as after a profile description; the time is on that line.
- Date: 2026-12-07
- Place: the decision page of this plan.
- Words: "A", with the note "the problem is that you can avoid ... if the line is complete. But you can have a very very long line that would wrap 100 lines, rigth? what do you propose then?"
- Shapes: R1, R2
- Note: the controls on that line and their labels are asked in Q5; in the owner's sketch, "▼ More" and "↕️ View" take the place of "Read more" (D6).

### D5 (Q3). The mark of the cut
- Decision: the 16th line ends with "…" only when the cut falls inside a line; a long line wrapped over many lines counts as many lines, of 32 or 80 characters each, so it is folded.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, item 40725.
- Words: "yes"
- Shapes: R1, R2

## Extending and the full-screen view

### D4. The fold extends in place
- Decision: the default control of a folded message shows it in place in the chat; it is not a viewer.
- Date: 2026-12-07
- Place: the decision page of this plan, and the SimpleX group of the Claude Code session, item 40725.
- Words: "sorry, what's the viewer? I assumed message would extend right in the chat."; "extend in place."
- Shapes: P1, R3
- Note: whether it extends fully or partly, and how it is folded again, is asked in Q5.

### D6. A full-screen view as the second control
- Decision: a folded message can also be opened in a full-screen view, useful for large messages and Markdown, with the whole message and Copy. It is opened by a control of its own, an icon, as the second option; it is never the default of the fold.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, items 40725 and 40748.
- Words: "The real choice is to whether extend fully or partly. Maybe extend to full screen is useful for large messages, esp MD, so propose UX that would allow both in place and full screen. "Read more" is not viewed full screen by any messenger I think, should be some icon. Maybe: [▼ More] [↕️ View]"; on the viewer with the whole message and Copy: "that may be a good idea if it's the second option, because it's not what people expect as default on "read more" I think"
- Shapes: R6
- Note: the control is asked in Q5, and where the view is shown on desktop in Q6. Copy is also in the message menu, as now (Kotlin `views/chat/item/ChatItemView.kt:450-455`; iOS `Shared/Views/Chat/ChatView.swift:2671-2684`).
