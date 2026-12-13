# Read more for long messages: decisions

The owner's decisions, each with its date and place. D1, D2 and D9 to D14 were made for the plan of long messages, `plans/2026-12-05-message-parts/2-decisions.md` on the branch `ep/message-parts` of `evgeny-simplex/simplex-chat`, whose decisions D15, D21, D37, D46, D51, D52 and D53 they record; that plan is not built (D13).

## Scope

### D13. Apps only
- Decision: Read more and the full-screen view are built in the apps, without changes to the core. Long messages, sent in parts, are not built.
- Date: 2026-12-13
- Place: the SimpleX group of the Claude Code session.
- Shapes: P1, R1 to R8, part 1 section 6, part 3
- Note: it replaces the decision that the core folds long texts and that "Read more" and the full-screen view load the whole text from the core (D37 of the plan of long messages).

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
- Shapes: P1, P2, R1, R4
- Note: option A also proposed a viewer for the whole message; the viewer was the plan author's proposal, and D4 and D6 replace it.
- Note: the numbers of the terminal layout are replaced by D12; silent messages have their own numbers (D10). The 1,000 characters were set for texts of up to 120 KB, which are not built (D13): Q10 asks to keep previews, quotes, the compose context and notifications as they are.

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

### D10. Silent messages fold to 4 lines
- Decision: a message sent without notification, silent, is folded when it has over 8 lines, to its first 4. Normal and high-priority messages are folded over 24 lines to 16.
- Date: 2026-12-12; the 4 lines restated on 2026-12-13.
- Place: the SimpleX group of the Claude Code session (D51 of the plan of long messages); the decision page of that plan, Q31, option B (its D53); the SimpleX group of the session on 2026-12-13.
- Shapes: R7
- Note: agents' messages in Claude Code sessions are sent silent.

### D12. The terminal layout folds as the classic one
- Decision: the terminal layout folds messages at the same numbers as the classic layout; a message of up to 500 lines is no longer shown whole there.
- Date: 2026-12-08
- Place: the SimpleX group of the Claude Code session, on line 1 of Q31 of the plan of long messages (its D46).
- Shapes: R2
- Note: it replaces the 500 and 400 lines of D2.

## Extending and the full-screen view

### D4. The fold extends in place
- Decision: the default control of a folded message shows the message in place in the chat, not on another screen.
- Date: 2026-12-07
- Place: the decision page of this plan, on Q2 and Q4; the SimpleX group of the Claude Code session, item 40725.
- Shapes: P1, R3
- Note: the whole message is shown, and it is folded again when the chat is opened again (D7).

### D14. The screen after Read more, search, captions
- Decision: after "Read more", the part of the message on the screen stays where it is, and the rest appears below it. Search results are folded as other messages, so a match below the fold is shown after "Read more". The full-screen view of an image, a video, a file or a link preview with a caption shows the caption's text.
- Date: 2026-12-12
- Place: the decision page of the plan of long messages, Q31, lines 4 to 6, option B (its D53).
- Shapes: R3, part 1 section 3

### D6. A full-screen view as the second control
- Decision: a folded message can also be opened in a full-screen view, with the whole message and Copy, for large messages and Markdown. The view is opened by a control of its own, an icon, as the second option; it is never the default of the fold.
- Date: 2026-12-07
- Place: the SimpleX group of the Claude Code session, items 40725 and 40748.
- Shapes: R6
- Note: the control is the expand icon in the message's top right corner (D7, D9); on desktop the view is shown over the chat (D8). Copy is also in the message menu, as now (Kotlin `views/chat/item/ChatItemView.kt:452-455`; iOS `Shared/Views/Chat/ChatView.swift:2666-2678`).

### D7 (Q5). "Read more", and an expand icon
- Decision: the fold line has "Read more", which shows the whole message in place. An expand icon beside the time opens the full-screen view; it is shown on folded messages and on messages extended in place. An extended message is folded again only when the chat is opened again. The icon is diagonal, the common expand symbol, not a vertical arrow.
- Date: 2026-12-07
- Place: the decision page of this plan, Q5, option B, with the note on the diagonal icon.
- Shapes: R1, R2, R3, R6
- Note: the icon is in the message's top right corner since D9.

### D9. The expand icon in the top right corner
- Decision: the expand icon, which opens the full-screen view, is in the message's top right corner, in place of beside the time.
- Date: 2026-12-12
- Place: the decision page of the plan of long messages, a note in "Anything else" (its D52).
- Shapes: R1, R3, R6

### D8 (Q6). The full-screen view over the chat on desktop
- Decision: on desktop, the full-screen view is shown over the chat, as a Markdown file is.
- Date: 2026-12-07
- Place: the decision page of this plan, Q6, option A.
- Shapes: R6

## Item info

### D11. Item info folds
- Decision: item info shows each version of a long message folded, with "Read more".
- Date: 2026-12-08; confirmed on 2026-12-12.
- Place: the decision page of this plan, a note on Q8 (D37 of the plan of long messages); the decision page of that plan, Q31, line 2, option B (its D53).
- Shapes: R8
- Note: it replaces the statement of part 1 that item info shows every version whole.
