# Read more for long messages: decisions

The owner's decisions, each with the words it follows. D1 and D2 were made in the SimpleX group of the Claude Code session, in the plan of long messages: `plans/2026-12-05-message-parts/2-decisions.md` on the branch `ep/message-parts` of `evgeny-simplex/simplex-chat`. D3 and D4 were made on the decision pages of this plan and of the plan of long messages.

### D1. Read more
- Decision: long messages are folded with "Read more", against abuse.
- Source: D15 of the plan of long messages.
- Date: 2026-12-06
- Words: "Read more is needed I think - 120k text is a recipe for abuse."
- Shapes: P1, R1, R2, R3

### D2. Thresholds
- Decision: option A of Q9 of the plan of long messages, except its clause on a viewer, which D4 replaces: "A message over 24 lines is shown as its first 16 lines and "Read more"; a line is 32 characters on phones and 80 on desktop. In the terminal layout: over 500 lines, shown as 400. A tap opens a viewer with the whole message and Copy. Chat previews, quotes, the compose context and notifications use the first 1,000 characters. A live message is folded while it is updated. Thresholds adjusted after a trial."
- Source: D21 (Q9) of the plan of long messages. In the wireframe of that question, "Read more" is drawn on a line of its own below the text.
- Date: 2026-12-06
- Words: "q9 looks ok, not convinced about numbers but we'll see."
- Shapes: P1, P2, R1, R2, R4, R5
- Note: the viewer was the plan author's proposal inside option A, not the owner's.

### D3 (Q1). Read more on a line of its own
- Decision: "Read more" is drawn on a line of its own below the 16th line, in the style of links, as after a profile description; the time is on that line.
- Date: 2026-12-07
- Words: "A", with the note "the problem is that you can avoid ... if the line is complete. But you can have a very very long line that would wrap 100 lines, rigth? what do you propose then?"
- Shapes: R1, R2
- Note: the mark of a cut inside a line is asked in Q3.

### D4. No viewer: the message is extended in the chat
- Decision: there is no viewer. After a tap on "Read more", the whole message is shown in place in the chat. This replaces the clause of D2 on a viewer.
- Date: 2026-12-07
- Words: "sorry, what's the viewer? I assumed message would extend right in the chat."; "where did "viewer" idea come from? I never suggested the viewer. There must be no "viewer"."
- Shapes: P1, R3
- Note: Copy is the Copy of the message menu; with it, the whole text is copied today (Kotlin `views/chat/item/ChatItemView.kt:450-455`; iOS `Shared/Views/Chat/ChatView.swift:2671-2684`). Whether the message can be folded again with "Show less" is asked in Q4.
