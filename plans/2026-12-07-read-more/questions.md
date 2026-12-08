# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Answered in [2-decisions.md](2-decisions.md): Q1 in D3, Q3 in D5, Q5 in D7, Q6 in D8. Q2 was replaced by Q6, and Q4 by Q5. Q7 was withdrawn: tablets run the phone apps, so D2's line of 32 characters applies to them.

## Q9. A new message while the newest message is read after "Read more"

Today: at the bottom, the chat follows new messages; at the bottom means the newest or the second newest message is the lowest one visible, also when the newest message is taller than the screen (D4 and D6 of `plans/2026-12-06-ui-jump-live-bell/2-decisions.md`; Kotlin `views/chat/ChatView.kt:2577, 2586`, iOS `Shared/Views/Chat/ChatView.swift:3497, 3503-3505`).

Decided: after "Read more", the part on the screen stays where it is and the rest appears below it (D4, R3). After "Read more" on the newest message, the reader reads its middle while the message is the lowest one visible.

| Option | What people get |
|---|---|
| A. The rule of D4 and D6 stays. | A new message moves the reader from the middle of the extended message to the new message. A long answer written live moves up as it is written, as now. |
| B. The chat follows new messages only when the end of the newest message is on the screen. | A reader inside the extended message stays where they are; a new message is shown when they scroll to its end. A reader scrolled up inside a long live answer also stays, which changes D6. |
| C. As B, only while the newest message is one extended by "Read more". | As B for the extended message; D6 is unchanged for every other message. |

Recommendation: C.
