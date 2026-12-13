# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Answered in [2-decisions.md](2-decisions.md): Q1 in D3, Q3 in D5, Q5 in D7, Q6 in D8, Q10 in D15 and, by its note, D16, Q11 by its note in D9, Q12 in D17. Q2 was replaced by Q6, and Q4 by Q5. Q7 was withdrawn: tablets run the phone apps, so D2's line of 32 characters applies to them. Q9 was withdrawn: D6 of `plans/2026-12-06-ui-jump-live-bell/2-decisions.md` decides it. Q8, the confirmation of the changes to part 1 and of the types, got a note and no answer: the note is D11 and the decision that the core folds, which D13 replaces; its changes were asked again in Q10.

## Q13. A chat shorter than the window, on Android and desktop

While the chat is shorter than the window, "Read more" moves the part on the screen up: by 48 px in a test chat (run 49128401603); the message above moves with it (`readMoreInChatShorterThanWindow`). D14 says that part stays. iOS keeps it. Every new Claude Code session starts as such a chat.

| Option | What follows |
|---|---|
| A. Accept it for chats shorter than the window. | Part 3 records it; the code stays. |
| B. Fix it. | An empty row above the oldest message lets the list keep the top; it shifts the list's index arithmetic, so new tests and one more CI round. |

Recommendation: A.

## Q14. The typing dots of a folded live message

A live message stays folded while it is updated (D2). Its typing dots are drawn after "Read more", in both apps. LIVE is shown above the text in the classic layout and before the time in the terminal layout.

| Option | What follows |
|---|---|
| A. Keep the dots after "Read more". | As built; part 1 section 3 states it. |
| B. No dots while it is folded; LIVE shows it. | The dots are drawn only on a message shown whole; a change in both apps and their tests. |

Recommendation: A.
