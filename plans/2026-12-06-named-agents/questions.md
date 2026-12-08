# Named agents in session groups: open questions

Answered: Q1 by D5, Q2 by D13, Q3 by D14, Q4 by D15, Q5 by D17, Q6 by D18, Q8 by D20, Q12 by D21, Q13 by D22, Q14 by D23, Q16 by D27, Q17 by D28, which D32 replaced, Q18 by D29, Q19 by D30, Q21 by D31, Q22 by D32 and Q23 by D33; Q7 and Q15, on held messages, by D31, which replaced them. The owner's note to Q4 is entered as D9, and the details shown as decided beside Q13 to Q15 as D25 and D26. Q9 is merged into Q15, and Q10 and Q11 into Q14. With them, the owner chose option D of [1-people.md](1-people.md#3-product-surface) and its addressing.

## Q24. Messages to agents in auto mode

In auto mode, Claude Code puts every `SendMessage` of a plugin to its classifier: its permission check answers `ask` (3-spec.md, section 9, check 7). The plugin sends a message only when the check answers `allow`, so in auto mode Claude gets every message to agents with a turn and passes it on. D17 accepts that only as an edge case.

The plugin could send without the check in auto mode and leave each send to the classifier. Then a send can open a dialog that the plugin waits for: after the classifier blocks 3 actions in a row, or 20 in a session, auto mode opens a dialog for the next one, and an ask rule or a PreToolUse hook that asks opens one too (3-spec.md, section 9, check 11). While the dialog is open, the member's message waits, and so do the messages after it.

- A. Keep it: in auto mode Claude passes every message to agents on, with a turn and its `→ @NAME` line. Recommended until Claude Code lets a plugin send without a dialog.
- B. Send without the check in auto mode: the classifier reviews each forward, a dialog can hold the messages, and a block falls back to Claude.
