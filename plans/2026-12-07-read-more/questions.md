# Read more for long messages: open questions

Paths as in [1-people.md](1-people.md). Answered in [2-decisions.md](2-decisions.md): Q1 in D3, Q3 in D5, Q5 in D7, Q6 in D8. Q2 was replaced by Q6, and Q4 by Q5.

## Q7. The line on tablets

Today: the Android and iOS apps run on phones and tablets; the width of a message on an iPad in portrait, 820 pt wide, is (820 − 32) × 0.84 = 662 pt (iOS `Shared/Views/Chat/ChatView.swift:946-948`), about 75 characters of text a line, against about 32 on a phone.

Decided: a line is 32 characters on phones and 80 on desktop (D2); the numbers are tuned in use.

| Option | What people get |
|---|---|
| A. The Android and iOS apps count 32 characters a line on every device. | On a tablet, a log or a list is folded after 16 lines, as on a phone; a paragraph of prose after about 7 of its lines. |
| B. Tablets count 80 characters a line, as desktop. | On a tablet, prose is folded after about 17 of its lines; a log or a list after 16 lines, as in A. |

Recommendation: A.
