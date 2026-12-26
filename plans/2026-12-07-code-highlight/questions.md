# Code highlighting and diffs of Claude's edits: open questions

All questions are answered, in [2-decisions.md](2-decisions.md):
- Q2: D2;
- Q5: D3, D4, D5;
- Q6: D16;
- Q7: D15;
- Q9: D18;
- Q10: D19;
- Q11: D17.

Questions asked again:
- Q1 as Q5;
- Q3 as Q6, with Q4 merged into it;
- Q8 as Q9.

The diffs plan's questions are decisions here:
- its Q1: D13;
- its Q2: D9;
- its Q3: D10;
- its Q4: D11.

Decided:
- code in messages is highlighted in all three apps (D1), in GitHub's colours (D2);
- only the colour of the code changes (R2);
- colouring only tagged blocks is rejected (D4);
- Claude is asked to tag its blocks (D5);
- without a tag, only strings and comments are coloured (D15);
- the same in a block tagged with another language; a `text` block is drawn in one colour (D17);
- highlighting is built as rules written here, in Haskell, in the core (D16);
- Claude's edits are shown as diffs in the same feature (D3, D7);
- a diff longer than a long message is posted in several messages (D18).
