# Code highlighting and diffs of Claude's edits: decisions

The owner's decisions.
D7 to D13 were made in the diffs plan (branch `ep/plugin-diffs`, `plans/2026-12-07-plugin-diffs/`),
its D1 to D7 in that order, and merged into this plan by D3.

## Scope

### D1. Code in messages is highlighted
- Decision: code in messages is highlighted in the iOS, Android and desktop apps.
  It is a step of the roadmap of the Claude plugin, which the owner set as the goal of this session.
- Dates: 2026-11-11, the request; 2026-12-06, the goal.
- Places:
  - the earlier SimpleX group of this session (the current group's items start on 2026-11-16), item 169;
  - the SimpleX group of this session, item 38729.
- Shapes: U1, U2, U3, R1, R2, R3, R6

### D3 (Q5). Highlighting and the diffs of Claude's edits are one feature
- Decision: code highlighting and the diffs of Claude's edits are one feature, planned in this one plan.
- Date: 2026-12-09
- Place: the decision page of this plan, the note on Q5.
- Shapes: U4, U5, R8 to R13, the order of work

### D7. Claude's code changes are shown as diffs
- Decision: the session's group shows each code change of Claude as a git diff while Claude works.
  It is the second half of the roadmap step on seeing what Claude is doing.
  The steps of that roadmap line are shipped (#8168).
- Dates:
  - 2026-11-11, the request;
  - 2026-11-12, the diffs moved to a pull request of their own;
  - 2026-12-06, the goal to work through the roadmap that lists the step.
- Places:
  - the earlier SimpleX group of this session, item 169;
  - the decision page of the steps plan, its Q3 answered A (`plans/2026-11-12-mcp-activity.md:112-116`);
  - the SimpleX group of this session, item 38729.
- Note: option A of that Q3 also proposed a look for the diffs.
  The owner's answer was about the timing, and the look was asked in Q2 of the diffs plan (D9).
- Shapes: U4, R8, R9, R10, R13

### D13. Claude's own edits only
- Decision: diffs are shown for the Edits and Writes of Claude's own steps, the main conversation.
  A subagent's edits stay named on its card, its one live message, without their diffs,
  as Claude Code's terminal shows them.
  NotebookEdit and commands that change files keep their line only.
- Date: 2026-12-07
- Place: the decision page of the diffs plan, Q1, answered at 18:59 UTC.
- Shapes: R8, the subagent row of the product surface, [1-10](images/1-10-diffs-whose.svg)

## Which code is coloured

### D4 (Q5). Colouring only tagged blocks is rejected
- Decision: colouring only the code blocks that have a language tag, with every untagged block in one colour,
  is rejected.
- Date: 2026-12-09
- Place: the decision page of this plan, the note on Q5.
- Shapes: D15

### D5 (Q5). Claude is asked to tag its code blocks
- Decision: the plugin asking Claude to write a language tag on every code block, as option B of Q5 proposed, is tried.
- Date: 2026-12-09
- Place: the decision page of this plan, the note on Q5.
- Shapes: R7

### D15 (Q7). Without a tag, strings and comments only
- Decision: in a code block without a tag and in inline code, only strings and comments are coloured,
  by rules that most languages share.
- Date: 2026-12-12
- Place: the decision page of this plan, Q7 answered A at 12:58 UTC.
- Shapes: R5

### D17 (Q11). Blocks in other languages: strings and comments only
- Decision: a code block tagged with a language other than the 8 of D16 is coloured as a block without a tag:
  only its strings and comments, by the rules of R5.
  A block tagged `text` is drawn in one colour, as Claude tags output with it (R7).
- Date: 2026-12-21
- Place: the cc open questions page, Q11 answered A at 21:20 UTC.
- Shapes:
  - R5;
  - the product surface;
  - the core types;
  - part 3, sections 2.1 and 7.

## Look

### D2 (Q2). GitHub's colours
- Decision: code is coloured in GitHub's colours, one set for light themes and one for dark themes:
  - its code colours for the five classes of code of R1;
  - its green and red for added and removed diff lines.

  Option A of the colour question, mockups [1-03](images/1-03-colours-light.svg), [1-04](images/1-04-colours-dark.svg)
  and [1-07](images/1-07-ios.svg).
- Date: 2026-12-07
- Place: the decision page of this plan.
- Background:
  - A contrast ratio is the relative luminance of the lighter of two colours, text and background,
    divided by that of the darker one, each plus 0.05; it is 1:1 for two equal colours and 21:1 for black on white.
  - The accessibility guidelines (WCAG, level AA) require at least 4.5:1 for normal text and 3:1 for large text.
  - In GitHub's colours, the lowest ratio on the default card colours is 3.4:1, for removed diff lines on dark cards.
  - Comments are 3.7:1 to 4.7:1, dimmer by design.
- Shapes: R1, R4

### D9. The diff is in the step's own message
- Decision: when an Edit or a Write ends, its line is completed with its duration and the diff is added below it,
  in the same message: one message per edit.
  The step's line contains the file's path, so git's header lines of the file are left out.
- Date: 2026-12-07
- Place: the decision page of the diffs plan, Q2, answered between 18:47 and 18:49 UTC.
- Shapes: R8, R9

### D10. A long diff is posted whole, as a long message
- Decision: a diff is posted whole in the step's message, also when it is longer than a message is today.
  Such a diff is sent as a long message of the long messages plan, of up to 16,000 characters (simplex-chat#8555).
- Date: 2026-12-07
- Place: the decision page of the diffs plan, Q3, answered between 18:47 and 18:49 UTC, with a note.
- Shapes: R11, D18, the order of work

### D11. A new file is shown as all its lines added
- Decision: the diff of a new file is all its lines, as added, under the hunk header `@@ -0,0 +1,N @@`,
  as git shows a new file once it is added; a long one is posted as D10 and D18 state.
- Date: 2026-12-07
- Place: the decision page of the diffs plan, Q4, answered between 18:47 and 18:49 UTC.
- Shapes: R11

### D18 (Q9). A diff longer than a long message is posted in several messages
- Decision: a diff longer than a long message is posted whole, in several messages, in order.
  The chat holds the whole diff, and such a step has several posts.
- Date: 2026-12-23
- Place: the SimpleX group of this session, Q9 answered C.
- Shapes: R11, the product surface, [1-11](images/1-11-diffs-long.svg), part 3, section 6.6

## Alerts

### D8. Tool uses are silent
- Decision: the posts of Claude's tool uses are silent, and the end of a turn is important.
- Date: 2026-12-04
- Place: the SimpleX group of this session, item 33135; built in #8458.
- Shapes: U5, R12

## How it is built

### D16 (Q6). Rules written here, in Haskell, in the core
- Decision: highlighting is built as rules written here, in Haskell, in the core, for the 8 languages in real use.
  It is option A of Q6.
- Date: 2026-12-16
- Place: the SimpleX group of this session, at about 12:40 UTC, an answer to the recommendation.
- Shapes: R1, R5, the system design, part 3

## Order of work

### D6 (Q6). How highlighting is built is chosen after the move to GHC 9.14
- Decision: the choice of how highlighting is built waits until the move of the core to GHC 9.14 is merged.
- Date: 2026-12-09
- Place: the decision page of this plan, the note on Q6.
- Shapes: Q6, the order of work

### D12. The diffs are built after long messages
- Decision: the diffs are not coded until long messages are merged and the plugin sends long messages,
  because D10 and D11 depend on them.
  The plugin's sending of long messages is a step of its own, independent of this plan and without urgency.
- Date: 2026-12-07
- Places: the decision page of the diffs plan, the note to its Q4; the SimpleX group of this session, item 42714.
- Shapes: the order of work

### D19 (Q10). The plugin's steps are checked against master now
- Decision: the plan's account of the plugin's steps, and D13 with it, are checked against master now,
  before long messages are merged.
- Date: 2026-12-23
- Place: the SimpleX group of this session, Q10 answered B.
- Shapes: D13, part 3, section 6.6, [1-13](images/1-13-subagent-card.svg)
