# Code highlighting and diffs of Claude's edits: open questions

Paths as in [1-people.md](1-people.md).
Each question starts with what master does today; the recommended option is first.

Answered, in [2-decisions.md](2-decisions.md):
- Q2: D2;
- Q5: D3, D4, D5;
- Q6: D16;
- Q7: D15;
- Q8: D14.

Q1 was asked again as Q5, Q3 as Q6, and Q4 was merged into Q3. The diffs plan's questions are decisions here:
- its Q1: D13;
- its Q2: D9;
- its Q3: D10;
- its Q4: D11.

Open:
- Q11, now;
- Q9 and Q10, for when the diffs resume, after long messages are merged (D12).

Decided:
- code in messages is highlighted in all three apps (D1), in GitHub's colours (D2);
- only the colour of the code changes (R2);
- colouring only tagged blocks is rejected (D4);
- Claude is asked to tag its blocks (D5);
- without a tag, only strings and comments are coloured (D15);
- highlighting is built as rules written here, in Haskell, in the core (D16);
- Claude's edits are shown as diffs in the same feature (D3, D7).

## Q11. A block tagged with a language without rules

Today: every code block is drawn in one colour.

The plan: a block tagged with a language without rules, such as `python`, `rust` or `sql`, is drawn as today
(R5, its last sentence; part 3, section 2.1). No decision states it:
- D4 rejects one colour for every untagged block;
- D15 gives blocks without a tag and inline code their strings and comments;
- D16 gives the 8 languages in real use their rules.

So the same code is coloured without a tag and drawn in one colour with such a tag.
14 of the 207 tagged blocks in Claude's answers have such tags ([1-05](images/1-05-languages.svg)).
Claude tags every block (R7), so its code in these languages gets no colours.

Options:
- A (recommended). Strings and comments in colour, by the rules of R5, as in a block without a tag;
  `text` stays in one colour, as Claude tags output with it (R7).
- B. One colour, as R5 states now.

## Q9. Diffs longer than a long message

For when the diffs resume.

Today: R11, D10 and D14 were planned for a long message of about 120 KB.
Long messages (simplex-chat#8555) hold 16,000 characters in up to 4 blocks; the owner noted that this is much less.
R11, D10 and D14 are planned again against that limit.

Real use ([1-09](images/1-09-diffs-real-use.svg)), Claude's own edits from 2026-10-12 to 2026-12-07:
- 379 of 16,122 (2.4%) are longer than one message, about 14,000 characters;
- 4 are longer than 120,000 characters.

So about 2.4% of the edits would be longer than a long message; the count at 16,000 characters is made then.

The decisions around it:
- D10: a diff is posted whole, as one long message;
- D11: a new file is shown as all its lines added;
- D14: a diff longer than a long message is cut, with the last line `… N more lines`.

Options, to be confirmed with that count:
- A (recommended). Cut at 16,000 characters, as D14 states: one message per edit; about 2.4% of the edits shown in part.
- B. The whole diff as a file in the step's message when it is longer: complete, opened with one tap.
- C. Several messages for one edit: complete in the chat; more posts for one step.

## Q10. The steps of the plugin changed on master

For when the diffs resume.

Today: part 1, "Diffs today", was written on 32095e85f.
12 pull requests changed the plugin's hook, hub and agents since; simplex-chat#8561 among them:
- a subagent's card names its open step as `last: ✏️ Edit PATH`, not `now: ✏️ Edit PATH`
  (plugin `src/agents.ts:330`);
- the references marked "Lines of 32095e85f" in part 1 no longer point to that code.

The decisions around it:
- D13: a subagent's edits stay named in its one progress message, without their diffs;
- R8: a subagent's edits are shown as today, without diffs.

D13's wording and the mockup [1-10](images/1-10-diffs-whose.svg) show the old text.

Options:
- A (recommended). When the diffs resume: check "Diffs today" against master again,
  and show the owner how a subagent's edits appear on its card then, for D13.
- B. Check it now, before long messages are merged.
