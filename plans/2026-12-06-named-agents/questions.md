# Named agents in session groups: open questions

The questions of parts 1 and 2 are answered: Q1 by D5, Q2 by D13, Q3 by D14, Q4 by D15, Q5 by D17, Q6 by D18, Q7 by D19, Q8 by D20, Q12 by D21, Q13 by D22, Q14 by D23 and Q15 by D24. The owner's note to Q4 is entered as D9 and D16, and the details shown as decided beside Q13 to Q15 as D25 and D26. Q9 is merged into Q15, and Q10 and Q11 into Q14. With them, the owner chose option D of [1-people.md](1-people.md#3-product-surface) and its addressing.

Part 3 and its review found the matters below, grouped in four questions; each option settles every item of its question. Q16, Q17 and Q18 keep their ids, with the matters added to them; Q19 is new. [3-spec.md](3-spec.md) follows parts 1 and 2 where they decide an item, and option A where they do not; its header names the option of each item. The work that a question touches waits for its answer (3-spec.md, section 8).

## Principles

### Q19. Names at the start of a message

- Open:
  1. "@Claude @reviewer check the tests": part 1 gives Claude only a copy, without a turn, as for "@alice @reviewer" (D26), so Claude does not answer.
  2. Letter case: part 1 ignores it in every name. Your words for D21 send an "exact" name of a member or of Claude to Claude.
  3. A name of both a member and an agent: part 1 sends it to the agent. Your words for D21: "it will then be just sent to claude if some member name matches".
- Around it: D15, a leading agent's name goes to the agent; D18 and D21, a leading mention, or a member's or Claude's name, goes to Claude; D26, "@alice @reviewer …" gives Claude a copy.
- A, recommended:
  1. reviewer gets it, and Claude gets it as a message and answers.
  2. Letter case is ignored in every name.
  3. The member's name wins: the message goes to Claude.
  - Users: naming Claude gets Claude's answer; "@claude what next?" reaches Claude; an agent that shares a member's name is reached by a reply to its post.
- B, your words read strictly: 1 and 3 as A; a member's or Claude's name counts only in its exact letter case, an agent's in any case.
  - Users: "@claude what next?" in lower case is held with the question "Did you mean …?", unless an agent is named claude.
- C, part 1 as it is: Claude gets only the copy; letter case is ignored; the agent's name wins.
  - Users: "@Claude" beside an agent gets no answer from Claude; "@alice" reaches the agent alice when a member is also Alice, and that member is reached by a mention from the `@` menu.

### Q16. What Claude gets of messages for agents

- Open:
  1. A Claude Code without the plugin's hooks module, the part of the plugin that runs inside Claude Code (an older version, or plugins' hooks turned off), can't send the plugin's messages to agents.
  2. Claude Code can refuse to add Claude's copy, as when another plugin denies it. Then Claude does not see a message that the agent got, as D9 requires.
  3. Claude's goal is blocked or paused. Goal D19 resumes it at any message of a person; a message to an agent gives Claude only a copy without a turn (D20), and a resumed goal sends its next reminder only after Claude's next answer.
  4. A 👍 or ✅ on the plugin's question "Did you mean @reviewer?" (D24): part 1 does not say whose reaction counts, or where other reactions on the question go; today a reaction on a message of Claude reaches Claude, which never got the held message. Your note: "thumbs up or check reaction should also be treated as a confirmation".
- Around it: D9, the agent and Claude get the message; D17, Claude passes on what Claude Code refuses; D20, Claude's copy without a turn; D24; goal D19.
- A, recommended:
  1. As when Claude Code refuses a send (D17): Claude gets the message to pass it on; the sender sees Claude's turn and its `→ @NAME` line.
  2. Claude gets the message as a prompt marked as already delivered: one turn of Claude.
  3. The goal stays blocked or paused until someone writes to Claude.
  4. Any member's 👍 or ✅ sends the message on when one agent is close; no reaction on the question reaches Claude.
  - Users: messages to agents work with every Claude Code version; a refused copy costs a turn; "@reviewer …" never restarts Claude's work on a goal; anyone in the group can confirm.
- B:
  1. The plugin replies `Messages to agents need a newer Claude Code.`, and Claude does not get the message.
  2. Claude does not get it; a dim line in the terminal says so.
  3. As A.
  4. Only the sender's 👍 or ✅ confirms; other reactions on the question reach Claude.
  - Users: no extra turns; the sender writes again without the agent's name; Claude can miss a message, and answers reactions about a message it never got.
- C: as A, and in 3 a message to an agent resumes the goal: Claude gets it as a prompt marked as already delivered.
  - Users: "@reviewer …" restarts Claude's work on the goal, one turn each time.

## Details

### Q17. Agents after a restart

- Open: the plugin keeps each agent's name for the session's life (R15), in its memory.
  1. A restart of the plugin's service, as after a plugin update, forgets the agents.
  2. A restart of Claude Code in the same session, as `claude --resume`, keeps the names; the new Claude Code may not know the earlier agents, so "@reviewer" goes to an agent that it may refuse.
- Around it: R15, R2, R9, D17.
- A, recommended: either restart forgets the earlier agents. "@reviewer" for such an agent is held with the question when the session has a later named agent, else goes to Claude; a reply to their earlier posts goes to Claude; their progress messages end with ⏹️.
  - Users: after a restart, an earlier agent is reached through Claude, as by asking Claude to start it again.
- B: the names and the agents of each post are kept for the session's life, in the group's data. "@reviewer" goes to the earlier agent; Claude Code resumes it from its transcript or refuses, and then Claude gets the message to pass it on.
  - Users: names and replies continue across restarts; a message can reach Claude for an agent that no longer exists; one more write of the group's data per post of an agent.

### Q18. Lines of agents' messages, and the idle time

- Open:
  1. One agent's message to another is `→ @tester: SUMMARY` (D14): the line does not say which agent wrote.
  2. A teammate's message to all teammates, which Claude also gets: part 3 posts it in full, as a message to Claude; D14 sets one summary line for a message between agents.
  3. "idle since 13:52", as drawn: part 3 uses the time zone of the computer that runs the plugin; the plugin's other times, as an approval's expiry, are in UTC and say so.
- Around it: D13, D14, R10.
- A, recommended: `@reviewer → @tester: SUMMARY` between agents, and `→ @tester: SUMMARY` for Claude's; a message to all in full, as **@reviewer:** TEXT; `idle since 13:52 UTC`.
  - Users: the sender is named; what Claude reads from agents is in the group in full; the time reads the same for every member.
- B: `→ @tester: SUMMARY` for both, as D14; a message to all as one small line, `→ all: SUMMARY`; `idle since 13:52`, in the computer's time zone, as drawn.
  - Users: shorter lines; the reader can't tell which agent wrote to tester; the time is off for a member in another time zone.
