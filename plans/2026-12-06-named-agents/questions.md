# Named agents in session groups: open questions

The questions of parts 1 and 2 are answered: Q1 by D5, Q2 by D13, Q3 by D14, Q4 by D15, Q5 by D17, Q6 by D18, Q7 by D19, Q8 by D20, Q12 by D21, Q13 by D22, Q14 by D23 and Q15 by D24. The owner's note to Q4 is entered as D9 and D16, and the details shown as decided beside Q13 to Q15 as D25 and D26. Q9 is merged into Q15, and Q10 and Q11 into Q14. With them, the owner chose option D of [1-people.md](1-people.md#3-product-surface) and its addressing.

Part 3 found the gaps below. [3-spec.md](3-spec.md) is written with option A of each until the answers.

## Principles

### Q16. A Claude Code that can't deliver the plugin's messages to agents

- Open: the plugin delivers a message to an agent through its hooks module (D17). A Claude Code version without hooks modules, or a session started with plugins' hooks off, runs no such module. Part 1 names only Claude Code's refusal after Esc, when Claude passes the message on (D17).
- Around it: D9, a message to an agent reaches the agent and Claude; D17, the plugin sends it, and Claude passes on what Claude Code refuses; D20, Claude's copy without a turn.
- A, recommended: as a refusal. Claude gets the message as a prompt to pass it on, and the sender sees Claude's turn and its `→ @NAME` line, as after Esc. Users: addressing works with every Claude Code version; each such message costs a turn of Claude.
- B: the plugin replies `Messages to agents need a newer Claude Code.`, and Claude does not get the message. Users: no turn of Claude; the person writes the message again without the agent's name.

## Details

### Q17. Named agents after a restart of the service

- Open: R15 keeps each agent's name for the session's life. The service keeps the agents in memory, as the subagents of master. A restart of the service during a Claude Code session, as after a plugin update, ends their progress messages with ⏹️ and forgets them.
- Around it: R15, R2, R9; D17.
- A, recommended: as master. After a restart, the agents started before it are unknown: a message to such a name is held when the session has a later named agent, else it reaches Claude; a reply to their earlier posts reaches Claude; their later messages and steps are not shown. Users: after a plugin update, an earlier agent is reached through Claude until Claude Code restarts.
- B: the agents and the agents of each post are kept in the session group's custom data, written at each agent's start and each post of an agent. Users: names, replies and progress messages continue across the restart; one more write of the group's data per post of an agent.

### Q18. The line of one agent's message to another

- Open: D14 sets one line for Claude's message to an agent and for one agent's message to another: `→ @tester: SUMMARY`. For a message between agents, that line does not name the sender.
- Around it: D14, R10; R2, a reply to the line reaches tester.
- A, as decided: `→ @tester: SUMMARY` for both. Users: with several agents at work, the reader can't see which agent wrote to tester.
- B, recommended: `@reviewer → @tester: SUMMARY` for a message between agents, and `→ @tester: SUMMARY` for Claude's. Users: the sender is named, one more word; a reply still reaches tester.
