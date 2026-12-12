# Named agents in session groups: decisions

The owner's decisions. An entry without a place was made in the SimpleX group of the Claude Code session.

## Scope

### D1. The UX first
- Decision: the UX of named agents is proposed to the owner before anything is designed further or built.
- Date: 2026-12-06

### D2. Its own work
- Decision: named agents and teammates are planned and completed as their own work, apart from other changes.
- Reason: teammates need more design.
- Date: 2026-12-04, 2026-12-06

## Core

### D3. The core is unchanged
- Decision:
  - Named agents are built in the plugin, with no change of the core.
  - The plugin marks an agent's messages with the agent's name in their text.
  - Claude passes a member's message to an agent (D35).
  - The agent is not a member of the group.
- Date: 2026-12-03
- Shapes: R5

### D4. Not a separate core per session
- Decision:
  - Agents' profiles are not kept in a separate chat core per session.
  - Profiles as users of Claude's core would require tracking which profiles each session owns.
- Date: 2026-11-22
- Shapes: the costs of option A

## Marks

### D5 (Q1). The plugin marks an agent's messages with its name
- Decision:
  - An agent's messages are Claude's messages, marked with the agent's name, as `**@reviewer**: message text`.
  - The plugin marks them, not Claude the model.
  - Agents as members with their own profiles are not built now; the work on them stops.
  - They are later work, with the plugin as a chat relay for its groups, which waits for groups with several owners.
- Date: 2026-12-03
- Earlier decision, superseded on 2026-12-03:
  - Each teammate gets its own profile, and its tool steps show under that profile.
  - Made on 2026-11-14 in the session's earlier SimpleX group, items 1594 and 1596.
  - The current group's items start on 2026-11-16.
- Shapes: R6, the choice against option A

### D14 (Q3). Agents' messages in full, Claude's as summary lines
- Decision:
  - These are posted in full, as Claude's message starting **@reviewer:**, silent:
    - an agent's message to Claude
    - the result of each of its turns
  - A result that repeats the agent's last message is posted once.
  - Each of these is one small line with the summary, `→ @tester: SUMMARY`:
    - Claude's message to an agent
    - one agent's message to another
  - A long report is a long message until "Read more".
- Date: 2026-12-06
- Place:
  - the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents
  - option A of Q3, saved at 17:15:40 UTC
- The line of one agent's message to another, and a teammate's message to all: D29.
- An agent's stop: D33, which replaces the alert `⛔ @tester stopped: REASON` of this decision.
- Shapes: R10, the choice of option D over C

### D29 (Q18). The sender in a line between agents, a message to all in full, the idle time in UTC
- Decision:
  - One agent's message to another is one small line that names both, `@reviewer → @tester: SUMMARY`.
  - Claude's message to an agent stays `→ @tester: SUMMARY` (D14).
  - A teammate's message to all teammates is posted in full, as Claude's message starting **@reviewer:**.
  - A teammate's progress message shows the idle time in UTC: `idle since 13:52 UTC`.
- Date: 2026-12-07
- Place:
  - the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents
  - option A of Q18, saved between 09:37 and 09:41 UTC
- Shapes: R9, R10

## Addressing

### D6. People address an agent directly
- Decision:
  - People in the session group address a named agent directly, teammates and named background agents alike.
  - It is the purpose of the feature.
  - Claude passes the message on (D35).
- Date: 2026-11-14, 2026-11-19
- Place:
  - 2026-11-14: the session's earlier SimpleX group, item 1596
  - 2026-11-19: the session's SimpleX group, item 2024
- Shapes: R1

### D35. Claude passes members' messages to agents
- Decision:
  - The plugin sends no message to agents and does not route members' messages.
  - It shows what the agents do and say.
  - A member writes to agents by starting a message with their `@names` or by replying to an agent's post.
  - The message reaches Claude, as every message does, and Claude sends it to those agents.
  - The group shows Claude's step line `→ @NAME: SUMMARY`.
  - When a name looks misspelt, Claude asks.
  - Claude's channel instructions have these two lines, approved as product text:

  ```
  A message that starts with your agents' `@names`, or replies to an agent's post, is for those agents: send it to them.
  If a name looks misspelt, ask.
  ```
- Date: 2026-12-08
- Place: the session's SimpleX group, the owner's answer to:
  - Q24
  - the team lead's proposal to drop the plugin's delivery
- It replaces:
  - D7
  - D8
  - D9
  - D15
  - D17
  - D18
  - D20 to D23
  - D25 to D27
  - D30
  - D31
  - the routing parts of D32
- Their texts are in the history of this file.
- It answers Q24.
- The earlier decision of 2026-11-22, option A of Q4 of the members-via review, had the same delivery through Claude.
- Shapes: R1, R2, R4

## Agents

### D10. Unnamed subagents unchanged
- Decision: unnamed subagents keep their small-print progress messages.
- Date: 2026-11-22
- Shapes: R7

### D11. Blocking one agent is not needed
- Decision: muting or blocking a single agent is not a requirement.
- Date: 2026-12-03

### D12. Every agent's stop is shown
- Decision: the group shows when any agent stops, a subagent included, in small print.
- Purpose: the owner knows when an agent is stuck.
- Date: 2026-11-28
- The lines of a stop: D33.
- Shapes: R8

### D13 (Q2). One progress message per agent
- Decision:
  - Each named agent has one progress message, as subagents have, `🤖 @reviewer · TASK`.
  - It is silent and is moved to the end at each edit.
  - Between turns, it shows "idle since HH:MM", without a clock and a stall warning, and stays in place.
  - At its end, ✅ and its last result.
  - A reply to it reaches the agent through Claude (D35).
  - With 20 working agents, the end of the group is their 20 progress messages.
- Date: 2026-12-06
- Place:
  - the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents
  - option A of Q2, saved at 17:14:32 UTC
- The idle time is in UTC: D29.
- Shapes: R9, R14, the choice of option D over B

### D32 (Q22). Agents are known from their events, and nothing is stored
- Decision:
  - The plugin stores no names of agents in the group's data.
  - It knows the session's named agents and teammates from their hook events, in memory.
  - After a restart of the plugin's service, an agent's progress message is posted again:
    - at the agent's next event
    - from its record
- Date: 2026-12-07
- Place:
  - the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents
  - option A of Q22
- It replaces D28 (Q17), which kept the names in the group's data.
- Its routing of replies after a restart is replaced by D35.
- Shapes: R15

### D33 (Q23). Rare stops and old progress messages as today
- Decision:
  - The plugin keeps today's behaviour for rare stops and for progress messages older than a day.
  - A teammate that ends at an API error shows it in its own progress message, in small print.
  - A stop at a usage limit keeps today's alert.
  - A progress message ends after 23 hours, and the agent's next event posts a new one.
- Date: 2026-12-07
- Place:
  - the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents
  - option A of Q23
- It replaces:
  - the alert `⛔ @NAME stopped: REASON` of D14
  - two additions of the earlier part 3:
    - the alert of a teammate's API error
    - the new post of a progress message that the core no longer edits
- Shapes: R8, R9, R10

### D34. The board names the working background agents
- Decision:
  - The session's message on the board of "Claude Control" lists the session's working background agents by name.
  - Teammates are included.
  - Example: `🤖 topics-plan · a2a-plan`.
- Date: 2026-12-07
- Place: the session's SimpleX group:
  - the owner's request, item 42268, 17:10 UTC
  - the owner's agreement to the form proposed in item 42279
- Shapes: R14
