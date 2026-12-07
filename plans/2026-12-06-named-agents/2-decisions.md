# Named agents in session groups: decisions

The owner's decisions. An entry without a place was made in the SimpleX group of the Claude Code session.

## Scope

### D1. The UX first
- Decision: the UX of named agents is proposed to the owner before anything is designed further or built.
- Date: 2026-12-06

### D2. Its own work
- Decision: named agents and teammates are planned and completed as their own work, apart from other changes, because teammates need more design.
- Date: 2026-12-04, 2026-12-06

## Core

### D3. The core is unchanged
- Decision: named agents are built in the plugin, with no change of the core. The plugin marks an agent's messages with the agent's name in their text, and passes a message for an agent to it; the agent is not a member of the group.
- Date: 2026-12-03
- Shapes: R5

### D4. Not a separate core per session
- Decision: agents' profiles are not kept in a separate chat core per session. Profiles as users of Claude's core would require tracking which profiles each session owns.
- Date: 2026-11-22
- Shapes: the costs of option A

## Marks

### D5 (Q1). The plugin marks an agent's messages with its name
- Decision: an agent's messages are Claude's messages that the plugin, not Claude the model, marks with the agent's name, as `**@reviewer**: message text`. Agents as members with their own profiles are not built now; the work on them stops. They are later work, with the plugin as a chat relay for its groups, which waits for groups with several owners.
- Date: 2026-12-03
- Earlier decision, superseded on 2026-12-03: each teammate gets its own profile, and its tool steps show under that profile; made on 2026-11-14 in the session's earlier SimpleX group, items 1594 and 1596 (the current group's items start on 2026-11-16).
- Shapes: R6, the choice against option A

### D14 (Q3). Agents' messages in full, Claude's as summary lines
- Decision: an agent's message to Claude, and the result of each of its turns, are posted in full, as Claude's message starting **@reviewer:**, silent; a result that repeats the agent's last message is posted once. Claude's message to an agent, and one agent's message to another, are one small line with the summary, `→ @tester: SUMMARY`. An agent's stop is `⛔ @tester stopped: REASON`, an alert. A long report is a long message until "Read more".
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q3, saved at 17:15:40 UTC
- The line of one agent's message to another, and a teammate's message to all: D29.
- Shapes: R10, the choice of option D over C

### D29 (Q18). The sender in a line between agents, a message to all in full, the idle time in UTC
- Decision: one agent's message to another is one small line that names both, `@reviewer → @tester: SUMMARY`; Claude's message to an agent stays `→ @tester: SUMMARY` (D14). A teammate's message to all teammates is posted in full, as Claude's message starting **@reviewer:**. A teammate's progress message shows the idle time in UTC: `idle since 13:52 UTC`.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q18, saved between 09:37 and 09:41 UTC
- Shapes: R9, R10

## Addressing

### D6. People address an agent directly
- Decision: people in the session group address a named agent directly, teammates and named background agents alike; it is the purpose of the feature.
- Date: 2026-11-14, 2026-11-19
- Place: 2026-11-14, the session's earlier SimpleX group, item 1596; 2026-11-19, the session's SimpleX group, item 2024
- Shapes: R1

### D7. A reply goes to the agent of the replied message
- Decision: the plugin knows which agent each of its posts belongs to, and routes a reply by the replied message. For a name it does not recognise, the plugin may reply, so that a typo shows (D16).
- Date: 2026-12-03
- Shapes: R2

### D8. The plugin confirms each forward
- Decision: when the plugin passes a message to an agent, it replies "forwarded to @NAME", so that a mistyped name shows. To a held message, it replies as D19 states.
- Date: 2026-12-03
- Shapes: R3

### D9. A message to an agent reaches Claude too
- Decision: a message addressed to an agent reaches both the agent and Claude, and Claude is told that it need not pass the message on; the plugin's tool documentation explains this. How the message reaches the agent: D17; how Claude gets its copy: D20.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, the owner's note to Q4, saved at 17:21:42 UTC
- Earlier decision, superseded on 2026-12-06: a person's message reaches an agent through Claude, the lead, which passes it on with SendMessage; made on 2026-11-22 with option A of Q4 of the members-via review.
- Shapes: R4

### D15 (Q4). A reply or a leading @name addresses agents
- Decision: a reply to any message posted for an agent, or a message that starts with one or more `@names`, goes to those agents, and to Claude (D9); every other message goes to Claude only, as today, so "What did @reviewer find?" stays Claude's. A stopped teammate or a finished named agent is resumed with a message for it (D17). A message that starts with a mention of a member goes to Claude (D18); one with a leading name of no agent and no member is held (D16).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q4, saved at 17:21:42 UTC
- Superseded: the page stated for both options of Q4 that a message for an agent that ended goes to Claude with the agent's name; the owner's choice of option A of Q5 at 17:47:06 UTC replaces it (D17).
- Shapes: R2, R11

### D16. A leading name of no agent is held
- Decision: a message whose text, trimmed, starts with an `@name` of no agent and no member (D18) is held: Claude does not get it, and the plugin replies with a question, with the closest agent's name by fuzzy matching, or with the list of the session's named agents (D19, D24).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, the owner's note to Q4, saved at 17:21:42 UTC; first raised on 2026-12-03, with D7
- It replaces the plan's rule, stated on the page for both options of Q4, that a name of no agent goes to Claude without a forwarded reply, so that the typo shows. The note proposed commands in the plugin's reply, to forward the message to a corrected name or to send it to Claude; D19 replaces them: the plugin's reply has no commands.
- Shapes: R12

### D17 (Q5). The plugin delivers the message to the agent
- Decision: the plugin delivers a message addressed to an agent to the agent itself, through Claude Code's plugin API for sending to an agent (`$.session.send` of a hooks module), and the plugin decides whom it goes to; Claude only reads it (D9, D20). An idle teammate reads it within about half a second, a busy one at the end of its turn, and a stopped teammate or a finished named agent is resumed with it. The agent reads it as Claude's message, so the sender is named in its text. When Claude Code refuses to send the plugin's message, as after Esc in the terminal until a person's next input, Claude passes that message on; this refusal is accepted as an edge case. The API is early access and changes between releases.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37608, 17:47 UTC; the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q5, saved at 17:47:06 UTC
- It replaces the page text of Q4 that D15 records as superseded.
- A Claude Code that cannot send the plugin's messages, a refused copy and Claude's goal: D27. An earlier agent after a restart: D28.
- Shapes: R4, R9, R15

### D18 (Q6). A leading mention of a member reaches Claude
- Decision: a message that starts with a SimpleX mention of a member reaches Claude without the plugin's question, as "@Claude what next?" and "@alice can you check?". A mention, not a typed name, identifies a member: picking a member from the app's `@` menu makes a mention, which the message contains (`ChatItem.mentions`, keyed by the name in the text); agents are not members, so an agent's `@name` is plain text. A leading `@name` of no agent and no member is held (D16).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q6, with the owner's note, saved at 17:47:56 UTC
- Shapes: R11, R12

### D19 (Q7). The plugin only asks, and sends the held message on after an edit
- Decision: the plugin replies to a held message with a question only, with no commands: with one close match, "@reviwer is not an agent of this session. Did you mean @reviewer?"; with none, the list of the session's agents. When the person edits the held message to fix the name, the plugin sends it on to that agent, with no command; members below admin, whose `/` commands are refused, send it on the same way. An edit is simpler than a command. The wording of the question, and a reaction that confirms it: D24.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option B of Q7, with the owner's note, saved at 17:49:09 UTC
- With the note, the owner removed the commands of option B, to send the message to Claude or to forward it to a named agent, and with them the commands proposed in the note of D16.
- Shapes: R12, R13

### D20 (Q8). Claude's copy is added without a turn
- Decision: Claude's copy of a message that the plugin delivered to an agent is added to Claude's conversation without a turn, with Claude Code's plugin API `$.session.append`: Claude reads it at its next turn, with no extra turn and no extra alert. A test in part 3 checks that Claude Code starts no turn for an appended row.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option B of Q8, saved at 17:49:26 UTC
- Shapes: R4

### D21 (Q12). A member's or Claude's exact name counts as a mention
- Decision: a message that starts with a mention, or with the exact name of a member or of Claude, typed or picked from the app's `@` menu, goes to Claude: "@Claude what next?", typed without the menu, reaches Claude without a question. Several members can share a name, and only a mention identifies which; a message with a member's exact name goes to Claude all the same. A message that starts with an agent's name goes to that agent; one that starts with any other `@word` is held (D16).
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37654, 18:32 UTC; the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, its list of decided details, shown beside Q13 to Q15, which the owner answered from 23:07 to 23:09 UTC; the session's SimpleX group, item 38809, 23:09 UTC
- Letter case, a name of both an agent and a member, and Claude named beside agents: D30.
- Shapes: R11, R12

### D22 (Q13). The agent gets what Claude gets
- Decision: the agent's copy of a message has the sender's name, the quoted line of a reply, the text and the path of the message's file, so "@reviewer check this screenshot" reaches reviewer with the screenshot. A reaction to an agent's post goes only to Claude, as today: a 👍 on reviewer's report does not wake reviewer.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q13, saved at 23:07:26 UTC
- Shapes: R4

### D23 (Q14). One rule for messages, replies and edits
- Decision: the names at the start of a message decide where it goes (D15, D21). Without them, a reply to an agent's post goes to that agent, and every other message goes to Claude. An agent's posts are its marked messages, its progress message, Claude's `→ @NAME` line to it, its `⛔` stop alert and the plugin's `forwarded to @NAME` reply. "@tester fix the second issue", in reply to reviewer's report, goes to tester only. An edit is routed by its new text: editing "@reviewer" to "@tester" sends the new text to tester, so a wrong name is fixed by an edit.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q14, saved at 23:07:54 UTC
- Shapes: R2, R11, R13

### D24 (Q15). The plugin's question has no instruction, and a reaction confirms it
- Decision: the plugin's question about a held message is short and has no instruction: "@reviwer is not an agent of this session. Did you mean @reviewer?"; with several close agents, it names them, and with none close, every agent of the session. A 👍 or ✅ on the question confirms it: with one close agent, the plugin sends the held message to that agent, as after an edit (D19). A reaction confirms the one close agent that the question suggests; with several close agents or none, it cannot choose an agent, and only an edit sends the message on. A reply "yes" to the question goes to Claude (D23), which never got the held message.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option B of Q15, with the owner's note, saved at 23:09:24 UTC
- Whose reaction confirms, and where other reactions on the question go: D27.
- Shapes: R12, R13

### D25. "forwarded to @NAME" is silent, the question is normal
- Decision: the plugin's reply `forwarded to @NAME` is posted silent, and its question about a held message is posted with normal priority.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, its list of decided details, shown beside Q13 to Q15, which the owner answered from 23:07 to 23:09 UTC; the session's SimpleX group, item 38809, 23:09 UTC
- Shapes: R3, R12

### D26. A member named beside an agent: Claude gets a copy
- Decision: a message that starts with a member's and an agent's names, as "@alice @reviewer ...", goes to reviewer, and Claude gets a copy without a turn (D20), not a prompt. D30 applies it also when Claude is named beside agents.
- Date: 2026-12-06
- Place: as D25
- Shapes: R4, R11

### D27 (Q16). What Claude gets of messages for agents
- Decision: when Claude Code cannot send the plugin's messages to agents, as a Claude Code without the plugin's hooks module (an older version, or plugins' hooks turned off), Claude gets each message to pass it on, as when Claude Code refuses a send (D17). When Claude Code refuses to add Claude's copy, Claude gets the message as a prompt marked as already delivered, with a turn. A message to agents does not resume Claude's blocked or paused goal: the goal stays blocked or paused until someone writes to Claude (goal D19). Any member's 👍 or ✅ on the plugin's question sends the held message on when one agent is close (D24); no reaction on the question reaches Claude. So messages to agents work with every Claude Code version, a refused copy costs a turn, a message to an agent never restarts Claude's work on a goal, and anyone in the group can confirm.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q16, saved between 09:37 and 09:41 UTC
- Shapes: R4, R12, R13

### D30 (Q19). Names at the start of a message, as part 1 states
- Decision: the names at the start of a message are read as part 1 states them. A message that names Claude beside agents, as "@Claude @reviewer check the tests", goes to the agents, and Claude gets only the copy without a turn (D20, D26). Letter case is ignored in every name. A typed name of both an agent and a member addresses the agent; that member is reached by a mention from the app's `@` menu.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option C of Q19, with the owner's note, saved between 09:37 and 09:41 UTC
- It replaces, for these three details, the reading of D21 that options A and B of Q19 offered: a name exact in letter case, and a member's name before an agent's.
- Shapes: R4, R11

## Agents

### D10. Unnamed subagents unchanged
- Decision: unnamed subagents keep their small-print progress messages.
- Date: 2026-11-22
- Shapes: R7

### D11. Blocking one agent is not needed
- Decision: muting or blocking a single agent is not a requirement.
- Date: 2026-12-03

### D12. Every agent's stop is shown
- Decision: the group shows when any agent stops, a subagent included, in small print, so that the owner knows when an agent is stuck.
- Date: 2026-11-28
- Shapes: R8

### D13 (Q2). One progress message per agent
- Decision: each named agent has one progress message, as subagents have, `🤖 @reviewer · TASK`, moved to the end at each edit, silent. Between turns it shows "idle since HH:MM", without a clock and a stall warning, and stays in place; at its end, ✅ and its last result. A reply to it reaches the agent. With 20 working agents, the end of the group is their 20 progress messages.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q2, saved at 17:14:32 UTC
- The idle time is in UTC: D29.
- Shapes: R9, R14, the choice of option D over B

### D28 (Q17). The agents' names are kept in the group's data
- Decision: the plugin keeps the names of the session's named agents and teammates in the group's data, for the session's life, also across a restart of the plugin's service and a new Claude Code process of the session. "@reviewer" then goes to the earlier agent: Claude Code resumes it, or refuses, and then Claude passes the message on (D17). The group's data is written only when the set of known agents changes, as at the first post of an agent with a new name, not at every post of an agent; so the agent of a post is not stored per post.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option B of Q17, with the owner's note, saved between 09:37 and 09:41 UTC
- It replaces the statement of option B on the page that each post of an agent costs one more write of the group's data.
- Shapes: R2, R12, R15
