# Named agents in session groups

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Status: for the owner's review as committed. The decisions in part 2 are approved: option D (D13, D14), its addressing (D9, D15, D18, D21, D23, D25, D26, D30), a misspelt name sent to Claude (D31), Claude's copy of a message to an agent (D20), what the agent gets (D22), a stopped teammate or a finished named agent resumed with a message (D17), what Claude gets when Claude Code cannot send or add a copy (D27), agents known from their events (D32), the lines between agents and the idle time (D29), stops and old progress messages as today (D33), and the working agents named on the board (D34). This version follows the simpler design of the plan's page: the plugin's hooks module takes the plugin's message for agents as Claude Code receives it.

A named agent is an agent that Claude starts with a name: a teammate of an agent team, or a named background agent. Claude Code records both with a `name`; a teammate's record also has `taskKind` `in_process_teammate`, its team and its color. Unnamed subagents keep their progress messages (D10).

## 1. Problem

The owner runs a session with a team of named agents, about 20 at a time, and in the session group sees almost nothing of them: not who works, not what each one says, not what Claude asks of them. A reply or an `@name` is delivered to Claude, never to the agent.

![Today](images/1-01-today.svg)

| Event | What the group shows | Code |
|---|---|---|
| A teammate starts | nothing | [hook.ts:657](../../packages/simplex-chat-mcp/src/hook.ts#L657) |
| A teammate runs a tool | nothing | [agents.ts:98-100](../../packages/simplex-chat-mcp/src/agents.ts#L98-L100) |
| A teammate sends Claude a message | Claude's small silent line `✉️ Message from NAME: SUMMARY`; the text itself stays in the terminal | [hook.ts:602-612](../../packages/simplex-chat-mcp/src/hook.ts#L602-L612), [hub.ts:767](../../packages/simplex-chat-mcp/src/hub.ts#L767) |
| A teammate ends a turn with its result | nothing | [hook.ts:606](../../packages/simplex-chat-mcp/src/hook.ts#L606), [hook.ts:615-621](../../packages/simplex-chat-mcp/src/hook.ts#L615-L621) |
| A teammate stops at an error or a limit | Claude's important line `⛔ Teammate "NAME" stopped: REASON` | [hook.ts:624-633](../../packages/simplex-chat-mcp/src/hook.ts#L624-L633), [hub.ts:767](../../packages/simplex-chat-mcp/src/hub.ts#L767) |
| Claude sends a teammate a message | Claude's step line `🔧 SendMessage`, without the name or the text | [hook.ts:50](../../packages/simplex-chat-mcp/src/hook.ts#L50), [hook.ts:728-732](../../packages/simplex-chat-mcp/src/hook.ts#L728-L732) |
| A named background agent works | a progress message `🤖 TYPE · DESCRIPTION`, with its type, such as `fork`, in place of its name | [hook.ts:658-659](../../packages/simplex-chat-mcp/src/hook.ts#L658-L659), [agents.ts:174](../../packages/simplex-chat-mcp/src/agents.ts#L174) |
| A person replies to a line about an agent, or writes `@NAME` | a prompt to Claude, as any message | [hub.ts:595-604](../../packages/simplex-chat-mcp/src/hub.ts#L595-L604), [hub.ts:1095](../../packages/simplex-chat-mcp/src/hub.ts#L1095) |

The line of a teammate's message is posted at the UserPromptSubmit hook of Claude's copy of it; #8209 records that Claude Code 2.1.325 ran no such hook for a teammate's message, so in some versions even this line is missing.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | The owner, while a team of named agents works | Sees in the session group which agents work, what each does now, and which one is stalled or idle, as in the terminal |
| U2 | The owner, when an agent reports to Claude or ends a turn | Reads what it said and sees which agent said it |
| U3 | The owner, when Claude gives an agent a task or a message | Sees which agent Claude asked, and about what |
| U4 | The owner, reading an agent's message | Replies to it, and the reply is delivered to that agent |
| U5 | The owner, with an instruction for one agent | Writes `@name` and the message, and it is delivered to that agent |
| U6 | The owner, after addressing an agent | Sees that the message was forwarded to it; a message with a mistyped name reaches Claude, which asks which agent was meant or passes it on |
| U7 | The owner, when an agent stops at an error or a usage limit | Sees that it stopped, and which agent |
| U8 | The owner, when an agent ends | Sees that it ended, and its last result |
| U9 | A member who opens the group later | Reads each agent's messages, attributed to it |
| U10 | A member of "Claude Control" | Sees which named agents and teammates of each session work, by name, and how many other agents work |
| U11 | The owner, with an instruction for a teammate that stopped or a named agent that finished | Writes `@name` and the message, and the agent is resumed with it |

## 3. Product surface

Four options. The mockup of each option shows the same minutes of one session: alice starts reviewer, reviewer reports two issues, alice replies to that report, and reviewer answers. D5 chose Claude's marked messages over A; D13 (Q2) and D14 (Q3) chose D over B and C; D29 set its lines between agents; D33 kept today's stop lines; D9, D15, D17, D18, D20 to D23, D25 to D27 and D30 to D32 set the addressing.

In every option the core is unchanged (D3), and a message addressed to an agent reaches the agent and Claude, which is told that it need not pass the message on (D9). The plugin sends the message to the agent itself (D17) and replies `forwarded to @NAME`, silent (D8, D25); Claude's copy is added to Claude's conversation without a turn, so Claude reads it at its next turn, with no turn or alert of its own (D20).

### Option A, not chosen. Members: each named agent has its own profile

Not chosen by D5: members with their own profiles are later work, through the plugin as a chat relay for its groups.

![Option A](images/1-02-option-a-members.svg)

The agent's profile joins the session group as a member. Its tool steps, messages and results are its own posts; the app's `@` menu lists it, as any member ([GroupMentions.swift:163-169](../../apps/ios/Shared/Views/Chat/Group/GroupMentions.swift#L163-L169)).

What it takes without a core change, with the profiles as users of Claude's core (D4 rules out a separate core per session):

| Step | Command | Acts as |
|---|---|---|
| Create the agent's profile | `CreateActiveUser`; it becomes the active user, and its display name must differ from every other user's of the core ([Commands.hs:476-499](../../src/Simplex/Chat/Library/Commands.hs#L476-L499)) | the new user |
| Connect it with Claude | `APIAddContact`, `APIConnectPlan`, `APIConnect` take the user ([Commands.hs:2199](../../src/Simplex/Chat/Library/Commands.hs#L2199), [2260](../../src/Simplex/Chat/Library/Commands.hs#L2260), [2486](../../src/Simplex/Chat/Library/Commands.hs#L2486)) | the named user |
| Add it to the group | `APIAddMember` ([Commands.hs:2914](../../src/Simplex/Chat/Library/Commands.hs#L2914)) | the active user, Claude |
| Join | `APIJoinGroup` ([Commands.hs:2978](../../src/Simplex/Chat/Library/Commands.hs#L2978)); then the group connects it with each member | the active user, the agent |
| Post and edit | `APISendMessages`, `APIUpdateChatItem` ([Commands.hs:775](../../src/Simplex/Chat/Library/Commands.hs#L775), [824](../../src/Simplex/Chat/Library/Commands.hs#L824)) | the active user, the agent |
| Leave | `APILeaveGroup`, or Claude's `APIRemoveMembers` ([Commands.hs:3345](../../src/Simplex/Chat/Library/Commands.hs#L3345), [3230](../../src/Simplex/Chat/Library/Commands.hs#L3230)) | the active user |
| Delete the profile | `APIDeleteUser`, refused for the active user while other users exist ([Commands.hs:610-614](../../src/Simplex/Chat/Library/Commands.hs#L610-L614), [4582-4586](../../src/Simplex/Chat/Library/Commands.hs#L4582-L4586)) | another active user |
| Switch | `/_user ID` ([Commands.hs:531-538](../../src/Simplex/Chat/Library/Commands.hs#L531-L538)) | |

Costs:
- Every command of Claude and of each agent is run in one queue, with a switch of the active user before it; the service sorts each event by its user and tracks which profiles each session owns (D4).
- Each agent is connected with Claude and with every other member; every message of the group is also sent to each agent.
- With more than 20 current members, delivery receipts are off in the group ([Subscriber.hs:1155-1162](../../src/Simplex/Chat/Library/Subscriber.hs#L1155-L1162)); 20 agents with Claude, User and the people exceed that number.
- Its posts are held until it has joined; each agent adds one member and its join and leave events to the group.
- Built once on `ep/mcp-teammate-steps` and #8209, with a separate core per session.

### Option B, not chosen. Marked lines: everything under Claude, marked `@name`

Not chosen by D13: an agent's work is one progress message, not a line per tool call.

![Option B](images/1-03-option-b-marked-lines.svg)

Claude's profile posts everything; the plugin starts each post about an agent with its name. A message of an agent is Claude's message starting **@reviewer:**; each tool call of each agent is a small line `@reviewer · STEP`.

Costs: with 20 agents, their tool calls are most lines of the group. `@reviewer` typed by a person is plain text, since the app formats only mentions of members ([MsgContentView.swift:725-742](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L725-L742)).

### Option C, not chosen. Progress only: one message per agent, as subagents

Not chosen by D14: what an agent says is posted in full.

![Option C](images/1-04-option-c-progress.svg)

Each agent has one progress message, as subagents have ([agents.ts:173-185](../../packages/simplex-chat-mcp/src/agents.ts#L173-L185)), with `@name` in place of the type and a last line with the summary of its last message. It is moved to the end at each edit, silent, as for subagents.

Costs: the text of what agents say stays in the terminal. With 20 agents at work, the end of the group is 20 such messages that change places.

### Option D, chosen. Marked messages and one progress message per agent

Chosen by D13 and D14.

![Option D](images/1-05-option-d-recommended.svg)

- What an agent says to Claude, a teammate's message to all teammates, and the result of each of its turns: in full, as Claude's message starting **@reviewer:**, silent; a result that repeats the agent's last message is posted once.
- Claude's message to an agent: one small line with the message's summary, `→ @tester: SUMMARY`; one agent's message to another names both, `@reviewer → @tester: SUMMARY` (D29). A message that the plugin itself sends to an agent gets no such line; the plugin's `forwarded to @NAME` reply stands for it.
- Its work: one progress message per agent, as subagents, with `@name` in place of the type, moved to the end at each edit, silent. Between a teammate's turns, it shows `idle since HH:MM UTC` (D29), without a clock and a stall warning, and stays in place; a named background agent ends with its turn. At its end, `✅` and its last result. A stopped teammate or a finished named agent, resumed with a message, shows working again. A reply to it reaches the agent. A progress message ends after 23 hours, as a subagent's today, and the agent's next event posts a new one (D33).
- Its stop: today's lines (D33). A stop at a usage limit is today's alert, as `⛔ Agent "Review the diff" stopped: REASON` or `⛔ Teammate "tester" stopped: REASON`; a teammate that ends at an API error shows it in its progress message, in small print.

Costs: with 20 agents at work, the end of the group is their progress messages, as in C. A long report is a long message; "Read more" is on the roadmap ([ROADMAP.md:10](../../packages/simplex-chat-mcp/ROADMAP.md#L10)). Claude Code's plugin API for sending to an agent is early access and changes between releases (D17).

### Addressing

![Addressing](images/1-06-addressing.svg)

A message whose leading `@names` include an agent's is addressed to the agents named, also when a member's or Claude's name or a mention is among them, as "@alice @reviewer ..." (D15, D26, D30). Without leading names, a reply to an agent's post is addressed to that agent; its posts are its marked messages, its progress message, Claude's `→ @NAME` line to it, another agent's `@SENDER → @NAME` line to it and the plugin's `forwarded to @NAME` reply (D23, D29). A stop alert keeps today's form, and a reply to it reaches Claude, as today (D33). An edit is routed by its new text: "@reviewer" edited to "@tester" sends the new text to tester, and reviewer keeps the earlier one (D23). Every other message reaches Claude only, as today, so "What did @reviewer find?" stays Claude's.

The plugin hands the message for the addressed agents to Claude Code and replies `forwarded to @NAME`, silent (D8, D25). The plugin's hooks module in Claude Code sends it to each agent (D17); a stopped teammate or a finished named agent is resumed with it. The agent gets the sender's name, the quoted line of a reply, the text and the path of the message's file; the sender is named in the text, since the agent reads it as Claude's. A reaction to an agent's post goes to Claude only, as today (D17, D22). Claude's copy is added to its conversation without a turn, also for "@alice @reviewer ...": Claude reads it at its next turn and is told that it need not pass it on (D9, D20, D26). When Claude Code refuses to send the plugin's message to an agent, as after Esc in the terminal until a person's next input, Claude gets the message once, as a prompt to pass it on to that agent, in place of the copy, and the sender sees Claude's turn and its `→ @NAME` line after `forwarded to` (D17). A Claude Code without the plugin's hooks module, as an older version, gives Claude each message to pass on the same way. When Claude Code refuses to add Claude's copy, Claude gets the message as a prompt marked as already delivered, with a turn. A message to agents does not resume Claude's blocked or paused goal, also when Claude gets it as a prompt (D27).

The plugin knows the session's named agents and teammates from their hook events, in memory, and stores nothing (D32). A message goes to an agent by its name, so Claude Code finds the agent also after `claude --resume`, and resumes it or refuses, and then Claude passes the message on (D17). A reply to an agent's post reaches the agent that the post names, also after a restart of the plugin's service, as after a plugin update. After such a restart, an agent's progress message is posted again at its next event, and `@NAME` for an agent with no event since the restart reaches Claude, which passes it on.

A message that starts with a mention, or with the exact name of a member or of Claude, typed or picked from the `@` menu, reaches Claude, as "@Claude what next?" (D18, D21). In the mobile and desktop apps, a mention is made by picking a member from the `@` menu, and an `@name` typed without the menu is plain text ([GroupMentions.swift:195-225](../../apps/ios/Shared/Views/Chat/Group/GroupMentions.swift#L195-L225), [types.ts:1911](../../packages/simplex-chat-client/types/typescript/src/types.ts#L1911)); the terminal client makes a mention of a typed member's name ([Commands.hs:2686-2711](../../src/Simplex/Chat/Library/Commands.hs#L2686-L2711), [Internal.hs:359-366](../../src/Simplex/Chat/Library/Internal.hs#L359-L366)). An agent's name is always plain text, since agents are not members. A mention counts also when the core no longer finds its member. Letter case in names is ignored, and a typed name of both an agent and a member addresses the agent (D30).

A message whose leading `@names` include one of no agent, no member and no mention reaches Claude, as any message, also when an agent's name is among them; the plugin posts nothing. Such a name may be a misspelt agent's name: Claude asks who was meant, or passes the message on when the agent is clear. An edit of the name sends the new text to the agent, as any edit (D23). Claude's channel instructions describe this addressing (D31).

### The options side by side

| | A. Members, not chosen | B. Marked lines, not chosen | C. Progress only, not chosen | D. Marked messages and progress, chosen |
|---|---|---|---|---|
| Core change | none | none | none | none |
| The agent's name | its own name line and avatar | a mark in Claude's text | in its progress message | a mark in Claude's text and in its progress message |
| What it says | in full | in full | a summary line | in full |
| Its work | a line per tool call, under its name | a line per tool call, marked | one message per agent | one message per agent |
| Address by reply | yes | yes | yes | yes |
| Address by `@` | the app's `@` menu | typed `@name`, plain text | typed `@name`, plain text | typed `@name`, plain text |
| Group members | one more per agent | unchanged | unchanged | unchanged |
| Connections per agent | one with each member | none | none | none |
| Delivery receipts | off above 20 members | unchanged | unchanged | unchanged |
| History for later members | by member | by mark | the last state only | by mark |
| Mute or block one agent | yes | no; not needed (D11) | no | no |

## 4. Flows

For option D.

An agent at work, and its message:
```mermaid
sequenceDiagram
  participant L as Claude, the lead
  participant R as reviewer
  participant P as plugin service
  participant G as session group
  L->>R: Agent with the name reviewer
  R-->>P: hooks: start, record with the name
  P->>G: progress message "🤖 @reviewer · TASK"
  loop each tool call
    R-->>P: hooks: tool step
    P->>G: progress message edited, moved to the end
  end
  R->>L: SendMessage
  R-->>P: hook: SendMessage of reviewer
  P->>G: Claude: "@reviewer: TEXT", silent
  R-->>P: hook: turn end, with its result
  P->>G: Claude: "@reviewer: RESULT", silent, unless it repeats TEXT
  alt reviewer is a teammate
    P->>G: progress message: idle since HH:MM UTC
  else reviewer is a named background agent
    P->>G: progress message: ✅ and its last result
  end
```

How the plugin routes a person's message:
```mermaid
flowchart TD
  M["a person's message, a reply, or an edit by its new text (D23)"] --> N{"its leading @names (D21)"}
  N -- "an @word of no agent, no member and no mention among them: Claude asks who was meant, or passes it on (D31)" --> C["to Claude, as today"]
  N -- "at least one agent's name, the others members', Claude's or mentions (D26)" --> S
  N -- "only members', Claude's or mentions" --> C
  N -- "none" --> R{"a reply to an agent's post? (D23)"}
  R -- "no" --> C
  R -- "yes" --> F["forwarded to @NAME, silent; the message handed to Claude Code for the agents (D8, D25)"]
  F --> S{"does Claude Code send it to every agent and add Claude's copy?"}
  S -- "yes" --> D["sent to each agent, a stopped teammate or a finished named agent resumed; Claude's copy without a turn (D17, D20)"]
  S -- "a refusal, as after Esc, or no hooks module" --> P["to Claude as a prompt, to pass on to the agents that did not get it (D17, D27)"]
```

A person's reply to an agent:
```mermaid
sequenceDiagram
  participant A as alice
  participant G as session group
  participant P as plugin service
  participant M as hooks module in Claude Code
  participant L as Claude, the lead
  participant R as reviewer
  A->>G: reply to "@reviewer: TEXT"
  G->>P: message, quoting an item posted for reviewer
  P->>G: reply to alice, silent: "forwarded to @reviewer"
  P->>M: the message, with the agents' names
  alt Claude Code sends it
    M->>R: the message, naming alice, $.session.send, reviewer resumed if it stopped or finished
    M->>L: Claude's copy, $.session.append, without a turn
  else Claude Code refuses it, as after Esc in the terminal
    M->>L: the message as a prompt, to pass on to reviewer
    L->>R: SendMessage
    L-->>P: hook: SendMessage to reviewer
    P->>G: Claude: "→ @reviewer: SUMMARY"
  end
  R->>L: SendMessage with the answer
  R-->>P: hook: SendMessage of reviewer
  P->>G: Claude: "@reviewer: ANSWER", silent
```

A misspelt name (D31):
```mermaid
sequenceDiagram
  participant A as alice
  participant P as plugin service
  participant L as Claude, the lead
  participant R as reviewer
  A->>P: "@reviwer what about Android?"
  P->>L: a prompt, as any message
  alt the agent is clear to Claude
    L->>R: SendMessage
    P->>A: Claude: "→ @reviewer: SUMMARY"
  else
    L->>A: Claude's answer: who was meant?
    A->>P: edit: "@reviewer what about Android?"
    P->>A: reply, silent: "forwarded to @reviewer"
    P->>R: the new text, marked edited, as any message to an agent (D23)
  end
```

States of a named agent's progress message:
```mermaid
stateDiagram-v2
  [*] --> working: its first event, also after a restart of the plugin's service (D32)
  working --> idle: a teammate's turn end
  idle --> working: a message, or a tool step
  working --> stalled: no step for 2 min, 10 min during a tool call
  stalled --> working: a tool step
  stalled --> idle: a teammate's turn end
  working --> ended: it finishes, stops or shuts down, Claude Code ends, or 23 hours after its post
  idle --> ended: it finishes, stops or shuts down, Claude Code ends, or 23 hours after its post
  stalled --> ended: it finishes, stops or shuts down, Claude Code ends, or 23 hours after its post
  ended --> working: a stopped teammate or a finished named agent, resumed with a message (D17)
  ended --> [*]: 23 hours after its post: the agent's next event posts a new progress message (D33)
```

## 5. Principles and rules

Only rules that follow from part 2; a detail that the plan adds under them is marked "Detail".

| | Rule |
|---|---|
| R1 (U4, U5, U6) | People address a named agent from the session group. (D6) |
| R2 (U4) | A reply without leading `@names` to an agent's post is delivered to that agent, found by the names in the first line of the replied post. An agent's posts are its marked messages, its progress message, Claude's `→ @NAME` line to it, another agent's `@SENDER → @NAME` line to it and the plugin's `forwarded to @NAME` reply; a reply to a post of several agents is delivered to each. A stop alert keeps today's form, and a reply to it reaches Claude. (D7, D15, D23, D29, D32, D33) |
| R3 (U6) | When the plugin hands a message to Claude Code for agents, it replies `forwarded to @NAME`, silent. (D8, D25) |
| R4 (U4, U5, U11) | A message addressed to an agent reaches the agent and Claude; Claude is told that it need not pass the message on, and the plugin's tool documentation explains this. The plugin sends it to the agent itself, with the sender's name, the quoted line of a reply, the text and the path of the message's file; the sender is named in the text. A reaction to an agent's post goes to Claude only. A stopped teammate or a finished named agent is resumed with the message. Claude's copy is added to its conversation without a turn, also when a member or Claude is named beside the agents, and Claude reads it at its next turn, with no turn or alert of its own. When Claude Code refuses to send it to an agent, also when it cannot send the plugin's messages at all, Claude gets the message once, as a prompt to pass it on to that agent, in place of the copy, and the sender sees Claude's turn and its `→ @NAME` line after `forwarded to`. When Claude Code refuses to add Claude's copy, Claude gets the message as a prompt marked as already delivered. A message to agents does not resume Claude's blocked or paused goal. (D9, D17, D20, D22, D26, D27, D30) |
| R5 | The core is unchanged. (D3) |
| R6 (U2, U9) | An agent's messages are Claude's messages, marked with the agent's name by the plugin, not by Claude the model. (D5) |
| R7 (U1) | Unnamed subagents keep their small-print progress messages. (D10) |
| R8 (U7) | The stop of any agent is shown in the group, with today's lines: a stop at a usage limit is today's alert, and a teammate that ends at an API error shows it in its progress message, in small print. (D12, D33) |
| R9 (U1, U8, U11) | Each named agent has one progress message, as subagents, with `@name` in place of the type, moved to the end at each edit, silent. Between a teammate's turns, it shows `idle since HH:MM UTC`, without a clock and a stall warning, and stays in place; a named background agent ends with its turn. At its end, `✅` and its last result. A stopped teammate or a finished named agent, resumed with a message, shows working again. A progress message ends after 23 hours, and the agent's next event posts a new one. (D13, D17, D29, D33) |
| R10 (U2, U3, U9) | An agent's message to Claude, a teammate's message to all teammates, and the result of each of its turns are posted in full, as Claude's message starting `@name:`, silent; a result that repeats the agent's last message is posted once. Claude's message to an agent is one small line with the summary, `→ @tester: SUMMARY`, and one agent's message to another names both, `@reviewer → @tester: SUMMARY`; a message that the plugin itself sends to an agent gets no such line, since the plugin's `forwarded to @NAME` reply stands for it, and a check in a real session tests it. Detail: each part of a message too long for one is marked. (D8, D14, D29) |
| R11 (U4, U5, U11) | A message whose leading `@names` include an agent's is addressed to the agents named, also when a member's or Claude's name or a mention is among them; without leading names, a reply to an agent's post is addressed to that agent (R2). A message that starts with a mention, or with the exact name of a member or of Claude, typed or picked from the `@` menu, reaches Claude. In the mobile and desktop apps, a mention is made by picking a member from the `@` menu, and an `@name` typed without the menu is plain text; the terminal client makes a mention of a typed member's name. A mention counts also when the core no longer finds its member. Every other message reaches Claude only (R16). An edit is routed by its new text: "@reviewer" edited to "@tester" sends the new text to tester, and reviewer keeps the earlier one. Letter case in names is ignored; a typed name of both an agent and a member addresses the agent. (D15, D18, D21, D23, D26, D30) |
| R14 (U1, U10) | On the board of "Claude Control", the session's message names its working named agents and teammates, as `🤖 topics-plan · a2a-plan`; its working unnamed subagents and the agents of its workflows are counted and its workflows shown as today. An idle teammate is neither named nor counted as working or stalled, as its progress message shows no clock and no stall warning. (D13, D34) |
| R15 (U5, U11) | The plugin knows each named agent and teammate from its hook events, in memory, also after the agent ends, so that a stopped teammate or a finished named agent can be resumed with a message; it stores nothing. A message goes to an agent by its name: Claude Code resumes the agent, or refuses, and then Claude passes the message on. After a restart of the plugin's service, a reply to an agent's post still reaches the agent that the post names; the agent's progress message is posted again at its next event; `@NAME` for an agent with no event since the restart reaches Claude, which passes it on. Detail: when two agents share one name, `@NAME` goes to the newer one. (D17, D32) |
| R16 (U6) | A message whose leading `@names` include one of no agent, no member and no mention reaches Claude, as any message, also when an agent's name is among them; the plugin posts nothing. Claude asks who was meant, or passes the message on when the agent is clear. Claude's channel instructions describe the addressing. (D31) |

## 6. System design

For option D.

```mermaid
flowchart LR
  subgraph CC["Claude Code"]
    L["Claude, the lead"]
    N["named agents"]
    M["the plugin's hooks module"]
  end
  subgraph S["plugin service"]
    AG["Agents: a progress message per agent, the agents' names in memory"]
    SE["Session: marked messages, addressing"]
  end
  SS["session server"]
  N -- "hooks: each event with the agent's record" --> AG
  N -- "hooks: SendMessage, turn result" --> SE
  L -- "hooks: the step of SendMessage to an agent" --> SE
  S -- "send and update as Claude" --> CORE["Claude's core"]
  CORE --> G["session group"]
  G -- "message, reply or edit, with the replied post's text" --> SE
  SE -- "prompts, the agents' names on those for agents" --> SS
  SS -- "channel prompt" --> M
  M -- "a prompt for Claude, passed on unchanged" --> L
  M -- "$.session.send to each agent by name" --> N
  M -- "$.session.append: Claude's copy; the prompt dropped" --> L
  M -- "a refusal: the prompt, with the agents to pass it on to" --> L
```

| Option | Core commands |
|---|---|
| A | the commands of the table in option A, with a switch of the active user before each |
| B, C, D | `APISendMessages` and `APIUpdateChatItem` as Claude, as today ([hub.ts:1430-1432](../../packages/simplex-chat-mcp/src/hub.ts#L1430-L1432), [hub.ts:1487-1493](../../packages/simplex-chat-mcp/src/hub.ts#L1487-L1493)) |

The hooks module and its links are new. Today [hooks.json](../../packages/simplex-chat-mcp/hooks/hooks.json) lists command hooks and the MCP tool hook `pre_tool_use`, and the session server passes the service's prompts to Claude as channel notifications ([session.ts:269-273](../../packages/simplex-chat-mcp/src/session.ts#L269-L273)). The hooks module handles `prompt.submit`, which Claude Code raises for a channel notification: a prompt that names agents is sent to them and dropped, and every other prompt is passed on. The service stores nothing new: it knows the agents from their events, and the agents of a replied post from the post's own first line (D32).

## 7. Core types

The core is unchanged (D3); these are the plugin's types. `// new` and `// changed` mark the lines that differ from [protocol.ts](../../packages/simplex-chat-mcp/src/protocol.ts), [agents.ts](../../packages/simplex-chat-mcp/src/agents.ts) and [hub.ts](../../packages/simplex-chat-mcp/src/hub.ts); a decision id marks a field that the decision sets.

```ts
// protocol.ts: hook → service

export type AgentRole = // new
  | {role: "subagent"; type: string; toolUse?: string}
  | {role: "named"; name: string; toolUse?: string}
  | {role: "teammate"; name: string}

export type AgentStart = {description: string; transcript: string} & AgentRole // changed: type and toolUse move into AgentRole

export type AgentEvent = {id: string; agent: AgentStart} & ( // changed: each event has the agent's record, so a progress message is posted at the agent's first event, also after a restart of the service (D32)
  | {start: true} // changed: the record moves to agent
  | {step: Step}
  | {report: string} // changed: the full text
  | {stop: string} // changed: the full text; a teammate's turn end
  | {message: AgentMessage} // new
  | {shutdown: true} // new: a teammate's approved shutdown
)

export interface AgentMessage { // new: an agent's SendMessage, in full
  to: string
  text: string
  summary?: string
}

export interface TurnRequest {
  // master's fields
  peer?: string // new: the sender of a peer prompt; its note is not posted for a known agent, whose text is posted in full
}

// protocol.ts: service → session server

export interface AttachLine {
  prompt?: {
    // master's fields
    to?: [string, ...string[]] // new: the names of the agents that the message is for (D17, D26, D30); Claude Code's channel tag has them as `to`
  }
  // master's fields
}

// agents.ts: service

export interface Live { // changed: end moves into Agent.run and Workflow.run
  // master's fields, without end
}

type Run = {state: "working"} | {state: "ended"; end: End} // new
type Idle = {state: "idle"; since: number} // new: a teammate between its turns (D13, D29)

export type Agent = Live & AgentStart & { // changed
  kind: "agent"
  id: string
  startedAt: number
  lastEventAt: number
  steps: number
  open: Map<string, string>
  last?: string
  tokens?: number
  result?: string // changed: a named agent's last posted text
} & ({role: "subagent" | "named"; run: Run} | {role: "teammate"; run: Run | Idle}) // new: idle only for a teammate

export type NamedAgent = Agent & {role: "named" | "teammate"} // new

export interface Workflow extends Live {
  // master's fields
  run: Run // new
}

// hub.ts: service, one per session

type Addressing = // new
  | {to: "claude"} // also for a leading name of no agent, no member and no mention (D31)
  | {to: "agents"; names: [string, ...string[]]} // Claude gets a copy (D26, D30)
```

The hooks module, `hooks/delivery.ts`, reads Claude Code's channel tag of a prompt, `<channel source="plugin:simplex:simplex" from="alice" item="36921" to="reviewer, tester">`, and needs no type of the service.
