# Named agents in session groups

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)

Status: for the owner's review as committed.

The decisions in part 2 are approved:
- option D (D13, D14)
- members' messages to agents passed on by Claude (D35)
- agents known from their events (D32)
- the lines between agents and the idle time (D29)
- stops and old progress messages as today (D33)
- the working agents named on the board (D34)

The plugin shows what the agents do and say, and delivers no message to them.

A named agent is an agent that Claude starts with a name:
- a teammate of an agent team
- a named background agent

Claude Code records both with a `name`.
A teammate's record also has:
- `taskKind` `in_process_teammate`
- its team
- its color

Unnamed subagents keep their progress messages (D10).

## 1. Problem

The owner runs a session with a team of named agents, about 20 at a time.
In the session group, the owner sees almost nothing of them.
The group does not show:
- who works
- what each one says
- what Claude asks of them

A reply or an `@name` is delivered to Claude, never to the agent.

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

The line of a teammate's message is posted at the UserPromptSubmit hook of Claude's copy of it.
#8209 records that Claude Code 2.1.325 ran no such hook for a teammate's message.
So in some versions even this line is missing.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | The owner, while a team of named agents works | Sees in the session group which agents work, what each does now, and which one is stalled or idle, as in the terminal |
| U2 | The owner, when an agent reports to Claude or ends a turn | Reads what it said and sees which agent said it |
| U3 | The owner, when Claude gives an agent a task or a message | Sees which agent Claude asked, and about what |
| U4 | The owner, reading an agent's message | Replies to it, and Claude passes the reply to that agent |
| U5 | The owner, with an instruction for one agent | Writes `@name` and the message, and Claude passes it to that agent |
| U6 | The owner, after addressing an agent | Sees Claude's line that the message went to the agent; for a mistyped name, Claude asks which agent was meant |
| U7 | The owner, when an agent stops at an error or a usage limit | Sees that it stopped, and which agent |
| U8 | The owner, when an agent ends | Sees that it ended, and its last result |
| U9 | A member who opens the group later | Reads each agent's messages, attributed to it |
| U10 | A member of "Claude Control" | Sees which named agents and teammates of each session work, by name, and how many other agents work |
| U11 | The owner, with an instruction for a teammate that stopped or a named agent that finished | Writes `@name` and the message; Claude passes it on, and the agent is resumed with it |

## 3. Product surface

Four options.
The mockup of each option shows the same minutes of one session:
1. alice starts reviewer
2. reviewer reports two issues
3. alice replies to that report
4. reviewer answers

Decisions:
- D5 chose Claude's marked messages over A.
- D13 (Q2) and D14 (Q3) chose D over B and C.
- D29 set its lines between agents.
- D33 kept today's stop lines.
- D35 has Claude pass members' messages to agents.

In every option the core is unchanged (D3).
The mockups of options A to C show the plugin's `forwarded to @NAME` reply of earlier decisions.
Under D35, a message addressed to an agent reaches Claude, which passes it on.

### Option A, not chosen. Members: each named agent has its own profile

Not chosen by D5: members with their own profiles are later work, through the plugin as a chat relay for its groups.

![Option A](images/1-02-option-a-members.svg)

The agent's profile joins the session group as a member.
Its own posts are:
- its tool steps
- its messages
- its results

The app's `@` menu lists it, as any member
([GroupMentions.swift:163-169](../../apps/ios/Shared/Views/Chat/Group/GroupMentions.swift#L163-L169)).

D4 rules out a separate core per session.
What it takes without a core change, with the profiles as users of Claude's core:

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
- Every command of Claude and of each agent is run in one queue, with a switch of the active user before it.
- The service sorts each event by its user and tracks which profiles each session owns (D4).
- Each agent is connected with Claude and with every other member.
- Every message of the group is also sent to each agent.
- With more than 20 current members, delivery receipts are off in the group
  ([Subscriber.hs:1155-1162](../../src/Simplex/Chat/Library/Subscriber.hs#L1155-L1162)).
- 20 agents with Claude, User and the people exceed that number.
- Its posts are held until it has joined.
- Each agent adds one member and its join and leave events to the group.
- Built once on `ep/mcp-teammate-steps` and #8209, with a separate core per session.

### Option B, not chosen. Marked lines: everything under Claude, marked `@name`

Not chosen by D13: an agent's work is one progress message, not a line per tool call.

![Option B](images/1-03-option-b-marked-lines.svg)

Claude's profile posts everything; the plugin starts each post about an agent with its name.
A message of an agent is Claude's message starting **@reviewer:**.
Each tool call of each agent is a small line `@reviewer · STEP`.

Costs:
- With 20 agents, their tool calls are most lines of the group.
- `@reviewer` typed by a person is plain text, since the app formats only mentions of members
  ([MsgContentView.swift:725-742](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L725-L742)).

### Option C, not chosen. Progress only: one message per agent, as subagents

Not chosen by D14: what an agent says is posted in full.

![Option C](images/1-04-option-c-progress.svg)

Each agent has one progress message, as subagents have
([agents.ts:173-185](../../packages/simplex-chat-mcp/src/agents.ts#L173-L185)), with:
- `@name` in place of the type
- a last line with the summary of its last message

It is moved to the end at each edit, silent, as for subagents.

Costs:
- The text of what agents say stays in the terminal.
- With 20 agents at work, the end of the group is 20 such messages that change places.

### Option D, chosen. Marked messages and one progress message per agent

Chosen by D13 and D14.

![Option D](images/1-05-option-d-recommended.svg)

- In full, as Claude's message starting **@reviewer:**, silent:
  - what an agent says to Claude
  - a teammate's message to all teammates
  - the result of each of its turns; a result that repeats the agent's last message is posted once
- Claude's message to an agent: one small line with the message's summary, `→ @tester: SUMMARY`.
  - A member's message that Claude passes on to an agent gets the same line (D35).
- One agent's message to another names both, `@reviewer → @tester: SUMMARY` (D29).
- Its work: one progress message per agent, as subagents, with `@name` in place of the type.
  - It is silent and is moved to the end at each edit.
  - Between a teammate's turns:
    - it shows `idle since HH:MM UTC` (D29), without a clock and a stall warning
    - it stays in place
  - A named background agent ends with its turn.
  - At its end, `✅` and its last result.
  - A stopped teammate or a finished named agent, resumed with a message, shows working again.
  - A reply to it reaches the agent through Claude (D35).
  - A progress message ends after 23 hours, as a subagent's today, and the agent's next event posts a new one (D33).
- Its stop: today's lines (D33).
  - A stop at a usage limit is today's alert, one of:
    - `⛔ Agent "Review the diff" stopped: REASON`
    - `⛔ Teammate "tester" stopped: REASON`
  - A teammate that ends at an API error shows it in its progress message, in small print.

Costs:
- With 20 agents at work, the end of the group is their progress messages, as in C.
- A long report is a long message; "Read more" is on the roadmap
  ([ROADMAP.md:10](../../packages/simplex-chat-mcp/ROADMAP.md#L10)).
- Each member's message to an agent costs a turn of Claude, which passes it on (D35).

### Addressing

A member writes to agents by starting a message with their `@names` or by replying to an agent's post.
The message reaches Claude, as every message does, and Claude sends it to those agents with SendMessage.
The group shows Claude's step line `→ @NAME: SUMMARY`.
When a name looks misspelt, Claude asks.
Claude's channel instructions have two lines for this (D35).
The plugin routes nothing: it posts the agents' messages and progress, and Claude decides where a member's message goes.

### The options side by side

| | A. Members, not chosen | B. Marked lines, not chosen | C. Progress only, not chosen | D. Marked messages and progress, chosen |
|---|---|---|---|---|
| Core change | none | none | none | none |
| The agent's name | its own name line and avatar | a mark in Claude's text | in its progress message | a mark in Claude's text and in its progress message |
| What it says | in full | in full | a summary line | in full |
| Its work | a line per tool call, under its name | a line per tool call, marked | one message per agent | one message per agent |
| Address by reply | yes | yes | yes | yes, through Claude |
| Address by `@` | the app's `@` menu | typed `@name`, plain text | typed `@name`, plain text | typed `@name`, plain text, through Claude |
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

A person's reply to an agent (D35):
```mermaid
sequenceDiagram
  participant A as alice
  participant G as session group
  participant P as plugin service
  participant L as Claude, the lead
  participant R as reviewer
  A->>G: reply to "@reviewer: TEXT"
  G->>P: message
  P->>L: a prompt, as any message
  alt a name that looks misspelt
    L->>G: Claude's answer: who was meant?
  else
    L->>R: SendMessage, reviewer resumed if it stopped or finished
    L-->>P: hook: SendMessage to reviewer
    P->>G: Claude: "→ @reviewer: SUMMARY"
    R->>L: SendMessage with the answer
    R-->>P: hook: SendMessage of reviewer
    P->>G: Claude: "@reviewer: ANSWER", silent
  end
```

States of a named agent's progress message:
```mermaid
stateDiagram-v2
  [*] --> working: its first event, also after a restart of the plugin's service (D32)
  working --> idle: a teammate's turn end, also when the teammate is stopped in the terminal
  idle --> working: a message, or a tool step
  working --> stalled: no step for 2 min, 10 min during a tool call
  stalled --> working: a tool step
  stalled --> idle: a teammate's turn end, also when the teammate is stopped in the terminal
  working --> ended: a named agent finishes, a teammate shuts down or fails, Claude Code ends, or 23 hours after its post
  idle --> ended: a teammate shuts down or fails, Claude Code ends, or 23 hours after its post
  stalled --> ended: a named agent finishes, a teammate shuts down or fails, Claude Code ends, or 23 hours after its post
  ended --> [*]: a newer event of the agent, as its resumption with a message (D35), or its next event after 23 hours (D33), posts a new progress message
```

## 5. Principles and rules

Only rules that follow from part 2; a detail that the plan adds under them is marked "Detail".

### R1 (U4, U5, U6)

People address a named agent from the session group.

Decision: D6.

### R2 (U4, U5, U6)

- A message that starts with agents' `@names`, or replies to an agent's post, reaches Claude as every message does.
- Claude's channel instructions tell it to send the message to those agents and to ask when a name looks misspelt.
- The instructions' two lines are part 2's product text.

Decision: D35.

### R4 (U4, U5, U6, U11)

- The plugin sends no message to agents and routes no message of a member.
- Claude's message to an agent shows as its step line `→ @NAME: SUMMARY` (R10).
- A stopped teammate or a finished named agent is resumed with Claude's message.

Decision: D35.

### R5

The core is unchanged.

Decision: D3.

### R6 (U2, U9)

An agent's messages are Claude's messages, marked with the agent's name by the plugin, not by Claude the model.

Decision: D5.

### R7 (U1)

Unnamed subagents keep their small-print progress messages.

Decision: D10.

### R8 (U7)

The stop of any agent is shown in the group, with today's lines:
- a stop at a usage limit is today's alert
- a teammate that ends at an API error shows it in its progress message, in small print

Decisions: D12, D33.

### R9 (U1, U8, U11)

- Each named agent has one progress message, as subagents, with `@name` in place of the type.
- It is silent and is moved to the end at each edit.
- Between a teammate's turns:
  - it shows `idle since HH:MM UTC`, without a clock and a stall warning
  - it stays in place
- A named background agent ends with its turn.
- At its end, `✅` and its last result.
- A stopped teammate or a finished named agent, resumed with a message, shows working again.
- A progress message ends after 23 hours, and the agent's next event posts a new one.

Decisions: D13, D29, D33, D35.

### R10 (U2, U3, U9)

- These are posted in full, as Claude's message starting `@name:`, silent:
  - an agent's message to Claude
  - a teammate's message to all teammates
  - the result of each of its turns
- A result that repeats the agent's last message is posted once.
- Claude's message to an agent is one small line with the summary, `→ @tester: SUMMARY`.
  - It is the same line when Claude passes on a member's message.
- One agent's message to another names both, `@reviewer → @tester: SUMMARY`.
- Detail: each part of a message too long for one is marked.

Decisions: D14, D29, D35.

### R14 (U1, U10)

- On the board of "Claude Control", the session's message names its working named agents and teammates.
  - Example: `🤖 topics-plan · a2a-plan`.
- Its working unnamed subagents and the agents of its workflows are counted and its workflows shown as today.
- An idle teammate is neither named nor counted as working or stalled:
  its progress message shows no clock and no stall warning.

Decisions: D13, D34.

### R15 (U1, U11)

- The plugin knows each named agent and teammate from its hook events, in memory, also after the agent ends.
- It stores nothing.
- After a restart of the plugin's service, the agent's progress message is posted again at its next event.
- Detail: of two agents with one name, the newer one is meant.

Decision: D32.

## 6. System design

For option D.

```mermaid
flowchart LR
  subgraph CC["Claude Code"]
    L["Claude, the lead"]
    N["named agents"]
  end
  subgraph S["plugin service"]
    AG["Agents: a progress message per agent, the agents' names in memory"]
    SE["Session: marked messages"]
  end
  SS["session server"]
  N -- "hooks: each event with the agent's record" --> AG
  N -- "hooks: SendMessage, turn result" --> SE
  L -- "hooks: the step of SendMessage to an agent" --> SE
  S -- "send and update as Claude" --> CORE["Claude's core"]
  CORE --> G["session group"]
  G -- "message, reply or edit" --> SE
  SE -- "prompts, as today" --> SS
  SS -- "channel prompt" --> L
  L -- "SendMessage: a member's message for an agent" --> N
```

| Option | Core commands |
|---|---|
| A | the commands of the table in option A, with a switch of the active user before each |
| B, C, D | `APISendMessages` and `APIUpdateChatItem` as Claude, as today ([hub.ts:1430-1432](../../packages/simplex-chat-mcp/src/hub.ts#L1430-L1432), [hub.ts:1487-1493](../../packages/simplex-chat-mcp/src/hub.ts#L1487-L1493)) |

The prompts take today's path:
- the session server passes the service's prompts to Claude as channel notifications
  ([session.ts:269-273](../../packages/simplex-chat-mcp/src/session.ts#L269-L273))
- the channel instructions tell Claude to send a message for its agents to them (D35)

The service stores nothing new: it knows the agents from their events (D32).

## 7. Core types

The core is unchanged (D3); these are the plugin's types.
`// new` and `// changed` mark the lines that differ from:
- [protocol.ts](../../packages/simplex-chat-mcp/src/protocol.ts)
- [agents.ts](../../packages/simplex-chat-mcp/src/agents.ts)
- [hub.ts](../../packages/simplex-chat-mcp/src/hub.ts)

A decision id marks a field that the decision sets.

```ts
// protocol.ts: hook → service

export type AgentRole = // new
  | {role: "subagent"; type: string; toolUse?: string}
  | {role: "named"; name: string; toolUse?: string}
  | {role: "teammate"; name: string}

// type and toolUse move into AgentRole
export type AgentStart = {description: string; transcript: string} & AgentRole // changed

// each event has the agent's record,
// so a progress message is posted at the agent's first event, also after a restart of the service (D32)
export type AgentEvent = {id: string; agent: AgentStart} & ( // changed
  | {start: true} // changed: the record moves to agent
  | {step: Step}
  | {report: string} // changed: the full text
  // the full text; a teammate's turn end; error: the type of the API error of a teammate's StopFailure (D33)
  | {stop: string; error?: string} // changed
  | {message: AgentMessage} // new
  | {shutdown: true} // new: a teammate's approved shutdown
)

export interface AgentMessage { // new: an agent's SendMessage, in full
  to: string
  toAgent?: string // the name of the session's agent that `to` names, for the line between agents (D29)
  text: string
  summary?: string
}

export interface TeammateFailure { // new: a teammate's failed idle notification
  name: string
  reason: string
}

export interface TurnRequest {
  // master's fields

  // the sender of a peer prompt; its note is not posted for a known agent, whose text is posted in full
  peer?: string // new
  // beside its note, which a teammate's card takes the place of at an API error (D33)
  teammateFailure?: TeammateFailure // new
}

// agents.ts: service

export interface Live { // changed: end moves into Agent.run and Workflow.run
  // master's fields, without end
}

export interface End {
  // master's fields
  awaitsStop?: true // new: a teammate's shutdown, until the end of the turn that approved it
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
  alerted?: true // new: a teammate's stop at a usage limit got its alert, once (D33)
} & ({role: "subagent" | "named"; run: Run} | {role: "teammate"; run: Run | Idle}) // new: idle only for a teammate

export type NamedAgent = Agent & {role: "named" | "teammate"} // new

export interface Workflow extends Live {
  // master's fields
  run: Run // new
}
```
