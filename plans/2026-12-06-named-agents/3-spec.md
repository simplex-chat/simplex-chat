# Named agents in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code.
- Rules: [1-people.md](1-people.md)
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)

Parts 1 and 2 decide every item.
The owner's answer to Q24 is D35: Claude passes members' messages to agents, and the plugin delivers none.

An independent review of the code on 2026-12-08 found details that this part had missed or got wrong.
The details that follow from parts 1 and 2 are in section 0, marked "review of 2026-12-08".

Code is in `packages/simplex-chat-mcp`, read at master `32095e85f`, which has `ep/plugin-goal` (#8479) merged.

The hook inputs of named agents are the facts of a plan, recorded with Claude Code 2.1.325:
- plan: `plans/2026-11-14-mcp-teammate-profiles.md`
- branch: `ep/mcp-teammate-steps`

Fact 3: `subagents/agent-ID.meta.json` beside the session's transcript, with the fields:
- `agentType`
- `name`
- `description`
- `taskKind`
- `teamName`
- `color`
- `toolUseId`

Fact F1, a teammate:
- SubagentStart with `agent_type` equal to its name
- its tool hooks with its `agent_id`, `SendMessage` included
- SubagentStop at the end of each of its turns, with `last_assistant_message`
- a record with `taskKind` `in_process_teammate`
- an approved shutdown is its PostToolUse of `SendMessage` with `type` `shutdown_response` and `approve` true
- its message reaches the lead without a UserPromptSubmit hook

Fact F2, a named background agent:
- its report is its `SubagentHandback` call, before SubagentStop
- the report reaches the lead as a prompt of origin `peer` with `handback`

What these sources do not state is recorded in a real session before the code that depends on it: section 9.

## 0. Details decided in this part

### Role of an agent

Read from its record:
- `taskKind` `in_process_teammate` → teammate, named by the record's `name`, else `agent_type`
- another `taskKind` → no agent, as on master
- a non-blank `name` → named agent
- else unnamed subagent

Follows from: R7, R9, facts 3, F1.

### The record at each event

Read at every hook event of an agent, as at SubagentStart on master:
- up to 20 reads 100 ms apart at SubagentStart
- one read at every other event

An event without a record sends nothing.

Follows from: D32.

### Names in posts

`@` and `viewName(name)` in:
- progress titles
- marks
- lines between agents

Follows from: R10.

### Title of a progress message

- `🤖 @NAME · DESCRIPTION` for a named agent and a teammate
- `🤖 TYPE · DESCRIPTION` for a subagent, as on master

Follows from: D13, R7.

### Idle line

`idle since HH:MM UTC · N steps · X tokens`, HH:MM of `Idle.since`.

Follows from: D13, D29.

### Edits of a progress message

- master's: at most every 5 s while not ended, priority -1
- in place while idle, else as new

Follows from: D13, R9.

### Order of an agent's events

- By the request's `at`, the start of the hook's process.
- "newer" is at or after.
- A start, step, report or message newer than an idle teammate's `since` resumes it in its card.
- A stop or a shutdown resumes none.
- A stop, a failure and a task end of a card not ended apply only when newer than:
  - the card's `startedAt`
  - or `since` while idle

Follows from: R9; `hooks.json`: the agents' hooks run `async`.

### A resumed agent

Any event newer than the end of a named agent's or a teammate's ended card starts a new card:
- as master does for a resumed subagent
- a turn end included, so a teammate resumed by a message that answers with text alone gets a card
- except the one turn end that follows a teammate's shutdown, the end of the turn that approved it (`End.awaitsStop`)

Follows from: R9 "as subagents"; review of 2026-12-08.

### A card 23 hours old

- Master's rule ends every card not ended 23 hours after its post, `⏹️`.
- Every event of a named agent or a teammate after that, a turn end and a shutdown included, starts a new card.
- So does an event whose `at` is 23 hours after the post of a card not ended.

Follows from: D33 "the agent's next event"; review of 2026-12-08.

### A card at a first event

An event of an ID without a card starts a card from the event's record, for every role.

Follows from: D32.

### Cards kept

- named agents' and teammates' cards: for the service's life
- ended subagents and workflows: the newest 100, as on master

Follows from: R15.

### The result in a progress message

`shortened(firstLine(result))`

Follows from: R9.

### Texts of the hook

In full, cut at 250,000 characters (`cut`):
- a report
- a turn's result
- a message

Follows from: D14.

### Marked message

- `*@NAME:* TEXT`, the mark bold
- every part of a long text marked, each cut to fit with its mark
- priority -1

Follows from: D5, D14, R10.

### A repeated text

- A turn's result of a named agent or a teammate equal, trimmed, to its `result`, the last posted text, is not posted.
- A message or a report is posted each time.

Follows from: D14.

### The session's agents

- The named agents and teammates of the records `subagents/agent-ID.meta.json` beside the session's transcript.
- Read by the hook at each `SendMessage` of the lead or of an agent.
- A recipient is one of them when `to` is its ID or its name in any letter case.

Follows from:
- R10, D29, D32: the posts name only the session's named agents and teammates
- review of 2026-12-08

### An agent's message

- To another agent of the session, with a card or without one: `@FROM → @TO: SUMMARY`, small, priority -1.
- To any other recipient, the lead's `team-lead` and `*` included: a marked message.

Follows from: D14, D29, R10.

### SUMMARY

The message's `summary`, else its first line, `shortened`.

Follows from: D14.

### Claude's message to an agent

The step line of the lead's `SendMessage`, also when Claude passes on a member's message:
- `→ @TO: SUMMARY` when `to` is an agent of the session, TO its name, and SUMMARY is not empty
- else master's `🔧 SendMessage`, so a session's or an unnamed subagent's name is in no post

Follows from: R4, R10.

### Members' messages to agents

- Master's prompt path, unchanged: every message reaches Claude.
- The channel instructions have the two lines of D35 before the goal paragraph of `channelInstructions`.

Follows from: R2, R4, D35.

### An agent's `SendMessage`

- No step.
- At its PostToolUse with success:
  - `message` for a non-blank string
  - `shutdown` for `shutdown_response` with `approve` true, in `message` or in the input
  - nothing for another structured message

Follows from: F1.

### Stops

Master's notes at a usage limit, both priority 1:
- `⛔ Agent "…" stopped: REASON` of a task notification
- `⛔ Teammate "NAME" stopped: REASON`

A teammate's StopFailure and its failed idle notification:
- Claude Code runs the StopFailure with its `agent_id` in place of SubagentStop at a turn that ends at an API error
  (section 9, check 12).
- The failed idle notification is read by the lead's prompt hook.
- Both end its card `❌` with REASON, the error's first line, as its last line.
- Both post none of these:
  - a note
  - a marked text of the error
  - a `⛔ Claude Code stopped` line
- At a usage limit, an API error of type `rate_limit`:
  - the card goes idle
  - the note is posted once (`Agent.alerted`), whichever of the two comes first

Other cases:
- A failed idle notification of a teammate whose transcript ends without an API error,
  as after an exception in its loop, ends its card `❌` and keeps master's note.
- A teammate without a card keeps the note.
- A teammate killed in its turn runs SubagentStop without a text, as at Esc, and goes idle.
- One killed while idle runs no hook (section 9, check 8).

Follows from: D33.

### Notes of agents' prompts

- A teammate's message gets no `✉️ Message from NAME` note, as its text is posted in full.
- The note of a peer prompt is not posted when its sender is a named agent or a teammate with a card.
  - The sender: `origin.from`, else `origin.name`.

Follows from: D14, R10; F2.

### Goal reminders

- Held while a card is working.
- An idle teammate holds none.

Follows from: D9 and D34 of `plans/2026-12-06-plugin-goal`.

### The board

`agentsLine`: `🤖`, then these parts, all joined by ` · `:
1. the names of the working named agents and teammates, `viewName` of each, in the order of their cards
2. `N agents working` of the working subagents and the working agents of workflows
3. the stalls among all working agents and the workflows' phases, as on master

Example: `🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled 2:10 · ⚙️ review-changes Verify 3/8`

Follows from: R14, D34.

## 1. Types

The added and changed declarations. `// master` stands for the fields of master, unchanged.

```ts
// protocol.ts: hook → service

export type AgentRole =
  | {role: "subagent"; type: string; toolUse?: string}
  | {role: "named"; name: string; toolUse?: string}
  | {role: "teammate"; name: string}

export type AgentStart = {description: string; transcript: string} & AgentRole

export type AgentEvent = {id: string; agent: AgentStart} & (
  | {start: true}
  | {step: Step}
  | {report: string}
  | {stop: string; error?: string}
  | {message: AgentMessage}
  | {shutdown: true}
)

export interface AgentMessage {
  to: string
  toAgent?: string
  text: string
  summary?: string
}

export interface TeammateFailure {
  name: string
  reason: string
}

export interface TurnRequest {
  // master
  peer?: string
  teammateFailure?: TeammateFailure
}

// agents.ts

export interface Live {
  item?: Promise<number | undefined>
  sent: string
  sentAt: number
  postedAt: number
}

export interface End {
  // master
  awaitsStop?: true
}

type Run = {state: "working"} | {state: "ended"; end: End}
type Idle = {state: "idle"; since: number}

export type Agent = Live & AgentStart & {
  kind: "agent"
  id: string
  startedAt: number
  lastEventAt: number
  steps: number
  open: Map<string, string>
  last?: string
  tokens?: number
  result?: string
  alerted?: true
} & ({role: "subagent" | "named"; run: Run} | {role: "teammate"; run: Run | Idle})

export type NamedAgent = Agent & {role: "named" | "teammate"}

export interface Workflow extends Live {
  // master
  run: Run
}
```

The added and changed functions:

```ts
// agents.ts
export class Agents {
  all(): Card[]
  live(): Card[]
  working(): Card[]
  has(id: string): boolean
  start(id: string, start: AgentStart, at: number, ends?: boolean): Agent
  workflow(run: WorkflowRun, at: number): Workflow
  step(id: string, step: Step, at: number): void
  newText(id: string, text: string): NamedAgent | undefined
  repeats(id: string, text: string): boolean
  report(id: string, text: string): void
  fail(id: string, reason: string, at: number): Agent | undefined
  stop(id: string, text: string, at: number): Agent | undefined
  shutdown(id: string, at: number): Agent | undefined
  task(end: TaskEnd, at: number): Card | undefined
  endAll(at: number): Card[]
  named(ref: string): NamedAgent | undefined
}
export function cardText(card: Card, now: number): string
export function agentsLine(cards: Card[], now: number): string | undefined

// hook.ts
interface AgentRecord {
  agentType?: unknown
  description?: unknown
  toolUseId?: unknown
  taskKind?: unknown
  name?: unknown
}
function agentRecord(input: TurnInput, reads: number, readMs: number): Promise<AgentStart | undefined>
function agentEvent(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined>
function agentChange(input: TurnInput): Omit<AgentEvent, "id" | "agent"> | undefined
function messageOf(fields: {[field: string]: unknown}): Omit<AgentEvent, "id" | "agent"> | undefined
function sessionAgents(path: string | undefined): Promise<{id: string; name: string}[]>
function recipientOf(to: unknown, path: string | undefined, sender?: string): Promise<string | undefined>
function stepOf(input: TurnInput, recipient?: string): Step | undefined
function teammateFailure(text: string): TeammateFailure | undefined

// claude-code.ts
export function lastApiError(path: string): Promise<string | undefined>

// messages.ts, moved from hook.ts and hub.ts
export function firstLine(text: string): string
export function shortened(note: string): string
export const liveLineMs: number
export const stopMark: string
export const usageLimit: string
export function teammateStopLine(name: string, reason: string): string

// hub.ts
class Session {
  private onAgents(
    event: AgentEvent | undefined,
    task: TaskEnd | undefined,
    workflow: WorkflowRun | undefined,
    at: number,
  ): boolean
  private onAgent(event: AgentEvent, at: number, now: number): void
  private changeAgent(event: AgentEvent, at: number): Agent | undefined
  private stopAtError(id: string, name: string, reason: string, error: string, at: number): Agent | undefined
  private failTeammate(failure: TeammateFailure, at: number): Promise<Agent | undefined>
  private postMarked(id: string, text: string): void
  private postBetween(from: string, to: string, message: AgentMessage): void
}
function textParts(text: string, quote?: Parameters<typeof fitsMessage>[2], mark?: string): string[]
```

| Type, field | Values |
|---|---|
| `AgentRole.type` | subagent: `agent_type`, else the record's `agentType`, else `agent`, as on master |
| `AgentRole.name` | named: the record's `name`, trimmed, not blank; teammate: the record's `name`, else `agent_type` |
| `AgentEvent.agent` | the agent's record, at every event |
| `AgentEvent.start` | SubagentStart |
| `AgentEvent.report` | `SubagentHandback`'s `message` at its PreToolUse, in full |
| `AgentEvent.stop` | SubagentStop: `last_assistant_message` in full |
| `AgentEvent.message` | an agent's PostToolUse of `SendMessage` with `tool_response.success` true and a non-blank string `message` |
| `AgentEvent.shutdown` | a teammate's PostToolUse of `SendMessage` with success and `shutdown_response` with `approve` true |
| `TurnRequest.peer` | the sender of a prompt of origin `peer`: `origin.from`, else `origin.name`, beside the prompt's note |
| `TurnRequest.teammateFailure` | the teammate's name and the first line of `failureReason` of a failed idle notification, beside its note |
| `AgentMessage.toAgent` | the name of the session's agent that `to` names, by ID or by name in any letter case, other than the sender |
| `End.awaitsStop` | set at a teammate's shutdown, cleared by its next stop, the end of the turn that approved the shutdown |
| `Agent.alerted` | set when a teammate's stop at a usage limit got its note, from its StopFailure or its failed idle notification; cleared when it works again |
| `AgentEvent.stop.error` | a teammate's StopFailure: its `error`; `stop` its `last_assistant_message` |
| `Idle.since` | the `at` of the teammate's newest stop |
| `Agent.result` | a subagent's report, else the first text of its stop, as on master; a named agent's or teammate's last posted text |
| `Agent.startedAt` | its start, or its last resumption |

`Run` and `Idle` replace `Live.end`, so:
- these can't be represented:
  - an idle subagent
  - an idle named background agent
  - an idle workflow
- an idle teammate's time is held once

`AgentRole` gives `type` to a subagent only, and `toolUse` to no teammate.
`NamedAgent` has a name, so the marks and lines need no check.
The types of other concepts are unchanged.

## 2. State machines

### 2.1 An agent's progress message

The state is `Agent.run` of the agent's card in `Agents`.
"Stalled" is a working agent with no event for 2 minutes, or 10 minutes with an open step.
It is computed for the text and the board, not stored.

```mermaid
stateDiagram-v2
  [*] --> working: start, or the first event of an ID without a card
  working --> working: step, report, message
  working --> idle: a teammate's stop
  idle --> idle: a newer stop of the teammate, since refreshed
  idle --> working: a newer start, step, report or message
  working --> ended: stop of a subagent or a named agent, shutdown, a teammate's API error, task, last detach, hub stop, 23 hours after the post
  idle --> ended: shutdown, a teammate's API error, task, last detach, hub stop, 23 hours after the post
  ended --> [*]: a newer event of the agent posts a new card, working, as for a subagent (R9)
```

| From | Event | Role | Condition | To | Progress message |
|---|---|---|---|---|---|
| no card | any | any | | working | posted live, priority -1 |
| ended | `start` | subagent | | working, a new card | posted, as on master |
| ended | any | named, teammate | `at` newer than `end.at`, and not the `stop` that `end.awaitsStop` | working, a new card, then the event | posted live, priority -1 |
| ended | any | named, teammate | `at` not newer, or the `stop` that `end.awaitsStop` | unchanged; `awaitsStop` cleared by the stop | its text posted unless repeated |
| working, idle | any | named, teammate | the card posted 23 hours or more before `at` | working, a new card, then the event | posted live, priority -1 |
| working | `step`, `report`, `message` | any | | working | edited as new, at most every 5 s |
| idle | `start`, `step`, `report`, `message` | teammate | `at` newer than `since` | working, `startedAt` its `at` | edited as new, at most every 5 s |
| idle | `start`, `step`, `report`, `message` | teammate | `at` not newer | unchanged | its text posted unless repeated |
| ended | `step`, `report`, `stop` | subagent | | ended | none, as on master |
| working, idle | `stop` | teammate | `at` newer than `startedAt` or `since` | idle since `at` | edited in place |
| working | `stop` | subagent, named | `at` newer than `startedAt` | ended `completed` at `at` | edited, as new, live off |
| working, idle | `shutdown` | teammate | | ended `completed` at `at`, `awaitsStop` | edited, as new, live off |
| working | `stop` with an `error` other than `rate_limit` | teammate | `at` newer than `startedAt` | ended `failed` at `at`, result the error's first line | edited, as new, live off; no note, no marked text |
| working | `stop` with the `error` `rate_limit` | teammate | `at` newer than `startedAt` | idle since `at`, `alerted` | edited in place; the note, priority 1, unless `alerted`; no marked text |
| working, idle | `teammateFailure` at another API error | teammate | `at` newer than `startedAt` or `since` | ended `failed` at `at`, result the reason | edited, as new, live off; no note |
| working, idle | `teammateFailure` without an API error in the transcript | teammate | `at` newer than `startedAt` or `since` | ended `failed` at `at`, result the reason | edited, as new, live off; the note, priority 1 |
| working, idle, not `alerted` | `teammateFailure` at a usage limit | teammate | | `alerted` | the note, priority 1 |
| ended `failed`, or `alerted` at a usage limit | `teammateFailure` | teammate | | unchanged | no note |
| working, idle | `task` | any | `at` newer than `startedAt` or `since` | ended with its status and figures | edited, as new, live off |
| ended | `task` | any | | ended, its figures added, keeping its end's time | edited, as new |
| working, idle | last detach, hub stop | any | | ended `stopped` | edited |
| working, idle | 23 hours after its post | any | | ended `stopped` | edited, as on master |

Pseudocode of `Agents`:

```
newest(id) ← the newest agent card with id
newer(c, at) ← at ≥ c.startedAt while working, at ≥ c.run.since while idle, at ≥ c.run.end.at once ended
live(): cards not ended
working(): cards working
has(id): newest(id) is not none
start(id, start, at, ends):
  a ← newest(id)
  a is a named agent or a teammate, and continues(a, at, ends)
    → (a idle, not ends, newer(a, at) → run ← working, startedAt ← at, alerted cleared)
      (a ended, newer(a, at) → awaitsStop cleared); return a
  a is a working subagent → return a
  else → push a new card: run working, startedAt, lastEventAt and postedAt at; prune; return it
continues(a, at, ends) ← a ended ? not newer(a, at) or (ends and a.run.end.awaitsStop) : at - a.postedAt < liveLineMs
step(id, step, at): a ← newest(id), working; none → nothing; master's step with at
newText(id, text):
  a ← newest(id), a named agent or a teammate; none → none
  text blank → none
  result ← text; return a
repeats(id, text): newest(id).result?.trim() = text.trim()
report(id, text): a ← newest(id), working; none → nothing; text not empty → result ← text          (master)
fail(id, reason, at):
  a ← newest(id), not ended, newer(a, at); none → none
  result ← reason; run ← ended failed at at; return a
stop(id, text, at):
  a ← newest(id), not ended, newer(a, at); none → none
  a is a teammate → run ← idle since at; open emptied
  else → text not empty → result ??= text; run ← ended completed at at
  return a
shutdown(id, at): a ← newest(id), a teammate not ended → run ← ended completed at at, awaitsStop; return a
task(end, at): c ← the newest card of end.toolUse; c not ended and not newer(c, at) → none; else master's, on run
endAll(at): every live card → ended stopped at at
named(ref): the newest named agent or teammate whose name in lower case equals ref in lower case, or whose id equals ref
prune: drop the oldest ended subagent or workflow while more than 100 of them ended
```

Pseudocode of the hub: `Session.onAgents`, before the first await of `Session.turn`.
`at` is the request's `at`, else now:

```
onAgents(event, task, workflow, at):
  workflow → postCard(agents.workflow(workflow, at))
  event → onAgent(event, at, now)
  ended ← task ? agents.task(task, at) : none
  ended is a workflow → readWorkflow, then showCard; another ended card → showCard
  return ended is not none

onAgent(event, at, now):
  {id, agent} ← event
  ends ← stop or shutdown in event
  begun ← agent is a named agent or a teammate, or start in event, or no card has id
    ? agents.start(id, agent, at, ends)
    : none
  begun and begun.item is none → postCard(begun)
  card ← changeAgent(event, at) ?? begun
  card → showCard(card, now)

changeAgent(event, at):
  start    → none
  step     → agents.step(id, step, at); none
  report   → postMarked(id, report); agents.report(id, report); none
  message  → message.toAgent and agent has a name → postBetween(agent.name, message.toAgent, message)
             else → postMarked(id, message.text)
             none
  shutdown → agents.shutdown(id, at)
  stop     → error and a teammate → stopAtError(id, name, the first line of stop, error, at)
             else → (not agents.repeats(id, stop) → postMarked(id, stop)); agents.stop(id, stop, at)

stopAtError(id, name, reason, error, at):
  error ≠ "rate_limit" → agents.fail(id, reason, at)
  t ← agents.stop(id, "", at); none or t.alerted → t
  t.alerted ← true; post teammateStopLine(name, reason), small, priority 1; return t

turn(request):
  owned ← onAgents(agent, task, workflow, at ?? now)
  failed ← teammateFailure ? await failTeammate(teammateFailure, at ?? now) : none
  note posted when not failed, (not owned, or alert) and not (peer and agents.named(peer)); the rest as on master

failTeammate({name, reason}, at):
  t ← agents.named(name), a teammate; none → none
  t ended failed → t
  error ← lastApiError(t.transcript)
  error = "rate_limit" → (t.alerted ? t : (t.alerted ← true; none))
  f ← agents.fail(t.id, reason, at); f → showCard(f, now)
  return error ? f : none

afterAnswer: the reminder held while agents.working() is not empty

readAgents:
  tokens of each live card, as on master
  a live card posted 23 hours ago → ended stopped
  showCard of every card

showCard(card, now):
  text ← cardText(card, now)
  skip when card.item is none, text = card.sent, or the card is not ended and now - card.sentAt < 5 s
  updateItem(item, text, live: not ended, priority -1, asNew: not idle)

postMarked(id, text):
  a ← agents.newText(id, text); none → nothing
  mark ← "*@" + viewName(a.name) + ":* "
  post(textParts(text, none, mark), each part mark + part, priority -1), a refusal as Claude's text

postBetween(from, to, message):
  post(small("@" + viewName(from) + " → @" + viewName(to) + ": " + summary of message), priority -1),
    a refusal as a note
```

`cardText` of an agent:
- the title of section 0
- ended: the title with `STATUS M:SS · N steps · X tokens`, then `shortened(firstLine(result))`
- idle: the title, then the idle line
- working: as on master

`agentsLine(cards, now)`:

```
working ← the working cards; none, and no working agent of a workflow → none
names ← viewName(name) of each working named agent and teammate, in card order
counted ← the working subagents + the working agents of workflows
parts ← [
  ...names,
  counted > 0 ? "N agent(s) working" : none,
  stalls among working agents as on master,
  the workflows' phases as on master,
]
"🤖 " + parts joined by " · "; with no names and nothing counted, the parts without 🤖, as on master
```

## 3. Flows

An agent at work, its message and the end of its turn:

```mermaid
sequenceDiagram
  participant N as reviewer
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  N->>H: SubagentStart
  Note over H: the record: taskKind in_process_teammate, name reviewer
  H->>S: POST /turn agent {id, agent: teammate reviewer, start}
  S->>K: 🤖 @reviewer · TASK, live, priority -1
  N->>H: PreToolUse and PostToolUse with agent_id
  H->>S: POST /turn agent {id, agent, step}
  S->>K: progress message edited as new, at most every 5 s
  N->>H: PostToolUse SendMessage to team-lead, success
  H->>S: POST /turn agent {id, agent, message}, in full
  S->>K: *@reviewer:* TEXT, priority -1
  N->>H: SubagentStop, last_assistant_message
  H->>S: POST /turn agent {id, agent, stop}, in full
  S->>K: *@reviewer:* RESULT, priority -1, unless it equals TEXT
  S->>K: progress message edited in place: idle since HH:MM UTC
```

A restart of the service (D32):

```mermaid
sequenceDiagram
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  Note over S: the service starts again; no card
  H->>S: POST /turn agent {id, agent: teammate reviewer, step}
  S->>K: 🤖 @reviewer · TASK, live, from the record
```

A person's message to an agent, passed on by Claude (D35):

```mermaid
sequenceDiagram
  participant A as alice
  participant K as core of Claude
  participant S as service, Session
  participant P as session server
  participant L as Claude, the lead
  participant H as hook turn
  participant R as reviewer
  A->>K: reply to *@reviewer:* TEXT, or @reviewer explain xyz
  K->>S: newChatItems
  S->>P: attach line {prompt}, as on master
  P->>L: notifications/claude/channel
  alt a name that looks misspelt
    L->>K: Claude's answer: who was meant?
  else
    L->>H: PreToolUse SendMessage to reviewer
    H->>S: POST /turn step → @reviewer: SUMMARY
    S->>K: the step line → @reviewer: SUMMARY
    L->>R: SendMessage
  end
```

A teammate's turn that ends at an API error (D33, section 9, check 12):

```mermaid
sequenceDiagram
  participant R as reviewer
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  R->>H: StopFailure {agent_id, error, last_assistant_message}
  H->>S: POST /turn agent {id, agent, stop: TEXT, error}
  alt error rate_limit
    S->>K: progress message idle; ⛔ Teammate "reviewer" stopped: TEXT, priority 1, once
  else another error
    S->>K: progress message ❌ with the first line of TEXT
  end
  Note over S: the lead's prompt with the failed idle notification, before or after, posts no second note
```

## 4. Protocol and API

### 4.1 Socket protocol

`protocolVersion` stays 1.
The new fields of `TurnRequest` are optional.
The agent events changed shape: each has `agent`, the record, and `start` is `true`.
No release sends agent events: `TurnRequest` of 0.3.1 has none, so the version needs no change.

`POST /turn`, sent by `hook turn`:
- as the agent's hooks:
  - `agent` with `agent`, the record, at every event
  - `agent.start: true`
  - `agent.message`
  - `agent.shutdown`
  - `agent.report` and `agent.stop` in full
  - `agent.stop` with `error` at a teammate's StopFailure
- at UserPromptSubmit, beside its note:
  - `peer`, of a peer prompt
  - `teammateFailure`, of a teammate's failed idle notification

### 4.2 Channel

Lines inserted into `channelInstructions`, as approved (D35):
- before the goal paragraph, which starts with ``A member can give you a goal with /goal.``
- with an empty line before and after them

```
A message that starts with your agents' `@names`, or replies to an agent's post, is for those agents: send it to them.
If a name looks misspelt, ask.
```

### 4.3 Posts in the session group

| Post | Text | Small | Priority |
|---|---|---|---|
| progress message, working | `🤖 @NAME · DESCRIPTION`, then `N steps · X tokens · M:SS · now: STEP` | yes | -1, as new |
| progress message, idle | `🤖 @NAME · DESCRIPTION`, then `idle since HH:MM UTC · N steps · X tokens` (D29) | yes | -1, in place |
| progress message, ended | `🤖 @NAME · DESCRIPTION · ✅ M:SS · N steps · X tokens`, then the result's first line; `❌` failed, with a teammate's API error as the result, `⏹️` stopped | yes | -1, as new |
| marked message | `*@NAME:* TEXT`, the mark bold, on every part | no | -1 |
| Claude's message to an agent | the step line `→ @TO: SUMMARY`, TO an agent of the session | yes | -1 |
| an agent's message to another | `@FROM → @TO: SUMMARY` (D29), TO an agent of the session, with a card or without one | yes | -1 |
| stops | master's notes at a usage limit, `⛔ Agent "…" stopped: REASON`, `⛔ Teammate "NAME" stopped: REASON` (D33); the latter also for a teammate without a card | yes | 1 |

### 4.4 Calls to the core

| Call | Use |
|---|---|
| `apiSendMessages([Group, groupId], parts, live)` | every post of 4.3, by `Session.post` |
| `apiUpdateChatItem(Group, groupId, item, {type: "text", text}, live, -1, asNew)` | progress messages: `asNew` false while idle |

## 5. Storage

Nothing new is stored (D32).
The cards are kept in the service's memory, as on master.

A restart of the service ends every live progress message with ⏹️, as on master (`Hub.stop`, `endLive`).
An agent's next event posts its card again from its record (section 0).

A new Claude Code process of the session, as after `claude --resume`:
- the last detach of the earlier process ended the progress messages with ⏹️, as on master
  (`onAttach` of `service.ts`, `endLive`)
- the cards stay

## 6. Changes by module

### `src/protocol.ts`

Declarations:
- `AgentRole`
- `AgentStart`
- `AgentEvent`
- `AgentChange`
- `AgentMessage`
- `TeammateFailure`
- `TurnRequest`

Change: section 1.

### `src/claude-code.ts`

Declarations:
- `lastApiError`
- `tailLines`
- `lastUsage`

Changes:
- the error type of a teammate's last API error
- the tail read shared with `lastUsage`

### `src/messages.ts`, `src/hook.ts`, `src/hub.ts`

1. Declarations:
   - `firstLine`
   - `shortened`
   - `maxNote`
   - `liveLineMs`

   Change: moved to `messages.ts`, exported.
2. Declarations:
   - `stopMark`
   - `usageLimit`
   - `teammateStopLine`

   Changes:
   - moved to `messages.ts`, exported
   - `teammateNote` replaced by `teammateStopLine`, so `recordKind` reads a failed idle notification once

### `src/hook.ts`

1. Declarations:
   - `AgentRecord`
   - `agentRecord`
   - `agentEvent`
   - `agentChange`
   - `messageOf`
   - `eventFields`

   Changes:
   - the record at every event of an agent
   - `agentStart` and `agentStep` replaced
   - the role of section 0
   - `report`, `stop` and `message` in full
   - `SendMessage` of an agent: no step
   - a teammate's StopFailure: its `stop` with `error`, in place of the session's `failure`
2. Declarations:
   - `stepOf`
   - `stepText`
   - `sessionAgents`
   - `recipientOf`

   Changes:
   - `SendMessage`: `→ @TO: SUMMARY` for an agent of the session's records
   - `toAgent` of an agent's message (section 0)
3. Declarations:
   - `PromptKind`
   - `recordKind`
   - `teammateFailure`
   - `teammateStop`

   Changes:
   - `peer` of a peer prompt
   - `teammateFailure` beside the stop line of a failed idle notification
   - a teammate's message gets no note
   - `idleNotification` removed

### `src/agents.ts`

Declarations:
- `Live`
- `Run`
- `Idle`
- `Agent`
- `NamedAgent`
- `Workflow`
- `Agents`
- `cardText`
- `agentText`
- `workflowText`
- `agentsLine`

Change: section 2.1.

### `src/hub.ts`

Declarations:
- `Session.onAgents`
- `onAgent`
- `changeAgent`
- `stopAtError`
- `failTeammate`
- `readAgents`
- `showCard`
- `postMarked`
- `postBetween`
- `turn`
- `afterAnswer`
- `textParts`

Change: 2.1.

### `src/session.ts`

Declaration: `channelInstructions`.

Change: 4.2.

### Docs

| File | Declaration | Change |
|---|---|---|
| `spec/api.md` | new anchor `named-agents` | the posts of 4.3, the channel lines |
| `spec/architecture.md` | the rows of the changed declarations | anchor `agents-agents` |
| `spec/flows.md` | `## 45. Named agents in the session group` | the flows of section 3 |
| `REFERENCE.md` | new `### Named agents` after `### Goals` | what the group shows, how to write to an agent through Claude |
| `REFERENCE.md` | `### Sessions and their groups` | the board's names of working agents |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the tests and checks of section 7 |

Each new declaration in `src/` gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks.

## 7. Tests

`npm test` in the package runs the unit tests.
CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`).
The hub's tests are in `sessions.test.ts`, `describe("named agents")`, with `FakeChat` of `test/unit/fixtures.ts`.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R2 | `session.test.ts` | tells Claude in the channel instructions, before the goals, to send a message for its agents to them | the lines of 4.2 in `instructions` |
| R5 | review | the diff changes no file outside `packages/simplex-chat-mcp` and `plans/` | `git diff --stat` of the pull request |
| R6, R10 | `sessions.test.ts` | posts an agent's message to team-lead or to * and its report in full as *@NAME:* TEXT, silent, every part of a long text marked, and the result of its turn unless it repeats its last text | `*@reviewer:* …` priority -1; two marked parts within the message limit; the repeated result not posted |
| R10, D14 | `sessions.test.ts` | posts an agent's message equal to its last posted text again | two marked posts |
| R6, R10 | `sessions.test.ts` | posts no note for a named agent's peer prompt, and keeps it for an unnamed subagent and for another session | the notes |
| R7 | `agents.test.ts`, `sessions.test.ts` | the subagent tests of master, with the record at each event: an unnamed subagent's report and stop post no marked message, and its card keeps its report over its stop's text | the card texts of master; no marked post |
| R8 | `hook.test.ts` | sends the stop note of a teammate's failed idle notification without a line of its message, with the teammate's name and reason, and no note for a teammate's message | request bodies |
| R8, D33 | `sessions.test.ts` | shows a teammate's API error in its own progress message with ❌ and posts no alert, and keeps the alert for a usage limit, read from the teammate's transcript, and for a teammate without a progress message | the notes; the card's text |
| R8, D33 | `sessions.test.ts` | ends a teammate's progress message with ❌ and posts the alert for a failed idle notification without an API error in its transcript | the note, priority 1; the card's text |
| R8, D33 | `hook.test.ts` | send a teammate's StopFailure as its stop with the error type, and the session's failure for another agent's | request bodies |
| R8, D33 | `sessions.test.ts` | ends a teammate's progress message with ❌ at its StopFailure, keeps it idle with one alert at a usage limit, and posts neither its error as its message nor a second note for its failed idle notification, before or after it | the notes; the card's text; `run` |
| R9 | `agents.test.ts` | shows a named agent and a teammate with @NAME, an idle teammate with idle since HH:MM UTC without a clock or a stall, and an ended one with ✅ and the first line of its last text | `cardText` |
| R9 | `agents.test.ts` | resumes an idle teammate at a newer event on the same card, keeps it at an older one and at a stop, refreshes since at a newer stop, and starts a new card for one posted 23 hours earlier | `run`; the card returned by `start` |
| R9 | `agents.test.ts` | starts a new card for a named agent or a teammate whose card ended, at any newer event, as for a subagent, and keeps the ended card at an older event and at the one turn end that follows a teammate's shutdown | the card returned by `start` |
| R9, D33 | `sessions.test.ts` | posts a new progress message for a finished named agent resumed by a newer event, and for a teammate's turn end after its message was closed at 23 hours, and none for a turn end after a shutdown | the posted cards |
| R9 | `sessions.test.ts` | edits an idle teammate's progress message in place and a working one as new | `updatePriorities` `asNew` |
| R9, D32 | `sessions.test.ts` | posts a named agent's progress message at its first event in a session without its card, as after a restart of the service | the posted card |
| R10 | `hook.test.ts` | sends the lead's SendMessage step as → @NAME: SUMMARY to a named agent or a teammate of the session's records, by name in any letter case or ID, and as 🔧 SendMessage to another recipient, as a session, or for a structured message | the step texts |
| R10 | `hook.test.ts` | sends a teammate's start with its role and name and the record at each event, its SendMessage as message without a step, with the name of a recipient that is another agent of the records, its approved shutdown as shutdown, nothing for another structured message, its report and stop in full, and nothing for an agent without a record | request bodies |
| R10 | `sessions.test.ts` | posts an agent's message to another agent of the session as @FROM → @TO: SUMMARY, also when that agent has no card (D29) | the post |
| R14, D34 | `agents.test.ts` | names the working named agents and teammates, then counts the working subagents and the agents of workflows, and names or counts no idle teammate, also not as stalled | `agentsLine`: `🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled 2:10`, and `🤖 topics-plan` with an idle teammate beside it |
| R14, D34 | `sessions.test.ts` | shows the working named agents by name in the session's board message | `boardSession().text` |
| R15 | `agents.test.ts` | finds a named agent or a teammate by its name in any letter case and by its ID, the newest of a name, also after it ended, and no subagent | `named` |
| goal plan D9 | `sessions.test.ts` | holds the reminder while a named agent or a teammate works, and not while a teammate is idle | `↻` posts |

Tests of master that change with the rules above:

| File | `it` of master | Change |
|---|---|---|
| `hook.test.ts` | send the start of a subagent ... and nothing for a teammate or without a record | the record in `agent`; a teammate's record sends a start with role `teammate` |
| `hook.test.ts` | send a subagent's tool uses as its steps, its hand-back as its report and its stop with the first line of its answer | the record at each event; the report and the stop in full |
| `hook.test.ts` | send a one-line note of each kind of Claude Code's own prompt ... | `peer` beside the notes of the peer prompts |
| `hook.test.ts` | send a note of a teammate's message with its sender and summary ... | no note for a teammate's message |
| `hook.test.ts` | send the stop of a teammate from its failed idle notification as the note ... followed by the line of its message | the stop line alone, with `teammateFailure` |
| `hook.test.ts` | send the end of the Monitor tool as a step in background ... a subagent's monitor (from master after the merge) | the subagent's event with its record |
| `sessions.test.ts` | posts a silent live message of a subagent at its start ...; shows the working subagents ...; posts a stop line with priority 1 ... | the record in each `agent` event |
| `agents.test.ts` | each `it` | the record and `run` in place of `end` |

The end-to-end harness runs the hooks and the session server without Claude Code.
The engine's part is checked in a real session, as new last checks of `TESTING.md`, "Checks in a real session":

1. Ask Claude to start a teammate `reviewer` that reads a file and reports to Claude.
   The group shows:
   - `🤖 @reviewer · …`, edited with its steps
   - its message in full as `@reviewer: …`, the mark bold
   - then `idle since HH:MM UTC`
2. Reply to that message:
   - Claude sends it to reviewer, with the step `→ @reviewer: …`
   - reviewer's answer is posted as `@reviewer: …`

   `@reviwer hi`: Claude asks whom you meant.
3. Ask Claude to start a named background agent:
   - at its end, `✅` and its result
   - `@NAME continue` reaches it through Claude, with a new progress message

   Ask Claude to shut reviewer down:
   - its progress message ends with `✅`
   - `@reviewer hi` resumes it through Claude, with a new progress message working
4. Ask Claude to start an unnamed background subagent: its progress message is `🤖 TYPE · DESCRIPTION`, as on master.
5. With reviewer idle, stop the service, `kill $(cat /tmp/simplex-mcp-test/service.lock)`:
   - reviewer's progress message ends with `⏹️`
   - after the service starts again, reviewer's next event posts a new progress message `🤖 @reviewer`
6. A teammate's turn that ends at an API error:
   - its progress message ends with ❌ and the error, with no alert and no `⛔ Claude Code stopped` line
   - at a usage limit, one alert and the message idle

   A teammate stopped from the terminal in its turn shows idle.

## 8. Order of work

One pull request, `mcp: named agents in session groups`, from `ep/named-agents`, on master, as one topic.
Each commit passes `npm test` and `tsc` of `-p .` and `-p test`.
Its content against master, by part:

### Plan

Content: the plan folder, parts 1 to 3.

### Progress messages

Content:
- `protocol.ts`: roles and events
- `hook.ts`: records at each event and a teammate's StopFailure
- `agents.ts`:
  - runs
  - resumption
  - idle state
  - cards
  - names and the board's names of working agents
- the hub's cards
- a teammate's errors
- the 23-hour rule
- the goal's reminder
- in `messages.ts`:
  - `firstLine`
  - `shortened`
  - `liveLineMs`
  - `stopMark`
  - `usageLimit`
  - `teammateStopLine`

Tests: R7, R8, R9, R14, R15, D32, D33, D34, goal plan D9.

### Messages and results

Content:
- `hook.ts`:
  - messages
  - shutdown
  - texts in full
  - `peer`
  - notes
  - the lead's `SendMessage` step to an agent of the session's records
- the hub's marked messages and lines between agents

Tests: R6, R10.

### Messages to agents

Content: the two lines of the channel instructions.

Tests: R2, D35.

### Docs

Content:
- `spec/`
- `REFERENCE.md`
- `TESTING.md`

Tests: `spec.test.ts`.

The branch's history also holds the plugin's own delivery of members' messages, built before D35 and removed by it.

## 9. Checks

What the design depends on in Claude Code.

A probe in a real session can't run on the build machine:
its managed settings refuse `--plugin-dir` (`disableSideloadFlags`).
So the results below are read from the code, by byte offset, not recorded in a session:
- Claude Code 2.1.311, `/usr/local/bin/claude`
- on 2026-12-07 and 2026-12-08

The checks of section 7 record them in a real session after the merge.

### Check 8: task notifications of in-process teammates, and the hooks of a kill

Result, read from the code on 2026-12-08: no notification.

- A kill:
  - marks the teammate's task `killed` with `notified: true`
  - aborts its lifecycle controller, not the controller of its current work (`f$n`, offset 256960569)
- A shutdown:
  - marks it `completed` with `notified: true`
  - puts `teammate_terminated` in the lead's inbox (offset 276032800)
- The runner leaves a turn at its next streamed event when the lifecycle is aborted
  (offset 272560000, `lifecycle aborted`), as at Esc (`current work aborted`).
- The closed turn's `finally` runs SubagentStop without `last_assistant_message`,
  because its completion flag is set only when the query ends or a SubagentStop ran
  (`runAgent cleanup`, offsets 256654890, 256656670, 256657446).

So:
- a teammate killed in its turn goes idle on its card, as at Esc
- one killed while idle runs no hook

The plugin ends a teammate's card at its approved `shutdown_response`.

### Check 9: the error type of a teammate's API error

Result, read from the code: the teammate's transcript.

- Its last `assistant` entry has `isApiErrorMessage` and `error`, `rate_limit` for a usage limit,
  as a subagent transcript on this machine shows (`"error":"rate_limit"`, `"apiErrorStatus":429`).
- The failed idle notification carries only the text (`OHe` and `izs`, offset 253260438).

### Check 12: the hooks of a teammate's turn that ends at an API error

Result, read from the code on 2026-12-08:
- The query loop returns `{reason: "api_error"}` after `uze`, the StopFailure runner, and before the stop hooks
  (offset 257513695).
- `uze`:
  - skips only an isolated agent context (`Os`, which `isIsolated` names at offset 250568341)
  - builds the input with `tf`, which adds `agent_id` and `agent_type` (offset 251843438)
- `runAgent` sets its completion flag when the query ends, so its cleanup runs no SubagentStop (offset 256656670).

Observed on this machine, in session 4 (`9527ede7`):
- API errors of agents on 2026-12-08:
  - 02:47:44
  - 02:47:49
  - 02:48:23
  - 02:52:19
- each has a `session 4 stop rate_limit` line in `service.log` about 3.5 s later, two per pair of agents

So:
- a teammate's API error comes as StopFailure with its `agent_id`
- master posts it as the session's `⛔ Claude Code stopped` line

The plugin now sends a teammate's to its card.
