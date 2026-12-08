# Named agents in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Parts 1 and 2 decide every item; the owner's answers to Q21 to Q23 are D31 to D33. An independent review of the code on 2026-12-08 found details that this part had missed or got wrong; the details that follow from parts 1 and 2 are in section 0, marked "review of 2026-12-08".

Code is in `packages/simplex-chat-mcp`, read at master `32095e85f`, which has `ep/plugin-goal` (#8479) merged. The API of the hooks module is read from the declarations of Claude Code 2.1.311 (`claude-code.d.ts` of its skill `plugin-authoring`, early access, D17). The hook inputs of named agents are the facts of `plans/2026-11-14-mcp-teammate-profiles.md` on the branch `ep/mcp-teammate-steps`, recorded with Claude Code 2.1.325:

| Fact | What it states |
|---|---|
| 3 | `subagents/agent-ID.meta.json` beside the session's transcript: `agentType`, `name`, `description`, `taskKind`, `teamName`, `color`, `toolUseId` |
| F1 | a teammate: SubagentStart with `agent_type` equal to its name; its tool hooks with its `agent_id`, `SendMessage` included; SubagentStop at the end of each of its turns, with `last_assistant_message`; a record with `taskKind` `in_process_teammate`; an approved shutdown is its PostToolUse of `SendMessage` with `type` `shutdown_response` and `approve` true; its message reaches the lead without a UserPromptSubmit hook |
| F2 | a named background agent: its report is its `SubagentHandback` call, before SubagentStop, and reaches the lead as a prompt of origin `peer` with `handback` |

What these sources do not state is recorded in a real session before the code that depends on it: section 9.

## 0. Details decided in this part

| Detail | Decision | Follows from |
|---|---|---|
| role of an agent | read from its record: `taskKind` `in_process_teammate` → teammate, named by the record's `name`, else `agent_type`; another `taskKind` → no agent, as on master; a non-blank `name` → named agent; else unnamed subagent | R7, R9, facts 3, F1 |
| the record at each event | read at every hook event of an agent, as at SubagentStart on master: up to 20 reads 100 ms apart at SubagentStart, one read at every other event; an event without a record sends nothing | D32 |
| names in posts | `@` and `viewName(name)` in progress titles, marks and lines between agents | R10, R11 |
| title of a progress message | `🤖 @NAME · DESCRIPTION` for a named agent and a teammate; `🤖 TYPE · DESCRIPTION` for a subagent, as on master | D13, R7 |
| idle line | `idle since HH:MM UTC · N steps · X tokens`, HH:MM of `Idle.since` | D13, D29 |
| edits of a progress message | master's: at most every 5 s while not ended, priority -1; in place while idle, else as new | D13, R9 |
| order of an agent's events | by the request's `at`, the start of the hook's process; "newer" is at or after; a start, step, report or message newer than an idle teammate's `since` resumes it in its card; a stop or a shutdown resumes none; a stop, a failure and a task end of a card not ended apply only when newer than the card's `startedAt`, or `since` while idle | R9; `hooks.json`: the agents' hooks run `async` |
| a resumed agent | any event newer than the end of a named agent's or a teammate's ended card starts a new card, as master does for a resumed subagent, a turn end included, so a teammate resumed by a message that answers with text alone gets a card; except the one turn end that follows a teammate's shutdown, the end of the turn that approved it (`End.awaitsStop`) | R9 "as subagents"; review of 2026-12-08 |
| a card 23 hours old | master's rule ends every card not ended 23 hours after its post, `⏹️`; every event of a named agent or a teammate after that, a turn end and a shutdown included, starts a new card, and so does an event whose `at` is 23 hours after the post of a card not ended | D33 "the agent's next event"; review of 2026-12-08 |
| a card at a first event | an event of an ID without a card starts a card from the event's record, for every role | D32 |
| cards kept | named agents' and teammates' cards for the service's life; ended subagents and workflows, the newest 100, as on master | R15 |
| the result in a progress message | `shortened(firstLine(result))` | R9 |
| texts of the hook | a report, a turn's result and a message in full, cut at 250,000 characters (`cut`) | D14 |
| marked message | `*@NAME:* TEXT`, the mark bold; every part of a long text marked, each cut to fit with its mark; priority -1 | D5, D14, R10 |
| a repeated text | a text of a named agent or a teammate equal, trimmed, to its `result` is not posted | D14 |
| the session's agents | the named agents and teammates of the records `subagents/agent-ID.meta.json` beside the session's transcript, read by the hook at each `SendMessage` of the lead or of an agent; a recipient is one of them when `to` is its ID or its name in any letter case | R2, R10, D29, D32: the posts name only the session's named agents and teammates; review of 2026-12-08 |
| an agent's message | to another agent of the session, with a card or without one: `@FROM → @TO: SUMMARY`, small, priority -1; to any other recipient, the lead's `team-lead` and `*` included: a marked message | D14, D29, R10 |
| SUMMARY | the message's `summary`, else its first line, `shortened` | D14 |
| Claude's message to an agent | the step line of the lead's `SendMessage` is `→ @TO: SUMMARY` when `to` is an agent of the session, TO its name, and SUMMARY is not empty; else master's `🔧 SendMessage`, so a session's or an unnamed subagent's name is in no post | R10 |
| the plugin's own send | Claude Code runs `$.session.send` as a `SendMessage` tool use with the hooks (section 9); its step, an ID that starts with `toolu_plugin_` and a message that starts with the module's first line, is not posted | R10 |
| approval of the plugin's send | the module asks `$.tool.check` for each `SendMessage` first, and sends only at `allow`; `ask`, `deny` or a rejected check counts as a refused send, so the module never waits for a dialog, and Claude gets the message (D17, D27); in auto mode Claude Code's check answers `ask` for the classifier, so there Claude passes every message on, with a turn; a send without the check in auto mode can open a dialog (section 9, check 11), so this is the owner's question (Q24 in `questions.md`) | D17, D27; review of 2026-12-08 |
| an agent's `SendMessage` | no step; at its PostToolUse with success: `message` for a non-blank string, `shutdown` for `shutdown_response` with `approve` true, in `message` or in the input; nothing for another structured message | F1 |
| stops | master's notes at a usage limit: `⛔ Agent "…" stopped: REASON` of a task notification, `⛔ Teammate "NAME" stopped: REASON`, both priority 1; a teammate's StopFailure, which Claude Code runs with its `agent_id` in place of SubagentStop at a turn that ends at an API error (section 9, check 12), and its failed idle notification, read by the lead's prompt hook, end its card `❌` with REASON, the error's first line, as its last line, and post no note, no marked text of the error and no `⛔ Claude Code stopped` line; at a usage limit, an API error of type `rate_limit`, the card goes idle and the note is posted once (`Agent.alerted`), whichever of the two comes first; a teammate without a card keeps the note; a teammate killed in its turn runs SubagentStop without a text, as at Esc, and goes idle; one killed while idle runs no hook (section 9, check 8) | D33 |
| notes of agents' prompts | a teammate's message gets no `✉️ Message from NAME` note, as its text is posted in full; the note of a peer prompt is not posted when its sender, `origin.from` else `origin.name`, is a named agent or a teammate with a card | D14, R10; F2 |
| leading names | the grammar of 4.4; an unquoted name ends before its trailing punctuation, as the core's mention (`displayNameTextP_`, `splitPunctuation` in `Markdown.hs`); names compared in lower case | D15, D21, R11: a leading name reads as the core reads a mention; review of 2026-12-08 |
| order of the checks of one leading name | a mention, then a named agent or teammate with a card, then a member's or Claude's name, else unknown | R11, D18, D21, D30 |
| an unknown leading name | the message goes to Claude, as on master, also beside an agent's name; the plugin posts nothing | R16, D31 |
| the agents of a replied post | the names of the first line of the replied item when Claude's core sent it, `quotedItem.chatDir` `groupSnd` with an `itemId`, by `postNames` (4.4), as written, without a lookup | R2, D23, D32 |
| edits | an edit of a message routed to Claude or to agents is routed by its new text when the text changed, as master passes edits | D23 |
| a message for agents | master's prompt line with `to`, the agents' names; not in `pushed`, so it is quoted by no answer and replaces no goal reminder; in `prompted`, for its edits; no resumption of a blocked or paused goal | D17, D23, D27 |
| `forwarded to` | `forwarded to @A, @B`, small, priority -1, quoting the message, once the line is written; `Session N is not running.` while Claude Code is not attached, as on master | D8, D25 |
| the hooks module | handles `prompt.submit` of origin `channel` whose text starts with the plugin's channel tag with `to`: sends the agent's text to each name, in order, by `$.session.send` after `$.tool.check` allows it; once every agent got it, appends Claude's copy by `$.session.append` and drops the prompt; else passes the prompt on with a context line (4.5) | D17, D20, D27 |
| the drop's reason | `forwarded to @A, @B`, which Claude Code shows in the terminal | D8 |
| Claude's copy in the transcript | a user row whose text starts with the copy's first line (4.5) is no prompt in the hook's reading of the transcript | D20 |
| goal reminders | held while a card is working; an idle teammate holds none | D9 and D34 of `plans/2026-12-06-plugin-goal` |
| the board | `agentsLine`: `🤖`, then the names of the working named agents and teammates, `viewName` of each, in the order of their cards, then `N agents working` of the working subagents and the working agents of workflows, then the stalls among all working agents and the workflows' phases, as on master; all joined by ` · `, as `🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled 2:10 · ⚙️ review-changes Verify 3/8` | R14, D34 |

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

// protocol.ts: service → session server

export interface AttachLine {
  prompt?: {text: string; from: string; item: number; file?: string; replyTo?: {item?: number; from?: string}; edited?: boolean; to?: [string, ...string[]]}
  permission?: {requestId: string; behavior: "allow" | "deny"}
  tools?: ApprovedTool[]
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

// hub.ts

type Addressing =
  | {to: "claude"}
  | {to: "agents"; names: [string, ...string[]]}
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
function forwarded(tool: string, id: string, fields: {[field: string]: unknown}): boolean
function teammateFailure(text: string): TeammateFailure | undefined
function isPrompt(entry: TranscriptEntry): boolean

// claude-code.ts
export function lastApiError(path: string): Promise<string | undefined>

// messages.ts, moved from hook.ts and hub.ts
export function firstLine(text: string): string
export function shortened(note: string): string
export const liveLineMs: number

// control.ts
export function leadingNames(text: string): string[]
export function postNames(text: string): string[]
class Control {
  isMemberName(name: string): boolean
}

// hub.ts
class Session {
  private onAgents(event: AgentEvent | undefined, task: TaskEnd | undefined, workflow: WorkflowRun | undefined, at: number): boolean
  private onAgent(event: AgentEvent, at: number, now: number): void
  private changeAgent(event: AgentEvent, at: number): Agent | undefined
  private failTeammate(failure: TeammateFailure, at: number): Promise<Agent | undefined>
  private postMarked(id: string, text: string): void
  private postBetween(from: string, to: string, message: AgentMessage): void
  private route(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: "message" | "edit"): Promise<void>
  private addressing(item: T.ChatItem, text: string): Addressing
  private deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind, to?: [string, ...string[]]): Promise<boolean>
}
function textParts(text: string, quote?: Parameters<typeof fitsMessage>[2], mark?: string): string[]

// session.ts
function channelNotification(line: AttachLine): {method: string; params: {[key: string]: unknown}} | undefined

// hooks/delivery.ts, the hooks module
export function register(on: On): void
```

`On`, `Engine` and `Submitted` of `hooks/delivery.ts` declare the part of Claude Code's API that the module uses, with the shapes of `claude-code.d.ts` 2.1.311: `on("prompt.submit", ($, e, next) => …)` with `e.text`, `e.origin` and `e.context`, answered by `next(e)`, `next({...e, context})` or `{drop}`; `$.session.send({to, text})` resolving `{isDelivered: true}` or `{isDelivered: false, reason}`; `$.session.append({message: {type: "user", content: [{type: "text", text}]}})` resolving `{message, uuid}` or `{deny}`; `$.tool.check({tool: "SendMessage", input: {to, message}})` resolving `{decision: "allow" | "ask" | "deny", reason?}`. The module imports no file: the npm package ships `hooks` without `src`, and an import of `hooks/` by `src/` would move the build from `dist/` to `dist/src/`, as `tsconfig.json` sets no `rootDir`.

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
| `AttachLine.prompt.to` | the agents of `Addressing`, each once, in the order of the leading names or of the replied post's names |
| `Idle.since` | the `at` of the teammate's newest stop |
| `Agent.result` | a subagent's report, else the first text of its stop, as on master; a named agent's or teammate's last posted text |
| `Agent.startedAt` | its start, or its last resumption |
| `Addressing.names` | the card's name of each leading agent name; the names of the replied post, as written |

`Run` and `Idle` replace `Live.end`, so an idle subagent, an idle named background agent and an idle workflow can't be represented, and an idle teammate's time is held once. `AgentRole` gives `type` to a subagent only, and `toolUse` to no teammate. `NamedAgent` has a name, so the marks and lines need no check. The types of other concepts are unchanged: a prompt for Claude and a message for agents are one `AttachLine.prompt`, which has `to` for agents.

## 2. State machines

### 2.1 An agent's progress message

The state is `Agent.run` of the agent's card in `Agents`. "Stalled" is a working agent with no event for 2 minutes, or 10 minutes with an open step; it is computed for the text and the board, not stored.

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
| working, idle | `teammateFailure`, not a usage limit | teammate | `at` newer than `startedAt` or `since` | ended `failed` at `at`, result the reason | edited, as new, live off; no note |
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
  text blank, or text.trim() = a.result?.trim() → none
  result ← text; return a
report(id, text): a ← newest(id), working; none → nothing; text not empty → result ← text          (master)
fail(id, reason, at): a ← newest(id), not ended, newer(a, at); none → none; result ← reason; run ← ended failed at at; return a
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

Pseudocode of the hub, `Session.onAgents`, before the first await of `Session.turn`, with `at` the request's `at`, else now:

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
  begun ← agent is a named agent or a teammate, or start in event, or no card has id ? agents.start(id, agent, at, ends) : none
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
             else → postMarked(id, stop); agents.stop(id, stop, at)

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
  lastApiError(t.transcript) = "rate_limit" → (t.alerted ? t : (t.alerted ← true; none))
  f ← agents.fail(t.id, reason, at); f → showCard(f, now); return f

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
  post(small("@" + viewName(from) + " → @" + viewName(to) + ": " + summary of message), priority -1), a refusal as a note
```

`cardText` of an agent: the title of section 0; ended: the title with `STATUS M:SS · N steps · X tokens`, then `shortened(firstLine(result))`; idle: the title, then the idle line; working: as on master.

`agentsLine(cards, now)`:

```
working ← the working cards; none, and no working agent of a workflow → none
names ← viewName(name) of each working named agent and teammate, in card order
counted ← the working subagents + the working agents of workflows
parts ← [...names, counted > 0 ? "N agent(s) working" : none, stalls among working agents as on master, the workflows' phases as on master]
"🤖 " + parts joined by " · "; with no names and nothing counted, the parts without 🤖, as on master
```

### 2.2 Addressing

A message's route has no state of its own: `route` reads the message, the cards and the members. A reaction and a deletion are handled as on master: a reaction to an agent's post reaches Claude only (D22).

Pseudocode, on the delivery chain (`Session.queue`):

```
route(ci, text, member, file, replyTo, kind):
  isUser(member) → return
  addressing(ci.chatItem, text):
    claude → prompt(ci, text, member, file, replyTo, kind), as master's pass
    agents → deliver(ci, text, member, file, replyTo, kind, names)
             → post(small("forwarded to " + "@A, @B"), priority -1, quoting the message), a refusal as a note

pass: route in place of prompt
onUpdate, in master's queue: earlier ← prompted.get(item); earlier ≠ text → route(ci, text, member, none, replyTo(ci), "edit")

addressing(item, text):
  names ← leadingNames(text)
  names is empty → posted ← quoted item of Claude ? postNames(its text) : []; posted not empty ? {agents, posted, each once} : {claude}
  found ← []
  for name of names, compared in lower case:
    item.mentions has name         → next
    a ← agents.named(name)         → add a.name to found once; next        (D30: an agent before a member of its name)
    control.isMemberName(name)     → next
    else                           → return {claude}                       (D31)
  found not empty ? {agents, found} : {claude}

deliver(..., to):
  as on master; when to is given: the line {prompt: {..., to}}, no entry in pushed; prompted gets the text
```

```mermaid
flowchart TD
  M["a message, or an edit by its new text"] --> L{"leading names"}
  L -- "none" --> R{"a reply to a post of Claude whose first line names agents?"}
  R -- "yes" --> A["the post's names"]
  R -- "no" --> C["Claude, as on master"]
  L -- "each: mention, named agent, member or Claude, else unknown (D30)" --> U{"an unknown name among them?"}
  U -- "yes (D31)" --> C
  U -- "no" --> F{"an agent among them?"}
  F -- "yes" --> A
  F -- "no" --> C
  A --> D["the prompt line with to, then forwarded to (D8, D26, D30)"]
```

### 2.3 The hooks module

Each `prompt.submit` is handled on its own; the module keeps no state.

```mermaid
stateDiagram-v2
  [*] --> passed: no channel tag of the plugin with to
  [*] --> sending: the channel tag with to
  sending --> sending: $.tool.check allows the next name, then $.session.send to it
  sending --> appending: every name delivered
  sending --> refused: a name refused or rejected, or its check not allow
  appending --> dropped: the copy stored
  appending --> refused: the copy denied or rejected
  refused --> [*]: next with the context line of 4.5
  dropped --> [*]: drop, forwarded to @A, @B
  passed --> [*]: next(e)
```

Pseudocode:

```
register(on): on("prompt.submit", hook)

hook($, e, next):
  to ← e.origin.kind = "channel" ? the names of `to` of the channel tag that starts e.text : none
  to is none → return next(e)
  refused ← []
  for name of to:
    v ← await $.tool.check({tool: "SendMessage", input: {to: name, message: agentText(e.text)}})
    r ← v.decision = allow ? await $.session.send({to: name, text: agentText(e.text)}) : {isDelivered: false, reason: v.reason ?? v.decision}
        a rejection of either as {isDelivered: false, reason: its message}
    r not delivered → refused += {name, reason}
  refused empty → c ← await $.session.append(copy of e.text), a rejection as {deny: its message}
                  c has no deny → return {drop: "forwarded to @A, @B"}
  return next({...e, context: [...(e.context ?? []), passOn(to, refused, c?.deny)]})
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
  Note over S: @reviewer now reaches reviewer; before, it reached Claude (D31)
```

A person's message to an agent, sent:

```mermaid
sequenceDiagram
  participant A as alice
  participant K as core of Claude
  participant S as service, Session
  participant P as session server
  participant M as hooks module
  participant R as reviewer
  participant L as Claude, the lead
  A->>K: reply to *@reviewer:* TEXT, or @reviewer explain xyz
  K->>S: newChatItems
  Note over S: pass, queue, route, addressing: agents, by the leading name or by the first line of the replied post
  S->>P: attach line {prompt: {text, from, item, file?, replyTo?, to: [reviewer]}}
  S->>K: forwarded to @reviewer, small, priority -1, quoting the message
  P->>M: notifications/claude/channel, meta to "reviewer"
  Note over M: prompt.submit, origin channel
  M->>M: $.tool.check of SendMessage to reviewer: allow
  M->>R: $.session.send({to: "reviewer", text}), isDelivered true; its hook steps not posted
  M->>L: $.session.append, a user row with Claude's copy
  M-->>M: {drop: "forwarded to @reviewer"}
```

Claude Code refuses a send, as after Esc in the terminal (D17), or refuses the copy (D27):

```mermaid
sequenceDiagram
  participant M as hooks module
  participant L as Claude, the lead
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  M->>M: $.tool.check: ask or deny; or $.session.send: isDelivered false, reason; or $.session.append: deny
  M->>L: next(e), the prompt with the context line of 4.5
  L->>L: a turn; after a refused send: SendMessage to reviewer
  L->>H: PreToolUse SendMessage
  H->>S: POST /turn step → @reviewer: SUMMARY
  S->>K: the step line → @reviewer: SUMMARY
```

A Claude Code without the hooks module gives Claude the channel prompt with `to`, and Claude passes it on, as its instructions state (4.2).

A misspelt name (D31):

```mermaid
sequenceDiagram
  participant A as alice
  participant K as core of Claude
  participant S as service, Session
  participant P as session server
  participant L as Claude, the lead
  A->>K: @reviwer what about Android?
  K->>S: newChatItems
  Note over S: addressing: an unknown name, claude
  S->>P: attach line {prompt: {...}}, as on master
  P->>L: notifications/claude/channel
  alt the agent is clear to Claude
    L->>L: SendMessage to reviewer; the step line → @reviewer: SUMMARY
  else Claude asks who was meant, and alice edits the name
    A->>K: edit: @reviewer what about Android?
    K->>S: chatItemUpdated
    Note over S: onUpdate, route, addressing: agents
    S->>P: attach line {prompt: {..., edited: true, to: [reviewer]}}
  end
```

## 4. Protocol and API

### 4.1 Socket protocol

`protocolVersion` stays 1. The new fields are optional. A session server of master passes a prompt line with `to` as a prompt without `to`, and Claude answers it as any message.

| Route, line | Field | Sender |
|---|---|---|
| `POST /turn` | `agent` with `agent`, the record, at every event; `agent.start: true`; `agent.message`; `agent.shutdown`; `agent.report` and `agent.stop` in full | `hook turn`, the agent's hooks |
| `POST /turn` | `peer` | `hook turn`, UserPromptSubmit of a peer prompt, beside its note |
| `/attach` line | `{prompt: {..., to}}` | `Session.deliver` for a message to agents |

### 4.2 Channel

| Method | Param | Value |
|---|---|---|
| `notifications/claude/channel` | `meta.to` | `prompt.to`, joined with `, `, for a prompt with `to` |

Paragraph inserted into `channelInstructions` before the goal paragraph, which starts with ``A member can give you a goal with /goal.``, with an empty line before and after it, as approved (D31):

```
Members can write to your named agents and teammates:
- A message that starts with `@NAME` (one or more names of your agents), or that replies to an agent's message in the group, goes to those agents. The plugin sends it to them itself. You get a copy marked as already delivered: do not pass it on.
- When the plugin cannot send it, you get the message with the agents' names to pass it on: send it to them.
- A message that starts with an `@name` of no agent and no member comes to you. It may be a misspelt agent's name: ask who was meant, or pass it on when the agent is clear.
- Your agents' messages are posted in the group as `@NAME: …`.
```

### 4.3 The hooks module

File: `hooks/delivery.ts`, named in `hooks/hooks.json` as `"modules": ["./delivery.ts"]` beside `"hooks"`, the form that Claude Code 2.1.311 writes itself. It is shipped as source, in the package's `hooks` folder, imports no file, and Claude Code loads it as TypeScript.

| Event, call | Use |
|---|---|
| `prompt.submit` | the hook of 2.3; a prompt of another origin, or without the plugin's channel tag with `to`, is passed on unchanged |
| `$.tool.check({tool: "SendMessage", input: {to: name, message}})` | before each send; a verdict other than `allow`, or a rejection, is a refused send, so the module never waits for an approval |
| `$.session.send({to: name, text})` | the agent's text of 4.5, to each name of `to`, in order; Claude Code resumes a stopped teammate or a finished named agent |
| `$.session.append({message: {type: "user", content: [{type: "text", text}]}})` | Claude's copy of 4.5, once every agent got the message, without a turn (D20) |

The channel tag is the one that `pushedIn` of `hub.ts` reads: `<channel source="plugin:simplex:simplex" ATTRIBUTES>` on the text's first line; `to` is its attribute `to="A, B"`, split at `, `.

### 4.4 Leading names and the names of a post

`leadingNames(text)` returns the names at the start of the text, without `@` and quotes:

```
names     = space* name (separator name)* end-of-names
name      = "@" ( "'" quoted "'" | word )
quoted    = one or more characters other than "'" and a line break
word      = one or more characters other than white space, ",", ":", "@" and "'"
separator = ("," | ":")? space+  |  ("," | ":") followed by "@"
end-of-names = ("," | ":")? (space | the end of the text)
```

As a pattern: `/^\s*(?:@(?:'[^'\n]+'|[^\s,:@']+)(?:[,:]?\s+|[,:](?=@)|[,:]?$))+/`, its names by `/@(?:'([^'\n]+)'|([^\s,:@']+))/g`. A word's trailing Unicode punctuation, `/\p{P}+$/u`, is not part of its name, as the core's `splitPunctuation` drops it from a mention; a quoted name keeps it.

| Text | Names |
|---|---|
| `@reviewer explain xyz` | `reviewer` |
| `@alice @reviewer, check it` | `alice`, `reviewer` |
| `@reviewer,@tester run it` | `reviewer`, `tester` |
| `@'Jane Doe' look` | `Jane Doe` |
| `@reviewer: done?` | `reviewer` |
| `What did @reviewer find?` | none |
| `@reviewer's report` | none |
| `@reviewer! check`, `@reviewer. please check`, `@reviewer? ok` | `reviewer` |
| `@'tester!' run` | `tester!` |

`postNames(text)` returns the names of the agents of a post of the plugin, without `@` and quotes, read from the text up to its first line break, in the forms of 4.6:

```
post      = marked | progress | arrow | between | forwarded
marked    = "*" name ":*"
progress  = "!- 🤖 " name (" · " | "!")
arrow     = "!- → " name ": "
between   = "!- " name " → " name ": "          its names: the second only
forwarded = "!- forwarded to " name (", " name)* "!"
name      = "@" ( "'" quoted "'" | word )
quoted    = one or more characters other than "'" and a line break
word      = one or more characters other than white space, ",", ":", "@", "'", "!" and "*"
```

| First line | Names |
|---|---|
| `*@reviewer:* Two issues in hub.ts` | `reviewer` |
| `*@'code reviewer':* Two issues` | `code reviewer` |
| `!- 🤖 @reviewer · Review the diff!` | `reviewer` |
| `!- 🤖 @reviewer!` | `reviewer` |
| `!- → @tester: Run the snapshot tests 1.2 s!` | `tester` |
| `!- @reviewer → @tester: Run the snapshot tests!` | `tester` |
| `!- forwarded to @reviewer, @tester!` | `reviewer`, `tester` |
| `!- 🤖 general-purpose · Explore the code!` | none |
| `!- ⛔ Teammate "tester" stopped: You've hit your weekly limit!` | none |

`Control.isMemberName(name)`: a current member of the group (`memberCurrent`), or Claude's own membership, with that display name in lower case.

### 4.5 Texts of the hooks module

The agent's text, sent by `$.session.send`: the line `A member of the SimpleX group of this session wrote to you:`, then the prompt's text as Claude Code has it, the channel tag included:

```
A member of the SimpleX group of this session wrote to you:
<channel source="plugin:simplex:simplex" from="alice" item="36921" reply_to="36918" reply_to_from="Claude" file="/home/u/.simplex-mcp/_sessions/ID/files/group/41.png" to="reviewer">
> Two issues in hub.ts: the…
Is the second one covered by a test?
</channel>
```

Claude's copy, appended by `$.session.append`: the line `The SimpleX plugin sent this message to the agents in its to attribute. Do not pass it on.`, then the prompt's text. `isPrompt` of `hook.ts` reads a user row that starts with this line as no prompt.

The context line of a prompt passed on, with A the names that got the message and R those refused with their reasons:

| Case | Context line |
|---|---|
| a refused or rejected send, or a check other than `allow` | `The plugin could not send this message to R (REASON; …). Send it to them.` and, when A is not empty, ` It was sent to A.`; REASON a check's reason, else its verdict |
| a denied or rejected copy | `The plugin sent this message to A. Do not pass it on.` |

### 4.6 Posts in the session group

| Post | Text | Small | Priority | Quote | Its agents, by `postNames` |
|---|---|---|---|---|---|
| progress message, working | `🤖 @NAME · DESCRIPTION`, then `N steps · X tokens · M:SS · now: STEP` | yes | -1, as new | none | the agent |
| progress message, idle | `🤖 @NAME · DESCRIPTION`, then `idle since HH:MM UTC · N steps · X tokens` (D29) | yes | -1, in place | none | the agent |
| progress message, ended | `🤖 @NAME · DESCRIPTION · ✅ M:SS · N steps · X tokens`, then the result's first line; `❌` failed, with a teammate's API error as the result, `⏹️` stopped | yes | -1, as new | none | the agent |
| marked message | `*@NAME:* TEXT`, the mark bold, on every part | no | -1 | none | the agent |
| Claude's message to an agent | the step line `→ @TO: SUMMARY`, TO an agent of the session | yes | -1 | none | TO |
| an agent's message to another | `@FROM → @TO: SUMMARY` (D29), TO an agent of the session, with a card or without one | yes | -1 | none | TO |
| forwarded | `forwarded to @A, @B` | yes | -1 | the message | A, B |
| stops | master's notes at a usage limit, `⛔ Agent "…" stopped: REASON`, `⛔ Teammate "NAME" stopped: REASON` (D33); the latter also for a teammate without a card | yes | 1 | none | none |
| not running | `Session N is not running.` | no | 1 | the message | none |

### 4.7 Calls to the core

| Call | Use |
|---|---|
| `apiSendMessages([Group, groupId], parts, live)` | every post of 4.6, by `Session.post`; a quote the core refuses is dropped, as on master |
| `apiUpdateChatItem(Group, groupId, item, {type: "text", text}, live, -1, asNew)` | progress messages: `asNew` false while idle |
| `apiListMembers(groupId)` | the members' names of `isMemberName`, from `Control.refreshMembers`, as on master |

## 5. Storage

Nothing new is stored (D32). The cards are kept in the service's memory, as on master. A restart of the service ends every live progress message with ⏹️, as on master (`Hub.stop`, `endLive`); an agent's next event posts its card again from its record (section 0). A new Claude Code process of the session, as after `claude --resume`: the last detach of the earlier process ended the progress messages with ⏹️, as on master (`onAttach` of `service.ts`, `endLive`); the cards stay; `@NAME` reaches the agent through `$.session.send`, and Claude Code resumes it from its transcript, or refuses, and Claude then passes the message on (D17).

## 6. Changes by module

| File | Declaration | Change |
|---|---|---|
| `src/protocol.ts` | `AgentRole`, `AgentStart`, `AgentEvent`, `AgentMessage`, `TeammateFailure`, `TurnRequest`, `AttachLine` | section 1 |
| `src/claude-code.ts` | `lastApiError`, `tailLines`, `lastUsage` | the error type of a teammate's last API error; the tail read shared with `lastUsage` |
| `src/messages.ts`, `src/hook.ts`, `src/hub.ts` | `firstLine`, `shortened`, `maxNote`, `liveLineMs` | moved to `messages.ts`, exported |
| `src/hook.ts` | `AgentRecord`, `agentRecord`, `agentEvent`, `agentChange`, `messageOf`, `eventFields` | the record at every event of an agent; `agentStart` and `agentStep` replaced; the role of section 0; `report`, `stop` and `message` in full; `SendMessage` of an agent: no step; a teammate's StopFailure: its `stop` with `error`, in place of the session's `failure` |
| `src/messages.ts`, `src/hook.ts`, `src/hub.ts` | `stopMark`, `usageLimit`, `teammateStopLine` | moved to `messages.ts`, exported; `teammateNote` replaced by `teammateStopLine`, so `recordKind` reads a failed idle notification once |
| `src/hook.ts` | `stepOf`, `stepText`, `forwarded`, `sessionAgents`, `recipientOf` | `SendMessage`: `→ @TO: SUMMARY` for an agent of the session's records; no step for the hooks module's own send; `toAgent` of an agent's message (section 0) |
| `src/hook.ts` | `PromptKind`, `recordKind`, `teammateFailure`, `teammateStop` | `peer` of a peer prompt; `teammateFailure` beside the stop line of a failed idle notification; a teammate's message gets no note; `idleNotification` removed |
| `src/hook.ts` | `isPrompt` | a user row that starts with the first line of Claude's copy (4.5) is no prompt |
| `src/agents.ts` | `Live`, `Run`, `Idle`, `Agent`, `NamedAgent`, `Workflow`, `Agents`, `cardText`, `agentText`, `workflowText`, `agentsLine` | section 2.1 |
| `src/control.ts` | `leadingNames`, `postNames`, `Control.isMemberName` | 4.4 |
| `src/hub.ts` | `Session.onAgents`, `onAgent`, `changeAgent`, `stopAtError`, `failTeammate`, `readAgents`, `showCard`, `postMarked`, `postBetween`, `turn`, `afterAnswer` | 2.1 |
| `src/hub.ts` | `Addressing`, `Session.pass`, `onUpdate`, `route`, `addressing`, `deliver`, `textParts` | 2.2 |
| `src/session.ts` | `channelNotification`, `channelInstructions` | 4.2 |
| `hooks/delivery.ts` | new | 2.3, 4.3, 4.5 |
| `hooks/hooks.json` | `modules` | `["./delivery.ts"]` |
| `test/tsconfig.json` | `include` | `../hooks/**/*` |
| `test/unit/spec.test.ts` | the files of `// spec:` lines | `src/*.ts` and `hooks/*.ts` |
| `spec/api.md` | new anchors `named-agents`, `addressing` | the posts of 4.6, addressing, `to`, the channel paragraph, the hooks module |
| `spec/architecture.md` | the rows of the changed declarations; plugin files | anchors `agents-agents`, `control-leadingnames`, `control-postnames`, `hub-session-addressing`, `hooks-delivery`; the hooks module in the system diagram |
| `spec/flows.md` | `## 45. Named agents in the session group` | the flows of section 3 |
| `REFERENCE.md` | new `### Named agents` after `### Goals`; `### Sessions and their groups` | what the group shows, how to address an agent, a misspelt name, Claude's copy, a refused send; the board's names of working agents |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the tests and checks of section 7 |

Each new declaration in `src/` and `hooks/` gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks.

## 7. Tests

`npm test` in the package runs the unit tests; CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`). The hub's tests are in `sessions.test.ts`, `describe("named agents")`, with `FakeChat` of `test/unit/fixtures.ts`; the hooks module's in the new `test/unit/delivery.test.ts`, with a fake `$` that records `send` and `append` and a fake `next`.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R1, R11 | `sessions.test.ts` | passes a member's message that starts with @NAME of a named agent or a teammate, in any letter case, as a prompt line with to, and replies forwarded to @NAME, small and silent, quoting it | the line `{prompt: {..., to: ["reviewer"]}}`; the post |
| R2 | `sessions.test.ts` | passes a reply without leading names to the agents that the first line of the replied post of Claude names: a marked message and the second part of a long one, a progress message, a → line, a line between agents and a forwarded reply, to both agents of one of two | `to` of each line; a line without `to` for a reply to Claude's answer, to a member's message that starts with `*@reviewer:*`, and to a stop note |
| R2 | `commands.test.ts`, `describe("postNames")` | reads the names of the second table of 4.4 | the names |
| R2, D32 | `sessions.test.ts` | passes a reply to an agent's post to that agent in a session without cards, as after a restart of the service | `to` of the line |
| R4 | `sessions.test.ts` | passes a reaction to an agent's post to Claude only | a line with the emoji, without `to` |
| R4 | `sessions.test.ts` | receives the file of a message to an agent and puts its path in the line (D22) | `file` of the line |
| R4 | `sessions.test.ts` | replies Session N is not running to a message for an agent while Claude Code is not attached, and posts no forwarded reply | the post, priority 1, quoting the message |
| R4, D27 | `sessions.test.ts` | keeps a blocked goal blocked at a message to agents, adds no entry that an answer quotes, and resumes it at a message to Claude | no `▶️ Goal resumed` after the line with `to`; the next answer's quote |
| R4 | `delivery.test.ts` | sends the agent's text to each agent of to in order, appends Claude's copy, and drops the prompt with forwarded to @A, @B | `send` calls; one `append`; the drop |
| R4, D17 | `delivery.test.ts` | checks each send before it and sends nothing to an agent whose send Claude Code would ask about or deny, or when the check rejects, and passes on the prompt with the context line | `check` calls; `send` calls; the context |
| R4 | `sessions.test.ts` | passes nothing to agents for User's post of a terminal prompt that starts with an agent's name | no line; no post |
| R4 | `delivery.test.ts` | passes on a prompt of another origin, of another channel, and without to, unchanged | `next(e)`; no `send` |
| R4, D17 | `delivery.test.ts` | passes on the prompt with the context line of a refused or rejected send, naming the agents that got it, and appends no copy | the context; no `append` |
| R4, D27 | `delivery.test.ts` | passes on the prompt with the context line of a denied or rejected copy | the context |
| R4 | `session.test.ts` | sends to of a prompt line as the channel's meta to, and has the paragraph of 4.2 before the goal paragraph (D31) | `meta.to`; `instructions` |
| R5 | review | the diff changes no file outside `packages/simplex-chat-mcp` and `plans/` | `git diff --stat` of the pull request |
| R6, R10 | `sessions.test.ts` | posts an agent's message to team-lead or to * and its report in full as *@NAME:* TEXT, silent, every part of a long text marked, and the result of its turn unless it repeats its last text | `*@reviewer:* …` priority -1; two marked parts within the message limit; the repeated result not posted |
| R6, R10 | `sessions.test.ts` | posts no note for a named agent's peer prompt, and keeps it for an unnamed subagent and for another session | the notes |
| R7 | `agents.test.ts`, `sessions.test.ts` | the subagent tests of master, with the record at each event: an unnamed subagent's report and stop post no marked message, and its card keeps its report over its stop's text | the card texts of master; no marked post |
| R8 | `hook.test.ts` | sends the stop note of a teammate's failed idle notification without a line of its message, with the teammate's name and reason, and no note for a teammate's message | request bodies |
| R8, D33 | `sessions.test.ts` | shows a teammate's API error in its own progress message with ❌ and posts no alert, and keeps the alert for a usage limit, read from the teammate's transcript, and for a teammate without a progress message | the notes; the card's text |
| R8, D33 | `hook.test.ts` | send a teammate's StopFailure as its stop with the error type, and the session's failure for another agent's | request bodies |
| R8, D33 | `sessions.test.ts` | ends a teammate's progress message with ❌ at its StopFailure, keeps it idle with one alert at a usage limit, and posts neither its error as its message nor a second note for its failed idle notification, before or after it | the notes; the card's text; `run` |
| R9 | `agents.test.ts` | shows a named agent and a teammate with @NAME, an idle teammate with idle since HH:MM UTC without a clock or a stall, and an ended one with ✅ and the first line of its last text | `cardText` |
| R9 | `agents.test.ts` | resumes an idle teammate at a newer event on the same card, keeps it at an older one and at a stop, refreshes since at a newer stop, and starts a new card for one posted 23 hours earlier | `run`; the card returned by `start` |
| R9 | `agents.test.ts` | starts a new card for a named agent or a teammate whose card ended, at any newer event, as for a subagent, and keeps the ended card at an older event and at the one turn end that follows a teammate's shutdown | the card returned by `start` |
| R9, D33 | `sessions.test.ts` | posts a new progress message for a finished named agent resumed by a newer event, and for a teammate's turn end after its message was closed at 23 hours, and none for a turn end after a shutdown | the posted cards |
| R9 | `sessions.test.ts` | edits an idle teammate's progress message in place and a working one as new | `updatePriorities` `asNew` |
| R9, D32 | `sessions.test.ts` | posts a named agent's progress message at its first event in a session without its card, as after a restart of the service | the posted card |
| R10 | `hook.test.ts` | sends the lead's SendMessage step as → @NAME: SUMMARY to a named agent or a teammate of the session's records, by name in any letter case or ID, and as 🔧 SendMessage to another recipient, as a session, or for a structured message | the step texts |
| R10 | `hook.test.ts` | sends no step for the hooks module's own SendMessage, and a step for another plugin's and for Claude's passing on of the same text | the steps, with the text that the module's `register` sends |
| R10 | `hook.test.ts` | sends a teammate's start with its role and name and the record at each event, its SendMessage as message without a step, with the name of a recipient that is another agent of the records, its approved shutdown as shutdown, nothing for another structured message, its report and stop in full, and nothing for an agent without a record | request bodies |
| R10 | `sessions.test.ts` | posts an agent's message to another agent of the session as @FROM → @TO: SUMMARY, also when that agent has no card (D29) | the post; a reply to it passed to TO |
| R11 | `commands.test.ts`, `describe("leadingNames")` | reads the names of the first table of 4.4, an unquoted name without its trailing punctuation | the names |
| R11 | `sessions.test.ts` | addresses by leading names: a mention, a member's or Claude's name in any letter case, or no name to Claude; an agent with a member, Claude or a mention to the agent; a typed name of both an agent and a member to the agent; What did @reviewer find? to Claude (D30) | lines with and without `to` |
| R11, R16 | `sessions.test.ts` | routes an edit by its new text: @reviewer edited to @tester passes the new text to tester, marked edited; @reviwer, which reached Claude, edited to @reviewer passes it to reviewer; an unchanged text passes nothing | the lines |
| R11 | `sessions.test.ts` | counts a mention whose member left the group: @alice beside @reviewer reaches reviewer | a line with `to` |
| R16 | `sessions.test.ts` | passes a message with a leading name of no agent, no member and no mention to Claude, also beside an agent's name, and posts nothing | a line without `to`; no post |
| R14, D34 | `agents.test.ts` | names the working named agents and teammates, then counts the working subagents and the agents of workflows, and names or counts no idle teammate, also not as stalled | `agentsLine`: `🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled 2:10`, and `🤖 topics-plan` with an idle teammate beside it |
| R14, D34 | `sessions.test.ts` | shows the working named agents by name in the session's board message | `boardSession().text` |
| R15 | `agents.test.ts` | finds a named agent or a teammate by its name in any letter case and by its ID, the newest of a name, also after it ended, and no subagent | `named` |
| D20 | `hook.test.ts` | reads a row of Claude's copy, made by the hooks module, as no prompt, so the usage of a turn whose prompt is more than 1 MiB back is read from the turn's prompt | `usage` and `toolUses` |
| goal plan D9 | `sessions.test.ts` | holds the reminder while a named agent or a teammate works, and not while a teammate is idle | `↻` posts |
| hooks | `plugin.test.ts` | the existing test of `hooks.json`, with `modules` of `["./delivery.ts"]` | the file |
| core | `test/e2e/service.test.ts` | an owner's @reviewer message after a teammate's start reaches the attach stream as a prompt line with to, with forwarded to @reviewer posted, and @reviwer as a prompt line without to | real cores; the owner's view of the group |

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

The end-to-end harness runs the hooks and the session server without Claude Code. The engine's part is checked in a real session, as new last checks of `TESTING.md`, "Checks in a real session", with the plugin loaded by `--plugin-dir`:

1. Pack the plugin with `npm pack`, extract the archive into a new folder and run `claude plugin validate` on its `package` folder: it lists the module `./delivery.ts`, its hook `prompt.submit` and its calls `$.session.append`, `$.session.send` and `$.tool.check`, and reports no file it cannot load.
2. Ask Claude to start a teammate `reviewer` that reads a file and reports to Claude. The group shows `🤖 @reviewer · …`, edited with its steps; its message in full as `@reviewer: …`, the mark bold; then `idle since HH:MM UTC`.
3. Reply to that message. `forwarded to @reviewer` follows, small, and reviewer answers. While Claude is idle, Claude Code starts no turn: no opening message, no answer, the board stays `🔴 idle` (D20). Then ask Claude what you asked reviewer: Claude answers with the text.
4. The group shows no `→` line for the plugin's own delivery (R10); this check is the test of that rule. Ask Claude for a task with several tool calls, and reply to reviewer while Claude works: `forwarded to @reviewer` follows at once, and reviewer gets the message at Claude's next step, not at the end of Claude's turn.
5. `@reviwer hi`: Claude gets it, and asks who was meant or passes it on to reviewer. Edit it to `@reviewer hi`: forwarded to reviewer.
6. Press Esc in the terminal while Claude works, then `@reviewer hi`: when Claude Code refuses the send, Claude gets the message with the context line and passes it on; the group shows `forwarded to @reviewer`, then `→ @reviewer: …`.
7. Ask Claude to start a named background agent; at its end, `✅` and its result; `@NAME continue` resumes it, with a new progress message. Ask Claude to shut reviewer down: its progress message ends with `✅`; `@reviewer hi` resumes it, with a new progress message working.
8. Ask Claude to start an unnamed background subagent: its progress message is `🤖 TYPE · DESCRIPTION`, as on master.
9. With reviewer idle, stop the service, `kill $(cat /tmp/simplex-mcp-test/service.lock)`: reviewer's progress message ends with `⏹️`. After the service starts again, a reply to reviewer's earlier message is forwarded to reviewer, and its answer is posted as `@reviewer: …`, after a new progress message `🤖 @reviewer`.
10. Exit Claude Code and start it again with `claude --resume` in the same session. `@reviewer hi`: Claude Code resumes reviewer, with its answer, or refuses it, with Claude's turn and `→ @reviewer: …`.

## 8. Order of work

One pull request, `mcp: named agents in session groups, addressed by reply and @name`, from `ep/named-agents`, on master, as one topic. Each commit passes `npm test` and `tsc` of `-p .` and `-p test`:

| Commit | Content | Tests |
|---|---|---|
| 1 | the plan folder, parts 1 to 3 | |
| 2 | `mcp: progress messages of named agents and teammates`: `protocol.ts` roles and events, `hook.ts` records at each event, `agents.ts` runs, resumption, idle state, cards, names and the board's names of working agents, the hub's cards, the 23-hour rule and the goal's reminder, `firstLine`, `shortened` and `liveLineMs` moved | R7, R9, R14, R15, D32, D34, goal plan D9 |
| 3 | `mcp: named agents' messages and results in full`: `hook.ts` messages, shutdown, texts in full, `peer`, notes, the lead's `SendMessage` step; the hub's marked messages and lines between agents | R6, R8, R10 |
| 4 | `mcp: messages to named agents by reply and @name`: `leadingNames`, `postNames`, `isMemberName`, addressing, `route`, `deliver` with `to`, `forwarded to`, the channel's `to` and instructions, the hooks module, `modules` of `hooks.json`, `isPrompt`, the end-to-end test; on the evidence of section 9 | R1 to R4, R11, R16, D20, D27 |
| 5 | `mcp: document named agents`: `spec/`, `REFERENCE.md`, `TESTING.md` | `spec.test.ts` |
| 6 to 11 | the review's fixes, each with its tests and docs: the plugin's own send without a step and without a wait for approval; a leading name without trailing punctuation; a new card for a resumed or closed agent; a teammate's API error in its card; names in posts from the session's records; a test of User's message | 1, 3, 4, 5, 2, 7, 8 and 9 of the review |
| 12 to 15 | the second review's fixes: the module's calls inside its promise; a quoted leading name before punctuation; a teammate's StopFailure in its card and the shutdown's one turn end; the docs of auto mode, versions and kills | N3, N5, N6 and N7 of the second review |

After the merge and the box's sync, each Claude Code session is started again, so that Claude Code loads the hooks module.

## 9. Checks

What the design depends on in Claude Code. A probe in a real session can't run on the build machine, whose managed settings refuse `--plugin-dir` (`disableSideloadFlags`) and other modules than managed ones (`allowManagedModsOnly`). So the results below are read from the code of Claude Code 2.1.311, `/usr/local/bin/claude`, on 2026-12-07 and 2026-12-08, by byte offset, not recorded in a session; the checks of section 7 record them in a real session after the merge.

| # | Check | Result, read from the code |
|---|---|---|
| 1 | `prompt.submit` fires for the plugin's channel message | yes, when the message leaves Claude Code's queue: the channel handler enqueues `{mode: "prompt", value: tHt(server, content, meta), priority: "next", isMeta: true, origin: {kind: "channel", server}}` (offset 276064515); `prompt.submit` runs at once while Claude is idle, and during a turn at the fold, when the turn takes queued items between its steps (`Pa`, offset 257319200); during one long tool call of Claude the message waits for that call's end |
| 2 | `e.text` holds the channel tag with its attributes | yes: `<channel source="SERVER" KEY="VALUE"…>\nCONTENT\n</channel>`, each meta key matching `^[a-zA-Z_][a-zA-Z0-9_]*$` as an attribute, its value escaped (`tHt`, offset 262798856) |
| 3 | `{drop}` starts no turn | yes: at the fold the item leaves the queue as dropped; while idle the submission ends with `Prompt dropped by a hook: REASON`, kind `dropped_by_hook`, without a query (`u1n`, offset 257155553) |
| 4 | `$.session.send` by name reaches an idle teammate and resumes a finished named agent | yes, read 2026-12-08: `Pko` (offset 249251750) passes a string `to` unchanged to the `SendMessage` tool; its resolver `I7t` (offset 270734254) finds a teammate in the team's context, and a named agent in `agentNameRegistry`, which keeps a finished agent's name (no deletion; rebuilt from the transcript at `--resume`); `X` (offset 270743606) gives a finished agent `agent-stopped`, or `agent-evicted` once its task is gone, and the tool's delivery resumes both from the transcript (offsets 271256022, 271257819) |
| 5 | the row of `$.session.append` starts no turn | stated by `reference.md` 2.1.311, line 181, not traced in the code |
| 6 | the hooks module's send runs the plugin's hooks | yes, read 2026-12-08: `session.send` runs `Pko` with `s2`, `$.tool.call` (offsets 252423935, 252368066), which runs the tool through `lV` with the permission check, its PreToolUse hooks included (offset 252296500), under an ID `toolu_plugin_` and a UUID (offset 252135365); so `hook turn` gets its `SendMessage` and skips it (`forwarded`) |
| 7 | the permission of that `SendMessage` | read 2026-12-08: its `checkPermissions` (offset 271224200) allows a local recipient, answers `passthrough` "Message to another agent requires classifier review." in auto mode, and asks for a recipient on another machine under `isolatePeerMachines`; the module asks `$.tool.check` first, which runs no dialog and no classifier, and sends only at `allow` |
| 8 | task notifications of in-process teammates, and the hooks of a kill | no notification, read 2026-12-08: a kill marks the teammate's task `killed` with `notified: true` and aborts its lifecycle controller, not the controller of its current work (`f$n`, offset 256960569); a shutdown marks it `completed` with `notified: true` and puts `teammate_terminated` in the lead's inbox (offset 276032800). The runner leaves a turn at its next streamed event when the lifecycle is aborted (offset 272560000, `lifecycle aborted`), as at Esc (`current work aborted`); the closed turn's `finally` runs SubagentStop without `last_assistant_message`, because its completion flag is set only when the query ends or a SubagentStop ran (`runAgent cleanup`, offsets 256654890, 256656670, 256657446). So a teammate killed in its turn goes idle on its card, as at Esc, and one killed while idle runs no hook; the plugin ends a teammate's card at its approved `shutdown_response` |
| 9 | the error type of a teammate's API error | the teammate's transcript: its last `assistant` entry has `isApiErrorMessage` and `error`, `rate_limit` for a usage limit, as a subagent transcript on this machine shows (`"error":"rate_limit"`, `"apiErrorStatus":429`); the failed idle notification carries only the text (`OHe` and `izs`, offset 253260438) |
| 10 | `allowManagedModsOnly` and this plugin | read 2026-12-08: the policy refuses the hooks module of a plugin of the tier `user` at `plugin.register` (offset 278366000), and only the module: the plugin's other hooks are read apart (offset 252936400); a plugin that managed settings enable gets the tier `prepend` (`Cor`, offset 242835699), as the SimpleX plugin on this machine, enabled in `/etc/claude-code/managed-settings.d/product.json` |
| 11 | a send without `$.tool.check` in auto mode | read 2026-12-08: the check answers `ask` for the classifier (check 7), and such a send would wait for whatever the permission check gives: after 3 blocks in a row or 20 in a session (`CG={maxConsecutive:3,maxTotal:20}`, offset 249751819) auto mode opens a dialog; and it falls back to the permission dialog for a safety check that the classifier may not approve, an ask rule, the plan mode floor or the organization's ask ceiling (`tengu_auto_mode_fallback_to_ask`, offsets 251380528, 251381292), and for a tool that requires the person (offset 251381585). So the module keeps the check, and Claude passes every message on in auto mode (Q24) |
| 12 | the hooks of a teammate's turn that ends at an API error | read 2026-12-08: the query loop returns `{reason: "api_error"}` after `uze`, the StopFailure runner, and before the stop hooks (offset 257513695); `uze` skips only an isolated agent context (`Os`, which `isIsolated` names at offset 250568341) and builds the input with `tf`, which adds `agent_id` and `agent_type` (offset 251843438); `runAgent` sets its completion flag when the query ends, so its cleanup runs no SubagentStop (offset 256656670). Observed on this machine: in session 4 (`9527ede7`), each API error of an agent on 2026-12-08, at 02:47:44, 02:47:49, 02:48:23 and 02:52:19, has a `session 4 stop rate_limit` line in `service.log` about 3.5 s later, two per pair of agents. So a teammate's API error comes as StopFailure with its `agent_id`, and master posts it as the session's `⛔ Claude Code stopped` line; the plugin now sends a teammate's to its card |

The schema of `hooks/hooks.json` has `modules` from Claude Code 2.1.242, read in the npm packages `@anthropic-ai/claude-code-linux-x64` without running them, on 2026-12-08: every version from 2.1.214, the plugin's minimum, to 2.1.241 (2.1.230 is not published) builds the schema as a plain zod object `{description, hooks}`, which drops an unknown key, so these versions ignore `modules` and load the plugin's other hooks (2.1.214: `t$n().parse(n).hooks`); 2.1.242, 2.1.243, 2.1.246, 2.1.250 and 2.1.286 read `modules`, an array of one string. 2.1.244 is not published, and 2.1.245 was not read. 2.1.242 loads hook modules: its code has the hooks module that the engine loads from a plugin's folder (offset 167924050). The calls of the module, counted as strings in each package: `"tool.check"` in 2.1.276 and later, none in 2.1.260; `"session.send"` from 2.1.280, none in 2.1.278; `"session.append"` from 2.1.285, none in 2.1.284. So the module sends from 2.1.285. Before that, a call that Claude Code does not have rejects inside the module's promise and counts as a refused send, so Claude gets the message to pass on (D27, 2.3); in 2.1.280 to 2.1.284 the sends run before the copy's call rejects, and the context line names the agents that got it, `Do not pass it on.` The plugin keeps master's support of every Claude Code version, with no version gate (D27).
