# Named agents in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

The open questions are specified as parts 1 and 2 decide them, and with the recommended option where they do not: Q16 A; Q17 A; Q18, D14's line of a message between agents and the idle line as drawn in mockup 1-05 (B), and a message to all agents in full (A); Q19 A, which follows the owner's words of D21 and D26 where the details of part 1 differ. A line that depends on one of them names it, and the work it touches waits for its answer (section 8).

Code is in `packages/simplex-chat-mcp`, read at `3c83f23f3` of `ep/named-agents`, stacked on `ep/plugin-goal` (#8479). The API of the hooks module is read from the declarations of Claude Code 2.1.311 (`claude-code.d.ts` of its skill `plugin-authoring`, early access, D17). The hook inputs of named agents are the facts of `plans/2026-11-14-mcp-teammate-profiles.md` on the branch `ep/mcp-teammate-steps`, recorded with Claude Code 2.1.325:

| Fact | Hook input |
|---|---|
| 3 | `subagents/agent-ID.meta.json` beside the session's transcript: `agentType`, `name`, `description`, `taskKind`, `teamName`, `color`, `toolUseId` |
| F1 | a teammate: SubagentStart with `agent_type` equal to its name; its tool hooks with its `agent_id`, `SendMessage` included; SubagentStop at the end of each of its turns, with `last_assistant_message`; a record with `taskKind` `in_process_teammate`; an approved shutdown is its PostToolUse of `SendMessage` with `type` `shutdown_response` and `approve` true; its message reaches the lead without a UserPromptSubmit hook |
| F2 | a named background agent: its report is its `SubagentHandback` call, before SubagentStop, and reaches the lead as a prompt of origin `peer` with `handback` |

What neither source states is recorded in a real session before the commit that depends on it: checks 6, 9 and 10 of section 7.

## 0. Details decided in this part

| Detail | Decision | Follows from |
|---|---|---|
| role of an agent | read from its record at SubagentStart: `taskKind` `in_process_teammate` → teammate, named by the record's `name`, else `agent_type`; another `taskKind` → no agent, as on master; a non-blank `name` → named agent; else unnamed subagent | R9, R7, facts 3, F1 |
| names in posts | `@` and `viewName(name)` in every post: progress titles, marks, `→` lines, `⛔` lines, `forwarded to` and the question; `viewName` quotes a name with white space or a final punctuation mark, as the grammar of 4.5 reads it | R10, R11 |
| title of a progress message | `🤖 @NAME · DESCRIPTION` for a named agent and a teammate; `🤖 TYPE · DESCRIPTION` for a subagent, as on master | D13, R7 |
| idle line | `idle since HH:MM · N steps · X tokens`, as drawn; HH:MM in 24 hours, in the time zone of the service's machine (Q18) | D13, mockup 1-05, Q18 |
| clock of a working named agent | from its start, or from its last resumption | R9 |
| edits of a progress message | working: at most every 5 s, as new; idle: at once, in place; ended: at once, as new; all priority -1 | D13, R9 |
| a progress message the core no longer edits | for a named agent or a teammate, an edit refused with `invalidChatItemUpdate` or `chatItemNotFound` (`isRefusedEdit`) posts the message anew, then deletes the old item for everyone (`CIDeleteMode.Broadcast`), as the board deletes a message it replaces (`renderEntry` of `main-group.ts`); both items stay posts of the agent; the end after 23 hours stays for subagents and workflows only | R9, core: `memberEditTimeLimit`, `asNewItemTs` |
| order of an agent's events | by the request's `at`, the start of the hook's process, as master orders texts and steps; `Agent.changedAt` is the `at` of the event that last changed `run`; an older event changes no `run`: its text is posted unless it repeats, and its step is counted only on a working card | R9, R10; `hooks.json`: the agents' hooks run `async` |
| resumption | a start, a step, a report or a message newer than `changedAt` makes an idle or ended named agent or teammate working on its own progress message | D17, R9 |
| idle | each idle of a teammate that has not ended, newer than `changedAt`, sets `since` to its `at`, also when the teammate was idle: a message of the plugin wakes it without a step | D13, R9 |
| the result in a progress message | the first line of the agent's last text, cut at 200 characters | R9 |
| texts of the hook | a report, a message, a turn's result and an answer in full, cut at 250,000 characters (`cut`) | D14 |
| marked message | `*@NAME:* TEXT`, the mark bold, as D5's words and mockup 1-05 show it; the first part marked, every part with priority -1 | D5, D14, R10 |
| a repeated result | a turn's result equal, trimmed, to the agent's last posted text is not posted; nor is a message older than `changedAt` equal to the posted result | D14 |
| an agent's message | to the name or ID of another known named agent or teammate: `→ @TO: SUMMARY`, as D14 sets it (Q18); to any other recipient, the lead's `team-lead` and `*` included: a marked message (Q18) | D14, R10, Q18 |
| SUMMARY | the message's `summary`, else its first line, cut at 200 characters | D14 |
| the lead's message to an agent | its step line is completed as `→ @TO: SUMMARY`; a message to another recipient keeps its step line, as on master | R10 |
| structured messages | a teammate's approved shutdown ends it; other protocol frames post nothing | F1 |
| an agent's stop | `⛔ @NAME stopped: REASON`, small, priority 1; `⛔ @NAME stopped` when REASON is empty, as on master; the agent ends `failed`. A teammate: at its TeammateIdle, when the newest assistant entry of its transcript is an API error (`isApiErrorMessage`), REASON the first line of that entry's text; check 10 records it before commit 3. A named agent: at its task notification of a usage limit. A subagent: its stop note, as on master | D12, D14, R8; F1; `claude-code.d.ts`: `TeammateIdleHookInput` |
| notes of agents' prompts | `✉️ Message from NAME` of a teammate's message is no longer posted; the note of a peer prompt, `✉️ Message from NAME` or `📋 Report from subagent NAME`, is not posted when its sender, `origin.name` else `origin.from`, is a known named agent or teammate (`agents.named`), whose message or report is posted in full | D14, R10; F2 |
| leading names | the grammar of 4.5; names compared in lower case, by `toLowerCase` | D15, D21, R11 |
| order of the checks of one leading name | a mention, then a member's or Claude's name, then an agent, else unknown (Q19 A) | R11, D18, D21, Q19 |
| Claude named beside agents | a message whose leading names include an agent's and Claude's, by mention or by name: the agents get it, and Claude gets it as a prompt with `delivered_to`, in place of its copy (Q19 A) | D9, D21, D26, Q19 |
| a session with named agents | one named agent or teammate started since the service started and since the session's Claude Code process last changed (Q17 A) | R12, Q17 |
| close agents | edit distance of the names in lower case at most 2 and at most a third of the longer name, rounded up; or the typed name, of 3 characters or more, starts the agent's name | D16, D24 |
| the question | `@NAME is not an agent of this session. Did you mean @A?`; several names `@A, @B or @C`; the close agents, or every agent's newest name in the order of their starts; a reply to the held message, without a priority | D19, D24, D25 |
| a confirming reaction | 👍 or ✅ on the question, by any member who can send, with one close agent; no reaction on the question reaches Claude (Q16 A) | D24, Q16 |
| a held message ends | at its sending on, at its edit to Claude, at its deletion, or behind 100 newer held messages | R12, R13 |
| edits | an edit of a message routed to Claude, to agents or held is routed by its new text when the text changed | D23 |
| `forwarded to` | `forwarded to @A, @B`, small, as mockups 1-05 and 1-06 show it; the agents that got it, one reply per delivery, priority -1 | D8, D25 |
| deliveries | each delivery has a number in the session, `Delivery.id`; an edit of a message for agents is a new delivery; a report settles its own delivery only | D17, D23 |
| wait for the results | 30 s; an agent without a result counts as refused | D17 |
| Claude's copy | appended by the hooks module once every agent got the message; Claude Code's refusal of it is reported with the results, as `copyRefused`, and Claude then gets the message as a prompt with `delivered_to` (Q16 A) | D9, D20, Q16 |
| a lost report | the session server retries `POST /delivery` on 409, in up to 15 attempts 1 s apart, as `hook turn` retries `/turn`; a report still lost counts as refused after 30 s, so the agent can get the message twice, from the plugin and from Claude | D17 |
| Claude Code without a polling hooks module | refused at once (Q16 A) | Q16 |
| polling | the hooks module polls only in an interactive session: `isInteractive` of `session.start` | `claude-code.d.ts`: `SessionStartInput` |
| refusal after Esc | `claude-code.d.ts` 2.1.311 names no refusal of `$.session.send` after Esc among the reasons of `isDelivered: false`; check 6 records the behaviour before commit 4, and another behaviour is entered in questions.md | D17 |
| prompt after a delivery | one prompt, on the delivery chain, when an agent did not get the message, when Claude's copy was refused, or when Claude was named: `pass_on`, the agents that did not get it, and `delivered_to`, those that did; it resumes a blocked or paused goal, and a delivery to agents alone does not (Q16 A) | D17, goal D19, Q16 |
| goal reminders | held while a named agent or a teammate works; an idle teammate holds none | goal D9, D34 |
| the posts of agents | the newest 1,000 items, with their agents | R2 |
| agents kept | named agents and teammates for the service's life, until the session's Claude Code process changes (Q17 A); ended subagents and workflows, the newest 100, as on master | R15, Q17 |
| Claude's copy in the transcript | a user row whose text starts with the copy's first line, `A copy of a message of the SimpleX group of this session`, is no prompt in the hook's reading of the transcript; the plugin alone writes that line outside channel tags, and the transcript's spelling of `origin` for an appended row is not declared | D20 |
| the hooks module's types | `Delivery`, `DeliveryReport` and `DeliveryResult` are declared in `hooks/delivery.ts`, which imports no file of `src/`: the npm package ships `hooks` without `src`, and an import of `hooks/` by `src/protocol.ts` would move the build from `dist/` to `dist/src/`, as `tsconfig.json` sets no `rootDir`; `delivery.test.ts` checks that both declarations match | `package.json` `files`; `claude-code.d.ts`, its header |

## 1. Types

The added and changed declarations. `// master` stands for the fields of master, unchanged.

```ts
// protocol.ts: hook → service

export type AgentRole =
  | {role: "subagent"; toolUse?: string}
  | {role: "named"; name: string; toolUse?: string}
  | {role: "teammate"; name: string; team: string}

export type AgentStart = {type: string; description: string; transcript: string} & AgentRole

export type AgentEvent = {id: string} & (
  | {start: AgentStart}
  | {step: Step}
  | {report: string}
  | {stop: string}
  | {idle: string}
  | {message: AgentMessage}
  | {failed: AgentFailure}
)

export interface AgentMessage {
  to: string
  text: string
  summary?: string
}

export interface AgentFailure {
  name: string
  reason: string
}

export interface TaskEnd {
  // master
  stopped?: string
}

export interface TurnRequest {
  // master
  message?: AgentMessage
  peer?: string
}

// protocol.ts: service → session server

export interface AgentRef {
  id: string
  name: string
}

export interface GroupMessage {
  text: string
  from: string
  item: number
  file?: string
  replyTo?: {item?: number; from?: string}
  edited?: boolean
}

export type ForClaude = "copy" | "prompt"

export interface AttachLine {
  prompt?: GroupMessage & {passOn?: [AgentRef, ...AgentRef[]]; delivered?: [AgentRef, ...AgentRef[]]}
  delivery?: GroupMessage & {id: number; to: [AgentRef, ...AgentRef[]]; forClaude: ForClaude}
  permission?: {requestId: string; behavior: "allow" | "deny"}
  tools?: ApprovedTool[]
}

// protocol.ts and hooks/delivery.ts: session server → hooks module, in the result of the tool `deliveries`

export interface Delivery {
  id: number
  item: number
  to: [AgentRef, ...AgentRef[]]
  text: string
  copy?: string
}

// protocol.ts and hooks/delivery.ts: hooks module → session server → service

export type DeliveryResult = {agent: string} & ({sent: true} | {refused: string})

export interface DeliveryReport {
  delivery: number
  results: DeliveryResult[]
  copyRefused?: string
}

// protocol.ts: session server → service

export interface DeliveryRequest {
  id: string
  report: DeliveryReport
}

// agents.ts

export interface Live {
  item?: Promise<number | undefined>
  sent: string
  sentAt: number
  postedAt: number
}

type Run = {state: "working"} | {state: "ended"; end: End}
type Idle = {state: "idle"; since: number}

export type Agent = Live & AgentStart & {
  kind: "agent"
  id: string
  startedAt: number
  lastEventAt: number
  changedAt: number
  steps: number
  open: Map<string, string>
  last?: string
  tokens?: number
  result?: string
} & ({role: "subagent" | "named"; run: Run} | {role: "teammate"; run: Run | Idle})

export type NamedAgent = Agent & {role: "named" | "teammate"}

export interface Workflow extends Live {
  // master
  run: Run
}

export type AgentPost =
  | {marked: string}
  | {to: AgentRef; summary: string}

export type Spoken = {agent: Agent} | {agent: NamedAgent; post: AgentPost}

// hub.ts

type Addressing =
  | {to: "claude"}
  | {to: "agents"; agents: [AgentRef, ...AgentRef[]]; forClaude: ForClaude}
  | {to: "held"; name: string; close: AgentRef[]; forClaude: ForClaude}

interface Held {
  question: number
  close: AgentRef[]
  forClaude: ForClaude
  message: T.AChatItem
}

interface Sending {
  id: number
  chatItem: T.ChatItem
  message: GroupMessage
  to: [AgentRef, ...AgentRef[]]
  forClaude: ForClaude
  timer: NodeJS.Timeout
}
```

The added and changed functions:

```ts
// agents.ts
export class Agents {
  all(): Card[]
  live(): Card[]
  working(): Card[]
  start(id: string, start: AgentStart, at: number): Agent
  workflow(run: WorkflowRun, now: number): Workflow
  step(id: string, step: Step, at: number): void
  report(id: string, text: string, at: number): Spoken | undefined
  message(id: string, message: AgentMessage, at: number): Spoken | undefined
  idle(id: string, text: string, at: number): Spoken | undefined
  stop(id: string, text: string, at: number): Spoken | undefined
  fail(id: string, at: number): NamedAgent | undefined
  task(end: TaskEnd, at: number): Card | undefined
  endAll(now: number): Card[]
  forget(now: number): NamedAgent[]
  named(name: string): AgentRef | undefined
  names(): AgentRef[]
}
export function isNamed(card: Card): card is NamedAgent
export function agentRef(agent: NamedAgent): AgentRef
export function messageSummary(message: AgentMessage): string
export function cardText(card: Card, now: number): string
export function agentsLine(cards: Card[], now: number): string | undefined

// hook.ts
interface AgentRecord {
  agentType?: unknown
  description?: unknown
  toolUseId?: unknown
  taskKind?: unknown
  name?: unknown
  teamName?: unknown
}
async function agentRecord(path: string, id: string, reads: number, readMs: number): Promise<AgentRecord | undefined>
function agentRole(record: AgentRecord, type: string | undefined): AgentRole | undefined
async function agentStart(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined>
async function agentEnd(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined>
async function agentFailure(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined>
function agentStep(input: TurnInput): Partial<TurnRequest> | undefined
function leadMessage(input: TurnInput): AgentMessage | undefined
function taskOf(prompt: string | undefined): TaskEnd | undefined
function isPrompt(entry: TranscriptEntry): boolean

// messages.ts, moved from hook.ts
export function firstLine(text: string): string
export function shortened(note: string): string

// control.ts
export function leadingNames(text: string): string[]
class Control {
  isMemberName(name: string): boolean
  get membership(): T.GroupMember
}

// main-group.ts
export function isRefusedEdit(error: unknown): boolean

// hub.ts
class Session {
  private readonly agentsByItem: Map<number, [AgentRef, ...AgentRef[]]>
  private readonly held: Map<number, Held>
  private readonly asked: Map<number, number>
  private readonly sending: Map<number, Sending>
  private deliveries: number
  private agentOrder: Promise<void>
  delivered(report: DeliveryReport): void
  forgetAgents(): void
  private addressing(item: T.ChatItem): Addressing
  private route(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: "message" | "edit"): Promise<void>
  private groupMessage(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<GroupMessage | undefined>
  private deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<boolean>
  private deliverToAgents(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: "message" | "edit", addressing: Addressing & {to: "agents"}): Promise<void>
  private settle(sending: Sending, report: DeliveryReport | undefined): void
  private promptClaude(sending: Sending, sent: AgentRef[], refused: AgentRef[]): Promise<void>
  private hold(ci: T.AChatItem, text: string, addressing: Addressing & {to: "held"}): Promise<void>
  private postAgent(from: AgentRef, post: AgentPost): void
  private postStop(name: string, ref: AgentRef | undefined, reason: string): void
  private agentPosts(itemIds: number[], agents: [AgentRef, ...AgentRef[]]): void
  private onAgents(agent: AgentEvent | undefined, task: TaskEnd | undefined, workflow: WorkflowRun | undefined, at: number): Card | undefined
  private step(step: Step, at: number): Promise<number | undefined>
  private postCard(card: Card): void
  private showCard(card: Card, now: number): Promise<unknown> | undefined
  onReaction(event: CEvt.ChatItemReaction): void
  onUpdate(ci: T.AChatItem): void
  onDeleted(ci: T.AChatItem): void
}
function closeAgents(name: string, agents: AgentRef[]): AgentRef[]
function editDistance(a: string, b: string): number
function questionText(name: string, agents: AgentRef[]): string
function bounded(known: Map<number, unknown>, max?: number): void

// service.ts
export interface SessionLike {
  // master
  delivered(report: DeliveryReport): void
  forgetAgents(): void
}

// session.ts
class Deliveries {
  add(delivery: Delivery): boolean
  next(signal: AbortSignal, ms: number): Promise<Delivery | undefined>
}
class ServiceLink {
  delivered(report: DeliveryReport): Promise<void>
}
function deliveryTexts(line: NonNullable<AttachLine["delivery"]>): Delivery
function channelNotification(line: AttachLine): {method: string; params: {[key: string]: unknown}} | undefined

// hooks/delivery.ts, the hooks module, with its own Delivery, DeliveryResult and DeliveryReport
export function register(on: On): void
export function poll($: Engine, report: DeliveryReport | undefined, retryMs: number): Promise<void>
export function deliver($: Engine, delivery: Delivery): Promise<DeliveryReport>
export function deliveryIn(reply: McpReply): Delivery | undefined
```

`Engine`, `On` and `McpReply` of `hooks/delivery.ts` declare the part of Claude Code's API that the module calls, with the shapes of `claude-code.d.ts` 2.1.311: `$.mcp.call(server, tool, args)` resolving `{content, isError, structuredContent?}`; `$.session.send({to: {agentId}, text})` resolving `{isDelivered: true}` or `{isDelivered: false, reason}`; `$.session.append({message: {type: "user", content: [{type: "text", text}]}})` resolving `{message, uuid}` or `{deny}`; `$.clock.after(ms, fn)`; `$.ui.log(text)`; `on("session.start", ($, e, next) => ...)` with `e.isInteractive`. The module imports no file: it declares `Delivery`, `DeliveryResult` and `DeliveryReport` itself, as section 0 states.

| Type, field | Values |
|---|---|
| `AgentRole.name` | named: the record's `name`, trimmed, not blank; teammate: the record's `name`, else `agent_type` |
| `AgentRole.team` | the record's `teamName`, else `""` |
| `AgentEvent.report` | `SubagentHandback`'s `message` at its PreToolUse, in full |
| `AgentEvent.stop` | SubagentStop of a named agent or a subagent: `last_assistant_message` in full; a teammate's approved shutdown: `""` |
| `AgentEvent.idle` | SubagentStop of a teammate: `last_assistant_message` in full |
| `AgentEvent.message` | an agent's PostToolUse of `SendMessage` with `tool_response.success` true and a non-blank string `message` |
| `AgentEvent.failed` | TeammateIdle of a teammate whose transcript's newest assistant entry is an API error: `teammate_name`, and the first line of that entry's text |
| `TurnRequest.message` | the lead's PostToolUse of `SendMessage`, as `AgentEvent.message`, in the request of the step's end |
| `TurnRequest.peer` | the sender of a prompt whose record has the origin `peer`: `origin.name`, else `origin.from`, beside the prompt's note |
| `TaskEnd.stopped` | the reason of a task notification whose summary matches `limitStop` |
| `AgentRef` | of a named agent or a teammate only: its `agent_id` and its name |
| `GroupMessage` | master's prompt line: the quote line and the text, the sender's display name, the item, the file's path, the quoted item and its sender, `edited` |
| `AttachLine.prompt.passOn` | the agents that did not get the message; Claude passes it on to them |
| `AttachLine.prompt.delivered` | the agents that got the message, in a prompt after a delivery |
| `AttachLine.delivery.id` | the delivery's number: `Session.deliveries`, counted from 1 for the service's life |
| `AttachLine.delivery.to` | the agents of `Addressing`, each once, in the order of the leading names or of the replied post's agents |
| `AttachLine.delivery.forClaude` | `copy`, Claude's copy without a turn (D20), or `prompt` when Claude is named beside agents (Q19 A) |
| `Delivery.text` | the agent's text of 4.6 |
| `Delivery.copy` | Claude's copy of 4.6; absent for `forClaude` `prompt` |
| `DeliveryResult.agent` | the `AgentRef.id` |
| `DeliveryResult.refused` | the `reason` of `$.session.send`, the text of its rejection, or the session server's reason of 4.2 |
| `DeliveryReport` | one per delivery, with a result for each agent of `to` |
| `DeliveryReport.copyRefused` | the `deny` of `$.session.append`, or the text of its rejection; only when every agent got the message |
| `Agent.result` | the agent's last text in full: a subagent's report, or its answer when no report came, as on master; a named agent's or teammate's last marked text |
| `Agent.startedAt` | its start, or its last resumption for a named agent and a teammate |
| `Agent.changedAt` | the `at` of the event that last changed `run` |
| `Idle.since` | the `at` of the teammate's newest idle |
| `Spoken` | with `post` only for a named agent or a teammate whose event makes a post: a marked message, or the line of a message to another agent |
| `Addressing.forClaude` | of `agents` and `held`: `prompt` when a leading name is Claude's, by mention or by name (Q19 A); else `copy` |
| `Addressing.held.name` | the first unknown leading name, in its typed letter case, without `@` and quotes |
| `Addressing.held.close` | `closeAgents(name, agents.names())` |
| `Held` | by the item of the held message; `question` the item of the question; `message` the held message, its newest edit |
| `asked` | the item of each question of the plugin → the item of its held message; the newest 100 |
| `Sending` | by `id`, the delivery's number; `timer` the wait of 30 s |
| `agentsByItem` | the agents of each post: progress messages, marked messages, `→` lines, `⛔` lines, `forwarded to` replies; the newest 1,000 items |

`Run` and `Idle` replace `Live.end`, so an idle subagent, an idle named background agent and an idle workflow can't be represented. `NamedAgent` has a name, so `agentRef` is total and `Spoken` admits a post only for a named agent or a teammate. The types of other concepts are unchanged: a prompt for Claude stays `AttachLine.prompt`, a parsed command stays `Command`.

## 2. State machines

### 2.1 An agent's progress message

The state is `Agent.run` of the agent's card in `Agents`. "Stalled" is a working agent with no event for 2 minutes, or 10 minutes with an open step; it is computed for the text and the board, not stored. Events are applied by their `at`: an event older than the card's `changedAt` changes no `run` (section 0, "order of an agent's events").

```mermaid
stateDiagram-v2
  [*] --> working: start, post
  working --> working: step, report, message
  working --> idle: a teammate's SubagentStop
  idle --> idle: a teammate's SubagentStop, since refreshed
  idle --> working: start, step, report, message
  working --> ended: stop, task, failed, last detach, hub stop
  idle --> ended: stop, failed, last detach, hub stop
  ended --> working: start, step, report, message of a named agent or a teammate
  ended --> ended: idle, task
```

| From | Event, newer than `changedAt` | Role | To | Progress message |
|---|---|---|---|---|
| none | `start` | any | working | posted live, priority -1 |
| ended | `start` of its ID | subagent | working, a new card | posted, as on master |
| working | `step`, `report`, `message` | any | working, `lastEventAt` its `at` | edited as new, at most every 5 s |
| working, idle | `idle` | teammate | idle, `since` its `at` | edited at once, in place |
| idle, ended | `start`, `step`, `report`, `message` | named, teammate | working, `startedAt` its `at` | edited as new at once |
| ended | `step`, `report`, `message`, `idle` | subagent | ended | none |
| working, idle | `stop` | any | ended `completed` | edited at once, as new, live off |
| working, idle | `failed` | teammate | ended `failed` | edited at once, as new, live off |
| working | `task` | subagent, named | ended with its status and figures, keeping an earlier end's time | edited at once, as new, live off |
| ended | `task` | subagent, named | ended, its figures added | edited at once |
| ended | `idle` | teammate | ended | none |
| working, idle | last detach, hub stop | any | ended `stopped` | edited at once |
| working | 23 hours after its post | subagent, workflow | ended `stopped` | edited, as on master |
| working, idle, ended | an edit refused by `isRefusedEdit` | named, teammate | unchanged | posted anew, live while not ended; the old item deleted for everyone |
| any | `forget`: the session's Claude Code process changed (Q17 A) | named, teammate | ended `stopped` when not ended, then the card dropped | edited at once when it ended here |

| From | Event, older than `changedAt` | Role | To | Effect |
|---|---|---|---|---|
| working | `step` | any | working | counted as on master |
| idle, ended | `step` | any | unchanged | none |
| any | `report`, `message`, `idle`, `stop` | named, teammate | unchanged | its text posted unless it equals, trimmed, the posted result |
| any | `start`, `failed` | named, teammate | unchanged | none |

Pseudocode of `Agents`:

```
card(id) ← the newest card with id
newer(a, at) ← at ≥ a.changedAt
start(id, start, at):
  known ← card(id), when start's role is named or teammate
  known → resume(known, at) when newer(known, at); return known
  else → push a new agent: run working, startedAt, lastEventAt and changedAt at; prune; return it
step(id, step, at):
  a ← card(id); a is none, or a subagent that ended → return
  newer(a, at) → resume(a, at)
  a is working → count the step as on master
report(id, text, at):
  a ← card(id); none, or a subagent that ended → none
  newer(a, at) → resume(a, at)
  return said(a, text, repeated when not newer(a, at) and text equals a.result)
message(id, message, at):
  a ← card(id); none → none
  newer(a, at) → resume(a, at)
  target ← named(message.to), when it is not a itself
  a is a subagent → {agent: a}
  target → {agent: a, post: {to: target, summary: messageSummary(message)}}
  else   → said(a, message.text, repeated when not newer(a, at) and text equals a.result)
idle(id, text, at):
  a ← card(id); none → none
  a is a teammate, not ended, newer(a, at) → run ← {idle, since: at}; changedAt ← at; open emptied
  return said(a, text, repeated when text equals a.result)
stop(id, text, at):
  a ← card(id); none or ended → none
  newer(a, at) → run ← ended completed at at; changedAt ← at
  a is a subagent → result ??= text, as on master; {agent: a}
  else → said(a, text, repeated when text equals a.result)
fail(id, at): a ← card(id), a teammate not ended, newer(a, at) → run ← ended failed at at; changedAt ← at; return a
forget(now): the named agents and teammates not ended → ended stopped at now; drop the cards of named agents and teammates; return those it ended (Q17 A)
said(a, text, repeated):
  a is a subagent → result ← text when not empty; {agent: a}
  text blank or repeated → {agent: a}
  result ← text; {agent: a, post: {marked: text}}
resume(a, at): a is named or a teammate and not working → run ← working; startedAt, changedAt ← at
  lastEventAt ← max(lastEventAt, at)
equals: compared trimmed
prune: drop the oldest ended subagent or workflow while more than 100 of them ended
named(name): the newest named agent or teammate whose name in lower case, or whose ID, equals name in lower case
names(): the newest card of each name of the named agents and teammates, in the order of their first starts
```

Pseudocode of the hub, `Session.onAgents`, before the first await of `Session.turn`:

```
onAgents(agent, task, workflow, at):
  now ← Date.now()
  workflow → postCard(agents.workflow(workflow, now))
  start    → a ← agents.start(id, start, at); a.item === undefined ? postCard(a) : showCard(a, now)
  step     → agents.step(id, step, at)
  report, message, idle, stop → s ← agents.EVENT(id, ..., at)
             s has post → postAgent(agentRef(s.agent), s.post)
             idle, stop → showCard(s.agent, now)
  failed   → a ← agents.fail(id, at)
             a, or no card of id (agents.named(id) is none) → postStop(a?.name ?? failed.name, a && agentRef(a), failed.reason)
             a → showCard(a, now)
  ended ← task ? agents.task(task, at) : none
  isNamed(ended), task.stopped → postStop(ended.name, agentRef(ended), task.stopped)
  ended is a workflow → readWorkflow, then showCard; another ended card → showCard
  return ended

turn(request):
  ended ← onAgents(agent, task, workflow, at ?? Date.now())
  stopLine ← isNamed(ended) and task.stopped
  step → arrow ← step.end and message and agents.named(message.to)
         line ← await step(arrow ? {...step, text: small("→ @" + viewName(arrow.name) + ": " + messageSummary(message))} : step, at)
         arrow and line → agentPosts([line], [arrow])
  note posted when (ended is none, or alert and not stopLine), and not (peer and agents.named(peer)); the rest as on master

showCard(card, now):
  text ← cardText(card, now)
  skip when card.item is none, text === card.sent, or card is working and now - card.sentAt < 5 s
  updateItem(item, text, live: card.run.state !== "ended", priority -1, asNew: card.run.state !== "idle")
  refused by isRefusedEdit, card is a named agent or a teammate →
    old ← item; postCard(card); then apiDeleteChatItems(Group, groupId, [old], CIDeleteMode.Broadcast), a failure logged

readAgents:
  tokens of each live card, as on master
  a working subagent or workflow posted 23 hours ago → ended stopped
  showCard of every card

postCard(card): as on master; its item, when sent, is the post of agentRef(card) for a named agent or a teammate

postAgent(from, post):                            chained on agentOrder, in the order of the calls
  marked → the parts of "*@" + viewName(from.name) + ":* " + text, each priority -1; their items are the post of [from]
  to     → small("→ @" + viewName(post.to.name) + ": " + summary), priority -1 (D14, Q18); its item is the post of [post.to]
  a post the core refuses → postRefusal, as a refused note

postStop(name, ref, reason):                      chained on agentOrder
  small("⛔ @" + viewName(name) + " stopped" + (reason === "" ? "" : ": " + reason)), priority 1; its item is the post of [ref] when ref is known

agentPosts(items, agents): each item → agents in agentsByItem, the newest 1,000 kept by bounded

forgetAgents():                                   Service.onSession, beside endToolApprovals, when the Claude Code process changed (Q17 A)
  now ← Date.now(); each card of agents.forget(now) → showCard(card, now); agentsByItem cleared; a delivery in `sending` settles as any other
```

`cardText` of an agent: the title of section 0; ended: the title with `STATUS M:SS · N steps · X tokens`, then `shortened(firstLine(result))`; idle: the idle line of section 0; working: as on master. `agentsLine` counts the working cards of `agents.working()` and the working agents of workflows, and the stalls among working agents only, so an idle teammate is in neither count.

### 2.2 A held message

The state is the entry of `Session.held` by the item of the held message, or no entry.

```mermaid
stateDiagram-v2
  [*] --> held: route, an unknown leading name, a session with named agents, question posted
  held --> held: edit, still an unknown name, the question again
  held --> [*]: edit to agents, sent on
  held --> [*]: 👍 or ✅ of a member on the question, one close agent, sent on
  held --> [*]: edit to Claude, a prompt marked edited
  held --> [*]: deleted, or 100 newer held messages
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| none | `route` | `addressing` is `held` | held | `prompted` gets the text; the question, quoting the message; the entry with the question's item; `asked` gets the question's item |
| none | `route` | the core refuses the question | none | the refusal, by `postRefusal` |
| held | edit with another text | `addressing` is `held` | held | a new question; the entry with its item and the edit |
| held | edit with another text | `addressing` is `agents` | none | `deliverToAgents`, as a message marked edited |
| held | edit with another text | `addressing` is `claude` | none | a prompt marked edited, by `deliver` |
| held | 👍 or ✅ on the question | any member who can send, one close agent | none | `deliverToAgents` to that agent, as a message (Q16 A) |
| held | 👍 or ✅ on the question | several or no close agents | held | none (Q16 A) |
| held | another reaction on the question | | held | none (Q16 A) |
| none | a reaction on the question of an earlier held message | its item in `asked` | none | none (Q16 A) |
| held | a reply to the question | | held | the reply to Claude, as any message |
| held | `chatItemsDeleted` of the held message | | none | none |

Pseudocode, on the delivery chain (`Session.queue`):

```
route(ci, text, member, file, replyTo, kind):
  isUser(member) → return
  held.delete(item)
  addressing(ci.chatItem):
    claude → if await deliver(ci, text, member, file, replyTo, kind) and resumable(goal): resumeGoal(goal)
    agents → deliverToAgents(ci, text, member, file, replyTo, kind, addressing)
    held   → hold(ci, text, addressing)

hold(ci, text, {name, close, forClaude}):
  prompted.set(item, text), bounded
  question ← post([{text: questionText(name, close.length > 0 ? close : agents.names())}], item)
  held.set(item, {question, close, forClaude, message: ci}), bounded to 100
  asked.set(question, item), bounded to 100

onReaction, after the emoji check of master, which keeps the reactions of members who can send:
  heldItem ← asked.get(the reacted item); none → as on master
  entry ← held.get(heldItem)
  entry and emoji is 👍 or ✅ and entry.close has one agent
    → queue: held.delete; deliverToAgents(entry.message, its text, its sender, its file, replyTo(entry.message), "message", {to: agents, agents: [entry.close[0]], forClaude: entry.forClaude})
  else → none: no reaction on the plugin's question reaches Claude (Q16 A)
```

`addressing(item)`:

```
names ← leadingNames(text of item)
names is empty → agents ← agentsByItem.get(item.quotedItem?.itemId); agents ? {to: agents, agents, forClaude: copy} : {to: claude}
mentions ← item.mentions, by their keys in lower case
found ← [], unknown ← none, claude ← false
for name of names, compared in lower case:
  mentions has name                → claude ← claude or its memberId is control.membership's; next
  control.isMemberName(name)       → claude ← claude or name is control.membership's display name; next   (Q19 A: before agents)
  ref ← agents.named(name)         → add ref to found once; next
  unknown ← unknown ?? name, as typed
forClaude ← claude ? prompt : copy                                                                         (Q19 A)
unknown and agents.names() not empty → {to: held, name: unknown, close: closeAgents(unknown, agents.names()), forClaude}
found not empty                      → {to: agents, agents: found, forClaude}
else                                 → {to: claude}
```

```mermaid
flowchart TD
  M["a message, or an edit by its new text"] --> L{"leading names"}
  L -- "none" --> R{"a reply to a post in agentsByItem?"}
  R -- "yes" --> A["agents of the post"]
  R -- "no" --> C["Claude, as on master"]
  L -- "each: mention, member or Claude, agent, else unknown (Q19 A)" --> U{"an unknown name, and a named agent since the start?"}
  U -- "yes" --> H["held, the question"]
  U -- "no" --> F{"an agent among them?"}
  F -- "yes" --> A
  F -- "no" --> C
  A --> D["deliverToAgents, with Claude's copy, or a prompt when Claude is named (Q19 A)"]
```

### 2.3 A delivery to agents

The state is the entry of `Session.sending` by the delivery's number. Each delivery, an edit's included, has its own number and entry.

```mermaid
stateDiagram-v2
  [*] --> sending: deliverToAgents, a new number, delivery line written
  sending --> [*]: its report, or 30 s passed
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| none | `deliverToAgents` | attached | sending | `prompted` gets the text; the number `++deliveries`; the line `{delivery: {...message, id, to, forClaude}}` |
| none | `deliverToAgents` | not attached | none | `Session N is not running.`, priority 1, quoting the message, as `deliver` |
| sending | `delivered` of its number | | none | `settle` with the report |
| sending | 30 s | | none | `settle` without a report: every agent refused |
| none | `delivered` of a number not in `sending` | | none | none |

`settle`:

| Condition | Action |
|---|---|
| some agents got it | `forwarded to @A, @B`, small, priority -1, quoting the message; its items are the post of those agents |
| an agent did not get it, Claude's copy was refused, or `forClaude` is `prompt` | `promptClaude`, on the delivery chain |

Pseudocode:

```
deliverToAgents(ci, text, member, file, replyTo, kind, {agents, forClaude}):
  message ← await groupMessage(ci, text, member, file, replyTo, kind); none → return
  prompted.set(item, text), bounded
  id ← ++deliveries
  sending.set(id, {id, chatItem, message, to: agents, forClaude, timer: after 30 s settle(this entry, none)})
  onLine({delivery: {...message, id, to: agents, forClaude}})

delivered(report):
  s ← sending.get(report.delivery); none → return
  settle(s, report)

settle(s, report):
  sending.delete(s.id); clearTimeout(s.timer)
  sent ← the agents of s.to with a sent result in report; refused ← the other agents of s.to
  sent not empty → post([{text: small("forwarded to " + sent as "@A, @B"), priority: -1}], item), then agentPosts(its items, sent)
  refused not empty, report?.copyRefused, or s.forClaude is prompt → queue(promptClaude(s, sent, refused))

promptClaude(s, sent, refused):
  not attached → post "Session N is not running.", priority 1, quoting the message; return
  pushed.push({text: s.message.text, item: s.chatItem, at: now}), at most 20
  onLine({prompt: {...s.message, passOn: refused when not empty, delivered: sent when not empty}})
  resumable(goal) → resumeGoal(goal)                                                   (Q16 A)

groupMessage(ci, text, member, file, replyTo, kind):    the first part of master's deliver
  wait for promptsHeldUntil; receive the file while attached; not attached → "Session N is not running.", none
  return {text: replyTo ? quoteLine(replyTo) + "\n" + text : text, from, item, file?, replyTo?, edited?}

deliver(...): message ← groupMessage(...); none → false; push, write {prompt: message}, prompted; true, as on master
```

## 3. Flows

An agent at work, its message and the end of its turn:

```mermaid
sequenceDiagram
  participant N as reviewer
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  N->>H: SubagentStart, record with name, taskKind
  H->>S: POST /turn agent start, role teammate, name reviewer
  S->>K: progress message 🤖 @reviewer · TASK, live, priority -1
  N->>H: PreToolUse and PostToolUse with agent_id
  H->>S: POST /turn agent step
  S->>K: progress message edited as new, at most every 5 s
  N->>H: PostToolUse SendMessage to team-lead, success
  H->>S: POST /turn agent message, in full, at
  S->>K: *@reviewer:* TEXT, priority -1
  N->>H: SubagentStop, last_assistant_message
  H->>S: POST /turn agent idle, in full, at
  Note over S: events applied by at, so an older message arriving after the idle is not posted when it repeats
  S->>K: *@reviewer:* RESULT, priority -1, unless it equals TEXT
  S->>K: progress message edited in place: idle since HH:MM
```

A teammate that stops at an API error (check 10 before commit 3):

```mermaid
sequenceDiagram
  participant N as reviewer
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  N->>H: TeammateIdle, agent_id, teammate_name
  Note over H: the newest assistant entry of reviewer's transcript is an API error
  H->>S: POST /turn agent failed {name, reason}, at
  S->>K: ⛔ @reviewer stopped: REASON, priority 1
  S->>K: progress message edited: ❌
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
  M->>P: $.mcp.call deliveries, the report of the last delivery
  Note over P: the poll waits up to 25 s
  A->>K: reply to *@reviewer:* TEXT, or @reviewer explain xyz
  K->>S: newChatItems
  Note over S: pass, queue, route, addressing: agents, forClaude copy
  S->>P: attach line {delivery: {text, from, item, file?, replyTo?, id, to, forClaude}}
  P->>M: result of the poll: {delivery: {id, item, to, text, copy}}
  M->>R: $.session.send to agentId, the agent's text
  R-->>M: isDelivered true
  M->>L: $.session.append, a user row with Claude's copy
  M->>P: $.mcp.call deliveries, report {delivery: id, results: sent}
  P->>S: POST /delivery {id, report}, retried on 409
  Note over S: delivered, settle
  S->>K: forwarded to @reviewer, small, priority -1, quoting the message
```

Claude Code refuses Claude's copy (Q16 A): the report has `copyRefused`; `settle` posts `forwarded to @reviewer`, and `promptClaude` gives Claude the message with `delivered_to` reviewer. `@Claude @reviewer …` (Q19 A) takes the same path: the delivery line has `forClaude` `prompt`, the module appends no copy, and Claude gets the message with `delivered_to`.

Claude Code refuses a send, as after Esc in the terminal, by D17; `claude-code.d.ts` 2.1.311 does not declare the refusal after Esc, and check 6 records it before commit 4:

```mermaid
sequenceDiagram
  participant S as service, Session
  participant P as session server
  participant M as hooks module
  participant L as Claude, the lead
  participant H as hook turn
  participant K as core of Claude
  S->>P: attach line delivery
  P->>M: result of the poll: the delivery
  M->>M: $.session.send: isDelivered false, reason
  Note over M: no copy appended
  M->>P: deliveries, report: refused
  P->>S: POST /delivery
  S->>P: attach line {prompt: {..., passOn: [reviewer]}}
  P->>L: notifications/claude/channel, meta pass_on reviewer
  L->>L: a turn: SendMessage to reviewer
  L->>H: PostToolUse SendMessage, success
  H->>S: POST /turn step end and message
  S->>K: the step line completed as → @reviewer: SUMMARY
```

Claude Code without a polling hooks module (Q16 A):

```mermaid
sequenceDiagram
  participant S as service, Session
  participant P as session server
  participant L as Claude, the lead
  S->>P: attach line delivery
  Note over P: no poll waits, none in the last 10 s
  P->>S: POST /delivery, refused for each agent
  S->>P: attach line {prompt: {..., passOn}}
  P->>L: notifications/claude/channel, meta pass_on
```

A held message:

```mermaid
sequenceDiagram
  participant A as alice
  participant K as core of Claude
  participant S as service, Session
  A->>K: @reviwer what about Android?
  K->>S: newChatItems
  Note over S: addressing: held, close reviewer
  S->>K: @reviwer is not an agent of this session. Did you mean @reviewer?, quoting it
  alt alice edits the name
    A->>K: edit: @reviewer what about Android?
    K->>S: chatItemUpdated
    Note over S: onUpdate, route, addressing: agents
    S->>S: deliverToAgents, edited
  else alice, or another member who can send, reacts 👍 or ✅ on the question (Q16 A)
    A->>K: reaction on the question
    K->>S: chatItemReaction
    S->>S: deliverToAgents to reviewer
  end
```

## 4. Protocol and API

### 4.1 Socket protocol

`protocolVersion` stays 1. The new fields are optional, and the new route is called only by a session server of this version. A session server of master ignores `delivery` lines: their agents count as refused after 30 s, and Claude gets the message to pass on.

| Route, line | Field | Sender |
|---|---|---|
| `POST /turn` | `agent.start` with `role`, `name`, `team`; `agent.idle`; `agent.message`; `agent.report` and `agent.stop` in full; `at`, as every request | `hook turn`, the agent's hooks |
| `POST /turn` | `agent.failed` | `hook turn`, TeammateIdle after a turn that ended at an API error |
| `POST /turn` | `message` | `hook turn`, the lead's PostToolUse of `SendMessage`, with the step's end |
| `POST /turn` | `task.stopped` | `hook turn`, UserPromptSubmit of a task notification at a usage limit |
| `POST /turn` | `peer` | `hook turn`, UserPromptSubmit of a peer prompt, beside its note |
| `POST /delivery` | `{id, report}`, reply `{}` | session server; the service passes `report` to the session's `delivered` |
| `/attach` line | `{delivery: {text, from, item, file?, replyTo?, edited?, id, to, forClaude}}` | `Session.deliverToAgents`; written only to the attachments of the process of the session's last `/session` |
| `/attach` line | `{prompt: {..., passOn?, delivered?}}` | `Session.promptClaude` |

`POST /delivery` is a session route, refused with 409 for an unknown session and 503 while the service stops, as `/permission`. The session server retries it on 409, in up to 15 attempts 1 s apart, as `postTurn` of `hook turn` retries `/turn`; a report still lost is logged.

### 4.2 The tool `deliveries` of the session server

Registered by `startSession` beside `pre_tool_use`, outside `registerTools`: the session server answers it itself, without an approval card.

```json
{
  "name": "deliveries",
  "description": "You never need to call `deliveries`.\nThe plugin's hooks module calls it to get the members' messages for the named agents of this session, and to report whether Claude Code delivered them.",
  "inputSchema": {
    "type": "object",
    "properties": {
      "report": {
        "type": "object",
        "properties": {
          "delivery": {"type": "integer"},
          "results": {
            "type": "array",
            "items": {
              "type": "object",
              "properties": {
                "agent": {"type": "string"},
                "sent": {"const": true},
                "refused": {"type": "string"}
              },
              "required": ["agent"]
            }
          },
          "copyRefused": {"type": "string"}
        },
        "required": ["delivery", "results"]
      }
    }
  },
  "outputSchema": {"type": "object", "properties": {"delivery": {"type": "object"}}}
}
```

| Case | Result |
|---|---|
| a queued delivery, or one written within 25 s | `{structuredContent: {delivery}, content: [{type: "text", text: JSON of it}]}` |
| none within 25 s, a newer call, or the call cancelled | `{structuredContent: {}, content: [{type: "text", text: "{}"}]}` |
| a run that is not interactive, invalid options | the tool error of `configError`, at once |

Each call with a `report` passes it to the service by `ServiceLink.delivered`: `POST /delivery` after the connect, retried as 4.1 states, beside the call's wait; nothing after the refusal of an unattended run.

`Deliveries`:

```
add(delivery):
  a call waits → it returns delivery; true
  the last call started or returned more than 10 s ago → false
  queue it; after 10 s, still queued → removed, refused; true
next(signal, ms):
  polledAt ← now; a waiting call → it returns none
  queued → shift; else wait up to ms, until a delivery, a newer call or signal
  polledAt ← now
```

A `delivery` line is rendered by `deliveryTexts`, then `add`. When `add` returns false, or a queued delivery is removed, the session server reports the delivery with each agent of `to` refused, `Claude Code runs no hooks module of the plugin.` (Q16 A). `channelNotification` returns none for a `delivery` line.

### 4.3 The hooks module

File: `hooks/delivery.ts`, named in `hooks/hooks.json` as `"modules": ["delivery.ts"]` beside `"hooks"`. It is shipped as source, in the package's `hooks` folder, imports no file, and is loaded by Claude Code as TypeScript.

Events and calls:

| Event, call | Use |
|---|---|
| `session.start` | `next(e)`, then, when `e.isInteractive`, `$.clock.after(0, poll)`; once per process, and again after a reload of the module |
| `$.mcp.call("plugin:simplex:simplex", "deliveries", {report})` | the report of the last delivery, when one was made, and the next delivery |
| `$.session.send({to: {agentId}, text})` | the agent's text, to each agent of `to`, in order; a stopped teammate or a finished named agent is resumed by Claude Code |
| `$.session.append({message: {type: "user", content: [{type: "text", text: copy}]}})` | Claude's copy, when the delivery has one and every agent got the message, without a turn (D20) |
| `$.clock.after(ms, fn)` | the next poll: at once after a poll, after 1 s, doubling to 30 s, after a failed one |
| `$.ui.log(text)` | `SimpleX: Claude's copy of message ITEM was not added: REASON` when the append is refused |

Pseudocode:

```
register(on): on("session.start", async ($, e, next) → { r ← await next(e); e.isInteractive → $.clock.after(0, () → poll($, none, 1 s)); r })

poll($, report, retryMs):
  reply ← await $.mcp.call(server, "deliveries", report ? {report} : {}); a rejection or isError
    → $.clock.after(retryMs, () → poll($, report, min(2 × retryMs, 30 s))); return
  delivery ← deliveryIn(reply)
  next ← delivery ? await deliver($, delivery) : none
  $.clock.after(0, () → poll($, next, 1 s))

deliver($, {id, item, to, text, copy}):
  results ← for agent of to, in order:
    r ← await $.session.send({to: {agentId: agent.id}, text}), a rejection as {isDelivered: false, reason: its message}
    {agent: agent.id, sent: true} or {agent: agent.id, refused: r.reason}
  every result sent and copy → a ← await $.session.append(copy), a rejection as {deny: its message}
    a.deny → $.ui.log(...); return {delivery: id, results, copyRefused: a.deny}
  return {delivery: id, results}

deliveryIn(reply): structuredContent.delivery parsed: id and item integers, to a non-empty list of {id, name} strings, text a string, copy a string or absent; else none
```

The module's fallbacks: a failed or erroring poll is repeated, its report kept; a refused or rejected send is reported as `refused`, and the service has Claude pass the message on; a refused or rejected append is reported as `copyRefused`, and the service gives Claude the message as a prompt (Q16 A); a report lost with the module's environment counts as refused after the service's 30 s; without a polling module, the session server refuses at once (4.2); in a run that is not interactive, the module does not poll, and the session server, which then attaches to no session (`unattendedRun` of `session.ts`), gets no deliveries.

### 4.4 Channel

| Method | Param | Value |
|---|---|---|
| `notifications/claude/channel` | `meta.pass_on` | the names of `prompt.passOn`, joined with `, `, for a prompt with `passOn` |
| `notifications/claude/channel` | `meta.delivered_to` | the names of `prompt.delivered`, joined with `, `, for a prompt with `delivered` |

Paragraph appended to `channelInstructions` after the goals, after an empty line:

```
Members can write to the named agents of this session: teammates, and agents that you started with a name.
A message that starts with an agent's name after `@`, or that replies to a message of an agent, is delivered to that agent by the plugin.
You get a copy of it in your conversation, without a turn. The copy starts with "A copy of a message" and names the agents. You need not pass it on.
A message with `delivered_to` was delivered by the plugin to those agents. You need not pass it on to them.
When Claude Code refuses the plugin's delivery, you get the message as a prompt with `pass_on`: the names of the agents that did not get it. Pass it on to each of them with SendMessage, and name its sender in your message.
```

### 4.5 Leading names

`leadingNames(text)` returns the names at the start of the text, without `@` and quotes:

```
names     = space* name (separator name)* end-of-names
name      = "@" ( "'" quoted "'" | word )
quoted    = one or more characters other than "'" and a line break
word      = one or more characters other than white space, ",", ":", "@" and "'"
separator = ("," | ":")? space+  |  ("," | ":") followed by "@"
end-of-names = ("," | ":")? (space | the end of the text)
```

As a pattern: `/^\s*(?:@(?:'[^'\n]+'|[^\s,:@']+)(?:[,:]?\s+|[,:](?=@)|[,:]?$))+/`, its names by `/@(?:'([^'\n]+)'|([^\s,:@']+))/g`.

| Text | Names |
|---|---|
| `@reviewer explain xyz` | `reviewer` |
| `@alice @reviewer, check it` | `alice`, `reviewer` |
| `@reviewer,@tester run it` | `reviewer`, `tester` |
| `@'Jane Doe' look` | `Jane Doe` |
| `@reviewer: done?` | `reviewer` |
| `What did @reviewer find?` | none |
| `@reviewer's report` | none |

`Control.isMemberName(name)`: a current member of the group (`memberCurrent`), or Claude's own membership, with that display name in lower case. `Control.membership`: the group's `membership`, Claude's own member; a mention is Claude's when its `memberId` is that member's, and a typed name is Claude's when it is that member's display name in lower case.

`closeAgents(name, agents)`: with `name` and each agent's name `n` in lower case, the agents whose `n` has `editDistance(name, n) <= 2` and `editDistance(name, n) <= ceil(max(length) / 3)`, or starts with `name` when `name` has 3 characters or more. `editDistance` is the Levenshtein distance of characters (insert, delete, substitute).

`questionText(name, agents)`: `@` and `viewName(name)`, then ` is not an agent of this session. Did you mean `, the agents as `@A`, `@A or @B`, `@A, @B or @C`, then `?`.

### 4.6 Texts for agents and for Claude

The agent's text, `Delivery.text`:

```
alice wrote in the SimpleX group of this session:
> Two issues in hub.ts: the…
Is the second one covered by a test?
The file of the message: /home/u/.simplex-mcp/_sessions/ID/files/group/41.png
```

`edited a message` in place of `wrote` for an edit; the last line only with a file. The middle lines are `GroupMessage.text`.

Claude's copy, `Delivery.copy`:

```
A copy of a message of the SimpleX group of this session, delivered by the plugin to @reviewer. You need not pass it on.
from: alice
item: 36921
reply_to: 36918
reply_to_from: Claude
file: /home/u/.simplex-mcp/_sessions/ID/files/group/41.png
edited: true

> Two issues in hub.ts: the…
Is the second one covered by a test?
```

The attribute lines `reply_to`, `reply_to_from`, `file` and `edited` only when the message has them, as the channel's meta. The copy is absent when Claude gets the message as a prompt, `forClaude` `prompt` (Q19 A). Its first line is the mark by which `isPrompt` of the hook tells the copy from a prompt (section 0).

### 4.7 Posts in the session group

| Post | Text | Small | Priority | Quote | Agents of the post |
|---|---|---|---|---|---|
| progress message, working | `🤖 @NAME · DESCRIPTION`, then `N steps · X tokens · M:SS · now: STEP` | yes | -1, as new | none | the agent |
| progress message, idle | `🤖 @NAME · DESCRIPTION`, then `idle since HH:MM · N steps · X tokens` (Q18) | yes | -1, in place | none | the agent |
| progress message, ended | `🤖 @NAME · DESCRIPTION · ✅ M:SS · N steps · X tokens`, then the result's first line; `❌` failed, `⏹️` stopped | yes | -1, as new | none | the agent |
| progress message, replaced | the same text, posted anew after a refused edit; the old item deleted for everyone | yes | -1 | none | the agent |
| marked message | `*@NAME:* TEXT`, the mark bold, in parts | no | -1 | none | the agent |
| Claude's message to an agent | `→ @TO: SUMMARY` | yes | -1 | none | TO |
| an agent's message to another | `→ @TO: SUMMARY`, as D14 sets it (Q18) | yes | -1 | none | TO |
| stop | `⛔ @NAME stopped: REASON` | yes | 1 | none | the agent, when known |
| forwarded | `forwarded to @A, @B` | yes, as mockups 1-05 and 1-06 | -1 | the message | A, B |
| question | `@NAME is not an agent of this session. Did you mean @A?` | no | none | the held message | none |
| not running | `Session N is not running.` | no | 1 | the message | none |

### 4.8 Calls to the core

| Call | Use |
|---|---|
| `apiSendMessages([Group, groupId], parts, live)` | every post of 4.7, by `Session.post`; a quote the core refuses is dropped, as on master |
| `apiUpdateChatItem(Group, groupId, item, {type: "text", text}, live, -1, asNew)` | progress messages: `asNew` false while idle; the core sends `live` only while the item is live (`Commands.hs`, `APIUpdateChatItem`) |
| `apiListMembers(groupId)` | the members' names of `isMemberName`, from `Control.refreshMembers`, as on master |
| `apiDeleteChatItems(Group, groupId, [item], CIDeleteMode.Broadcast)` | the old item of a progress message posted anew after a refused edit, as `MainGroup.deleteItem` |

## 5. Storage

The agents, `agentsByItem`, `held`, `asked` and `sending` are kept in the service's memory only, as the cards of master. A restart of the service ends the progress messages with ⏹️ and forgets the agents; a new Claude Code process of the session forgets the named agents and teammates and the agents of the posts (Q17 A).

## 6. Changes by module

| File | Declaration | Change |
|---|---|---|
| `src/protocol.ts` | `AgentRole`, `AgentStart`, `AgentEvent`, `AgentMessage`, `AgentFailure`, `TaskEnd`, `TurnRequest`, `AgentRef`, `GroupMessage`, `ForClaude`, `AttachLine`, `Delivery`, `DeliveryResult`, `DeliveryReport`, `DeliveryRequest` | section 1 |
| `src/hook.ts` | `AgentRecord`, `agentRecord`, `agentRole`, `agentStart` | the record read of `agentStart` becomes `agentRecord`; `agentRole` of section 0; a teammate's start is sent |
| `src/hook.ts` | `agentEnd`, `eventFields` | SubagentStop: `idle` for a teammate's record, else `stop`, with `last_assistant_message` cut by `cut` |
| `src/hook.ts` | `agentStep` | `SubagentHandback`: `report` in full; `SendMessage`: no step; at its PostToolUse with success, `message` for a string, `stop: ""` for `shutdown_response` with `approve` true, in `message` or in the input |
| `src/hook.ts` | `leadMessage`, `eventFields` | the lead's PostToolUse of `SendMessage` with success: `message` beside the step's end |
| `src/hook.ts` | `taskOf` | `stopped`: the reason of `limitStop` in the decoded summary |
| `src/hook.ts` | `TurnInput`, `agentFailure`, `eventFields` | TeammateIdle, with `teammate_name`: the newest assistant entry of the teammate's transcript, `subagents/agent-ID.jsonl` beside the session's, read by `findInTranscript` as `failureOf` reads the lead's; an entry with `isApiErrorMessage` true → `agent.failed` with `teammate_name` and the first line of its text; else nothing |
| `src/hook.ts` | `PromptKind`, `recordKind`, `noteOf` | a teammate's message to the lead (origin none, not scheduled): no note; a prompt of origin `peer`: `peer`, `origin.name` else `origin.from`, beside its note; `teammateNote`, `teammateStop` and `idleNotification` removed |
| `src/hook.ts` | `isPrompt` | a user row whose text starts with the first line of Claude's copy (4.6) is no prompt |
| `src/messages.ts`, `src/hook.ts` | `firstLine`, `shortened`, `maxNote` | moved to `messages.ts`, exported, imported by `hook.ts`, `agents.ts` and `hub.ts` |
| `src/agents.ts` | `Live`, `Run`, `Idle`, `Agent`, `NamedAgent`, `Workflow`, `AgentPost`, `Spoken`, `Agents`, `isNamed`, `agentRef`, `messageSummary`, `cardText`, `agentText`, `workflowText`, `agentsLine`, `stalledFor` | section 2.1; `end` of master read from `run`; events applied by `at` and `changedAt` |
| `src/control.ts` | `leadingNames`, `Control.isMemberName`, `Control.membership` | 4.5 |
| `src/main-group.ts` | `isRefusedEdit` | exported |
| `src/hub.ts` | constants | `deliveryWaitMs = 30_000`, `maxAgentPosts = 1_000`, `maxHeld = 100`, `heldConfirmations = ["👍", "✅"]` |
| `src/hub.ts` | `Addressing`, `Held`, `Sending`, `closeAgents`, `editDistance`, `questionText`, `bounded` | section 1, 4.5; `bounded` takes the limit, 100 by default |
| `src/hub.ts` | `Session.onAgents`, `readAgents`, `postCard`, `showCard`, `postAgent`, `postStop`, `agentPosts`, `forgetAgents` | 2.1; `postAgent` and `postStop` chain their posts on `agentOrder`, in the order of the requests; `showCard` deletes the old item of a progress message posted anew |
| `src/hub.ts` | `Session.turn` | 2.1: `onAgents` with the request's `at`, the step of the lead's `message`, the note's condition with `peer` |
| `src/hub.ts` | `Session.step` | returns the item of the step's line: its start's, its end's when posted alone, none when finished |
| `src/hub.ts` | `Session.afterAnswer` | the reminder held while `agents.working()` has a card |
| `src/hub.ts` | `Session.pass`, `onUpdate`, `route`, `addressing`, `hold`, `onReaction`, `onDeleted` | 2.2; `pass` and `onUpdate` call `route` in place of `prompt`; `onDeleted` drops a held message; `asked` |
| `src/hub.ts` | `Session.groupMessage`, `deliver`, `deliverToAgents`, `delivered`, `settle`, `promptClaude` | 2.3; `deliveries`, the number of the last delivery |
| `src/service.ts` | `SessionLike.delivered`, `SessionLike.forgetAgents`, `Service.routes`, `onAttach`, `onSession` | `POST /delivery`; `delivery` lines only to the writers of `entry.pid`; `forgetAgents` beside `endToolApprovals` when the Claude Code process changed (Q17 A) |
| `src/session.ts` | `Deliveries`, `deliveriesTool`, `deliveryPollMs`, `deliveryGapMs`, `reportAttempts`, `reportRetryMs`, `noHooksModule`, `deliveryTexts`, `ServiceLink.delivered`, `startSession`, `channelNotification`, `channelInstructions` | 4.2, 4.4, 4.6; `reportAttempts = 15`, `reportRetryMs = 1_000` |
| `hooks/delivery.ts` | new | 4.3; its own `Delivery`, `DeliveryResult` and `DeliveryReport` |
| `hooks/hooks.json` | `modules`, `TeammateIdle` | `["delivery.ts"]`; TeammateIdle runs `hook turn`, `async`, as SubagentStop |
| `test/tsconfig.json` | `include` | `../hooks/**/*` |
| `test/unit/spec.test.ts` | the files of `// spec:` lines | `src/*.ts` and `hooks/*.ts` |
| `spec/api.md` | 4.1, 4.3, 4.5, 4.6, new anchors `named-agents`, `addressing` | the tool `deliveries`, the posts of 4.7, addressing, `pass_on` and `delivered_to`, the channel paragraph, `/delivery`, the `delivery` line |
| `spec/architecture.md` | 8.1, 8.2 rows, 8.3, plugin files | anchors `hub-session-addressing`, `hub-session-held`, `hub-session-deliveries`, `hub-session-agentposts`, `control-leadingnames`, `session-deliveries`, `protocol-delivery`, `hooks-delivery`; the rows of the changed declarations; the hooks module in the system diagram |
| `spec/flows.md` | `## 45. Named agents in the session group` | the flows of section 3 |
| `REFERENCE.md` | new `### Named agents` after `### Goals`; `### Sessions and their groups` | what the group shows, how to address an agent, the question, Claude's copy, the prompts with `pass_on` and `delivered_to`; the board's count |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the tests of section 7 |

Each new declaration in `src/` and `hooks/` gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks.

## 7. Tests

`npm test` in the package runs the unit tests; CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`). The hub's tests are in `sessions.test.ts`, `describe("named agents")`, with `FakeChat` of `test/unit/fixtures.ts`; the hooks module's in the new `test/unit/delivery.test.ts`, with a fake `$` that records `send`, `append`, `call` and `after`.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R1, R11 | `sessions.test.ts` | delivers a member's message that starts with @NAME of a named agent to that agent, and of a teammate in any letter case | the attach line `{delivery: {text, from, item, id, to: [{id, name}], forClaude: "copy"}}`; no `prompt` line |
| R2 | `sessions.test.ts` | delivers a reply without leading names to the agents of the replied post: its marked message, its progress message, the → line to it, its ⛔ line and the forwarded reply, and to both agents of a post of two | `to` of each delivery line; a reply to the question and to Claude's answer: a `prompt` line |
| R3 | `sessions.test.ts` | replies forwarded to @NAME, small and silent, quoting the message, once every agent got it | `forwarded to @reviewer, @tester` as `small`, priority -1, `quotedItemId` |
| R4 | `sessions.test.ts` | passes a message refused for an agent, or without a report in 30 s, to Claude once, with pass_on of those agents and delivered_to of the others, and forwarded to the others | `{prompt: {..., passOn: [tester], delivered: [reviewer]}}` once; `forwarded to @reviewer`; a mocked clock |
| R4, D23 | `sessions.test.ts` | settles a message and its edit, made before the first report, each on its own report | delivery lines with ids 1 and 2; 1 sent, 2 refused: `forwarded to` for 1, a `prompt` with `passOn` for 2 |
| R4, D9 | `sessions.test.ts` | gives Claude the message with delivered_to when the report has copyRefused (Q16 A) | `{prompt: {..., delivered: [reviewer]}}`; `forwarded to @reviewer` |
| R4 | `sessions.test.ts` | passes a reaction to an agent's post to Claude only | `prompt` line with the emoji; no `delivery` line |
| R4 | `sessions.test.ts` | receives the file of a message to an agent and puts its path in the delivery | `file` of the line |
| R4 | `sessions.test.ts` | replies Session N is not running to a message for an agent while Claude Code is not attached | the post, priority 1, quoting the message; no `delivery` line |
| R4 | `delivery.test.ts` | sends the agent's text to each agent, appends Claude's copy once all got it, none when one refused or the delivery has no copy, and reports them at the next poll | `send` calls with `{agentId}`; one `append`; the `report` of the next `call` |
| R4 | `delivery.test.ts` | reports a refused or rejected append as copyRefused, and logs it | `report.copyRefused`; the `$.ui.log` text |
| R4 | `delivery.test.ts` | repeats a failed poll after 1 s, then 2 s, keeping its report, and reads a malformed reply as no delivery | `after` delays; `report` of the repeated call |
| R4 | `delivery.test.ts` | registers session.start, and polls after next only in an interactive session | the hook of `session.start`; no `call` for `isInteractive` false |
| R4 | `delivery.test.ts` | declares Delivery, DeliveryResult and DeliveryReport as src/protocol.ts does | assignments both ways between the two declarations, checked by the compiler |
| R4 | `session.test.ts` | renders a delivery line into the agent's text and Claude's copy with the sender, the quote line, the file and edited, and no copy for forClaude prompt, hands it to a waiting call of deliveries, and passes the next call's report to the service | the tool's result; `POST /delivery` body |
| R4 | `session.test.ts` | refuses each agent of a delivery at once when no call of deliveries came in the last 10 s, and a queued one after 10 s | `POST /delivery` with a report of `refused` results |
| R4 | `session.test.ts` | returns none to an older call of deliveries when a newer one comes, and to a cancelled call | `{}` for each |
| R4 | `session.test.ts` | retries POST /delivery on 409, as hook turn retries /turn | two 409 replies, then 200: three requests |
| R4 | `session.test.ts` | lists deliveries with its description, sends pass_on and delivered_to for a prompt with passOn and delivered, and tells Claude in the channel instructions how messages to agents reach it | `tools/list`; `meta.pass_on`, `meta.delivered_to`; `instructions` |
| R4 | `service.test.ts` | passes the report of POST /delivery to the session, writes a delivery line only to the attachment of the session's process, and refuses POST /delivery with 409 for an unknown session and 503 while stopping | the fake session's `delivered`; the lines of two attachments; the statuses |
| R5 | review | the diff changes no file outside `packages/simplex-chat-mcp` and `plans/` | `git diff --stat` of the pull request |
| R6, R10 | `sessions.test.ts` | posts an agent's message to Claude and its report in full as *@NAME:* TEXT, silent, in parts, and the result of its turn unless it repeats its last text | `*@reviewer:* …` priority -1; a long text in two parts, the first marked; the repeated result not posted |
| R6, R10 | `sessions.test.ts` | posts an agent's message to team-lead or to * in full (Q18) | `*@reviewer:* …` for each |
| R6, R10 | `sessions.test.ts` | writes an agent's name with viewName in its posts | `*@'code reviewer':* …`, `🤖 @'code reviewer' · …` |
| R6, R10 | `sessions.test.ts` | posts no note for a named agent's message or report, and keeps it for an unnamed subagent and for another session | `peer` of a named agent: no note; `peer` of an unnamed subagent: the note |
| R7 | `agents.test.ts`, `sessions.test.ts` | the subagent tests of master, unchanged, and an unnamed subagent's report and stop post no marked message | the card texts of master; no `@` post |
| R8 | `hook.test.ts` | sends agent.failed at TeammateIdle after a turn whose last entry is an API error and nothing after a turn that answered, task.stopped for a task notification at a usage limit, and no note for a teammate's message | request bodies |
| R8, R10 | `sessions.test.ts` | posts ⛔ @NAME stopped: REASON with priority 1 for a failed teammate and for a named agent at a usage limit, ends its progress message ❌, and posts a subagent's stop note as on master | the posts; the card's text |
| R9 | `agents.test.ts` | shows a named agent and a teammate with @NAME, an idle teammate with idle since HH:MM without a clock or a stall, an ended one with ✅ and the first line of its last text, and resumes an ended or idle one on its own card | `cardText`; `start` of a known ID returns the same card |
| R9, R10 | `agents.test.ts` | applies an agent's events by at: an idle before its older message leaves it idle and posts the message only when it differs, and an older step does not resume an idle teammate | `run`; `Spoken` with and without `post` |
| R9 | `agents.test.ts` | sets since at each idle of a teammate, also when it was idle | `since` of two idles |
| R9 | `sessions.test.ts` | edits an idle teammate's progress message in place and a working one as new, and posts it anew when the core refuses its edit, then deletes the old one for everyone | `updatePriorities` `asNew`; a refused update, a new send, a deletion with `broadcast` |
| R9 | `sessions.test.ts` | keeps a named agent's and a teammate's progress message live past 23 hours, and ends a subagent's | the card texts after 23 hours |
| R10 | `sessions.test.ts` | completes the step line of Claude's message to an agent as → @TO: SUMMARY, and keeps it for another recipient | the update's text; `🔧 SendMessage` for `to: "uds:…"` |
| R10 | `sessions.test.ts` | posts an agent's message to another agent as → @TO: SUMMARY, the post of TO (D14, Q18) | the post; a reply to it delivered to TO |
| R10 | `hook.test.ts` | sends a teammate's start with its role, name and team, its SendMessage as message without a step, nothing for a SendMessage whose message is not a string other than an approved shutdown, its approved shutdown as stop, its SubagentStop as idle, a named agent's SubagentStop as stop, all in full, and the lead's SendMessage as message with the step's end | request bodies |
| R10 | check 4 | the plugin's own delivery gets no → line; the hub gets no step for `$.session.send`, so a unit test of this rule can't fail | the group in a real session |
| R11 | `commands.test.ts`, `describe("leadingNames")` | reads the names of the table of 4.5 | the names |
| R11 | `sessions.test.ts` | addresses by leading names: a mention, a member's or Claude's name in any letter case, or no name to Claude; an agent with a member or a mention to the agent; a member before an agent of its name (Q19 A); @Claude @reviewer to reviewer with forClaude prompt (Q19 A); What did @reviewer find? to Claude | `prompt` or `delivery` lines |
| R11, R13 | `sessions.test.ts` | routes an edit by its new text: @reviewer edited to @tester delivers the new text to tester, marked edited, and an unchanged text passes nothing | `delivery` line `edited` |
| R12 | `sessions.test.ts` | holds a message with an unknown leading name and asks with the close agent, the close agents or every agent, quoting it, without a priority, and holds nothing in a session without named agents | the question texts; no `prompt` line |
| R12, R13 | `sessions.test.ts` | asks again when a held message is edited to another unknown name | a second question; no `prompt` line |
| R12 | `sessions.test.ts` | drops a held message when it is deleted | a 👍 on its question after the deletion: no `delivery` line |
| R12 | `sessions.test.ts` | drops the oldest held message behind 100 newer ones | a 👍 on its question: no `delivery` line |
| R12 | `sessions.test.ts` | counts a mention whose member left the group | `mentions` without `memberRef`: a `prompt` line |
| R13 | `sessions.test.ts` | sends a held message on after an edit of the name by a member below admin, or after a 👍 or ✅ of any member with one close agent (Q16 A); passes a reply to the question to Claude; and passes no reaction on the question to Claude, with several close agents or after the message was sent on (Q16 A) | the lines in order |
| R14 | `agents.test.ts` | counts no idle teammate as working or stalled | `agentsLine` |
| R14 | `sessions.test.ts` | shows the working named agents on the board without idle teammates | `boardSession().text` |
| R15 | `agents.test.ts` | finds the newest agent with a name in any letter case or its ID, also after its end and after 100 ended subagents | `named` |
| R15 | `agents.test.ts` | forgets the named agents and teammates at a new Claude Code process, and keeps subagents and workflows (Q17 A) | `named` and `all` after `forget` |
| D20 | `hook.test.ts` | reads a user row that starts with the first line of Claude's copy as no prompt, so the tool uses of a turn and its prompt record are counted past it | `toolUses` with such a row |
| goal D19 | `sessions.test.ts` | resumes a blocked goal with the prompt after a delivery, and not with a delivery to agents alone (Q16 A) | `▶️ Goal resumed` after `promptClaude` only |
| goal D34 | `sessions.test.ts` | holds the reminder while a named agent or a teammate works, and not while a teammate is idle | `↻` posts |
| hooks | `plugin.test.ts` | the existing test of `hooks.json`, with `modules` of `["delivery.ts"]` and TeammateIdle | the file |
| core | `test/e2e/service.test.ts` | an owner's @reviewer message after a teammate's start reaches the attach stream as a delivery line, a sent report posts forwarded to @reviewer, and @reviwer gets the question | real cores; the owner's view of the group |

Tests of master that change with the rules above:

| File | `it` of master | Change |
|---|---|---|
| `hook.test.ts` | send the start of a subagent ... and nothing for a teammate or without a record | a teammate's record sends a start with role `teammate` |
| `hook.test.ts` | send a subagent's tool uses as its steps, its hand-back as its report and its stop with the first line of its answer | the report and the stop in full |
| `hook.test.ts` | send a one-line note of each kind of Claude Code's own prompt ... | `peer` beside the notes of the peer prompts |
| `hook.test.ts` | send a note of a teammate's message with its sender and summary ... | no note for a teammate's message |
| `hook.test.ts` | send the stop of an agent at a usage limit as the note of what stopped and why ... | `task.stopped` with the reason of each usage limit |
| `hook.test.ts` | send the stop of a teammate from its failed idle notification as the note ... | no note and no stop: the stop is sent at TeammateIdle |
| `sessions.test.ts` | posts a stop line with priority 1, as the session's own stop line, also for a subagent ... | the teammate's line from `agent.failed`: `⛔ @wasm-sandbox stopped: …` |
| `agents.test.ts` | shows an ended agent with its status, time, steps and tokens of its task, and its report ... | `report` with the time |

The end-to-end harness runs the hooks and the session server without Claude Code. The engine's part is checked in a real session, as new last checks of `TESTING.md`, "Checks in a real session", by the implementing agent, with the plugin loaded by `--plugin-dir`. Checks 6, 9 and 10 run first with a probe hooks module of the implementing agent, before the commit that depends on them; a record other than this part states is entered in questions.md, and that commit waits for the answer.

1. Pack the plugin with `npm pack`, extract the archive into a new folder and run `claude plugin validate` on its `package` folder: it lists the module `hooks/delivery.ts`, its hook `session.start` and its calls `$.mcp.call`, `$.session.send`, `$.session.append`, `$.clock.after`, `$.ui.log`, and reports no file it cannot load.
2. Ask Claude to start a teammate `reviewer` that reads a file and reports to Claude. The group shows `🤖 @reviewer · …`, edited with its steps; its message in full as `@reviewer: …`, the mark bold; then `idle since HH:MM`.
3. Reply to that message. `forwarded to @reviewer` follows, small, and reviewer answers. While Claude is idle, Claude Code starts no turn: no opening message, no answer, the board stays `🔴 idle` (D20). Then ask Claude what you asked reviewer: Claude answers with the text. The transcript has the appended row, of type `user`, `isMeta` true, its text starting with the copy's first line; record its `origin` field.
4. The group shows no `→` line for the plugin's own delivery (R10); this check is the test of that rule.
5. `@reviwer hi`: the question. Edit it to `@reviewer hi`: forwarded. Again with a 👍 of another member on the question: forwarded.
6. Before commit 4, with the probe module: press Esc in the terminal while Claude works, then call `$.session.send` to a teammate; record whether Claude Code refuses it, its `reason`, until when, and whether the teammate reads the message. After commit 4: Esc, then `@reviewer hi`: as recorded, Claude gets it with `pass_on="reviewer"`, the group shows `→ @reviewer: …` and no `forwarded to`.
7. Ask Claude to start a named background agent; at its end, `✅` and its result; `@NAME continue` resumes it on its own progress message. Ask Claude to shut reviewer down: its progress message ends with `✅`; `@reviewer hi` resumes it, and its progress message shows it working again.
8. Ask Claude to start an unnamed background subagent: its record has no `name`, and its progress message is `🤖 TYPE · DESCRIPTION`, as on master. A record with a `name` that Claude Code set itself is entered in `questions.md`, and the role is taken from the `name` of the lead's `Agent` call instead.
9. Before commit 4, with the probe module: record whether its `$.mcp.call` of a tool of the plugin runs the plugin's PreToolUse and PostToolUse command hooks, and the Claude Code version. When they run, the matchers of `hooks.json` exclude the tool `deliveries`: `^(?!mcp__plugin_simplex_simplex__deliveries$).*` in place of `*`, and `mcp__plugin_simplex_simplex__(?!deliveries$).*` for `allow.js`; the record is repeated with them, and `plugin.test.ts` checks the matchers.
10. Before commit 3: make a teammate's turn end at an API error, as with a local proxy named by `ANTHROPIC_BASE_URL` that answers every request with HTTP 529 from the teammate's start until Claude Code's retries end; record which of TeammateIdle, SubagentStop and StopFailure run, with their inputs, and the last entry of the teammate's transcript. After commit 3: the group shows `⛔ @reviewer stopped: REASON`, and the progress message ends `❌`.

## 8. Order of work

One pull request, `mcp: named agents in session groups, addressed by reply and @name`, from `ep/named-agents`, stacked on `ep/plugin-goal`, as one topic. Each commit passes `npm test`:

| Commit | Content | Tests |
|---|---|---|
| 1 | the plan folder, parts 1 to 3 | |
| 2 | `mcp: progress messages of named agents and teammates`: `protocol.ts` roles and events, `hook.ts` start, end and `isPrompt`, `agents.ts` runs, events by `at`, cards and board, `forget`, the hub's cards, a refused edit's old item deleted, the 23-hour rule and the goal's reminder, `firstLine` and `shortened` moved, `isRefusedEdit` exported | R7, R9, R14, R15, D20, goal D34 |
| 3 | `mcp: named agents' messages, results and stops in full`: `hook.ts` messages, `peer`, `taskOf`, `agentFailure`, TeammateIdle in `hooks.json`; the hub's `postAgent`, `postStop`, `agentPosts`, the lead's arrow step; after check 10 | R6, R8, R10 |
| 4 | `mcp: messages to named agents by reply and @name`: `leadingNames`, `isMemberName`, `membership`, addressing, held messages, `asked`, `sending`, `/delivery`, the session server's tool and texts, the hooks module, `modules` of `hooks.json`; after checks 6 and 9 | R1 to R4, R11 to R13, goal D19 |
| 5 | `mcp: document named agents`: `spec/`, `REFERENCE.md`, `TESTING.md`, the end-to-end test | the end-to-end test, `spec.test.ts` |

Work that an open question touches waits for its answer: Q16 and Q19, commit 4; Q17, `forget` in commit 2 and the session with named agents in commit 4; Q18, the idle line in commit 2 and the agents' lines in commit 3. An answer other than A changes the lines that name it, in this pull request. After the merge and the box's sync, the running service is stopped, and each Claude Code session is started again, so that its session server has the tool `deliveries` and Claude Code loads the hooks module.
