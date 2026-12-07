# Named agents in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Parts 1 and 2 decide every item; the owner's answers to Q16 to Q19 are D27 to D30.

Code is in `packages/simplex-chat-mcp`, read at master `32095e85f`, which has `ep/plugin-goal` (#8479) merged. The API of the hooks module is read from the declarations of Claude Code 2.1.311 (`claude-code.d.ts` of its skill `plugin-authoring`, early access, D17). The hook inputs of named agents are the facts of `plans/2026-11-14-mcp-teammate-profiles.md` on the branch `ep/mcp-teammate-steps`, recorded with Claude Code 2.1.325; fact F3 is read from the code of Claude Code 2.1.311:

| Fact | What it states |
|---|---|
| 3 | `subagents/agent-ID.meta.json` beside the session's transcript: `agentType`, `name`, `description`, `taskKind`, `teamName`, `color`, `toolUseId` |
| F1 | a teammate: SubagentStart with `agent_type` equal to its name; its tool hooks with its `agent_id`, `SendMessage` included; SubagentStop at the end of each of its turns, with `last_assistant_message`; a record with `taskKind` `in_process_teammate`; an approved shutdown is its PostToolUse of `SendMessage` with `type` `shutdown_response` and `approve` true; its message reaches the lead without a UserPromptSubmit hook |
| F2 | a named background agent: its report is its `SubagentHandback` call, before SubagentStop, and reaches the lead as a prompt of origin `peer` with `handback` |
| F3 | a teammate's end and resumption: the lead's `SendMessage` with `{type: "shutdown_request"}` writes the request to the teammate's inbox; the teammate's `SendMessage` with `{type: "shutdown_response", approve: true}` writes `shutdown_approved` to the lead's inbox and ends the teammate: one in the lead's process aborts its loop, one in a terminal pane exits; the lead then removes it from the team file and from its team context, marks its background task completed, unassigns its open tasks of the task list and gets `teammate_terminated`, "NAME has shut down."; a `SendMessage` to a teammate that does not run resumes it in the lead's process from its transcript, or fails with "Cannot resume teammate: …"; at its exit, Claude Code kills the panes of the teammates it started and deletes its team directories; the tools TeamCreate and TeamDelete are removed, and a session has one implicit team (`claude-code.d.ts`: `Agent.team_name`, "Deprecated; ignored") |

What these sources do not state is recorded in a real session before the commit that depends on it: checks 6, 9 and 10 of section 7.

## 0. Details decided in this part

| Detail | Decision | Follows from |
|---|---|---|
| role of an agent | read from its record at SubagentStart: `taskKind` `in_process_teammate` → teammate, named by the record's `name`, else `agent_type`; another `taskKind` → no agent, as on master; a non-blank `name` → named agent; else unnamed subagent | R9, R7, facts 3, F1 |
| names in posts | `@` and `viewName(name)` in every post: progress titles, marks, `→` lines, lines between agents, `⛔` lines, `forwarded to` and the question; `viewName` quotes a name with white space or a final punctuation mark, as the grammars of 4.5 read it | R10, R11 |
| title of a progress message | `🤖 @NAME · DESCRIPTION` for a named agent and a teammate; `🤖 TYPE · DESCRIPTION` for a subagent, as on master | D13, R7 |
| idle line | `idle since HH:MM UTC · N steps · X tokens`; HH:MM of `Agent.changedAt`, in 24 hours, in UTC | D13, D29, mockup 1-05 |
| clock of a working named agent | from its start, or from its last resumption | R9 |
| edits of a progress message | working: at most every 5 s, as new; idle: at once, in place; ended: at once, as new; all priority -1 | D13, R9 |
| a progress message the core no longer edits | for a named agent or a teammate, an edit refused with `invalidChatItemUpdate` or `chatItemNotFound` (`isRefusedEdit`) posts the message anew, then deletes the old item for everyone (`CIDeleteMode.Broadcast`), as the board deletes a message it replaces (`renderEntry` of `main-group.ts`); the new item has the same title, so a reply to it reaches the agent; the end after 23 hours stays for subagents and workflows only | R9, core: `memberEditTimeLimit`, `asNewItemTs` |
| order of an agent's events | by the request's `at`, the start of the hook's process, as master orders texts and steps; `Agent.changedAt` is the `at` of the event that last changed `run`; an older event changes no `run`: its text is posted unless it repeats, and its step is counted only on a working card | R9, R10; `hooks.json`: the agents' hooks run `async` |
| resumption | a start, a step, a report or a message newer than `changedAt` makes an idle or ended named agent or teammate working on its own progress message | D17, R9 |
| a teammate's turn end | the hook sends every SubagentStop as `stop`, and the service reads the role from the card; each `stop` of a teammate that has not ended, newer than `changedAt`, makes it idle and sets `changedAt` to its `at`, also when the teammate was idle: a message of the plugin wakes it without a step | D13, R9 |
| the result in a progress message | the first line of the agent's last text, cut at 200 characters | R9 |
| texts of the hook | a report, a message, a turn's result and an answer in full, cut at 250,000 characters (`cut`) | D14 |
| marked message | `*@NAME:* TEXT`, the mark bold, as D5's words and mockup 1-05 show it; every part of a long text marked, each cut to fit with its mark, so that each part is attributed and a reply to any part reaches the agent; every part with priority -1 | D5, D14, R2, R10, U9 |
| a repeated result | a turn's result equal, trimmed, to the agent's last posted text is not posted; nor is a message older than `changedAt` equal to the posted result | D14 |
| an agent's message | to the name or ID of another known agent: `@FROM → @TO: SUMMARY`; to any other recipient, the lead's `team-lead` and `*` included: a marked message | D14, D29, R10 |
| SUMMARY | the message's `summary`, else its first line, cut at 200 characters | D14 |
| the lead's message to an agent | its step line is completed as `→ @TO: SUMMARY`; a message to another recipient keeps its step line, as on master | R10 |
| structured messages | a teammate's approved shutdown ends it, as `shutdown`; other protocol frames post nothing | F1 |
| an agent's stop | `⛔ @NAME stopped: REASON`, small, priority 1; `⛔ @NAME stopped` when REASON is empty, as on master; the agent ends `failed`. A teammate: at its TeammateIdle, when the newest assistant entry of its transcript is an API error (`isApiErrorMessage`), REASON the first line of that entry's text; check 10 records it before commit 3. A named agent: at its task notification of a usage limit. A subagent: its stop note, as on master | D12, D14, R8; F1; `claude-code.d.ts`: `TeammateIdleHookInput` |
| notes of agents' prompts | `✉️ Message from NAME` of a teammate's message is no longer posted; the note of a peer prompt, `✉️ Message from NAME` or `📋 Report from subagent NAME`, is not posted when its sender, `origin.name` else `origin.from`, is a known agent (`referencedAgent`), whose message or report is posted in full | D14, R10; F2 |
| leading names | the grammar of 4.5; names compared in lower case, by `toLowerCase` | D15, D21, R11 |
| order of the checks of one leading name | a mention, then a known agent, then a member's or Claude's name, else unknown: a typed name of both an agent and a member is the agent's | R11, D18, D21, D30 |
| Claude named beside agents | a message whose leading names include an agent's and Claude's, by mention or by name: the agents get it, and Claude gets the copy without a turn, as for a member named beside them | D20, D26, D30 |
| known agents | the newest named agent or teammate of each name, `KnownAgent` `{id, name, role}`, in the order of the names' first starts, in the group's data (`SessionGroupData.agents`) for the session's life; written at a start whose name is new, or whose name had another agent, and at no other event; a name's entry is replaced by a newer agent of that name and is kept after its agent ends, since a message resumes a stopped agent (F3) | R15, D28 |
| a session with named agents | the group's data has a known agent | R12, D28 |
| the agents of a post | read from the first line of the replied item when Claude's core sent it, `quotedItem.chatDir` `groupSnd` with an `itemId`, by `postNames` (4.5), each name looked up among the known agents; the quoted text is the replying member's copy of Claude's item (`QuotedMsg.content`; `getChatItemQuote_` of `Store/Messages.hs` sets `CIQGroupSnd` and finds the item by its shared message ID) | R2, D23, D28 |
| a post of Claude that starts as a mark | read as the post of the agent it names, as members read it | R2 |
| a known agent after a restart of the service | its first event other than a start, with no card of its ID, starts its card from the group's data, titled `🤖 @NAME`, as its description is in its record only; then the event applies | R9, D28 |
| close agents | edit distance of the names in lower case at most 2 and at most a third of the longer name, rounded up; or the typed name, of 3 characters or more, starts the agent's name | D16, D24 |
| the question | `@NAME is not an agent of this session. Did you mean @A?`; several names `@A, @B or @C`; the close agents, or every known agent, in the order of the names' first starts; a reply to the held message, without a priority | D19, D24, D25 |
| a confirming reaction | 👍 or ✅ on the newest question of a held message, by any member who can send, with one close agent; every question is read by its text (`isHeldQuestion`), so no reaction on a question reaches Claude, and a reaction on an earlier question, asked before an edit of its message or before a restart of the service, sends nothing | D24, D27 |
| a held message ends | at its sending on, at its edit to Claude, at its deletion, or behind 100 newer held messages | R12, R13 |
| edits | an edit of a message routed to Claude, to agents or held is routed by its new text when the text changed | D23 |
| `forwarded to` | `forwarded to @A, @B`, small, as mockups 1-05 and 1-06 show it; the agents that got it, one reply per delivery, priority -1 | D8, D25 |
| deliveries | each delivery has an ID, `Delivery.id`, made by `randomUUID()` of `crypto`, so that a report from before a restart of the service names no delivery of the new service; an edit of a message for agents is a new delivery; a report settles its own delivery only | D17, D23, D28 |
| wait for the results | 30 s; an agent without a result counts as refused | D17 |
| Claude's copy | appended by the hooks module once every agent got the message, also when Claude is named beside the agents; Claude Code's refusal of it is reported with the results, as `copyRefused`, and Claude then gets the message as a prompt with `delivered_to` | D9, D20, D27, D30 |
| a lost report | the session server retries `POST /delivery` on 409, in up to 15 attempts 1 s apart, as `hook turn` retries `/turn`; a report still lost counts as refused after 30 s, so the agent can get the message twice, from the plugin and from Claude | D17 |
| Claude Code without a polling hooks module | refused at once, so Claude gets the message to pass it on | D27 |
| polling | the hooks module polls only in an interactive session: `isInteractive` of `session.start` | `claude-code.d.ts`: `SessionStartInput` |
| refusal after Esc | `claude-code.d.ts` 2.1.311 names no refusal of `$.session.send` after Esc among the reasons of `isDelivered: false`; check 6 records the behaviour before commit 4, and another behaviour is entered in questions.md | D17 |
| prompt after a delivery | one prompt, on the delivery chain, when an agent did not get the message or Claude's copy was refused: `pass_on`, the agents that did not get it, and `delivered_to`, those that did; neither it nor a delivery resumes a blocked or paused goal | D17, D27, goal D19 |
| goal reminders | held while a named agent or a teammate works; an idle teammate holds none | goal D9, D34 |
| cards kept | named agents' and teammates' cards for the service's life; ended subagents and workflows, the newest 100, as on master | R9, R15 |
| Claude's copy in the transcript | a user row whose text starts with the copy's first line, `A copy of a message of the SimpleX group of this session`, is no prompt in the hook's reading of the transcript; the plugin alone writes that line outside channel tags, and the transcript's spelling of `origin` for an appended row is not declared | D20 |
| the hooks module's types | `Delivery`, `Sent`, `DeliveryResult` and `DeliveryReport` are declared in `hooks/delivery.ts`, which imports no file of `src/`: the npm package ships `hooks` without `src`, and an import of `hooks/` by `src/protocol.ts` would move the build from `dist/` to `dist/src/`, as `tsconfig.json` sets no `rootDir`; `delivery.test.ts` checks that both declarations match | `package.json` `files`; `claude-code.d.ts`, its header |

## 1. Types

The added and changed declarations. `// master` stands for the fields of master, unchanged.

```ts
// protocol.ts: hook → service

export type AgentRole =
  | {role: "subagent"; type: string; toolUse?: string}
  | {role: "named"; name: string; toolUse?: string}
  | {role: "teammate"; name: string}

export type AgentStart = {description: string; transcript: string} & AgentRole

export type AgentEvent = {id: string} & (
  | {start: AgentStart}
  | {step: Step}
  | {report: string}
  | {stop: string}
  | {shutdown: true}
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
  limit?: string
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

export interface AttachLine {
  prompt?: GroupMessage & {passOn?: [string, ...string[]]; delivered?: [string, ...string[]]}
  delivery?: GroupMessage & {id: string; to: [AgentRef, ...AgentRef[]]}
  permission?: {requestId: string; behavior: "allow" | "deny"}
  tools?: ApprovedTool[]
}

// protocol.ts and hooks/delivery.ts: session server → hooks module, in the result of the tool `deliveries`

export interface Delivery {
  id: string
  item: number
  to: [string, ...string[]]
  text: string
  copy: string
}

// protocol.ts and hooks/delivery.ts: hooks module → session server → service

export type Sent = {agent: string; sent: true}

export type DeliveryResult = Sent | {agent: string; refused: string}

export type DeliveryReport =
  | {delivery: string; results: [DeliveryResult, ...DeliveryResult[]]; copyRefused?: undefined}
  | {delivery: string; results: [Sent, ...Sent[]]; copyRefused: string}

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
type Idle = {state: "idle"}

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

export interface KnownAgent extends AgentRef {
  role: NamedAgent["role"]
}

export interface Workflow extends Live {
  // master
  run: Run
}

export type AgentPost =
  | {marked: string}
  | {to: string; summary: string}

export type Spoken = {agent: Agent} | {agent: NamedAgent; post: AgentPost}

// hub.ts

interface SessionGroupData {
  // master
  agents?: [KnownAgent, ...KnownAgent[]]
}

type Addressing =
  | {to: "claude"}
  | {to: "agents"; agents: [AgentRef, ...AgentRef[]]}
  | {to: "held"; name: string}

interface Held {
  question: number
  suggested?: AgentRef
  message: T.AChatItem
}

interface Sending {
  id: string
  chatItem: T.ChatItem
  message: GroupMessage
  to: [AgentRef, ...AgentRef[]]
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
  has(id: string): boolean
  start(id: string, start: AgentStart, at: number): Agent
  workflow(run: WorkflowRun, now: number): Workflow
  step(id: string, step: Step, at: number): Agent | undefined
  report(id: string, text: string, at: number): Spoken | undefined
  message(id: string, message: AgentMessage, to: KnownAgent | undefined, at: number): Spoken | undefined
  stop(id: string, text: string, at: number): Spoken | undefined
  shutdown(id: string, at: number): Agent | undefined
  fail(id: string, at: number): NamedAgent | undefined
  task(end: TaskEnd, at: number): Card | undefined
  endAll(now: number): Card[]
}
export function isNamed(card: Card): card is NamedAgent
export function knownAgent(agent: NamedAgent): KnownAgent
export function agentNamed(known: KnownAgent[], name: string): KnownAgent | undefined
export function referencedAgent(known: KnownAgent[], ref: string): KnownAgent | undefined
export function withAgent(known: KnownAgent[], agent: KnownAgent): [KnownAgent, ...KnownAgent[]] | undefined
export function knownAgentStart(agent: KnownAgent, sessionTranscript: string | undefined): AgentStart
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
}
function agentRole(record: AgentRecord, type: string | undefined): AgentRole | undefined
async function agentStart(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined>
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
export function postNames(text: string): string[]
export function isHeldQuestion(text: string): boolean
class Control {
  isMemberName(name: string): boolean
}

// main-group.ts
export function isRefusedEdit(error: unknown): boolean

// hub.ts
class Session {
  private readonly held: Map<number, Held>
  private readonly sending: Map<string, Sending>
  private agentOrder: Promise<void>
  private get known(): KnownAgent[]
  delivered(report: DeliveryReport): void
  private saveAgent(agent: KnownAgent): void
  private addressing(item: T.ChatItem): Addressing
  private repliedAgents(quote: T.CIQuote | undefined): [AgentRef, ...AgentRef[]] | undefined
  private route(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: "message" | "edit"): Promise<void>
  private groupMessage(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<GroupMessage | undefined>
  private deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<boolean>
  private deliverToAgents(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: "message" | "edit", to: [AgentRef, ...AgentRef[]]): Promise<void>
  private settle(sending: Sending, report: DeliveryReport | undefined): void
  private promptClaude(sending: Sending, sent: AgentRef[], refused: AgentRef[]): Promise<void>
  private hold(ci: T.AChatItem, text: string, name: string): Promise<void>
  private postAgent(name: string, post: AgentPost): void
  private postStop(name: string, reason: string): void
  private onAgents(agent: AgentEvent | undefined, task: TaskEnd | undefined, workflow: WorkflowRun | undefined, at: number): Card | undefined
  private postCard(card: Card): void
  private showCard(card: Card, now: number): Promise<unknown> | undefined
  onReaction(event: CEvt.ChatItemReaction): void
  onUpdate(ci: T.AChatItem): void
  onDeleted(ci: T.AChatItem): void
}
function closeAgents(name: string, agents: AgentRef[]): AgentRef[]
function editDistance(a: string, b: string): number
function questionText(name: string, agents: AgentRef[]): string
function sessionDataOf(customData: object | undefined): SessionGroupData | undefined
function knownAgentsOf(value: unknown): [KnownAgent, ...KnownAgent[]] | undefined

// service.ts
export interface SessionLike {
  // master
  delivered(report: DeliveryReport): void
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
function deliveryReportOf(value: unknown): DeliveryReport | undefined
function channelNotification(line: AttachLine): {method: string; params: {[key: string]: unknown}} | undefined

// hooks/delivery.ts, the hooks module, with its own Delivery, Sent, DeliveryResult and DeliveryReport
export function register(on: On): void
export function poll($: Engine, report: DeliveryReport | undefined, retryMs: number): Promise<void>
export function deliver($: Engine, delivery: Delivery): Promise<DeliveryReport>
export function deliveryIn(reply: McpReply): Delivery | undefined
```

`Engine`, `On` and `McpReply` of `hooks/delivery.ts` declare the part of Claude Code's API that the module calls, with the shapes of `claude-code.d.ts` 2.1.311: `$.mcp.call(server, tool, args)` resolving `{content, isError, structuredContent?}`; `$.session.send({to: {agentId}, text})` resolving `{isDelivered: true}` or `{isDelivered: false, reason}`; `$.session.append({message: {type: "user", content: [{type: "text", text}]}})` resolving `{message, uuid}` or `{deny}`; `$.clock.after(ms, fn)`; `$.ui.log(text)`; `on("session.start", ($, e, next) => ...)` with `e.isInteractive`. The module imports no file: it declares `Delivery`, `Sent`, `DeliveryResult` and `DeliveryReport` itself, as section 0 states.

| Type, field | Values |
|---|---|
| `AgentRole.type` | subagent: `agent_type`, else the record's `agentType`, else `agent`, as on master |
| `AgentRole.name` | named: the record's `name`, trimmed, not blank; teammate: the record's `name`, else `agent_type` |
| `AgentEvent.report` | `SubagentHandback`'s `message` at its PreToolUse, in full |
| `AgentEvent.stop` | SubagentStop of any agent: `last_assistant_message` in full; a teammate's turn end, a named agent's or a subagent's end |
| `AgentEvent.shutdown` | a teammate's PostToolUse of `SendMessage` with success and `shutdown_response` with `approve` true |
| `AgentEvent.message` | an agent's PostToolUse of `SendMessage` with `tool_response.success` true and a non-blank string `message` |
| `AgentEvent.failed` | TeammateIdle of a teammate whose transcript's newest assistant entry is an API error: `teammate_name`, and the first line of that entry's text |
| `TurnRequest.message` | the lead's PostToolUse of `SendMessage`, as `AgentEvent.message`, in the request of the step's end |
| `TurnRequest.peer` | the sender of a prompt whose record has the origin `peer`: `origin.name`, else `origin.from`, beside the prompt's note |
| `TaskEnd.limit` | the reason of a task notification whose summary matches `limitStop` |
| `AgentRef` | of a named agent or a teammate only: its `agent_id` and its name |
| `GroupMessage` | master's prompt line: the quote line and the text, the sender's display name, the item, the file's path, the quoted item and its sender, `edited` |
| `AttachLine.prompt.passOn` | the names of the agents that did not get the message; Claude passes it on to them |
| `AttachLine.prompt.delivered` | the names of the agents that got the message, in a prompt after a delivery |
| `AttachLine.delivery.id` | the delivery's ID of section 0 |
| `AttachLine.delivery.to` | the agents of `Addressing`, each once, in the order of the leading names or of the replied post's names |
| `Delivery.to` | the IDs of `AttachLine.delivery.to`, in its order |
| `Delivery.text` | the agent's text of 4.6 |
| `Delivery.copy` | Claude's copy of 4.6 |
| `DeliveryResult.agent` | an ID of `Delivery.to` |
| `DeliveryResult.refused` | the `reason` of `$.session.send`, the text of its rejection, or the session server's reason of 4.2 |
| `DeliveryReport` | one per delivery, with a result for each agent of `to` |
| `DeliveryReport.copyRefused` | the `deny` of `$.session.append`, or the text of its rejection; its variant has only `Sent` results, as the module appends the copy only when every agent got the message |
| `Agent.result` | the agent's last text in full: a subagent's report, or its answer when no report came, as on master; a named agent's or teammate's last marked text |
| `Agent.startedAt` | its start, or its last resumption for a named agent and a teammate |
| `Agent.changedAt` | the `at` of the event that last changed `run`; for an idle teammate, the `at` of its newest `stop`, shown in the idle line |
| `Spoken` | with `post` only for a named agent or a teammate whose event makes a post: a marked message, or the line of a message to another agent |
| `AgentPost.to` | the name of the known agent that the message is for |
| `KnownAgent` | a named agent's or a teammate's `agent_id`, name and role, from its card at its start (`knownAgent`) |
| `SessionGroupData.agents` | the known agents of section 0, in the group's data under `sessionKey`, beside `goal`; absent while the session has none |
| `Addressing.held.name` | the first unknown leading name, in its typed letter case, without `@` and quotes |
| `Held` | by the item of the held message, the newest 100; `question` the item of its newest question; `suggested` the close agent, when `closeAgents(name, known)` has one agent; `message` the held message, its newest edit |
| `Sending` | by `id`, the delivery's ID; `timer` the wait of 30 s |

`Run` and `Idle` replace `Live.end`, so an idle subagent, an idle named background agent and an idle workflow can't be represented; an idle teammate's time is `changedAt`, held once. `AgentRole` gives `type` to a subagent only, and `toolUse` to no teammate. `NamedAgent` has a name, so `knownAgent` is total and `Spoken` admits a post only for a named agent or a teammate. `KnownAgent` has no subagent role, and `SessionGroupData.agents` is absent or non-empty, so "no known agent" has one value. `Held` holds one question per held message, so a reaction on an earlier question finds no entry. The first variant of `DeliveryReport` has `copyRefused?: undefined`, so a report with a refused result and `copyRefused` can't be represented, and `report.copyRefused` is read on both variants. The types of other concepts are unchanged: a prompt for Claude stays `AttachLine.prompt`, a parsed command stays `Command`.

## 2. State machines

### 2.1 An agent's progress message

The state is `Agent.run` of the agent's card in `Agents`. "Stalled" is a working agent with no event for 2 minutes, or 10 minutes with an open step; it is computed for the text and the board, not stored. Events are applied by their `at`: an event older than the card's `changedAt` changes no `run` (section 0, "order of an agent's events").

```mermaid
stateDiagram-v2
  [*] --> working: start, post
  [*] --> working: a known agent's first event after a restart of the service, post
  working --> working: step, report, message
  working --> idle: a teammate's stop
  idle --> idle: a teammate's stop, changedAt refreshed
  idle --> working: start, step, report, message
  working --> ended: stop of a subagent or a named agent, shutdown, task, failed, last detach, hub stop
  idle --> ended: shutdown, failed, last detach, hub stop
  ended --> working: start, step, report, message of a named agent or a teammate
  ended --> ended: stop, task
```

| From | Event, newer than `changedAt` | Role | To | Progress message |
|---|---|---|---|---|
| none | `start` | any | working | posted live, priority -1 |
| none | another event of a known agent: after a restart of the service | named, teammate | working, from `knownAgentStart`, then the event applies | posted live, priority -1, titled `🤖 @NAME` |
| ended | `start` of its ID | subagent | working, a new card | posted, as on master |
| working | `step`, `report`, `message` | any | working, `lastEventAt` its `at` | edited as new, at most every 5 s |
| working, idle | `stop` | teammate | idle, `changedAt` its `at` | edited at once, in place |
| idle, ended | `start`, `step`, `report`, `message` | named, teammate | working, `startedAt` its `at` | edited as new at once |
| ended | `step`, `report`, `message` | subagent | ended | none |
| working | `stop` | subagent, named | ended `completed` | edited at once, as new, live off |
| working, idle | `shutdown` | teammate | ended `completed` | edited at once, as new, live off |
| working, idle | `failed` | teammate | ended `failed` | edited at once, as new, live off |
| working | `task` | subagent, named | ended with its status and figures, keeping an earlier end's time | edited at once, as new, live off |
| ended | `task` | subagent, named | ended, its figures added | edited at once |
| ended | `stop` | any | ended | none |
| working, idle | last detach, hub stop | any | ended `stopped` | edited at once |
| working | 23 hours after its post | subagent, workflow | ended `stopped` | edited, as on master |
| working, idle, ended | an edit refused by `isRefusedEdit` | named, teammate | unchanged | posted anew, live while not ended; the old item deleted for everyone |

| From | Event, older than `changedAt` | Role | To | Effect |
|---|---|---|---|---|
| working | `step` | any | working | counted as on master |
| idle, ended | `step` | any | unchanged | none |
| any | `report`, `message`, `stop` | named, teammate | unchanged | its text posted unless it equals, trimmed, the posted result |
| any | `start`, `shutdown`, `failed` | named, teammate | unchanged | none |

Pseudocode of `Agents`:

```
card(id) ← the newest card with id
newer(a, at) ← at ≥ a.changedAt
has(id): card(id) is not none
start(id, start, at):
  known ← card(id), when start's role is named or teammate
  known → resume(known, at) when newer(known, at); return known
  else → push a new agent: run working, startedAt, lastEventAt and changedAt at; prune; return it
step(id, step, at):
  a ← card(id); a is none, or a subagent that ended → none
  newer(a, at) → resume(a, at)
  a is working → count the step as on master
  return a
report(id, text, at):
  a ← card(id); none, or a subagent that ended → none
  newer(a, at) → resume(a, at)
  return said(a, text, repeated when not newer(a, at) and text equals a.result)
message(id, message, to, at):
  a ← card(id); none → none
  newer(a, at) → resume(a, at)
  a is a subagent → {agent: a}
  to and to.id ≠ id → {agent: a, post: {to: to.name, summary: messageSummary(message)}}
  else → said(a, message.text, repeated when not newer(a, at) and text equals a.result)
stop(id, text, at):
  a ← card(id); none, or a subagent that ended → none
  a not ended, newer(a, at) → changedAt ← at
    a is a teammate → run ← idle; open emptied
    else → run ← ended completed at at
  a is a subagent → result ??= text, as on master; {agent: a}
  else → said(a, text, repeated when text equals a.result)
shutdown(id, at): a ← card(id), a teammate not ended, newer(a, at) → run ← ended completed at at; changedAt ← at; return a
fail(id, at): a ← card(id), a teammate not ended, newer(a, at) → run ← ended failed at at; changedAt ← at; return a
said(a, text, repeated):
  a is a subagent → result ← text when not empty; {agent: a}
  text blank or repeated → {agent: a}
  result ← text; {agent: a, post: {marked: text}}
resume(a, at): a is named or a teammate and not working → run ← working; startedAt, changedAt ← at
  lastEventAt ← max(lastEventAt, at)
equals: compared trimmed
prune: drop the oldest ended subagent or workflow while more than 100 of them ended
```

Pseudocode of the known agents, functions of `agents.ts`:

```
knownAgent(a): {id: a.id, name: a.name, role: a.role}
agentNamed(known, name): the entry whose name in lower case equals name in lower case
referencedAgent(known, ref): agentNamed(known, ref) ?? the entry whose id equals ref
withAgent(known, agent):
  known has an entry equal to agent → none
  known has an entry whose name in lower case equals agent's → that entry replaced by agent, in its place
  else → known with agent appended
knownAgentStart(agent, sessionTranscript):
  {description: "", transcript: subagents/agent-ID.jsonl beside sessionTranscript, as agentStart of hook.ts makes it, "" without it, role: agent.role, name: agent.name}
```

Pseudocode of the hub, `Session.onAgents`, before the first await of `Session.turn`:

```
onAgents(agent, task, workflow, at):
  now ← Date.now()
  workflow → postCard(agents.workflow(workflow, now))
  restored ← agent, not a start, not agents.has(id) ? the entry of known whose id is id : none          (D28)
  restored → postCard(agents.start(id, knownAgentStart(restored, transcript), at))
  start    → a ← agents.start(id, start, at); a.item === undefined ? postCard(a) : showCard(a, now)
             isNamed(a) → saveAgent(knownAgent(a))
  step     → c ← agents.step(id, step, at)
  message  → s ← agents.message(id, message, referencedAgent(known, message.to), at)
  report, stop → s ← agents.EVENT(id, text, at)
  s has post → postAgent(s.agent.name, s.post)
  shutdown → c ← agents.shutdown(id, at)
  failed   → c ← agents.fail(id, at)
             c → postStop(c.name, failed.reason)
             no card of id → postStop(failed.name, failed.reason)
  card ← c ?? s.agent; card → showCard(card, now), whose guards skip an unchanged text and a working card edited within 5 s
  ended ← task ? agents.task(task, at) : none
  ended is a workflow → readWorkflow, then showCard; another ended card → showCard
  return ended

saveAgent(agent):
  next ← withAgent(known, agent); none → return
  saveData({...data, agents: next}), a failure logged                                          (D28)

known: data.agents ?? []

turn(request):
  ended ← onAgents(agent, task, workflow, at ?? Date.now())
  stopLine ← isNamed(ended) and task.limit
  stopLine → postStop(ended.name, task.limit)
  step → arrow ← step.end and message and referencedAgent(known, message.to)
         await step(arrow ? {...step, text: small("→ @" + viewName(arrow.name) + ": " + messageSummary(message))} : step, at)
  note posted when (ended is none, or alert and not stopLine), and not (peer and referencedAgent(known, peer)); the rest as on master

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

postCard(card): as on master

postAgent(name, post):                            chained on agentOrder, in the order of the calls
  mark ← "*@" + viewName(name) + ":* "
  marked → mark + each part of text, the parts cut to fit with the mark, each priority -1
  to     → small("@" + viewName(name) + " → @" + viewName(post.to) + ": " + summary), priority -1 (D29)
  a post the core refuses → postRefusal, as a refused note

postStop(name, reason):                           chained on agentOrder
  small("⛔ @" + viewName(name) + " stopped" + (reason === "" ? "" : ": " + reason)), priority 1
```

`cardText` of an agent: the title of section 0; ended: the title with `STATUS M:SS · N steps · X tokens`, then `shortened(firstLine(result))`; idle: the idle line of section 0, with the time of `changedAt`; working: as on master. `agentsLine` counts the working cards of `agents.working()` and the working agents of workflows, and the stalls among working agents only, so an idle teammate is in neither count.

### 2.2 A held message

The state is the entry of `Session.held` by the item of the held message, or no entry.

```mermaid
stateDiagram-v2
  [*] --> held: route, an unknown leading name, a session with named agents, question posted
  held --> held: edit, still an unknown name, the question again
  held --> [*]: edit to agents, sent on
  held --> [*]: 👍 or ✅ of a member on its newest question, one close agent, sent on
  held --> [*]: edit to Claude, a prompt marked edited
  held --> [*]: deleted, or 100 newer held messages
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| none | `route` | `addressing` is `held` | held | `prompted` gets the text; the question, quoting the message; the entry with the question's item and `suggested` |
| none | `route` | the core refuses the question | none | the refusal, by `postRefusal` |
| held | edit with another text | `addressing` is `held` | held | a new question; the entry with its item, its `suggested` and the edit |
| held | edit with another text | `addressing` is `agents` | none | `deliverToAgents`, as a message marked edited, with its file |
| held | edit with another text | `addressing` is `claude` | none | a prompt marked edited, with its file, by `deliver` |
| held | 👍 or ✅ on its question | any member who can send, `suggested` set | none | `deliverToAgents` to `suggested`, as a message (D27) |
| held | 👍 or ✅ on its question | `suggested` unset: several or no close agents | held | none (D27) |
| held | another reaction on its question | | held | none (D27) |
| any | a reaction on an earlier question: of a message asked again, sent on, deleted, or held before a restart of the service | Claude's item, `isHeldQuestion` | unchanged | none (D27) |
| held | a reply to the question | | held | the reply to Claude, as any message |
| held | `chatItemsDeleted` of the held message | | none | none |

Pseudocode, on the delivery chain (`Session.queue`):

```
route(ci, text, member, file, replyTo, kind):
  isUser(member) → return
  held.delete(item)
  addressing(ci.chatItem):
    claude → if await deliver(ci, text, member, file, replyTo, kind) and resumable(goal): resumeGoal(goal)
    agents → deliverToAgents(ci, text, member, file, replyTo, kind, addressing.agents)
    held   → hold(ci, text, addressing.name)

onUpdate, in master's queue, route in place of prompt:
  earlier ← prompted.get(item); earlier and earlier ≠ text →
    route(ci, text, member, held.has(item) ? ci.chatItem.file : none, replyTo(ci), "edit")       (D22: the file of a held message reached nobody)

hold(ci, text, name):
  prompted.set(item, text), bounded
  close ← closeAgents(name, known)
  question ← post([{text: questionText(name, close.length > 0 ? close : known)}], item)
  held.set(item, {question, suggested: close.length === 1 ? close[0] : none, message: ci}), bounded

onReaction, after the emoji check of master, which keeps the reactions of members who can send:
  the reacted item is not Claude's (groupSnd), or not isHeldQuestion(its text) → as on master
  queue:
    entry ← the entry of held whose question is the reacted item
    entry, entry.suggested, emoji 👍 or ✅ → held.delete(the item of entry.message); deliverToAgents(entry.message, its text, its sender, its file, replyTo(entry.message), "message", [entry.suggested])
  no reaction on the plugin's question reaches Claude (D27)
```

`addressing(item)`:

```
names ← leadingNames(text of item)
names is empty → agents ← repliedAgents(item.quotedItem); agents ? {to: agents, agents} : {to: claude}
mentions ← item.mentions, by their keys in lower case
found ← [], unknown ← none
for name of names, compared in lower case:
  mentions has name                → next
  agent ← agentNamed(known, name)  → add agent to found once; next          (D30: an agent before a member of its name)
  control.isMemberName(name)       → next
  unknown ← unknown ?? name, as typed
unknown and known not empty → {to: held, name: unknown}
found not empty             → {to: agents, agents: found}
else                        → {to: claude}

repliedAgents(quote):                                                        (D28)
  quote is none, quote.chatDir is not groupSnd, or quote.itemId is none → none
  each name of postNames(quote.content.text) → agentNamed(known, name); the found ones, each once; none when none is found
```

```mermaid
flowchart TD
  M["a message, or an edit by its new text"] --> L{"leading names"}
  L -- "none" --> R{"a reply to a post of Claude whose first line names known agents?"}
  R -- "yes" --> A["agents of the post"]
  R -- "no" --> C["Claude, as on master"]
  L -- "each: mention, known agent, member or Claude, else unknown (D30)" --> U{"an unknown name, and a known agent in the group's data?"}
  U -- "yes" --> H["held, the question"]
  U -- "no" --> F{"an agent among them?"}
  F -- "yes" --> A
  F -- "no" --> C
  A --> D["deliverToAgents, with Claude's copy (D26, D30)"]
```

### 2.3 A delivery to agents

The state is the entry of `Session.sending` by the delivery's ID. Each delivery, an edit's included, has its own ID and entry.

```mermaid
stateDiagram-v2
  [*] --> sending: deliverToAgents, a new ID, delivery line written
  sending --> [*]: its report, or 30 s passed
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| none | `deliverToAgents` | attached | sending | `prompted` gets the text; the ID `randomUUID()`; the line `{delivery: {...message, id, to}}` |
| none | `deliverToAgents` | not attached | none | `Session N is not running.`, priority 1, quoting the message, as `deliver` |
| sending | `delivered` of its ID | | none | `settle` with the report |
| sending | 30 s | | none | `settle` without a report: every agent refused |
| none | `delivered` of an ID not in `sending` | | none | none |

`settle`:

| Condition | Action |
|---|---|
| some agents got it | `forwarded to @A, @B`, small, priority -1, quoting the message |
| an agent did not get it, or Claude's copy was refused | `promptClaude`, on the delivery chain |

Pseudocode:

```
deliverToAgents(ci, text, member, file, replyTo, kind, to):
  message ← await groupMessage(ci, text, member, file, replyTo, kind); none → return
  prompted.set(item, text), bounded
  id ← randomUUID()
  sending.set(id, {id, chatItem, message, to, timer: after 30 s settle(this entry, none)})
  onLine({delivery: {...message, id, to: each agent as {id, name}}})

delivered(report):
  s ← sending.get(report.delivery); none → return
  settle(s, report)

settle(s, report):
  sending.delete(s.id); clearTimeout(s.timer)
  sent ← the agents of s.to with a sent result in report; refused ← the other agents of s.to
  sent not empty → post([{text: small("forwarded to " + sent as "@A, @B"), priority: -1}], item)
  refused not empty, or report?.copyRefused → queue(promptClaude(s, sent, refused))

promptClaude(s, sent, refused):                                                        a blocked or paused goal stays so (D27)
  not attached → post "Session N is not running.", priority 1, quoting the message; return
  pushed.push({text: s.message.text, item: s.chatItem, at: now}), at most 20
  onLine({prompt: {...s.message, passOn: the names of refused when not empty, delivered: the names of sent when not empty}})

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
  H->>S: POST /turn agent stop, in full, at
  Note over S: the card's role is teammate, so the stop makes it idle; events applied by at, so an older message arriving after the stop is not posted when it repeats
  S->>K: *@reviewer:* RESULT, priority -1, unless it equals TEXT
  S->>K: progress message edited in place: idle since HH:MM UTC
```

A teammate's first start, and a restart of the service (D28):

```mermaid
sequenceDiagram
  participant H as hook turn
  participant S as service, Session
  participant K as core of Claude
  H->>S: POST /turn agent start, role teammate, name reviewer
  Note over S: withAgent: a new name
  S->>K: apiSetGroupCustomData, agents [{id, name: reviewer, role: teammate}]
  H->>S: POST /turn agent start of a new teammate named reviewer, after the first one's shutdown
  S->>K: apiSetGroupCustomData when its ID differs: the entry of reviewer replaced in place
  Note over S: steps, messages and later starts of known agents write nothing
  Note over S: the service restarts, and sessionDataOf reads the known agents
  H->>S: POST /turn agent message of reviewer, no card of its ID
  S->>K: progress message 🤖 @reviewer, live, then *@reviewer:* TEXT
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
  Note over S: pass, queue, route, addressing: agents, by the leading name or by the first line of the replied post
  S->>P: attach line {delivery: {text, from, item, file?, replyTo?, id, to}}
  P->>M: result of the poll: {delivery: {id, item, to, text, copy}}
  M->>R: $.session.send to agentId, the agent's text
  R-->>M: isDelivered true
  M->>L: $.session.append, a user row with Claude's copy
  M->>P: $.mcp.call deliveries, report {delivery: id, results: sent}
  P->>S: POST /delivery {id, report}, retried on 409
  Note over S: delivered, settle
  S->>K: forwarded to @reviewer, small, priority -1, quoting the message
```

Claude Code refuses Claude's copy (D27): the report has `copyRefused`; `settle` posts `forwarded to @reviewer`, and `promptClaude` gives Claude the message with `delivered_to` reviewer. `@Claude @reviewer …` takes the path of `@reviewer …`: reviewer gets the message, and Claude the copy without a turn (D30).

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

Claude Code without a polling hooks module (D27):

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
  else alice, or another member who can send, reacts 👍 or ✅ on the question (D27)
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
| `POST /turn` | `agent.start` with `role`, and `type` or `name`; `agent.shutdown`; `agent.message`; `agent.report` and `agent.stop` in full; `at`, as every request | `hook turn`, the agent's hooks |
| `POST /turn` | `agent.failed` | `hook turn`, TeammateIdle after a turn that ended at an API error |
| `POST /turn` | `message` | `hook turn`, the lead's PostToolUse of `SendMessage`, with the step's end |
| `POST /turn` | `task.limit` | `hook turn`, UserPromptSubmit of a task notification at a usage limit |
| `POST /turn` | `peer` | `hook turn`, UserPromptSubmit of a peer prompt, beside its note |
| `POST /delivery` | `{id, report}`, reply `{}` | session server; the service passes `report` to the session's `delivered` |
| `/attach` line | `{delivery: {text, from, item, file?, replyTo?, edited?, id, to}}` | `Session.deliverToAgents`; written only to the attachments of the process of the session's last `/session` |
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
          "delivery": {"type": "string"},
          "results": {
            "type": "array",
            "minItems": 1,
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

Each call with a `report` passes it to the service by `ServiceLink.delivered`: `POST /delivery` after the connect, retried as 4.1 states, beside the call's wait; nothing after the refusal of an unattended run. `deliveryReportOf` parses the call's `report` first: `delivery` a string; `results` a non-empty list of `{agent, sent: true}` or `{agent, refused}`, with string `agent` and `refused`; `copyRefused` a string, only beside results that are all sent. A report that does not parse is dropped and logged, and its delivery counts as refused after 30 s.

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

A `delivery` line is rendered by `deliveryTexts`, then `add`. When `add` returns false, or a queued delivery is removed, the session server reports the delivery with each agent of `to` refused, `Claude Code runs no hooks module of the plugin.` (D27). `channelNotification` returns none for a `delivery` line.

### 4.3 The hooks module

File: `hooks/delivery.ts`, named in `hooks/hooks.json` as `"modules": ["delivery.ts"]` beside `"hooks"`. It is shipped as source, in the package's `hooks` folder, imports no file, and is loaded by Claude Code as TypeScript.

Events and calls:

| Event, call | Use |
|---|---|
| `session.start` | `next(e)`, then, when `e.isInteractive`, `$.clock.after(0, poll)`; once per process, and again after a reload of the module |
| `$.mcp.call("plugin:simplex:simplex", "deliveries", {report})` | the report of the last delivery, when one was made, and the next delivery |
| `$.session.send({to: {agentId}, text})` | the agent's text, to each agent of `to`, in order; a stopped teammate or a finished named agent is resumed by Claude Code |
| `$.session.append({message: {type: "user", content: [{type: "text", text: copy}]}})` | Claude's copy, when every agent got the message, without a turn (D20) |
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
  results ← for agentId of to, in order:
    r ← await $.session.send({to: {agentId}, text}), a rejection as {isDelivered: false, reason: its message}
    {agent: agentId, sent: true} or {agent: agentId, refused: r.reason}
  every result sent → a ← await $.session.append(copy), a rejection as {deny: its message}
    a.deny → $.ui.log(...); return {delivery: id, results, copyRefused: a.deny}
  return {delivery: id, results}

deliveryIn(reply): structuredContent.delivery parsed: id a string, item an integer, to a non-empty list of strings, text and copy strings; else none
```

The module's fallbacks: a failed or erroring poll is repeated, its report kept; a refused or rejected send is reported as `refused`, and the service has Claude pass the message on; a refused or rejected append is reported as `copyRefused`, and the service gives Claude the message as a prompt (D27); a report lost with the module's environment counts as refused after the service's 30 s; without a polling module, the session server refuses at once (4.2); in a run that is not interactive, the module does not poll, and the session server, which then attaches to no session (`unattendedRun` of `session.ts`), gets no deliveries.

### 4.4 Channel

| Method | Param | Value |
|---|---|---|
| `notifications/claude/channel` | `meta.pass_on` | `prompt.passOn`, joined with `, `, for a prompt with `passOn` |
| `notifications/claude/channel` | `meta.delivered_to` | `prompt.delivered`, joined with `, `, for a prompt with `delivered` |

Paragraph appended to `channelInstructions` after the goals, after an empty line:

```
Members can write to the named agents of this session: teammates, and agents that you started with a name.
A message that starts with an agent's name after `@`, or that replies to a message of an agent, is delivered to that agent by the plugin.
You get a copy of it in your conversation, without a turn. The copy starts with "A copy of a message" and names the agents. You need not pass it on.
A message with `delivered_to` was delivered by the plugin to those agents. You need not pass it on to them.
When Claude Code refuses the plugin's delivery, you get the message as a prompt with `pass_on`: the names of the agents that did not get it. Pass it on to each of them with SendMessage, and name its sender in your message.
```

### 4.5 Leading names and the names of a post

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

`postNames(text)` returns the names of the agents of a post of the plugin, without `@` and quotes, read from the text up to its first line break, in the forms of 4.7 that `small` and the mark write:

```
post      = marked | progress | arrow | between | stop | forwarded
marked    = "*" name ":*"
progress  = "!- 🤖 " name (" · " | "!")
arrow     = "!- → " name ": "
between   = "!- " name " → " name ": "          its names: the second only
stop      = "!- ⛔ " name " stopped" (": " | "!")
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
| `!- → @tester: Run the snapshot tests!` | `tester` |
| `!- @reviewer → @tester: Run the snapshot tests!` | `tester` |
| `!- ⛔ @tester stopped: You've hit your weekly limit!` | `tester` |
| `!- forwarded to @reviewer, @tester!` | `reviewer`, `tester` |
| `!- 🤖 general-purpose · Explore the code!` | none |
| `@reviwer is not an agent of this session. Did you mean @reviewer?` | none |

`Control.isMemberName(name)`: a current member of the group (`memberCurrent`), or Claude's own membership, with that display name in lower case.

`closeAgents(name, agents)`: with `name` and each agent's name `n` in lower case, the agents whose `n` has `editDistance(name, n) <= 2` and `editDistance(name, n) <= ceil(max(length) / 3)`, or starts with `name` when `name` has 3 characters or more. `editDistance` is the Levenshtein distance of characters (insert, delete, substitute).

`questionText(name, agents)`: `@` and `viewName(name)`, then ` is not an agent of this session. Did you mean `, the agents as `@A`, `@A or @B`, `@A, @B or @C`, then `?`.

`isHeldQuestion(text)`: the whole text has the form that `questionText` writes, with the `name` of `leadingNames`; the agents are not parsed, so any agent's name matches:

```
question = name " is not an agent of this session. Did you mean " one or more characters other than a line break "?"
```

As a pattern: `/^@(?:'[^'\n]+'|[^\s,:@']+) is not an agent of this session\. Did you mean [^\n]+\?$/`. It is true for `@reviwer is not an agent of this session. Did you mean @reviewer?` and `@'code reviwer' is not an agent of this session. Did you mean @'code reviewer', @tester or @Reviewer?`, and false for every other first line of the table of `postNames`.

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

The attribute lines `reply_to`, `reply_to_from`, `file` and `edited` only when the message has them, as the channel's meta. Its first line is the mark by which `isPrompt` of the hook tells the copy from a prompt (section 0).

### 4.7 Posts in the session group

| Post | Text | Small | Priority | Quote | Its agents, by `postNames` |
|---|---|---|---|---|---|
| progress message, working | `🤖 @NAME · DESCRIPTION`, then `N steps · X tokens · M:SS · now: STEP` | yes | -1, as new | none | the agent |
| progress message, idle | `🤖 @NAME · DESCRIPTION`, then `idle since HH:MM UTC · N steps · X tokens` (D29) | yes | -1, in place | none | the agent |
| progress message, ended | `🤖 @NAME · DESCRIPTION · ✅ M:SS · N steps · X tokens`, then the result's first line; `❌` failed, `⏹️` stopped | yes | -1, as new | none | the agent |
| progress message, replaced | the same text, posted anew after a refused edit; the old item deleted for everyone | yes | -1 | none | the agent |
| marked message | `*@NAME:* TEXT`, the mark bold, on every part | no | -1 | none | the agent |
| Claude's message to an agent | `→ @TO: SUMMARY` | yes | -1 | none | TO |
| an agent's message to another | `@FROM → @TO: SUMMARY` (D29) | yes | -1 | none | TO |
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
| `apiSetGroupCustomData(groupId, customData)` | the known agents, by `Session.saveData` through `Control.saveData`, as master writes the goal, only when `withAgent` changes them |

## 5. Storage

The known agents are stored in the group's data: the custom data of the session group in Claude's core, under `sessionKey`, as `agents` beside `goal` (`SessionGroupData`). `apiSetGroupCustomData` writes Claude's core only (`Commands.hs`, `APISetGroupCustomData`), so members do not receive them. `saveAgent` writes them at a start of a named agent or a teammate whose name is new, or whose name had another agent; steps, messages, ends and later starts of known agents write nothing, and no write is made per post: `repliedAgents` reads the agents of a post from its text, and `isHeldQuestion` reads a question from its text. The cards, `held` and `sending` are kept in the service's memory only, as the cards of master.

```mermaid
flowchart LR
  ST["start of a named agent or a teammate"] --> W{"withAgent: a new name, or another ID for a known name?"}
  W -- "yes" --> GD[("group's data: agents")]
  W -- "no" --> N["no write"]
  GD -- "sessionDataOf, at the service's start" --> K["known agents"]
  K --> AD["addressing: @NAME, the replied post's names, held names"]
  Q["the replied post's first line, from quotedItem"] --> AD
```

A restart of the service: its stop ends every live progress message with ⏹️, as on master (`Hub.stop`, `endLive`); at its start, `sessionDataOf` reads the known agents, so `@NAME` and a reply to an earlier post of an agent reach the same agents, and unknown names are held; the first later event of a known agent starts its card again (section 0). Held messages and deliveries in progress are lost: a 👍 on an earlier question sends nothing and reaches no one, as `isHeldQuestion` reads it, an edit of a message from before the restart reaches neither Claude nor an agent, as on master, and a delivery without its report shows no `forwarded to`.

A new Claude Code process of the session, as after `claude --resume`: the last detach of the earlier process ended the progress messages with ⏹️, as on master (`onAttach` of `service.ts`, `endLive`); the known agents stay; `@NAME` is delivered to the stored ID by `$.session.send`, and Claude Code resumes the agent from its transcript (F3), or refuses, and Claude then gets the message with `pass_on` (D17, D28); a resumed agent continues on its own progress message while the service runs, as its events are newer than its card's `changedAt`.

## 6. Changes by module

| File | Declaration | Change |
|---|---|---|
| `src/protocol.ts` | `AgentRole`, `AgentStart`, `AgentEvent`, `AgentMessage`, `AgentFailure`, `TaskEnd`, `TurnRequest`, `AgentRef`, `GroupMessage`, `AttachLine`, `Delivery`, `Sent`, `DeliveryResult`, `DeliveryReport`, `DeliveryRequest` | section 1 |
| `src/hook.ts` | `AgentRecord`, `agentRole`, `agentStart` | `name` of the record; `agentRole` of section 0; a teammate's start is sent |
| `src/hook.ts` | `eventFields` | SubagentStop: `stop`, with `last_assistant_message` cut by `cut` in place of `shortened(firstLine(…))`, for any agent, as on master |
| `src/hook.ts` | `agentStep` | `SubagentHandback`: `report` in full; `SendMessage`: no step; at its PostToolUse with success, `message` for a string, `shutdown` for `shutdown_response` with `approve` true, in `message` or in the input |
| `src/hook.ts` | `leadMessage`, `eventFields` | the lead's PostToolUse of `SendMessage` with success: `message` beside the step's end |
| `src/hook.ts` | `taskOf` | `limit`: the reason of `limitStop` in the decoded summary |
| `src/hook.ts` | `TurnInput`, `agentFailure`, `eventFields` | TeammateIdle, with `teammate_name`: the newest assistant entry of the teammate's transcript, `subagents/agent-ID.jsonl` beside the session's, read by `findInTranscript` as `failureOf` reads the lead's; an entry with `isApiErrorMessage` true → `agent.failed` with `teammate_name` and the first line of its text; else nothing |
| `src/hook.ts` | `PromptKind`, `recordKind`, `noteOf` | a teammate's message to the lead (origin none, not scheduled): no note; a prompt of origin `peer`: `peer`, `origin.name` else `origin.from`, beside its note; `teammateNote`, `teammateStop` and `idleNotification` removed |
| `src/hook.ts` | `isPrompt` | a user row whose text starts with the first line of Claude's copy (4.6) is no prompt |
| `src/messages.ts`, `src/hook.ts` | `firstLine`, `shortened`, `maxNote` | moved to `messages.ts`, exported, imported by `hook.ts`, `agents.ts` and `hub.ts` |
| `src/agents.ts` | `Live`, `Run`, `Idle`, `Agent`, `NamedAgent`, `KnownAgent`, `Workflow`, `AgentPost`, `Spoken`, `Agents`, `isNamed`, `knownAgent`, `agentNamed`, `referencedAgent`, `withAgent`, `knownAgentStart`, `messageSummary`, `cardText`, `agentText`, `workflowText`, `agentsLine`, `stalledFor` | section 2.1; `end` of master read from `run`; events applied by `at` and `changedAt` |
| `src/control.ts` | `leadingNames`, `postNames`, `isHeldQuestion`, `Control.isMemberName` | 4.5 |
| `src/main-group.ts` | `isRefusedEdit` | exported |
| `src/hub.ts` | constants | `deliveryWaitMs = 30_000`, `heldConfirmations = ["👍", "✅"]` |
| `src/hub.ts` | `SessionGroupData`, `sessionDataOf`, `knownAgentsOf` | `agents`, parsed at the service's start: entries with a string `id`, a non-blank string `name` and the role `named` or `teammate`; absent when none parses |
| `src/hub.ts` | `Addressing`, `Held`, `Sending`, `closeAgents`, `editDistance`, `questionText` | section 1, 4.5; `held` bounded by master's `bounded`, 100 |
| `src/hub.ts` | `Session.onAgents`, `known`, `saveAgent`, `readAgents`, `showCard`, `postAgent`, `postStop` | 2.1; `postAgent` and `postStop` chain their posts on `agentOrder`, in the order of the requests; `showCard` deletes the old item of a progress message posted anew |
| `src/hub.ts` | `Session.turn` | 2.1: `onAgents` with the request's `at`, the stop line of `task.limit`, the step of the lead's `message`, the note's condition with `peer` |
| `src/hub.ts` | `Session.afterAnswer` | the reminder held while `agents.working()` has a card |
| `src/hub.ts` | `Session.pass`, `onUpdate`, `route`, `addressing`, `repliedAgents`, `hold`, `onReaction`, `onDeleted` | 2.2; `pass` and `onUpdate` call `route` in place of `prompt`, and `onUpdate` passes the file of a held message; `onDeleted` drops a held message |
| `src/hub.ts` | `Session.groupMessage`, `deliver`, `deliverToAgents`, `delivered`, `settle`, `promptClaude` | 2.3; the delivery's ID by `randomUUID` of `crypto` |
| `src/service.ts` | `SessionLike.delivered`, `Service.routes`, `onAttach` | `POST /delivery`; `delivery` lines only to the writers of `entry.pid` |
| `src/session.ts` | `Deliveries`, `deliveriesTool`, `deliveryPollMs`, `deliveryGapMs`, `reportAttempts`, `reportRetryMs`, `noHooksModule`, `deliveryTexts`, `deliveryReportOf`, `ServiceLink.delivered`, `startSession`, `channelNotification`, `channelInstructions` | 4.2, 4.4, 4.6; `reportAttempts = 15`, `reportRetryMs = 1_000` |
| `hooks/delivery.ts` | new | 4.3; its own `Delivery`, `Sent`, `DeliveryResult` and `DeliveryReport` |
| `hooks/hooks.json` | `modules`, `TeammateIdle` | `["delivery.ts"]`; TeammateIdle runs `hook turn`, `async`, as SubagentStop |
| `test/tsconfig.json` | `include` | `../hooks/**/*` |
| `test/unit/fixtures.ts` | `FakeChat`'s message items | the quoted item's `chatDir` and text, beside its `itemId` |
| `test/unit/spec.test.ts` | the files of `// spec:` lines | `src/*.ts` and `hooks/*.ts` |
| `spec/api.md` | 4.1, 4.3, 4.5, 4.6, new anchors `named-agents`, `addressing` | the tool `deliveries`, the posts of 4.7, addressing, `pass_on` and `delivered_to`, the channel paragraph, `/delivery`, the `delivery` line |
| `spec/architecture.md` | 8.1, 8.2 rows, 8.3, plugin files | anchors `hub-session-addressing`, `hub-session-held`, `hub-session-deliveries`, `hub-session-knownagents`, `agents-knownagents`, `control-leadingnames`, `control-postnames`, `session-deliveries`, `protocol-delivery`, `hooks-delivery`; the rows of the changed declarations; the known agents in the group's data; the hooks module in the system diagram |
| `spec/flows.md` | `## 45. Named agents in the session group` | the flows of section 3 |
| `REFERENCE.md` | new `### Named agents` after `### Goals`; `### Sessions and their groups` | what the group shows, how to address an agent, the question, Claude's copy, the prompts with `pass_on` and `delivered_to`, the agents' names kept across restarts; the board's count |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the tests of section 7 |

Each new declaration in `src/` and `hooks/` gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks.

## 7. Tests

`npm test` in the package runs the unit tests; CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`). The hub's tests are in `sessions.test.ts`, `describe("named agents")`, with `FakeChat` of `test/unit/fixtures.ts`; the hooks module's in the new `test/unit/delivery.test.ts`, with a fake `$` that records `send`, `append`, `call` and `after`.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R1, R11 | `sessions.test.ts` | delivers a member's message that starts with @NAME of a named agent to that agent, and of a teammate in any letter case | the attach line `{delivery: {text, from, item, id, to: [{id, name}]}}`; no `prompt` line |
| R2 | `sessions.test.ts` | delivers a reply without leading names to the agents that the first line of the replied post of Claude names: its marked message and the second part of a long one, its progress message, the → line to it, another agent's line to it, its ⛔ line, and the forwarded reply, to both agents of one of two | `to` of each delivery line; a `prompt` line for a reply to the question, to Claude's answer, to a member's message that starts with `*@reviewer:*`, and to a post of Claude that names no known agent |
| R2 | `commands.test.ts`, `describe("postNames")` | reads the names of the second table of 4.5 | the names |
| R3 | `sessions.test.ts` | replies forwarded to @NAME, small and silent, quoting the message, once every agent got it | `forwarded to @reviewer, @tester` as `small`, priority -1, `quotedItemId` |
| R4 | `sessions.test.ts` | passes a message refused for an agent, or without a report in 30 s, to Claude once, with pass_on of those agents and delivered_to of the others, and forwarded to the others | `{prompt: {..., passOn: ["tester"], delivered: ["reviewer"]}}` once; `forwarded to @reviewer`; a mocked clock |
| R4, D23 | `sessions.test.ts` | settles a message and its edit, made before the first report, each on its own report | two delivery lines with different `id`s; the first sent, the second refused: `forwarded to` for the first, a `prompt` with `passOn` for the second |
| R4, D9 | `sessions.test.ts` | gives Claude the message with delivered_to when the report has copyRefused (D27) | `{prompt: {..., delivered: ["reviewer"]}}`; `forwarded to @reviewer` |
| R4 | `sessions.test.ts` | passes a reaction to an agent's post to Claude only | `prompt` line with the emoji; no `delivery` line |
| R4 | `sessions.test.ts` | receives the file of a message to an agent and puts its path in the delivery, also for a held message sent on by an edit (D22) | `file` of each line |
| R4 | `sessions.test.ts` | replies Session N is not running to a message for an agent while Claude Code is not attached | the post, priority 1, quoting the message; no `delivery` line |
| R4 | `delivery.test.ts` | sends the agent's text to each agent, appends Claude's copy once all got it, none when one refused, and reports them at the next poll | `send` calls with `{agentId}`; one `append`; the `report` of the next `call` |
| R4 | `delivery.test.ts` | reports a refused or rejected append as copyRefused, and logs it | `report.copyRefused`; the `$.ui.log` text |
| R4 | `delivery.test.ts` | repeats a failed poll after 1 s, then 2 s, keeping its report, and reads a malformed reply as no delivery | `after` delays; `report` of the repeated call |
| R4 | `delivery.test.ts` | registers session.start, and polls after next only in an interactive session | the hook of `session.start`; no `call` for `isInteractive` false |
| R4 | `delivery.test.ts` | declares Delivery, Sent, DeliveryResult and DeliveryReport as src/protocol.ts does | assignments both ways between the two declarations, checked by the compiler |
| R4 | `session.test.ts` | renders a delivery line into the agent's text and Claude's copy with the sender, the quote line, the file and edited, hands it to a waiting call of deliveries, and passes the next call's report to the service | the tool's result; `POST /delivery` body |
| R4 | `session.test.ts` | refuses each agent of a delivery at once when no call of deliveries came in the last 10 s, and a queued one after 10 s | `POST /delivery` with a report of `refused` results |
| R4 | `session.test.ts` | returns none to an older call of deliveries when a newer one comes, and to a cancelled call | `{}` for each |
| R4 | `session.test.ts` | retries POST /delivery on 409, as hook turn retries /turn | two 409 replies, then 200: three requests |
| R4 | `session.test.ts` | drops a report with empty results, or with copyRefused beside a refused result | no `POST /delivery` |
| R4 | `session.test.ts` | lists deliveries with its description, sends pass_on and delivered_to for a prompt with passOn and delivered, and tells Claude in the channel instructions how messages to agents reach it | `tools/list`; `meta.pass_on`, `meta.delivered_to`; `instructions` |
| R4 | `service.test.ts` | passes the report of POST /delivery to the session, writes a delivery line only to the attachment of the session's process, and refuses POST /delivery with 409 for an unknown session and 503 while stopping | the fake session's `delivered`; the lines of two attachments; the statuses |
| R5 | review | the diff changes no file outside `packages/simplex-chat-mcp` and `plans/` | `git diff --stat` of the pull request |
| R6, R10 | `sessions.test.ts` | posts an agent's message to Claude and its report in full as *@NAME:* TEXT, silent, every part marked, and the result of its turn unless it repeats its last text | `*@reviewer:* …` priority -1; a long text in two parts, each marked and within the message limit; the repeated result not posted |
| R6, R10 | `sessions.test.ts` | posts an agent's message to team-lead or to * in full (D29) | `*@reviewer:* …` for each |
| R6, R10 | `sessions.test.ts` | writes an agent's name with viewName in its posts | `*@'code reviewer':* …`, `🤖 @'code reviewer' · …` |
| R6, R10 | `sessions.test.ts` | posts no note for a named agent's message or report, and keeps it for an unnamed subagent and for another session | `peer` of a named agent: no note; `peer` of an unnamed subagent: the note |
| R7 | `agents.test.ts`, `sessions.test.ts` | the subagent tests of master, unchanged, and an unnamed subagent's report and stop post no marked message | the card texts of master; no `@` post |
| R8 | `hook.test.ts` | sends agent.failed at TeammateIdle after a turn whose last entry is an API error and nothing after a turn that answered, task.limit for a task notification at a usage limit, and no note for a teammate's message | request bodies |
| R8, R10 | `sessions.test.ts` | posts ⛔ @NAME stopped: REASON with priority 1 for a failed teammate and for a named agent at a usage limit, ends its progress message ❌, and posts a subagent's stop note as on master | the posts; the card's text |
| R9 | `agents.test.ts` | shows a named agent and a teammate with @NAME, an idle teammate with idle since HH:MM UTC without a clock or a stall, an ended one with ✅ and the first line of its last text, and resumes an ended or idle one on its own card | `cardText`; `start` of a known ID returns the same card |
| R9, R10 | `agents.test.ts` | applies an agent's events by at: a teammate's stop before its older message leaves it idle and posts the message only when it differs, and an older step does not resume an idle teammate | `run`; `Spoken` with and without `post` |
| R9 | `agents.test.ts` | sets changedAt at each stop of a teammate, also when it was idle, and shows it in the idle line | `changedAt` of two stops; `cardText` |
| R9 | `sessions.test.ts` | edits an idle teammate's progress message in place and a working one as new, at once at the step that resumes an idle teammate, and posts it anew when the core refuses its edit, then deletes the old one for everyone | `updatePriorities` `asNew`; an update right after the step; a refused update, a new send, a deletion with `broadcast` |
| R9 | `sessions.test.ts` | keeps a named agent's and a teammate's progress message live past 23 hours, and ends a subagent's | the card texts after 23 hours |
| R10 | `sessions.test.ts` | completes the step line of Claude's message to an agent as → @TO: SUMMARY, and keeps it for another recipient | the update's text; `🔧 SendMessage` for `to: "uds:…"` |
| R10 | `sessions.test.ts` | posts an agent's message to another agent as @FROM → @TO: SUMMARY (D29) | the post; a reply to it delivered to TO |
| R10 | `hook.test.ts` | sends a teammate's start with its role and name, its SendMessage as message without a step, nothing for a SendMessage whose message is not a string other than an approved shutdown, its approved shutdown as shutdown, its SubagentStop and a named agent's as stop, all in full, and the lead's SendMessage as message with the step's end | request bodies |
| R10 | check 4 | the plugin's own delivery gets no → line; the hub gets no step for `$.session.send`, so a unit test of this rule can't fail | the group in a real session |
| R11 | `commands.test.ts`, `describe("leadingNames")` | reads the names of the table of 4.5 | the names |
| R11 | `sessions.test.ts` | addresses by leading names: a mention, a member's or Claude's name in any letter case, or no name to Claude; an agent with a member, Claude or a mention to the agent, Claude with the copy only; a typed name of both an agent and a member to the agent; What did @reviewer find? to Claude (D30) | `prompt` or `delivery` lines; no `prompt` line beside a `delivery` line |
| R11, R13 | `sessions.test.ts` | routes an edit by its new text: @reviewer edited to @tester delivers the new text to tester, marked edited, and an unchanged text passes nothing | `delivery` line `edited` |
| R12 | `sessions.test.ts` | holds a message with an unknown leading name and asks with the close agent, the close agents or every agent, quoting it, without a priority, and holds nothing in a session without named agents | the question texts; no `prompt` line |
| R12, R13 | `sessions.test.ts` | asks again when a held message is edited to another unknown name, and sends nothing for a 👍 on the first question | a second question; no `prompt` or `delivery` line |
| R13 | `commands.test.ts`, `describe("isHeldQuestion")` | reads the two questions of 4.5 as questions, and no other first line of the table of `postNames` | `true`, `false` |
| R12 | `sessions.test.ts` | drops a held message when it is deleted | a 👍 on its question after the deletion: no `delivery` line |
| R12 | `sessions.test.ts` | drops the oldest held message behind 100 newer ones | a 👍 on its question: no `delivery` line |
| R12 | `sessions.test.ts` | counts a mention whose member left the group | `mentions` without `memberRef`: a `prompt` line |
| R13 | `sessions.test.ts` | sends a held message on after an edit of the name by a member below admin, or after a 👍 or ✅ of any member with one close agent (D27); passes a reply to the question to Claude; and passes no reaction on the question to Claude, with several close agents or after the message was sent on (D27) | the lines in order |
| R14 | `agents.test.ts` | counts no idle teammate as working or stalled | `agentsLine` |
| R14 | `sessions.test.ts` | shows the working named agents on the board without idle teammates | `boardSession().text` |
| R15 | `agents.test.ts` | finds a known agent by its name in any letter case, and by its ID only as a reference; keeps the known agents unchanged for a known agent, replaces a name's entry in place for another ID, and appends a new name | `agentNamed`, `referencedAgent`; `withAgent`, none for no change |
| R15, D28 | `sessions.test.ts` | saves the known agents in the group's data at a start of a new name or of another ID for a known name, and at no step, message, end or later start | the `customData` writes of `FakeChat` |
| R15, D28 | `sessions.test.ts` | in a session made anew from the group's data, as after a restart of the service, delivers @NAME and a reply to an earlier post to the stored agent, holds an unknown name, passes a 👍 on a question of the earlier session object to no one, and starts a card titled 🤖 @NAME at the agent's first event | `delivery` lines; the question; no line for the 👍; the posted card |
| R15, D28 | `sessions.test.ts` | settles nothing for a report of a delivery that the session object did not make, as one from before a restart of the service | no post; no `prompt` line |
| D20 | `hook.test.ts` | reads a user row that starts with the first line of Claude's copy as no prompt, so the tool uses of a turn and its prompt record are counted past it | `toolUses` with such a row |
| goal D19 | `sessions.test.ts` | keeps a blocked goal blocked at a delivery to agents and at the prompt after a refused one, and resumes it at a message to Claude (D27) | no `▶️ Goal resumed` after `promptClaude`; `▶️ Goal resumed` after the message |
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
| `hook.test.ts` | send the stop of an agent at a usage limit as the note of what stopped and why ... | `task.limit` with the reason of each usage limit |
| `hook.test.ts` | send the stop of a teammate from its failed idle notification as the note ... | no note and no stop: the stop is sent at TeammateIdle |
| `sessions.test.ts` | posts a stop line with priority 1, as the session's own stop line, also for a subagent ... | the teammate's line from `agent.failed`: `⛔ @wasm-sandbox stopped: …` |
| `agents.test.ts` | shows an ended agent with its status, time, steps and tokens of its task, and its report ... | `report` with the time |

The end-to-end harness runs the hooks and the session server without Claude Code. The engine's part is checked in a real session, as new last checks of `TESTING.md`, "Checks in a real session", by the implementing agent, with the plugin loaded by `--plugin-dir`. Checks 6, 9 and 10 run first with a probe hooks module of the implementing agent, before the commit that depends on them; a record other than this part states is entered in questions.md, and that commit waits for the answer.

1. Pack the plugin with `npm pack`, extract the archive into a new folder and run `claude plugin validate` on its `package` folder: it lists the module `hooks/delivery.ts`, its hook `session.start` and its calls `$.mcp.call`, `$.session.send`, `$.session.append`, `$.clock.after`, `$.ui.log`, and reports no file it cannot load.
2. Ask Claude to start a teammate `reviewer` that reads a file and reports to Claude. The group shows `🤖 @reviewer · …`, edited with its steps; its message in full as `@reviewer: …`, the mark bold; then `idle since HH:MM UTC`.
3. Reply to that message. `forwarded to @reviewer` follows, small, and reviewer answers. While Claude is idle, Claude Code starts no turn: no opening message, no answer, the board stays `🔴 idle` (D20). Then ask Claude what you asked reviewer: Claude answers with the text. The transcript has the appended row, of type `user`, `isMeta` true, its text starting with the copy's first line; record its `origin` field.
4. The group shows no `→` line for the plugin's own delivery (R10); this check is the test of that rule.
5. `@reviwer hi`: the question. Edit it to `@reviewer hi`: forwarded. Again with a 👍 of another member on the question: forwarded.
6. Before commit 4, with the probe module: press Esc in the terminal while Claude works, then call `$.session.send` to a teammate; record whether Claude Code refuses it, its `reason`, until when, and whether the teammate reads the message. After commit 4: Esc, then `@reviewer hi`: as recorded, Claude gets it with `pass_on="reviewer"`, the group shows `→ @reviewer: …` and no `forwarded to`.
7. Ask Claude to start a named background agent; at its end, `✅` and its result; `@NAME continue` resumes it on its own progress message. Ask Claude to shut reviewer down: its progress message ends with `✅`; `@reviewer hi` resumes it, and its progress message shows it working again.
8. Ask Claude to start an unnamed background subagent: its record has no `name`, and its progress message is `🤖 TYPE · DESCRIPTION`, as on master. A record with a `name` that Claude Code set itself is entered in `questions.md`, and the role is taken from the `name` of the lead's `Agent` call instead.
9. Before commit 4, with the probe module: record whether its `$.mcp.call` of a tool of the plugin runs the plugin's PreToolUse and PostToolUse command hooks, and the Claude Code version. When they run, the matchers of `hooks.json` exclude the tool `deliveries`: `^(?!mcp__plugin_simplex_simplex__deliveries$).*` in place of `*`, and `mcp__plugin_simplex_simplex__(?!deliveries$).*` for `allow.js`; the record is repeated with them, and `plugin.test.ts` checks the matchers.
10. Before commit 3: make a teammate's turn end at an API error, as with a local proxy named by `ANTHROPIC_BASE_URL` that answers every request with HTTP 529 from the teammate's start until Claude Code's retries end; record which of TeammateIdle, SubagentStop and StopFailure run, with their inputs, and the last entry of the teammate's transcript. After commit 3: the group shows `⛔ @reviewer stopped: REASON`, and the progress message ends `❌`.
11. After commit 4, with reviewer idle: stop the service, `kill $(cat /tmp/simplex-mcp-test/service.lock)`. reviewer's progress message ends with `⏹️`. After the service starts again, `@reviewer hi` and a reply to reviewer's earlier message are forwarded to reviewer; its answer is posted as `@reviewer: …`, after a new progress message `🤖 @reviewer`.
12. After commit 4: exit Claude Code and start it again with `claude --resume` in the same session. `@reviewer hi`: record whether Claude Code resumes reviewer, with `forwarded to @reviewer` and its answer, or refuses it, with Claude's turn and `→ @reviewer: …` (D28).

## 8. Order of work

One pull request, `mcp: named agents in session groups, addressed by reply and @name`, from `ep/named-agents`, on master, as one topic. Each commit passes `npm test`:

| Commit | Content | Tests |
|---|---|---|
| 1 | the plan folder, parts 1 to 3 | |
| 2 | `mcp: progress messages of named agents and teammates`: `protocol.ts` roles and events, `hook.ts` start, end and `isPrompt`, `agents.ts` runs, events by `at`, cards and board, the known agents' functions, the hub's cards, the known agents in the group's data and a known agent's card after a restart of the service, a refused edit's old item deleted, the 23-hour rule and the goal's reminder, `firstLine` and `shortened` moved, `isRefusedEdit` exported | R7, R9, R14, R15, D20, D28, goal D34 |
| 3 | `mcp: named agents' messages, results and stops in full`: `hook.ts` messages, `peer`, `taskOf`, `agentFailure`, TeammateIdle in `hooks.json`; the hub's `postAgent`, `postStop`, the lead's arrow step; after check 10 | R6, R8, R10 |
| 4 | `mcp: messages to named agents by reply and @name`: `leadingNames`, `postNames`, `isHeldQuestion`, `isMemberName`, addressing, `repliedAgents`, held messages, `sending`, `/delivery`, the session server's tool and texts, the hooks module, `modules` of `hooks.json`; after checks 6 and 9 | R1 to R4, R11 to R13, goal D19 |
| 5 | `mcp: document named agents`: `spec/`, `REFERENCE.md`, `TESTING.md`, the end-to-end test | the end-to-end test, `spec.test.ts` |

The owner confirms the types and signatures of section 1 before commit 2. After the merge and the box's sync, the running service is stopped, and each Claude Code session is started again, so that its session server has the tool `deliveries` and Claude Code loads the hooks module.
