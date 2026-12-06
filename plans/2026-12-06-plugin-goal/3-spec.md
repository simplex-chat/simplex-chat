# Goals in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

The open questions are specified with their recommended answers: Q23 A, Q24 B, Q25 B, Q26 A. A line that depends on one of them names it. Q24 B is the second pull request (section 8).

Code is in `packages/simplex-chat-mcp`. Claude Code 2.1.311 is the version read for this part.

## 0. Details decided in this part

| Detail | Decision | Follows from |
|---|---|---|
| `/goal` syntax | after optional spaces, `/goal`, then white space or the end of the message; TEXT is the rest, trimmed, on one line or more | D13 |
| clear words | `clear`, `stop`, `off`, `reset`, `none`, `cancel`, in any letter case, as Claude Code 2.1.311 matches them (`y.has(t.toLowerCase())`) | D24 |
| length of TEXT | `String.length`, as Claude Code 2.1.311 counts it (`e.length>X2t`, `X2t=4000`) | D24 |
| order of the refusals of `/goal TEXT` | too long, then Claude Code's own goal, then `Session N is not running.` | D24 |
| menu entry | keyword `goal`, label `Set a goal for Claude`, params `""`, after the entries of today; a tap puts `/goal ` in the message field (iOS `CommandsMenuView.swift`, Android and desktop `CommandsMenuView.kt`) | D24 |
| `/goal clear` without a goal | the ✅ reaction, as with a goal | D23 |
| turns | each end-of-turn answer while the goal is set, the answer that ends it included | D23 |
| result of the `goal` tool | `{}`; the refusal without a set goal is `No goal is set.` | D12 |
| reason | at most 1000 characters by the tool's schema; posted on one line (`oneLine`), with `!` shown as `ǃ` | D12, D16 |
| an answer whose tool uses the hook can't read | the count towards the pause is unchanged | D26 |
| an accepted edit of the goal's message | the goal is set anew: the edited TEXT, the time of the edit, 0 turns, `active` | D24 |
| the first reminder after a summary or `/clear` | a check-in contains the goal's text too, as a reminder does | D11, D20, D28 |
| a report in a turn that ends without an answer | kept, and applied at the next answer | D12 |
| the quote line of the reminder's prompt | the quote line of `/goal ` and the goal's text, by `quoteLine` | D4, D28 |
| `🟢 working` between an answer and its reminder | from the answer until a read of the record returns `busy` after the reminder's send; it replaces Claude Code's `idle` only, so `⛔️ waiting for you in Claude Code` and `⚙️ working in the background` stay | D18, D25 |
| the reminder while the record says `busy` after an answer | due until the next read without `busy`; the answer of a turn that started meanwhile replaces it | D3, D6 |
| rollout | package version unchanged; the box's service and Claude Code sessions are started again after the sync (section 8) | task |

## 1. Types

The added and changed declarations. `// master` stands for the fields of master, unchanged.

```ts
// protocol.ts: hook → service

export interface TurnRequest {
  // master
  toolUses?: number
  compacted?: boolean
}

export interface TitleRequest {
  // master
  cleared?: boolean
}

// tools.ts: the session's tool `goal`, beside `reply`

export type ToolName = "connect" | "send" | "receive" | "search" | "download" | "list" | "leave" | "reply" | "goal"

export interface GoalReport {
  status: "completed" | "blocked" | "failed"
  reason?: string
}

export interface Agent {
  // master
  report?: (report: GoalReport) => void
}

export const goalTool: ToolDefinition

// control.ts: the command

export const sessionCommands: T.ChatBotCommand[]
export const maxGoal = 4_000

export type GoalCommand =
  | {kind: "show"}
  | {kind: "clear"}
  | {kind: "set"; text: string}
  | {kind: "tooLong"; length: number}

// hub.ts: one goal per session, in the custom data of its group

interface SessionGroupData {
  session: number
  pending?: {connId: number; at: number}[]
  mode?: Mode
  goal?: Goal
}

export type Goal = {text: string; item: number; from: string; at: number; turns: number} & (
  | {state: "active"; resend: boolean; report?: GoalReport; answersWithoutTools: 0 | 1 | 2}
  | {state: "blocked" | "paused"; resend: boolean; report?: GoalReport}
  | {state: "completed" | "failed"; endedAt: number}
)

// hub.ts: the reminder after an answer, in memory only

type Reminder =
  | {state: "due"; checkIns: number}
  | {state: "held"; checkIns: number; timer: NodeJS.Timeout}
  | {state: "sent"; checkIns: number; item: Promise<number | undefined>; started: boolean}

// hook.ts

interface TurnFigures {
  usage: string
  toolUses: number
}
```

The added and changed functions:

```ts
// hook.ts
function usageOf(tail: string, promptId: string, answer: AnswerUsage): TurnFigures | undefined
async function turnUsage(path: string, promptId: string, answer: AnswerUsage, tail: string): Promise<TurnFigures | undefined>
async function answerRecord(input: TurnInput, readMs: number): Promise<{model?: string} & Partial<TurnFigures>>

// tools.ts
class AgentTools {
  private report(input: GoalReport): Promise<object>
}

// control.ts
export function parseGoal(text: string): GoalCommand | undefined

// hub.ts
class Session {
  private reminder?: Reminder
  resendGoal(): void
  onDeleted(ci: T.AChatItem): void
  private report(report: GoalReport): void
  private goalCommand(ci: T.AChatItem, member: T.GroupMember, text: string, command: GoalCommand): Promise<void>
  private setGoal(ci: T.AChatItem, member: T.GroupMember, text: string, goal: string, kind: "message" | "edit"): Promise<void>
  private editGoal(ci: T.AChatItem, member: T.GroupMember, text: string): Promise<void>
  private clearGoal(): void
  private confirmGoal(ci: T.AChatItem, line: string): Promise<void>
  private afterAnswer(quoted: T.ChatItem | undefined, toolUses: number | undefined, at: number): Promise<void>
  private resumeGoal(goal: Goal & {state: "blocked" | "paused"}): Promise<void>
  private followReminder(): void
  private checkIn(checkIns: number): void
  private sendReminder(prompt: string, checkIns: number): void
  private setReminder(reminder: Reminder | undefined): void
  private saveGoal(goal: Goal | undefined): void
  private goalLine(text: string, priority: number): Promise<void>
  private goalParts(): {board?: string; profile?: string}
  private details(goal: string | undefined): string
  private deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<boolean>
}
function waits(goal: Goal | undefined): goal is Goal & {state: "blocked" | "paused"}
function goalStatus(goal: Goal, now: number): string
function reportLine(report: GoalReport): string
function reminderPrompt(goal: Goal & {state: "active"}, prompt: string): string
function small(text: string): string

// service.ts
export interface SessionLike {
  // master
  resendGoal(): void
}
```

`details`, `deliver` and `small` are of master: `details` takes the goal part, `deliver` returns whether the prompt line was written, `small` replaces `!`.

| Type, field | Values |
|---|---|
| `TurnRequest.toolUses` | Stop hook: the distinct `tool_use` IDs in the assistant entries of the main conversation after the turn's first prompt entry; absent when the usage is absent |
| `TurnRequest.compacted` | PostCompact hook without `agent_id`: `true` |
| `TitleRequest.cleared` | SessionStart hook with `source: "clear"`: `true` |
| `GoalCommand` | the result of `parseGoal`, the only producer: `show` for `/goal` alone, `clear` for a clear word, `tooLong` with `String.length` over `maxGoal`, `set` otherwise |
| `Goal.item`, `from` | the item of the goal's message and its sender's display name |
| `Goal.at` | the time of the `/goal` message or of its accepted edit, ms |
| `Goal.report` | the last call of `goal` in the turn under way |
| `Goal.answersWithoutTools` | the answers in a row to reminders and check-ins with `toolUses === 0` |
| `Reminder.checkIns` | the check-ins sent since the last plain reminder: the wait before the next check-in is `checkInWaits[min(checkIns, 2)]` |
| `Reminder.held.timer` | the timer of the next check-in |
| `Reminder.sent.item` | the item of the `↻ goal reminder` line, `undefined` when its post failed |
| `Reminder.sent.started` | a read of Claude Code's record returned `busy` after the send |

The types of other concepts are unchanged: Claude Code's own goal stays `GoalState` of `claude-code.ts`, read from the transcript; the parsed one-line command stays `Command`, handled by `Control.ownerCommand`.

## 2. State machines

### 2.1 The goal, stored

The state is the one value `SessionGroupData.goal`: its `state` field, or no goal when the field is absent.

```mermaid
stateDiagram-v2
  [*] --> active: /goal TEXT, or an accepted edit
  active --> active: answer without a report, turns + 1, count
  active --> blocked: answer with report blocked
  active --> paused: 3rd answer to a reminder without a tool use
  blocked --> blocked: answer with report blocked, or without a report
  paused --> paused: answer without a report
  blocked --> active: a person's prompt, resumed line
  paused --> active: a person's prompt, resumed line
  active --> completed: answer with report completed
  active --> failed: answer with report failed
  blocked --> completed: answer with report completed
  blocked --> failed: answer with report failed
  paused --> completed: answer with report completed
  paused --> failed: answer with report failed
  paused --> blocked: answer with report blocked
  completed --> active: /goal TEXT, or an accepted edit
  failed --> active: /goal TEXT, or an accepted edit
  active --> [*]: /goal clear, or Q25 B
  blocked --> [*]: /goal clear, or Q25 B
  paused --> [*]: /goal clear, or Q25 B
  completed --> [*]: /goal clear, or Q25 B
  failed --> [*]: /goal clear, or Q25 B
```

| From | Event | To | Posted | To Claude |
|---|---|---|---|---|
| any or none | `/goal TEXT` of an approver, accepted | `active`, `turns` 0, `resend` false | ✅ on the command, or `✅ Goal set` | the message, as a prompt |
| any | accepted edit of the goal's message into `/goal TEXT'`, TEXT' differs | `active`, anew | `✅ Goal set` when the ✅ reaction is missing and refused | the edit, as a prompt marked edited |
| any | `/goal clear` | none | ✅ on the command, or `✅ Goal cleared` | nothing |
| any | Q25 B: an edit of the goal's message into another text, or its deletion | none | `✅ Goal cleared`, quoting the edited message; without a quote after a deletion | the edit as today |
| any or none | `/goal` | unchanged | the state, or `No goal set` | nothing |
| `active`, `blocked`, `paused` | call of `goal` | unchanged, `report` set | nothing | `{}` |
| none, `completed`, `failed` | call of `goal` | unchanged | nothing | error `No goal is set.` |
| `active`, `blocked`, `paused` | answer, `report` set | `blocked`, or `completed` or `failed` with `endedAt`; `turns` + 1; `report` removed | `goal STATUS[: REASON]`, priority 1 | nothing |
| `blocked`, `paused` | answer without a report | unchanged, `turns` + 1 | nothing | nothing |
| `active` | answer without a report, the third to a reminder without a tool use | `paused`, `turns` + 1 | the pause line, priority 1 | nothing |
| `active` | answer without a report, otherwise | `active`, `turns` + 1, count updated | nothing; the reminder of 2.2 | the reminder of 2.2 |
| `blocked`, `paused` | a person's prompt delivered: message, reply, reaction, edit, typed terminal prompt | `active`, count 0 | `▶️ Goal resumed`, priority -1 | the prompt, as today |
| `active`, `blocked`, `paused` | `compacted` or `cleared` | `resend` true | nothing | nothing |
| any | a failed turn, a turn without Stop | unchanged | nothing | nothing |

The count of an answer of an `active` goal without a report:

```
answersWithoutTools =
  toolUses === undefined                      → unchanged
  toolUses > 0                                → 0
  the answer's turn is the last reminder's    → + 1
  otherwise                                   → unchanged
```

Pseudocode of `Session.afterAnswer(quoted, toolUses, at)`, called by `Session.turn` after `answer`:

```
sentItem ← reminder is sent ? await reminder.item : undefined
goal ← data.goal
if goal is none, completed or failed: return
reminded ← sentItem !== undefined and sentItem === quoted?.meta.itemId
turns ← goal.turns + 1
if goal.report:
  setReminder(none)
  saveGoal(report.status === blocked ? goal as blocked, turns, no report : common fields, turns, report.status, endedAt at)
  goalLine(reportLine(report), 1)
  return
if goal is blocked or paused: saveGoal(goal with turns); return
count ← the count above
if count === 3: setReminder(none); saveGoal(common fields, turns, paused, resend); goalLine(pausedLine, 1); return
saveGoal(goal with turns, count)
if agents.live() is not empty or claude.goal === "set": setReminder(none); return
setReminder(due, checkIns of the current reminder, or 0)
```

Pseudocode of the command, on the delivery chain (`Session.queue`), in arrival order:

```
goalCommand(ci, member, text, command):
  show    → post small goalStatus(goal) quoting goal.item, or small "No goal set" quoting the command
  clear   → clearGoal(); confirmGoal(ci, "✅ Goal cleared")
  tooLong → post "A goal is limited to 4000 characters (got N)." quoting the command
  set     → setGoal(ci, member, text, command.text, "message")

setGoal(ci, member, text, goalText, kind):
  if claude.goal === "set": post ownGoalRefusal quoting the command; return
  if not await deliver(ci, text, member, kind === message ? file : none, replyTo(ci), kind): return
  setReminder(none)
  saveGoal(active, goalText, item, from, at now, turns 0, resend false, count 0)
  confirmGoal(ci, "✅ Goal set")

editGoal(ci, member, text):                       goal's own message only
  if not approves(member): post commandsApproversOnly quoting it; return
  command ← parseGoal(text)
  set, same text  → nothing
  set             → setGoal(ci, member, text, command.text, "edit")
  tooLong         → goalCommand(ci, member, text, command)
  other (Q25 B)   → clearGoal(); post small "✅ Goal cleared" quoting it; prompt the edit as today

confirmGoal(ci, line):
  if ci's reactions have Claude's ✅: return
  apiChatItemReaction ✅; on refusedFeature → post small line quoting ci, priority none
```

### 2.2 The reminder, in memory

```mermaid
stateDiagram-v2
  [*] --> none
  none --> due: answer of an active goal that 2.1 leaves active, while agents and Claude Code's own goal are absent
  due --> due: read of the record, busy
  due --> held: read, shell
  due --> sent: read, other status or none, plain reminder
  held --> sent: timer, shell, check-in
  held --> sent: timer, other status, plain reminder
  held --> none: timer, busy or not attached
  sent --> sent: read, busy, started
  due --> due: next answer
  held --> due: next answer
  sent --> due: next answer
  due --> none: a change of the goal
  held --> none: a change of the goal
  sent --> none: a change of the goal
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| any | `setReminder(x)` | from `held` | x | `clearTimeout` of the old timer |
| `due` | `followReminder` after a read | `busy` | `due` | none |
| `due` | `followReminder` | `shell` | `held` | timer of `checkInWaits[min(checkIns, 2)]` |
| `due` | `followReminder` | other, none | `sent`, `checkIns` 0 | `sendReminder(goalReminder, 0)` |
| `held` | timer, `checkIn` | not attached, `busy` | none | none |
| `held` | timer | `shell` | `sent`, `checkIns` + 1 | `sendReminder(goalCheckIn, checkIns + 1)` |
| `held` | timer | other, none | `sent`, `checkIns` 0 | `sendReminder(goalReminder, 0)` |
| `sent` | `followReminder` | `busy` | `sent`, `started` | none |

`checkInWaits = [30 min, 1 h, 2 h]`. After a service restart, the reminder is none (D20, D22).

Pseudocode:

```
followReminder():                                 end of readStatus, after claudeStatus is set
  if reminder is sent and claudeStatus === busy: reminder.started ← true
  if reminder is not due or claudeStatus === busy: return
  if claudeStatus === shell: setReminder(held, checkIns, timer → checkIn(checkIns)); return
  sendReminder(goalReminder, 0)

checkIn(checkIns):
  if not attached or claudeStatus === busy: setReminder(none); return
  if claudeStatus === shell: sendReminder(goalCheckIn, checkIns + 1)
  else sendReminder(goalReminder, 0)

sendReminder(prompt, checkIns):
  goal ← data.goal
  if goal is not active or onLine is none or claude.goal === "set": setReminder(none); return
  text ← reminderPrompt(goal, prompt)
  item ← post small "↻ goal reminder", priority -1, quoting goal.item
         then push {text, item: sent} to pushed, and onLine prompt {text, from: profile name,
              item: sent id, replyTo: {item: sent.quotedItem?.itemId, from: goal.from}}
  if goal.resend: saveGoal(goal with resend false)
  setReminder(sent, checkIns, item, started false)
```

`reminderPrompt(goal, prompt)`:

```
quoteLine({text: "/goal " + goal.text}) + "\n" + prompt + (goal.resend ? "\nThe goal:\n" + goal.text : "")
```

Pseudocode of the resumption, at a delivered prompt of a person:

```
Session.prompt: if await deliver(...) and waits(data.goal): resumeGoal(data.goal)
Session.turn:   for a typed prompt, after await userPost, if waits(data.goal): resumeGoal(data.goal)

resumeGoal(goal):
  saveGoal(goal as active, answersWithoutTools 0, resend and report kept)
  goalLine("▶️ Goal resumed", -1)
```

### 2.3 The board and the short description

First line, `Session.state()`, the first row that applies:

| Condition | First line |
|---|---|
| goal `blocked` or `paused`, attached (Q26 A) | `🟠 N · NAME: goal STATE`, and `, K approval` or `, K approvals` while K > 0 |
| K > 0 pending cards | `🟠 N · NAME: waiting for you, K approvals`, as today |
| not attached | none: `⚪ N · NAME: stopped`, as today |
| goal `active`, reminder `due`, or `sent` and not `started`, Claude Code's state `idle` | `🟢 N · NAME: working` |
| otherwise | Claude Code's state, as today |

Goal part, `Session.goalParts()`, of the line of details and of the short description:

| Condition | Line of details | Short description |
|---|---|---|
| `claude.goal === "set"`, or no group goal | `goal ` and Claude Code's state, or none, as today | the same |
| `active` | `goal active` | `goal set` |
| `blocked`, `paused` | none while attached; `goal STATE` while not (Q26 A) | `goal set` |
| `completed`, `failed` | `goal STATE` | `goal STATE` |

## 3. Flows

`/goal TEXT`:

```mermaid
sequenceDiagram
  participant A as member's app
  participant K as core of Claude
  participant S as service, Session
  participant P as session process
  participant C as Claude Code
  A->>K: /goal TEXT
  K->>S: newChatItems
  Note over S: onMessage, pass, parseGoal gives set, queue, goalCommand, setGoal
  S->>P: deliver: attach line, prompt with the message, its sender and item
  P->>C: notifications/claude/channel
  S->>K: apiSetGroupCustomData, goal active
  S->>K: apiChatItemReaction, ✅ on the command
  K-->>S: refusal feature not allowed Message reactions, while reactions are off
  S->>K: apiSendMessages, small ✅ Goal set, quoting the command
```

The answer and the reminder:

```mermaid
sequenceDiagram
  participant C as Claude Code
  participant H as hook turn
  participant S as service, Session
  participant R as record of Claude Code
  participant K as core of Claude
  participant P as session process
  C->>H: Stop, last_assistant_message
  H->>H: transcript tail: model, usage, toolUses
  H->>S: POST /turn with answer, usage, toolUses
  S->>K: the answer, its last part with priority 1
  S->>S: afterAnswer: turns, count, reminder due
  S->>R: readStatus, every 2 s
  R-->>S: idle
  S->>K: small ↻ goal reminder, priority -1, quoting the goal's message
  K-->>S: the sent item
  S->>P: attach line, prompt from Claude: quote line and reminder text, replyTo the goal's message
  P->>C: notifications/claude/channel
```

A report:

```mermaid
sequenceDiagram
  participant C as Claude Code
  participant P as session process
  participant S as service, Session
  participant H as hook turn
  participant K as core of Claude
  C->>P: tools/call goal, status blocked, reason
  P->>S: POST /call, tool goal, input
  S->>S: Session.call, AgentTools.run, Agent.report, Session.report: goal.report
  S-->>P: result, structuredContent empty object
  P-->>C: tool result
  C->>H: Stop
  H->>S: POST /turn with answer and toolUses
  S->>K: the answer
  S->>K: small goal blocked: REASON, priority 1, quoting the goal's message
```

A background command:

```mermaid
sequenceDiagram
  participant S as service, Session
  participant R as record of Claude Code
  participant K as core of Claude
  participant P as session process
  Note over S: reminder due after an answer
  S->>R: readStatus
  R-->>S: shell
  S->>S: reminder held, timer 30 min
  Note over S: 30 min later
  S->>S: checkIn, claudeStatus shell
  S->>K: small ↻ goal reminder, quoting the goal's message
  S->>P: attach line, prompt with the check-in text
  Note over S: each answer to a check-in: due, then held for 1 h, then 2 h
```

A person's prompt after `blocked` or the pause:

```mermaid
sequenceDiagram
  participant A as member's app
  participant T as terminal
  participant H as hook turn
  participant K as core of Claude
  participant S as service, Session
  participant P as session process
  A->>K: a message, reply, reaction or edit
  K->>S: newChatItems, chatItemReaction or chatItemUpdated
  S->>P: deliver, as today
  S->>S: resumeGoal: active, count 0
  S->>K: small ▶️ Goal resumed, priority -1, quoting the goal's message
  T->>H: UserPromptSubmit of a typed prompt
  H->>S: POST /turn with prompt, typed
  S->>S: the core of User posts the prompt, as today
  S->>S: resumeGoal
  S->>K: small ▶️ Goal resumed
```

A summary of the context, and `/clear`:

```mermaid
sequenceDiagram
  participant C as Claude Code
  participant H as hook
  participant V as service routes
  participant S as Session
  C->>H: PostCompact without agent_id
  H->>V: POST /turn, compacted, note
  V->>S: turn: resendGoal
  C->>H: SessionStart, source clear
  H->>V: POST /title, cleared
  V->>S: applyTitle: resendGoal
  Note over S: the next reminder or check-in ends with The goal: and the text, then resend is false
```

## 4. Protocol and API

### 4.1 The MCP tool `goal`

Registered by the session process after `reply`, through `registerTools(..., [replyTool, goalTool])`; `action: false`. The PreToolUse hook `plugin/allow.js` allows it, as every tool of the plugin. As a tool of the plugin, it has no step line and no card (`stepOf`, `promptOf`).

```json
{
  "name": "goal",
  "description": "Report the result of your work on the goal.\nA member of the SimpleX group gave you a goal with /goal. Call this tool when one of these is true:\n- the goal is done: status `completed`;\n- you cannot continue until a member answers you: status `blocked`;\n- the goal cannot be done: status `failed`.\nIn `reason`, say briefly why. Members see it.\nUntil you call this tool, you get a reminder after each of your answers.",
  "inputSchema": {
    "type": "object",
    "properties": {
      "status": {"type": "string", "enum": ["completed", "blocked", "failed"]},
      "reason": {"type": "string", "minLength": 1, "maxLength": 1000}
    },
    "required": ["status"],
    "additionalProperties": false
  },
  "outputSchema": {"type": "object", "properties": {}}
}
```

| Result | `CallToolResult` |
|---|---|
| a set goal | `{content: [{type: "text", text: "{}"}], structuredContent: {}}` |
| no goal, or `completed` or `failed` | `{content: [{type: "text", text: "No goal is set."}], isError: true}` |

### 4.2 Texts that Claude reads

The paragraph of D28 is appended to `channelInstructions` after an empty line. The prompt of a reminder is `reminderPrompt` of 2.2, with `goalReminder` and `goalCheckIn` the texts of D28:

```
> /goal Finish step 4 of plans/roadmap.md, then step 5.
Continue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool.
The goal:
Finish step 4 of plans/roadmap.md, then step 5.
```

The last two lines only while `resend` is true. Its channel meta: `from: "Claude"`, `item`: the reminder line's ID, `reply_to`: the goal's message, `reply_to_from`: the goal's sender.

### 4.3 Socket protocol

`protocolVersion` stays 1; the new fields are optional, and a service without them ignores them.

| Route | Field | Sender |
|---|---|---|
| `POST /turn` | `toolUses` | `hook turn`, Stop |
| `POST /turn` | `compacted` | `hook turn`, PostCompact without `agent_id` |
| `POST /title` | `cleared` | `hook session-start`, `source: "clear"` |
| `POST /call` | `tool: "goal"` | session process |

### 4.4 Calls to the core

| Call | Command | Use |
|---|---|---|
| `apiChatItemReaction(T.ChatType.Group, groupId, item, true, {type: "emoji", emoji: "✅"})` | `/_reaction #G ITEM on {"type":"emoji","emoji":"✅"}` | confirmation; refused with `commandError` `feature not allowed Message reactions` while reactions are off ([Commands.hs](../../src/Simplex/Chat/Library/Commands.hs), `APIChatItemReaction`), which `refusedFeature` returns as `Message reactions` |
| `apiSendMessages([Group, groupId], [{msgContent, mentions: {}, quotedItemId, priority}])` | `/_send` | the goal's lines, by `Session.post`; a line whose quote the core refuses is sent again without it |
| `apiSetGroupCustomData(groupId, customData)` | `/_set custom` | the goal, by `Control.saveData` |
| `apiUpdateGroupProfile` | `/_group_profile` | the menu, by `Control.load`; the short description, by `Control.describe` |

### 4.5 Posts in the session group

| Post | Text | Small | Priority | Quote |
|---|---|---|---|---|
| confirmation | ✅ reaction | | | on the command |
| confirmation while reactions are off | `✅ Goal set`, `✅ Goal cleared` | yes | none | the command |
| state | `goal STATE · DURATION · N turns`, `1 turn`; DURATION by `duration` from `at` to now, or to `endedAt` | yes | none | the goal's message |
| no goal | `No goal set` | yes | none | the command |
| refusals | `A goal is limited to 4000 characters (got N).`, `Claude Code's own goal is set; clear it in its terminal with /goal clear.` | no | none | the command |
| not running | `Session N is not running.`, by `deliver` | no | 1 | the command |
| reminder, check-in | `↻ goal reminder` | yes | -1 | the goal's message |
| report | `goal completed`, `goal blocked`, `goal failed`, with `: REASON` | yes | 1 | the goal's message (Q23) |
| pause | `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.` | yes | 1 | the goal's message (Q23) |
| resumed | `▶️ Goal resumed` | yes | -1 | the goal's message (Q23) |

`small(text)` of `hub.ts` returns `!- TEXT!` with each `!` replaced by `ǃ`, as `small` of `hook.ts` and `agents.ts` returns it; on master, a text with `!` is returned unformatted.

## 5. Storage

The goal is the field `goal` of `SessionGroupData`, under the key `simplexMcpSession` of the session group's custom data, as `mode` is. It is read by `sessionDataOf` at `Hub.session`, and written by `Session.saveData`. An absent field is no goal, so no migration is needed. A service of master keeps the field when it writes `pending` or `mode`, because it spreads `this.data`.

```json
{
  "simplexMcpSession": {
    "session": 3,
    "mode": "requests",
    "goal": {"text": "Finish step 4 of plans/roadmap.md, then step 5.", "item": 36664, "from": "alice", "at": 1765012345678, "turns": 9, "state": "blocked", "resend": false}
  }
}
```

An ended goal is stored with the common fields, `state` and `endedAt` only.

## 6. Changes by module

| File | Declaration | Change |
|---|---|---|
| `src/protocol.ts` | `TurnRequest`, `TitleRequest` | the fields of section 1 |
| `src/hook.ts` | `sessionStart` | `cleared: input.source === "clear" \|\| undefined` in the `/title` request |
| `src/hook.ts` | `eventFields` | Stop: `{model, usage, toolUses}`; PostCompact: `undefined` with `agent_id`, else `{compacted: true}` and the note when `compactionNote` finds one |
| `src/hook.ts` | `TurnFigures`, `answerRecord`, `turnUsage`, `usageOf` | `usageOf` returns `TurnFigures`: `toolUses` is the count of distinct `tool_use` IDs in the entries read for the output tokens; `answerRecord` returns `{model, usage, toolUses}` |
| `src/tools.ts` | `ToolName`, `GoalReport`, `Agent.report`, `goalTool` | section 1 and 4.1 |
| `src/tools.ts` | `AgentTools.run`, `AgentTools.report` | `case "goal"`: `agent.report(input)` and `{}`; without `agent.report`, `ToolError("goal: this server has no session group.")` |
| `src/session.ts` | `channelInstructions`, `startSession` | the D28 paragraph; `[replyTool, goalTool]` |
| `src/control.ts` | `sessionCommands`, `maxGoal`, `clearWords`, `GoalCommand`, `parseGoal` | section 1; the pattern of `parseGoal` is `/^ *\/goal(?:\s+([\s\S]*))?$/` |
| `src/control.ts` | `Control.load` | `sessionCommands` for a session group, `controlCommands` otherwise, in the comparison and the update |
| `src/hub.ts` | `SessionGroupData`, `Goal`, `Reminder` | section 1 |
| `src/hub.ts` | constants | `goalReminderLine`, `goalReminder`, `goalCheckIn`, `goalPausedLine`, `goalResumedLine`, `goalSetLine`, `goalClearedLine`, `noGoalLine`, `ownGoalRefusal`, `noGoal`, `confirmEmoji`, `checkInWaits`, `maxAnswersWithoutTools` |
| `src/hub.ts` | `Session` constructor | `report: report => this.report(report)` in the agent |
| `src/hub.ts` | `Session.turn` | `compacted` → `resendGoal()` before the posts; after `answer`, `afterAnswer(quoted, toolUses, at)`; after `User`'s post of a typed prompt, `resumeGoal` when `waits(goal)` |
| `src/hub.ts` | `Session.pass`, `refusesCommand` | a goal command is a command: the refusal for a member; `User`'s is ignored; an approver's goes to `goalCommand` on the delivery chain, before `parseCommand` |
| `src/hub.ts` | `Session.onUpdate` | the tail becomes one queued task: the goal's message → `editGoal`; another message into a command or a goal command → nothing; else the edit, as today |
| `src/hub.ts` | `Session.onDeleted`, `Hub.onEvent` | Q25 B: each item of `chatItemsDeleted` in a session group is passed to its `onDeleted`; for the goal's message, `clearGoal` and `✅ Goal cleared` without a quote, on the delivery chain |
| `src/hub.ts` | `Session.prompt`, `deliver` | `deliver` returns `true` once the prompt line is written, `false` after `Session N is not running.`; after `true`, `prompt` calls `resumeGoal` when `waits(goal)` |
| `src/hub.ts` | `Session.readStatus` | ends with `followReminder()` in each path |
| `src/hub.ts` | `Session.state`, `details`, `boardSession`, `describe`, `goalParts` | section 2.3; `details(goal)` takes the goal part |
| `src/hub.ts` | `Session.resendGoal`, `report`, `goalCommand`, `setGoal`, `editGoal`, `clearGoal`, `confirmGoal`, `afterAnswer`, `resumeGoal`, `followReminder`, `checkIn`, `sendReminder`, `setReminder`, `saveGoal`, `goalLine` | section 2; `saveGoal` sets the goal by `saveData`, then calls `describe()` |
| `src/hub.ts` | `waits`, `goalStatus`, `reportLine`, `reminderPrompt`, `small` | module functions of section 2 and 4.5 |
| `src/hub.ts` | `Hub.createSessionGroup` | `commands: sessionCommands` |
| `src/service.ts` | `SessionLike.resendGoal`, `Service.applyTitle` | `cleared === true` → `agent.resendGoal()` |
| `spec/api.md` | 4.1, 4.3, 4.5, 4.6, new anchor `goals` | the tool, the command rows, the posts of 4.5, the channel paragraph, the socket fields |
| `spec/architecture.md` | 8.2 rows, 8.3 | anchors `hub-goal`, `hub-session-goal`, `hub-session-reminder`, `control-parsegoal`, `tools-goaltool`; the rows of the changed declarations; the stored goal and the reminder in 8.3 |
| `spec/flows.md` | `## 44. A goal in the session group` | the flows of section 3 |
| `spec/README.md` | executive summary | the session has `reply` and `goal` |
| `REFERENCE.md` | new `### Goals` after `### Prompts and answers`; `### The Main group`; `### Sessions and their groups`; `### Model, effort and usage` | the command, the posts, the reminders, the pause, the board lines, the short description, the menu entry; the multi-line `/goal` is a command |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the unit tests of section 7; the last check of section 7 |

Each new declaration gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks (spec/README.md, "Code references").

## 7. Tests

`npm test` in the package runs the unit tests; CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`). `FakeChat` of `test/unit/fixtures.ts` has `apiChatItemReaction`: each call is recorded in `reactions`, and the refusal of 4.4 is thrown while `reactionsOff` is set.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R1 | `sessions.test.ts`, `describe("goals")` | sets a goal at /goal TEXT of an admin or owner, on one line or more, and keeps it in the group's custom data; refuses a member's /goal with the one refusal; ignores User's | custom data `goal` active with text, item, from; the refusal quoting the member's message; nothing for `User` |
| R2, R3 | `sessions.test.ts` | applies the report of the goal tool at the answer of its turn, in place of the reminder, and sends a reminder after an answer without a report | `session.call("goal", ...)` returns `{}`; after the answer, `goal blocked: tests need the API key` small, priority 1, quoting the goal; no `↻`; `goal completed` without a reason |
| R4 | `sessions.test.ts` | posts ↻ goal reminder small and silent, quoting the goal's message, at the read of Claude Code's state after an answer, and passes the reminder to the session as a prompt from Claude in reply to the goal's message | the line, priority -1, `quotedItemId`; the attach line `{text: "> /goal …\nContinue…", from: "Claude", item, replyTo: {item, from}}` |
| R5 | `sessions.test.ts` | resumes a blocked or paused goal at a person's message, reply, reaction, edit or typed terminal prompt, with ▶️ Goal resumed, and a reminder follows the next answer; Claude Code's own prompt and a command resume nothing | one case per prompt kind; the line small, priority -1; state `active` |
| R6 | `sessions.test.ts`, in the R3 test | the answer's last part keeps priority 1 in a goal's turn | `chat.sent` priorities |
| R7 | `sessions.test.ts` | pauses the goal at the third answer in a row to reminders without a tool use, with the pause line; a turn with a tool use sets the count to 0, an answer without `toolUses` leaves it | pause line small, priority 1; counts 1, 0, 1, 2, then paused |
| R8 | `sessions.test.ts` | sends no reminder after an answer while a subagent or a workflow works, and one after the next answer once they ended | `agent.start` without stop: no `↻`; after `task`: `↻` |
| R8 | `sessions.test.ts` | holds the reminder while the record says shell, sends check-ins after 30 minutes, 1 hour, then every 2 hours, and the plain reminder after the answer of the job's end | fake timers; record file `{"status": "shell"}`; check-in text; waits 30, 60, 120, 120 min |
| R9 | `sessions.test.ts` | adds The goal: and the text to the first reminder after a summary and after /clear only, keeps the goal across a new hub, and starts no turn | `turn({compacted: true})`, `resendGoal()`; a second hub from the same custom data: the goal kept, and the hub posts and sends nothing |
| R10 | `commands.test.ts`, `describe("parseGoal")` | parses /goal alone, the clear words in any case, TEXT on more lines, and a TEXT over 4000 characters | `show`, `clear`, `set`, `tooLong`; `/goals` and `x /goal` are none |
| R10 | `commands.test.ts`, `describe("command menu")` | gives a session group /goal, Set a goal for Claude, with empty params, and the agent control chat of serve none | `chat.profiles` commands |
| R10 | `sessions.test.ts` | replies to /goal alone with the goal's state quoting the goal's message, and No goal set quoting /goal without a goal | `goal active · 2 h 4 min · 9 turns` with fake time; small, no priority |
| R10 | `sessions.test.ts` | clears the goal at /goal clear and at stop, off, reset, none and cancel, with ✅, also while Claude Code is not running | `chat.reactions`; custom data without `goal` |
| R10, R12 | `sessions.test.ts` | confirms /goal TEXT and /goal clear with the small replies ✅ Goal set and ✅ Goal cleared while reactions are off | the refusal flag; replies quoting the commands |
| R10 | `sessions.test.ts` | refuses /goal TEXT over 4000 characters, while Claude Code's own goal is set, and while the session is not running, and keeps the goal | the three replies, the last priority 1 |
| R10 | `sessions.test.ts` | replaces the goal at a new /goal TEXT in every state and at an edit of the goal's message into another /goal TEXT, passed as an edit; an edit to the same text and an edit of another message into /goal TEXT change nothing; an edit into another text clears it (Q25 B) | states; `edited: true`; `✅ Goal cleared` |
| R11 | `sessions.test.ts` | ends the goal at completed and failed: no reminder after later answers, and the goal tool refused with No goal is set. | no `↻`; `isError` |
| R12 | each test above | every line of the goal is `!- …!` | text |
| R13 | `sessions.test.ts` | sends no reminder after a failed turn and after a turn without an answer | `turn({failure})`, then `turn({prompt})` alone: `↻` is absent after both |
| R14 | `sessions.test.ts` | sends no reminder while Claude Code's own goal is set, and one again after it is met | transcript `goal_status` entries |
| R15 | `sessions.test.ts` | shows the goal on the board and in the short description | `boardSession().text` per row of 2.3; `chat.profiles` shortDescr |
| hooks | `hook.test.ts` | pass the tool uses of a Stop hook's turn, without earlier turns and sidechains | `toolUses` 3 for three `tool_use` parts, one of them in a second entry of the same message ID |
| hooks | `hook.test.ts` | pass compacted for the main conversation's PostCompact, also without its boundary, and nothing for a subagent's | requests |
| hooks | `hook.test.ts` | pass cleared at a SessionStart after /clear only | `/title` bodies |
| session | `session.test.ts` | lists goal after reply, with the description of D28, forwards its call to /call, and puts the paragraph of D28 in the instructions | `tools/list`; `/call` body; `instructions` |
| service | `service.test.ts` | passes cleared of a title to the session, and nothing without it | the fake session's `resendGoal` calls |
| core | `test/e2e/service.test.ts` | an owner's /goal gets Claude's ✅ and reaches the stream, the answer of its turn is followed by ↻ goal reminder quoting it and the reminder on the stream, and /goal clear while reactions are off gets ✅ Goal cleared | real cores: alice's `chatItemReaction` event, quotes, stream lines |

The end-to-end harness runs the hooks and the session server without Claude Code, and a `claude -p` run has no session group (REFERENCE.md, "Sessions and their groups"). The call of the tool by a real Claude Code is a new last check of `TESTING.md`, "Checks in a real session", run by the implementing agent in a session started as in step 2 there, with a member core of `test/e2e/helpers.ts` (`person`, `joinByLink`) or the SimpleX app:

1. `/goal Answer with the next number from 1 to 3, one number per answer. After 3, the goal is completed.`: ✅ on it; answers `1`, `2`, `3`, each followed by `↻ goal reminder` except the last; after `3`, `goal completed`. The transcript has a `tool_use` of `mcp__plugin_simplex_simplex__goal` with `status: "completed"`.
2. `/goal Ask me which colour to use, and write it into colour.txt.`: Claude asks; `goal blocked: …` follows the answer, with no reminder. A reply `blue`: `▶️ Goal resumed`; `colour.txt` has `blue`; `goal completed`.
3. The record of the check has the Claude Code version, the date, and whether Claude loaded the tool with ToolSearch before its first call.

## 8. Order of work

Pull request 1, `mcp: /goal in session groups, worked on until Claude reports the result`, from a branch `ep/plugin-goal`, in one pull request:

| Commit | Content | Tests |
|---|---|---|
| 1 | the plan folder | |
| 2 | the code of section 6, with its `spec/` rows and anchors | the unit tests of section 7, `spec.test.ts` |
| 3 | `REFERENCE.md`, `TESTING.md`, the end-to-end test | the end-to-end test |

The answers to Q23, Q25 and Q26 other than the recommended ones change the lines that name them, in this pull request. After the merge and the box's sync, the running service of the same version stays, because `ServiceClient.ensureService` replaces only an older one (`compareVersions(...) < 0`). It is stopped, as TESTING.md states after a change in `src/`, and each Claude Code session is started again, so that its session process has the tool `goal` and the paragraph of D28.

Pull request 2, Q24 B, after the owner's answer, with these checks in Claude Code first:

1. The PostToolUse of `Monitor` with `ws`, and of the tool that starts a `monitor_mcp` task: its `tool_input` and `tool_response` (`{taskId, timeoutMs, persistent}` in 2.1.311).
2. A hook input at each end of such a monitor: the socket's close, its timeout, `TaskStop`, the session's end.

With both, `hook turn` sends `monitor: {start: TASK}` and `monitor: {end: TASK}` in `TurnRequest`, the running task IDs are kept in `Session`, in memory, and the condition of `held` in `followReminder` and `checkIn` is `shell` or a running monitor. When an end reaches no hook, option B is entered in `questions.md` again with that finding.
