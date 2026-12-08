# Goals in session groups: specification

Part 3 of the plan, for the agents who implement the change and the reviewers of its code. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

The owner answered Q23 to Q26 with the options specified here: Q23 A (D29), Q24 B (D30), Q25 B (D31) and Q26 A (D32). A line that follows one of them names it. Q24 B is the second pull request (section 8); in the first, the reminder is sent as in Q24 A.

The details of section 0 marked "branch" were decided by the lead after the check of this part, and each is one separate piece of the code: the confirmation of an accepted edit, `/goal clear` without a goal, the refusal of every `/goal` while Claude Code's own goal is set, the goal's text after `/resume`, and no turn after a restart. The owner accepted the confirmation of an accepted edit with Q27 A (D33), and the others in D34. Teammates hold no reminder until the plugin follows teammates (D34).

Code is in `packages/simplex-chat-mcp`. Claude Code 2.1.311 is the version read for this part.

## 0. Details decided in this part

| Detail | Decision | Follows from |
|---|---|---|
| `/goal` syntax | after optional spaces, `/goal`, then white space or the end of the message; TEXT is the rest, trimmed, on one line or more | D13 |
| clear words | `clear`, `stop`, `off`, `reset`, `none`, `cancel`, in any letter case, as Claude Code 2.1.311 matches them (`y.has(t.toLowerCase())`) | D24 |
| length of TEXT | `String.length`, as Claude Code 2.1.311 counts it (`e.length>X2t`, `X2t=4000`) | D24 |
| order of the refusals of `/goal TEXT` | too long, then Claude Code's own goal, then `Session N is not running.` | D24 |
| `/goal` alone and `/goal clear` while Claude Code's own goal is set | refused with `Claude Code's own goal is set; clear it in its terminal with /goal clear.`, as `/goal TEXT`; the group's goal is unchanged | branch, D15, U10 |
| menu entry | keyword `goal`, label `Set a goal for Claude`, params `""`, after the entries of today; a tap puts `/goal ` in the message field (iOS `CommandsMenuView.swift`, Android and desktop `CommandsMenuView.kt`) | D24 |
| `/goal clear` without a goal | the small reply `No goal set`, quoting the command, as Claude Code replies | branch, D13 |
| turns | each end-of-turn answer while the goal is set, the answer that ends it included | D23 |
| result of the `goal` tool | `{}`; the refusal without a set goal is `No goal is set.` | D12 |
| reason | at most 1000 characters by the tool's schema; posted on one line (`oneLine`), trimmed, with `!` shown as `ǃ` | D12, D16 |
| tool uses of an answer | the distinct `tool_use_id`s of the tool results with the turn's prompt ID after its first prompt entry, also for a blank answer and after a prompt added to the turn with its own prompt ID; an answer whose turn's first entry the hook can't find leaves the count towards the pause unchanged | D26 |
| an accepted edit of the goal's message | the goal is set anew: the edited TEXT, the time of the edit, 0 turns, `active`; confirmed by the small reply `✅ Goal set` to the edited message, as the ✅ reaction is already on it | branch, D24, R12 |
| an edit of the goal's message into `/goal` or `/goal clear` | the goal is cleared, as by another text (Q25 B); no prompt, as for any edit into a one-line command | Q25 |
| the first reminder after a summary, `/clear` or `/resume` | a check-in contains the goal's text too, as a reminder does; `/resume` of another conversation counts as `/clear` | D11, D20, D28, branch |
| a report in a turn that ends without an answer | kept, and applied at the next answer | D12 |
| a report made in a turn that started before the goal was set | accepted and dropped: it was made for the goal that this one replaced | D24 |
| the quote line of the reminder's prompt | the quote line of `/goal ` and the goal's text, by `quoteLine` | D4, D28 |
| `🟢 working` between an answer and its reminder | from the answer until the first read of the record after the reminder's send; from that read the board shows Claude Code's own state, also after an Esc between two reads or in a session without the channel; it replaces Claude Code's `idle` only, so `⛔️ waiting for you in Claude Code` and `⚙️ working in the background` stay, and not while Claude Code's own goal is set | D18, D25 |
| the reminder while the record says `busy` or `waiting` after an answer | due until the next read without either | D3, D6 |
| the reminder after a later turn start, prompt to the session or answer, or a report of the turn under way | a due or held reminder is dropped at the next read: the next reminder is made at the answer of that turn, and none after a turn ended with Esc; the turn of a prompt typed during the answered turn starts at `takenAt`, the time of its own transcript entry, as its hook started before the answer | D3, D6, D12 |
| an answer whose post fails | `afterAnswer` runs as after a posted answer | D3, D12 |
| the reminder while Claude Code's own goal is set | due, and sent at the first read after the end of that goal | D15, R3 |
| the reminder at an attachment, at the last detach, at a failed turn and at a failed post of its line | dropped, so a new Claude Code process starts no turn, and the board shows Claude Code's own state | D17, D20 |
| a restart of the service | the goal is stored without its reminder, which is kept in memory only: no turn starts, and the next answer makes the next reminder; nothing is written for a change of the reminder alone | branch, D20, D22 |
| teammates | hold no reminder, until the plugin follows teammates | D34 |
| rollout | package version unchanged; the box's service and Claude Code sessions are started again after the sync (section 8) | task |

## 1. Types

The added and changed declarations. `// master` stands for the fields of master, unchanged.

```ts
// protocol.ts: hook → service

export interface TurnRequest {
  // master
  takenAt?: number
  toolUses?: number
  compacted?: boolean
}

export interface TitleRequest {
  // master
  newContext?: boolean
}

// tools.ts: the session's tool `goal`, beside `reply`

export type ToolName = "connect" | "send" | "receive" | "search" | "download" | "list" | "leave" | "reply" | "goal"

export interface GoalReport {
  status: "completed" | "blocked" | "failed"
  reason?: string
}

export interface Agent {
  // master
  report?: (report: GoalReport) => "accepted" | "refused"
}

export const goalTool: ToolDefinition

// control.ts: the command

export const sessionCommands: T.ChatBotCommand[]
export const maxGoal = 4_000

export type GoalCommand = {kind: "show"} | {kind: "clear"} | {kind: "set"; text: string} | {kind: "tooLong"; length: number}

// hub.ts: one goal per session, in the custom data of its group; the reminder only in an active goal

interface SessionGroupData {
  session: number
  pending?: {connId: number; at: number}[]
  mode?: Mode
  goal?: Goal
}

type Goal = {text: string; item: number; from: string; at: number; turns: number} & (
  | {state: "active"; resend: boolean; answersWithoutTools: number; report?: GoalReport; reminder?: Reminder}
  | {state: "blocked" | "paused"; resend: boolean; report?: GoalReport}
  | {state: "completed" | "failed"; endedAt: number}
)

type Reminder =
  | {state: "due"; checkIns: number; answeredAt: number}
  | {state: "held"; checkIns: number; answeredAt: number; until: number}
  | {state: "sending"; checkIns: number}
  | {state: "sent"; checkIns: number; item: number; started: boolean}

// hook.ts

interface TurnFigures {
  toolUses: number
  usage?: string
}
```

The added and changed functions:

```ts
// hook.ts
async function postTurn(client: HookDeps["client"], request: TurnRequest, retryMs: number): Promise<void>
function usageOf(tail: string, promptId: string, answer: AnswerUsage | undefined): TurnFigures | undefined
async function turnUsage(path: string, promptId: string, answer: AnswerUsage | undefined, tail: string): Promise<TurnFigures | undefined>
async function answerRecord(input: TurnInput, readMs: number): Promise<{model?: string; figures?: TurnFigures}>
function toolResultIds(content: unknown): unknown[]
function recordKind(record: TranscriptEntry, id: string | undefined, text: string): PromptKind

// tools.ts
class AgentTools {
  private report(input: GoalReport): Promise<object>
}

// control.ts
export function parseGoal(text: string): GoalCommand | undefined

// hub.ts
class Session {
  resendGoal(): void
  onDeleted(ci: T.AChatItem): void
  private report(report: GoalReport): "accepted" | "refused"
  private goalCommand(ci: T.AChatItem, member: T.GroupMember, text: string, command: GoalCommand, kind?: "message" | "edit"): Promise<void>
  private setGoal(ci: T.AChatItem, member: T.GroupMember, text: string, goal: string, kind: "message" | "edit"): Promise<void>
  private editGoal(ci: T.AChatItem, member: T.GroupMember, text: string): Promise<void>
  private dropGoal(itemId?: number): Promise<void>
  private confirmGoal(ci: T.AChatItem, line: string): Promise<void>
  private afterAnswer(quoted: T.ChatItem | undefined, toolUses: number | undefined, at: number): Promise<void>
  private resumeGoal(goal: Goal & {state: "blocked" | "paused"}): Promise<void>
  private followReminder(): void
  private sendReminder(goal: Goal & {state: "active"}, prompt: string, checkIns: number): void
  private dropReminder(): void
  private saveGoal(goal: Goal | undefined): void
  private goalLine(goal: Goal, text: string, priority: number): Promise<void>
  private waitingGoal(): (Goal & {state: "blocked" | "paused"}) | undefined
  private reminding(): boolean
  private goalParts(): {board?: string; profile?: string}
  private details(goal: string | undefined): string
  private deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<boolean>
}
function sessionDataOf(customData: object | undefined): SessionGroupData | undefined
function goalOf(value: unknown): Goal | undefined
function isReport(value: unknown): value is GoalReport
function storedData(data: SessionGroupData): SessionGroupData
function resumable(goal: Goal | undefined): goal is Goal & {state: "blocked" | "paused"}
function ended(goal: Goal): goal is Goal & {state: "completed" | "failed"}
function goalStatus(goal: Goal, now: number): string
function reportLine(report: GoalReport): string
function reminderPrompt(goal: Goal & {state: "active"}, prompt: string): string

// messages.ts
export function small(text: string): string

// service.ts
export interface SessionLike {
  // master
  resendGoal(): void
}
```

`details`, `deliver` and `sessionDataOf` are of master: `details` takes the goal part, `deliver` returns whether the prompt line was written, `sessionDataOf` parses the goal by `goalOf`. `small` replaces the three functions of master in `hub.ts`, `hook.ts` and `agents.ts`, and replaces `!`.

| Type, field | Values |
|---|---|
| `TurnRequest.takenAt` | UserPromptSubmit hook: the `timestamp` of the prompt's record when it is a user entry with another `promptId`, a prompt typed during a turn that Claude Code took as a turn of its own after that turn; `Session.turn` adds a turn record at that time, not marked as added |
| `TurnRequest.toolUses` | Stop hook: the distinct `tool_use_id`s of the tool results of the main conversation with the turn's `promptId` after its first prompt entry, also for a blank answer; absent without `prompt_id` or when that entry is not found |
| `TurnRequest.compacted` | PostCompact hook without `agent_id`: `true`, in a request of its own, sent before the boundary is searched |
| `TitleRequest.newContext` | SessionStart hook with `source` `clear` or `resume`: `true` |
| `GoalCommand` | the result of `parseGoal`, the only producer: `show` for `/goal` alone, `clear` for a clear word, `tooLong` with `String.length` over `maxGoal`, `set` otherwise |
| `Goal.item`, `from` | the item of the goal's message and its sender's display name |
| `Goal.at` | the time of the `/goal` message or of its accepted edit, ms; a report made in a turn that started before it is dropped |
| `Goal.report` | the last call of `goal` in the turn under way |
| `Goal.answersWithoutTools` | the answers in a row to reminders and check-ins with `toolUses === 0`, 0 to 2: `goalOf` drops another value, and `afterAnswer` pauses the goal at 3 |
| `Goal.reminder` | the reminder of an active goal, in memory only: `storedData` leaves it out of the group's custom data, so none is sent after a restart |
| `Reminder.checkIns` | the check-ins sent since the last plain reminder: the wait before the next check-in is `checkInWaits[min(checkIns, 2)]` |
| `Reminder.answeredAt` | of `due` and `held`: `Session.answeredAt` when the reminder was made, the hook start of its answer; the reminder is dropped at a later answer, a prompt pushed later, a turn record not marked as added with a later time, or a report |
| `Reminder.held.until` | the time of the next check-in, compared with the clock at each read of the record, every 2 s |
| `Reminder.sending` | the line `↻ goal reminder` is being posted |
| `Reminder.sent.item` | the item of the `↻ goal reminder` line |
| `Reminder.sent.started` | Claude Code's record was read after the send, whatever its state |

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
| any | accepted edit of the goal's message into `/goal TEXT'`, TEXT' differs | `active`, anew | `✅ Goal set`, quoting the edited message (branch) | the edit, as a prompt marked edited |
| any | `/goal clear` | none | ✅ on the command, or `✅ Goal cleared` | nothing |
| none | `/goal clear` | none | `No goal set`, quoting the command (branch) | nothing |
| any | Q25 B: an edit of the goal's message into another text, `/goal` or `/goal clear`, or its deletion | none | `✅ Goal cleared`, quoting the edited message; without a quote after a deletion | the edit into another text as today; nothing for a one-line command |
| any or none | `/goal` | unchanged | the state, or `No goal set` | nothing |
| any or none | `/goal TEXT`, `/goal`, `/goal clear` while Claude Code's own goal is set | unchanged | the refusal (branch) | nothing |
| `active`, `blocked`, `paused` | call of `goal` in a turn that started at or after `at`, or without a turn record | unchanged, `report` set | nothing | `{}` |
| `active`, `blocked`, `paused` | call of `goal` in a turn that started before `at` | unchanged | nothing | `{}` |
| none, `completed`, `failed` | call of `goal` | unchanged | nothing | error `No goal is set.` |
| `active`, `blocked`, `paused` | answer, `report` set | `blocked`, or `completed` or `failed` with `endedAt`; `turns` + 1; `report` removed | `goal STATUS[: REASON]`, priority 1 | nothing |
| `blocked`, `paused` | answer without a report | unchanged, `turns` + 1 | nothing | nothing |
| `active` | answer without a report, the third to a reminder without a tool use | `paused`, `turns` + 1 | the pause line, priority 1 | nothing |
| `active` | answer without a report, otherwise | `active`, `turns` + 1, count updated | nothing; the reminder of 2.2 | the reminder of 2.2 |
| `blocked`, `paused` | a person's prompt delivered: message, reply, reaction, edit, typed terminal prompt | `active`, count 0 | `▶️ Goal resumed`, priority -1 | the prompt, as today |
| `active`, `blocked`, `paused` | `compacted` or `newContext` | `resend` true | nothing | nothing |
| any | a failed turn, a turn without Stop | unchanged; the reminder dropped | nothing | nothing |

The count of an answer of an `active` goal without a report:

```
answersWithoutTools =
  toolUses === undefined                                   → unchanged
  toolUses > 0                                             → 0
  the answer's turn quotes the item of the sent reminder  → + 1
  otherwise                                                → unchanged
```

Pseudocode of `Session.afterAnswer(quoted, toolUses, at)`, called by `Session.turn` after `answer`, also when the answer's post fails:

```
goal ← data.goal
if goal is none, completed or failed: return
fields ← text, item, from, at of the goal, turns + 1
if goal.report:
  saveGoal(report.status === blocked ? fields, blocked, resend : fields, report.status, endedAt at)
  goalLine(goal, reportLine(report), 1)
  return
if goal is blocked or paused: saveGoal(goal with turns); return
reminded ← goal.reminder is sent and its item === quoted?.meta.itemId
count ← the count above
if count === 3: saveGoal(fields, paused, resend); goalLine(goal, pausedLine, 1); return
held ← agents.live() is not empty
saveGoal(goal with turns, count, reminder: held ? none : due with the checkIns of the reminder before, or 0, and answeredAt)
```

A goal built from `fields` has no reminder, so blocked, paused and ended goals have none by their type.

Pseudocode of the command, on the delivery chain (`Session.queue`), in arrival order:

```
goalCommand(ci, member, text, command, kind = message):
  tooLong                 → post "A goal is limited to 4000 characters (got N)." quoting the command
  claude.goal === "set"   → post ownGoalRefusal quoting the command                       (branch)
  set                     → setGoal(ci, member, text, command.text, kind)
  no goal                 → post small "No goal set" quoting the command                   (branch for clear)
  show                    → post small goalStatus(goal) quoting goal.item
  clear                   → saveGoal(none); confirmGoal(ci, "✅ Goal cleared")

setGoal(ci, member, text, goalText, kind):
  if not await deliver(ci, text, member, kind === message ? file : none, replyTo(ci), kind): return
  saveGoal(active, goalText, item, from, at now, turns 0, resend false, count 0)
  kind === edit ? post small "✅ Goal set" quoting ci (branch) : confirmGoal(ci, "✅ Goal set")

editGoal(ci, member, text):                       goal's own message only
  command ← parseGoal(text)
  none                    → dropGoal(ci)                                                    (Q25 B)
  not approves(member)    → post commandsApproversOnly quoting it
  show, clear             → dropGoal(ci)                                                    (Q25 B)
  set with another text, tooLong → goalCommand(ci, member, text, command, edit)
  set with the same text  → nothing

dropGoal(item?):                                  Q25 B
  saveGoal(none); post small "✅ Goal cleared" quoting item, or without a quote

onUpdate tail, queued:
  ci is the goal's message → editGoal
  one-line command or goal command → nothing
  else the edit as today, also after dropGoal

confirmGoal(ci, line):
  apiChatItemReaction ✅; on refusedFeature → post small line quoting ci, priority none
```

### 2.2 The reminder, part of an active goal

The reminder is the field `reminder` of an active goal, so a reminder of a blocked, paused, ended or absent goal can't be represented; every change of the goal to another state drops it. It is kept in memory only: `storedData` leaves it out of the group's custom data, `saveGoal` writes nothing for a change of the reminder alone, and none is sent after a restart (D20, D22).

"Replaced" is a report in the turn under way, a prompt pushed to the session after the reminder's `answeredAt`, an answer whose hook started after it, or a turn record not marked as added with a later time: a prompt's hook start, or `takenAt` of a prompt typed during the answered turn.

```mermaid
stateDiagram-v2
  [*] --> none
  none --> due: answer of an active goal that 2.1 leaves active, while no subagent or workflow works
  due --> none: read, replaced
  held --> none: read, replaced
  due --> due: read of the record, busy or waiting, or Claude Code's own goal set
  due --> held: read, shell
  due --> sending: read, other status or none, plain reminder
  held --> sending: read at until, shell, check-in
  held --> sending: read at until, other status, plain reminder
  held --> none: read at until, busy
  sending --> sent: line posted, prompt written
  sending --> none: post failed
  sent --> sent: first read, started
  due --> due: next answer
  held --> due: next answer
  sending --> due: next answer
  sent --> due: next answer
  due --> none: attach, detach, failed turn
  held --> none: attach, detach, failed turn
  sending --> none: attach, detach, failed turn
  sent --> none: attach, detach, failed turn
```

| From | Event | Condition | To | Action |
|---|---|---|---|---|
| `due`, `held` | `followReminder` after a read | replaced | none | none |
| `due` | `followReminder` | `busy`, `waiting`, or Claude Code's own goal set | `due` | none |
| `due` | `followReminder` | `shell` | `held`, `until` now + `checkInWaits[min(checkIns, 2)]` | none |
| `due` | `followReminder` | other, none | `sending`, `checkIns` 0 | `sendReminder(goal, goalReminder, 0)` |
| `held` | `followReminder` | before `until`, `waiting`, or Claude Code's own goal set | `held` | none |
| `held` | `followReminder` at `until` | `busy` | none | none |
| `held` | `followReminder` at `until` | `shell` | `sending`, `checkIns` + 1 | `sendReminder(goal, goalCheckIn, checkIns + 1)` |
| `held` | `followReminder` at `until` | other, none | `sending`, `checkIns` 0 | `sendReminder(goal, goalReminder, 0)` |
| `sending` | the post resolves | the goal still has this reminder, which a detach drops | `sent` with the line's item | push, prompt line, `resend` false |
| `sending` | the post fails | the goal still has this reminder | none | the refusal of a note, or a log line |
| `sent` | `followReminder` | not `started` | `sent`, `started` | none |
| any | `onLine` set, `fail` | | none | `dropReminder` |

`checkInWaits = [30 min, 1 h, 2 h]`. `followReminder` runs after each read of the record, every 2 s while the session is attached, so the time of a check-in is checked at reads, without a timer.

Pseudocode:

```
followReminder():                                 after the reads of readRecord
  replaced(answeredAt) ← goal.report, or Session.answeredAt > answeredAt, or a pushed prompt with at > answeredAt,
                         or a turn record not added with at > answeredAt
  due:     replaced → none; busy, waiting or claude.goal === "set" → nothing;
           shell → held(checkIns, answeredAt, now + checkInWaits[min(checkIns, 2)]); else sendReminder(goal, goalReminder, 0)
  held:    replaced → none; before until, waiting or claude.goal === "set" → nothing; busy → none;
           shell → sendReminder(goal, goalCheckIn, checkIns + 1); else sendReminder(goal, goalReminder, 0)
  sending: nothing
  sent:    not started → started

sendReminder(goal, prompt, checkIns):
  reminder ← sending(checkIns)
  post small "↻ goal reminder", priority -1, quoting goal.item, then:
    if the goal still has this reminder:
      text ← reminderPrompt(goal now, prompt)
      push {text, item: sent} to pushed; onLine prompt {text, from: profile name, item: sent id, replyTo: {item: goal.item, from: goal.from}}
      saveGoal(goal now with resend false, reminder sent(checkIns, sent id, started false))
  on a failed post: if the goal still has this reminder: reminder none; postRefusal as a note, or log
```

`reminderPrompt(goal, prompt)`:

```
quoteLine({text: "/goal " + goal.text}) + "\n" + prompt + (goal.resend ? "\nThe goal:\n" + goal.text : "")
```

Pseudocode of the resumption, at a delivered prompt of a person:

```
Session.prompt: if await deliver(...) and resumable(data.goal): resumeGoal(data.goal)
Session.turn:   for a typed prompt, after await userPost, if resumable(data.goal): resumeGoal(data.goal)

resumeGoal(goal):
  saveGoal(goal as active, answersWithoutTools 0, resend and report kept)
  goalLine(goal, "▶️ Goal resumed", -1)
```

Pseudocode of a report of the tool `goal`, `Session.report`:

```
goal none, completed or failed → refused
turnStart(Infinity), the start of the newest turn record not added, before goal.at → accepted, dropped
otherwise → saveGoal(goal with report); accepted
```

### 2.3 The board and the short description

First line, `Session.state()`, the first row that applies:

| Condition | First line |
|---|---|
| goal `blocked` or `paused`, attached (Q26 A) | `🟠 N · NAME: goal STATE`, and `, K approval` or `, K approvals` while K > 0 |
| K > 0 pending cards | `🟠 N · NAME: waiting for you, K approvals`, as today |
| not attached | none: `⚪ N · NAME: stopped`, as today |
| goal `active`, reminder `due`, `sending`, or `sent` and not `started`, Claude Code's state `idle`, Claude Code's own goal not set | `🟢 N · NAME: working` |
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
  S->>S: reminder held until 30 min later
  Note over S: the first read at or after that time
  S->>R: readStatus
  R-->>S: shell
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

A summary of the context, `/clear` and `/resume`:

```mermaid
sequenceDiagram
  participant C as Claude Code
  participant H as hook
  participant V as service routes
  participant S as Session
  C->>H: PostCompact without agent_id
  H->>V: POST /turn, compacted
  V->>S: turn: resendGoal
  H->>H: the boundary searched in the transcript
  H->>V: POST /turn, note
  C->>H: SessionStart, source clear or resume
  H->>V: POST /title, newContext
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
| `POST /turn` | `toolUses` | `hook turn`, Stop, also for a blank answer |
| `POST /turn` | `compacted` | `hook turn`, PostCompact without `agent_id`, in a request of its own before the search for the note |
| `POST /title` | `newContext` | `hook session-start`, `source` `clear` or `resume` |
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
| confirmation of an accepted edit (branch) | `✅ Goal set` | yes | none | the edited message |
| state | `goal STATE · DURATION · N turns`, `1 turn`; DURATION by `duration` from `at` to now, or to `endedAt` | yes | none | the goal's message |
| no goal, at `/goal` and `/goal clear` (branch) | `No goal set` | yes | none | the command |
| Q25 B | `✅ Goal cleared` | yes | none | the edited message, or none after a deletion |
| refusals | `A goal is limited to 4000 characters (got N).`; `Claude Code's own goal is set; clear it in its terminal with /goal clear.`, for `/goal TEXT`, `/goal` and `/goal clear` (branch) | no | none | the command |
| not running | `Session N is not running.`, by `deliver` | no | 1 | the command |
| reminder, check-in | `↻ goal reminder` | yes | -1 | the goal's message |
| report | `goal completed`, `goal blocked`, `goal failed`, with `: REASON` | yes | 1 | the goal's message (Q23) |
| pause | `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.` | yes | 1 | the goal's message (Q23) |
| resumed | `▶️ Goal resumed` | yes | -1 | the goal's message (Q23) |

`small(text)` of `messages.ts` returns `!- TEXT!` with each `!` replaced by `ǃ`, as `small` of master's `hook.ts` and `agents.ts` returns it, and replaces those two and `small` of `hub.ts`; on master, `small` of `hub.ts` returns a text with `!` unformatted.

## 5. Storage

The goal is the field `goal` of `SessionGroupData`, under the key `simplexMcpSession` of the session group's custom data, as `mode` is. It is read by `sessionDataOf` at `Hub.session`, and written by `Session.saveData` in the form of `storedData`, without the reminder. An absent field is no goal, so no migration is needed. A service of master keeps the field when it writes `pending` or `mode`, because it spreads `this.data`.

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
| `src/hook.ts` | `sessionStart` | `newContext: input.source === "clear" \|\| input.source === "resume" \|\| undefined` in the `/title` request; `resume` is the branch |
| `src/hook.ts` | `turn`, `postTurn` | the request of each event is sent by `postTurn`; PostCompact without `agent_id` first sends `{compacted: true}`, then `eventFields` searches for the note |
| `src/hook.ts` | `eventFields` | Stop: `{model, usage, toolUses}` of `answerRecord`'s figures; PostCompact: the note when `compactionNote` finds one, as on master |
| `src/hook.ts` | `TurnFigures`, `answerRecord`, `turnUsage`, `usageOf`, `toolResultIds` | `usageOf` returns `TurnFigures`: `toolUses` is the count of distinct `tool_use_id`s of the tool results of the main conversation with the turn's `promptId` after the turn's first entry, and `usage`, counted as on master, needs the answer's entry; `answerRecord` returns `{model, figures}`, the figures also for a blank answer |
| `src/hook.ts` | `PromptKind`, `recordKind` | `takenAt`, the `timestamp` of a record that is a user entry with another `promptId` |
| `src/tools.ts` | `ToolName`, `GoalReport`, `Agent.report`, `goalTool` | section 1 and 4.1 |
| `src/tools.ts` | `AgentTools.run`, `AgentTools.report`, `noGoal` | `case "goal"`: `agent.report(input)`, `{}` when accepted, `ToolError("No goal is set.")` when refused; without `agent.report`, `ToolError("goal: this server has no session group.")` |
| `src/session.ts` | `channelInstructions`, `startSession` | the D28 paragraph; `[replyTool, goalTool]` |
| `src/control.ts` | `sessionCommands`, `maxGoal`, `clearWords`, `GoalCommand`, `parseGoal` | section 1; the pattern of `parseGoal` is `/^ *\/goal(?:\s+([\s\S]*))?$/` |
| `src/control.ts` | `Control.load` | `sessionCommands` for a session group, `controlCommands` otherwise, in the comparison and the update |
| `src/hub.ts` | `SessionGroupData`, `Goal`, `Reminder`, `sessionDataOf`, `goalOf`, `isReport`, `storedData` | section 1; the goal parsed where it is read from custom data, and written without its reminder by `Session.saveData` |
| `src/hub.ts` | constants | `goalReminderLine`, `goalReminder`, `goalCheckIn`, `maxAnswersWithoutTools`, `goalPausedLine`, `goalResumedLine`, `goalSetLine`, `goalClearedLine`, `noGoalLine`, `ownGoalRefusal`, `confirmEmoji`, `checkInWaits` |
| `src/hub.ts` | `Session` constructor | `report: report => this.report(report)` in the agent |
| `src/hub.ts` | `Session.onLine` | `dropReminder()` at each change of the writer |
| `src/hub.ts` | `Session.turn` | `compacted` → `resendGoal()` before the posts; `takenAt` no earlier than `answeredAt` → a turn record at `takenAt` without an item, not marked as added; after `answer`, also when its post fails, `afterAnswer(quoted, toolUses, at)`; after `User`'s post of a typed prompt, `resumeGoal` when `resumable(goal)` |
| `src/hub.ts` | `Session.fail` | `dropReminder()` first |
| `src/hub.ts` | `Session.pass`, `refusesCommand` | a goal command is a command: the refusal for a member; `User`'s is ignored; an approver's goes to `goalCommand` on the delivery chain, before `parseCommand` |
| `src/hub.ts` | `Session.onUpdate` | the tail becomes one queued task: the goal's message → `editGoal`; then an edit into a command or a goal command → nothing; else the edit, as today |
| `src/hub.ts` | `Session.onDeleted`, `Hub.onEvent` | Q25 B: each item of `chatItemsDeleted` in a session group is passed to its `onDeleted`; for the goal's message, `dropGoal` without a quote, on the delivery chain |
| `src/hub.ts` | `Session.prompt`, `deliver` | `deliver` returns `true` once the prompt line is written, `false` after `Session N is not running.`; after `true`, `prompt` calls `resumeGoal` when `resumable(goal)` |
| `src/hub.ts` | `Session.readRecord` | `followReminder()` after the reads |
| `src/hub.ts` | `Session.state`, `details`, `boardSession`, `describe`, `goalParts`, `waitingGoal`, `reminding` | section 2.3; `details(goal)` takes the goal part; `waitingGoal` is the Q26 A piece |
| `src/hub.ts` | `Session.resendGoal`, `report`, `goalCommand`, `setGoal`, `editGoal`, `dropGoal`, `confirmGoal`, `afterAnswer`, `resumeGoal`, `followReminder`, `sendReminder`, `dropReminder`, `saveGoal`, `goalLine` | section 2; `saveGoal` sets the goal, writes it by `saveData` only when `storedData` changes, then calls `describe()`; `goalLine` is the Q23 A piece, `dropGoal` the Q25 B piece |
| `src/hub.ts` | `resumable`, `ended`, `goalStatus`, `reportLine`, `reminderPrompt` | module functions of section 2 and 4.5 |
| `src/messages.ts`, `src/hub.ts`, `src/hook.ts`, `src/agents.ts` | `small` | one exported function in `messages.ts` in place of the three of master, imported by the three modules |
| `src/hub.ts` | `Hub.createSessionGroup` | `commands: sessionCommands` |
| `src/service.ts` | `SessionLike.resendGoal`, `Service.applyTitle` | `newContext === true` → `agent.resendGoal()` |
| `test/unit/fixtures.ts` | `FakeChat` | `apiChatItemReaction`, recorded in `reactions`; the refusal of 4.4 is thrown while `reactionsOff` is set |
| `spec/api.md` | 4.1, 4.3, 4.5, 4.6, new anchor `goals` | the tool, the command rows, the posts of 4.5, the channel paragraph, the socket fields |
| `spec/architecture.md` | 8.2 rows, 8.3 | anchors `hub-goal`, `hub-session-goal`, `hub-session-reminder`, `control-parsegoal`, `tools-goaltool`, `messages-small`; the rows of the changed declarations; the stored goal and the reminder in 8.3 |
| `spec/flows.md` | `## 44. A goal in the session group` | the flows of section 3 |
| `spec/README.md` | executive summary | the session has `reply` and `goal` |
| `REFERENCE.md` | new `### Goals` after `### Prompts and answers`; `### The Main group`; `### Sessions and their groups`; `### Model, effort and usage` | the command, the posts, the reminders, the pause, the board lines, the short description, the menu entry; the multi-line `/goal` is a command |
| `TESTING.md` | `### Automated tests`, `### Checks in a real session` | the unit tests of section 7; the last check of section 7 |

Each new declaration gets its `// spec: spec/FILE.md#ANCHOR` line, which `test/unit/spec.test.ts` checks (spec/README.md, "Code references").

## 7. Tests

`npm test` in the package runs the unit tests; CI runs them and `npm run test:e2e` for `packages/simplex-chat-mcp/**` (scripts/ci/README.md, scope `mcp`). `FakeChat` of `test/unit/fixtures.ts` gains `apiChatItemReaction`: each call is recorded in `reactions`, and the refusal of 4.4 is thrown while `reactionsOff` is set. Time is moved by a mock of `Date.now`, as the reminder compares `until` with the clock at each read of the record.

| Rule | File | `it` | Checks |
|---|---|---|---|
| R1 | `sessions.test.ts`, `describe("goals")` | sets a goal at /goal TEXT of an admin or owner, on one line or more, passes the message to Claude, confirms it with ✅ and keeps it in the group's custom data; refuses a member's /goal with the one refusal and ignores User's | custom data `goal` active with text, item, from; the refusal quoting the member's message; nothing for `User` |
| R2, R3, R6 | `sessions.test.ts` | posts the line of the goal tool's report after the answer of its turn, in place of the reminder, quoting the goal's message, also for a blocked goal | `session.call("goal", ...)` returns `{}`; the answer's last part priority 1, then `!- goal blocked: tests need the API keyǃ!` priority 1 quoting the goal; no `↻`; `goal completed` without a reason |
| R4, R15 | `sessions.test.ts` | posts ↻ goal reminder small and silent, quoting the goal's message, at the first read of Claude Code's state without busy after an answer, passes the reminder as a prompt from Claude in reply to the goal's message, shows working until Claude Code is busy, and writes the goal without its reminder into the group's custom data once for the answer | the line, priority -1, `quotedItemId`; the attach line `{text: "> /goal …\nContinue…", from, item, replyTo: {item, from}}`; `🟢 working`, then `🔴 idle` after `busy`; one write of custom data after the goal's, the goal without `reminder` |
| R15 | `sessions.test.ts` | shows Claude Code's own state from the first read after the reminder's send, also when Claude Code is not busy then | `🟢 working` after the send, `🔴 idle` at the next read of `idle` |
| R3 | `sessions.test.ts` | applies the goal tool's report and counts the turn also when the post of the answer fails | a rejected send of the answer: `completed`, 1 turn, `goal completed` posted |
| R5 | `sessions.test.ts` | resumes a blocked or paused goal with ▶️ Goal resumed at a person's message, reply, reaction, edit or typed terminal prompt, and not at Claude Code's own prompt or a command | one case per prompt kind; the line small, priority -1; state `active` |
| R7 | `sessions.test.ts` | pauses the goal at the third answer in a row to reminders without a tool use, with the pause line; a turn with a tool use sets the count to 0, an answer without its tool uses leaves it, and a message resumes the goal | counts 0, 1, 0, 0, 1, 2, then paused; pause line small, priority 1 |
| R8 | `sessions.test.ts` | sends no reminder after an answer while a subagent or a workflow works, and one after the next answer once they ended | `agent.start` and `workflow` without end: no `↻`; after both `task`s: `↻` |
| R7, R8 | `sessions.test.ts` | holds the reminder while Claude Code works in the background, sends check-ins after 30 minutes, 1 hour, then every 2 hours, counts the answers to them, and sends the reminder after the answer of the job's end | record `{"status": "shell"}`; check-in text; waits 30, 60, 120, 120 min; counts 1, 0, 0 |
| R3, R8 | `sessions.test.ts` | drops a held reminder when another turn starts, when Claude Code is busy at the time of the check-in, and when Claude reports, and sends no check-in | a mocked clock; `held` after each answer, no reminder after each drop and 30 minutes |
| R9 | `sessions.test.ts` | adds The goal: and the goal's text to the first reminder after a summary of the context and after a new context, and keeps the goal across a restart of the service without a reminder or a post | `turn({compacted: true})`, `resendGoal()`; a second hub from the same custom data: the goal kept without its reminder, and the hub posts and sends nothing |
| R9 | `sessions.test.ts` | drops a due or held reminder when Claude Code detaches or attaches, so that no turn starts in a new Claude Code process | no `↻` after a re-attach with a due and with a held reminder |
| R10 | `commands.test.ts`, `describe("parseGoal")` | reads /goal alone, the clear words in any case, a goal on one line or more, and a goal over 4000 characters, and no other text | `show`, `clear`, `set`, `tooLong`; `/goals` and `x /goal` are none |
| R10 | `commands.test.ts`, `describe("command menu")` | has /goal, labelled Set a goal for Claude, with empty params, after these entries in the group of a plugin session only | `chat.profiles` commands |
| R10 | `sessions.test.ts` | replies to /goal alone with the goal's state, quoting the goal's message, and with No goal set, quoting /goal, without a goal | `goal active · 2 h 4 min · 9 turns` with a mocked clock; small, no priority |
| R10 | `sessions.test.ts` | clears the goal at /goal clear and at stop, off, reset, none and cancel with ✅, also while Claude Code is not running, and replies No goal set without a goal | `chat.reactions`; no goal |
| R10, R12 | `sessions.test.ts` | confirms /goal TEXT and /goal clear with the small replies ✅ Goal set and ✅ Goal cleared while the group's reactions are off | the refusal flag; replies quoting the commands |
| R10, R14 | `sessions.test.ts` | refuses /goal TEXT over 4000 characters, every /goal while Claude Code's own goal is set, and /goal TEXT while Claude Code is not running, and keeps the goal | the five replies, the last priority 1 |
| R10, R12, Q25 | `sessions.test.ts` | replaces the goal at a new /goal TEXT in every state and at an edit of the goal's message into another /goal TEXT, which Claude gets as an edit; an edit to the same text, an edit of another message into /goal TEXT and an edit by an author who is no longer an admin or owner, refused, change nothing, and an edit into another text or into /goal clear, or the deletion of the goal's message, clears the goal | states; `edited: true`; `✅ Goal set` quoting the edit; the refusal quoting the edit of a member; `✅ Goal cleared` quoting the edit, also into `/goal clear` without a prompt, and without a quote after the deletion |
| R11 | `sessions.test.ts` | ends the goal at completed and at failed: no reminder after later answers, and the goal tool refused with No goal is set. | no `↻`; `isError` |
| R12 | each test above | every line of the goal is `!- …!` | text |
| R13 | `sessions.test.ts` | sends no reminder after a failed turn, after a failed post of its line, and after a turn without an answer, and then shows Claude Code's own state | `turn({failure})`, `turn({prompt})` alone, a rejected send: no `↻`; `🔴 idle` |
| R3, R11 | `sessions.test.ts` | keeps the reminder of an answer while Claude Code waits for a person in its terminal, and sends none once Claude reported in the turn under way | record `waiting`: no `↻`; a `goal` call, then `idle`: no `↻`; the next answer: `goal completed` only |
| R7, R13 | `sessions.test.ts` | sends no reminder for an answer after which another turn started, also when that turn ends with Esc, and counts the answers to the reminders after it towards the pause | a task notification's turn with a later hook start: no `↻`; three reminders, each answered after a read: counts 1, 2, then paused |
| R13 | `sessions.test.ts` | sends no reminder for an answer after which the hub passed a person's message to Claude, also when its turn ends with Esc before the request of its prompt hook | a mocked clock; the message delivered after the answer's hook start, no `/turn` of its prompt: no `↻` |
| R13 | `sessions.test.ts` | sends no reminder for an answer after which Claude Code took a prompt typed in its terminal during the answered turn, also when that turn ends with Esc, before or after the answer's request | the prompt with `midTurn` and `takenAt` before and after the answer, then `idle`: no `↻` |
| R13 | `sessions.test.ts` | sends no reminder of an earlier answer while a later answer is posted, and one reminder after the later answer | the later answer's send held until after a read: one `↻` |
| R14 | `sessions.test.ts` | sends no reminder while Claude Code's own goal is set, showing Claude Code's own state, and the reminder of the last answer once that goal is met | transcript `goal_status` entries; `🔴 idle` meanwhile; the reminder at the read of `met`, with no later answer |
| D24 | `sessions.test.ts` | applies no report made in a turn that started before the goal was replaced | no report line; the next turn's report ends the new goal |
| R15 | `sessions.test.ts` | shows the goal on the board and in the short description: 🟠 while blocked or paused and attached, the goal in the details otherwise, and Claude Code's goal while it is set | `boardSession().text` per row of 2.3; `chat.profiles` shortDescr |
| hooks | `hook.test.ts` | pass the distinct tool uses of a Stop hook's turn, from the tool results with its prompt ID after its first prompt entry, also for a blank answer, without those of earlier and later turns and subagents | `toolUses` 3 for three tool results, one of them repeated, with a subagent's result and a later turn's result after the answer |
| hooks | `hook.test.ts` | count the tool uses and the output tokens of a Stop hook's turn also after a prompt added to it with its own prompt ID | `toolUses` 2 and `30 output tokens` with a channel entry `p9` between the two tool uses of `p1` |
| hooks | `hook.test.ts` | find a prompt that reaches a running turn by its queued command or its own later entry after the entry of the turn's prompt ID, mark it mid-turn, and send the time of its own later entry | `takenAt` of the later entry only |
| hooks | `hook.test.ts` | the PostCompact test of master: compacted is sent before the search, also without a boundary, and nothing for a subagent's | requests, and `compacted` posted before the boundary is written |
| hooks | `hook.test.ts` | starts the session with newContext after /clear and /resume only | `/title` bodies |
| session | `session.test.ts` | lists goal after reply with the description of the plan, forwards its call to /call, and tells Claude in the channel instructions how goals work | `tools/list`; `/call`; `instructions` |
| service | `service.test.ts` | has the session resend its goal at a title with newContext, and not at one without it | the fake session's `resendGoal` calls |
| core | `test/e2e/service.test.ts` | an owner's /goal gets Claude's ✅ reaction and reaches the attached session, the answer of its turn is followed by ↻ goal reminder quoting the /goal message and by the reminder to the session in reply to it, and /goal clear while reactions are off gets ✅ Goal cleared | real cores: alice's `chatItemReaction` event, quotes, stream lines |

Q24 B has no unit test in this pull request, as its code is the second pull request; until then a monitor of an MCP server or of a WebSocket leaves Claude Code's state `idle`, and the reminder is sent as after any answer, which the R4 test covers.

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

The owner chose the specified answers to Q23, Q25 and Q26 (D29, D31, D32), so the lines that name them stand. After the merge and the box's sync, the running service of the same version stays, because `ServiceClient.ensureService` replaces only an older one (`compareVersions(...) < 0`). It is stopped, as TESTING.md states after a change in `src/`, and each Claude Code session is started again, so that its session process has the tool `goal` and the paragraph of D28.

Pull request 2, Q24 B (D30), `mcp: WebSocket monitors shown as background work, goal reminders held`, from a branch `ep/plugin-goal-monitors` stacked on `ep/plugin-goal`:

| Commit | Content | Tests |
|---|---|---|
| 1 | the code below, with its `spec/` rows and anchors, `REFERENCE.md`, this section, and the lines of this part that the answers to Q23 to Q27 changed | the unit tests below, `spec.test.ts` |
| 2 | the review's fixes: the start time of each monitor, the state derived at each use, the monitors dropped only for another process, a turn without a Stop hook in the docs, `TESTING.md` | the unit tests below |
| 3 | the second review's fixes: the list of the latest Stop hook kept, so a start that arrives after that list without it is not counted; the 🟢 and 🔴 rows of the list of sessions without a monitor; tests of a check-in, of a process with the PID of an ended one and of a result without a task ID | the unit tests below |
| 4 | the checks in Claude Code, recorded at the end of this section | |

Claude Code 2.1.311, as read from its code:
- its record says `shell` in place of `idle` while a background shell task runs, a monitor of a command included, and `idle` while only a monitor of a WebSocket runs;
- it reports a monitor's end, at the socket's close, at its timeout or at `TaskStop`, only with a task notification without a status;
- the Stop hook's `background_tasks` lists the session's tasks that run or wait, a monitor of a WebSocket with the type `monitor`, the watch of an artifact included, and a monitor of a command with the type `shell`;
- it creates monitors of commands and of WebSockets only, so a monitor of an MCP server, `monitor_mcp`, is not followed.

Types:

```ts
// protocol.ts
export type MonitorEvent = {start: string} | {running: string[]}

export interface TurnRequest {
  // pull request 1
  monitor?: MonitorEvent
}

// hook.ts
interface TurnInput {
  // pull request 1
  background_tasks?: unknown
}
function monitorStart(input: TurnInput): MonitorEvent | undefined
function runningMonitors(tasks: unknown): MonitorEvent | undefined

// hub.ts
class Session {
  private readonly monitors: Map<string, number>
  private listed: {at: number; running: string[]}
  private get status(): string | undefined
  private onMonitor(monitor: MonitorEvent, at: number): void
  dropMonitors(): void
}

// service.ts
interface SessionLike {
  dropMonitors(): void
}
```

| Type, field | Values |
|---|---|
| `monitor.start` | PostToolUse of `Monitor` without `agent_id`, with `tool_input.ws` and a string `tool_response.taskId`: that task ID |
| `monitor.running` | Stop without `agent_id`, with a `background_tasks` array: the string `id` of each entry whose `type` is `monitor`, an empty list included |
| `Session.monitors` | the started monitors, by task ID, with the `at` of the start's `/turn`, in memory; after each `monitor`, those that `Session.listed` does not list and that started no later than its `at` are dropped; cleared when another Claude Code process registers the session |
| `Session.listed` | `monitor.running` of the Stop hook that started last, with its `at`; `{at: -Infinity, running: []}` before the first and after another Claude Code process registers the session |
| `Session.status` | `claudeStatus`, the status last read, with `idle` as `shell` while a monitor is kept, derived at each use |

Pseudocode:

```
hook, lead's PostToolUse of Monitor:   step "TEXT (in background)", as for run_in_background
                                       monitor = monitorStart(input)
hook, lead's Stop:                     monitor = runningMonitors(background_tasks)
Session.turn, before any await:        monitor, at → onMonitor
onMonitor({start}, at):                monitors + (start, at)
onMonitor({running}, at):              listed = (at, running) when at is later than listed's at
onMonitor, after either:               monitors − each ID started at or before listed's at and not in its running
Service.onSession, another process:    dropMonitors: monitors and listed cleared
readStatus:                            claudeStatus = status
status:                                claudeStatus idle and monitors not empty ? shell : claudeStatus
Session.state, followReminder:         read status: shell shows ⚙️ working in the background, and holds the reminder
                                       with the check-ins of D22 and D27
```

A task ID in `Session.monitors`:

```mermaid
stateDiagram-v2
  [*] --> kept: lead's PostToolUse of Monitor with ws, monitor.start
  kept --> kept: lead's Stop, the ID in monitor.running or started after the Stop's hook
  kept --> [*]: the list of the lead's latest Stop, also one received before the start, without the ID, and the ID started no later than that Stop's hook
  kept --> [*]: another Claude Code process registers the session
```

```mermaid
sequenceDiagram
  participant C as Claude Code
  participant H as hook turn
  participant S as service, Session
  participant R as record of Claude Code
  participant K as core of Claude
  C->>H: PostToolUse of Monitor, tool_input.ws, tool_response.taskId
  H->>S: POST /turn, step in background, monitor start
  C->>H: Stop, background_tasks
  H->>S: POST /turn, answer, monitor running
  S->>S: onMonitor: the IDs not listed dropped
  S->>R: readStatus, every 2 s
  R-->>S: idle
  S->>S: idle read as shell: reminder held, check-ins
  S->>K: the board: ⚙️ N · NAME: working in the background
  Note over C: the socket's close, the timeout or TaskStop: a task notification starts a turn
  C->>H: Stop of that turn, the monitor not in background_tasks
  H->>S: POST /turn, answer, monitor running
  S->>S: the monitor dropped: idle, the reminder after that answer
```

Claude Code skips the Stop hook of a turn ended with Esc, and StopFailure, at an API error, has no `background_tasks`, so a monitor that ended in such a turn is dropped at the next Stop. The monitors are lost at a restart of the service. The check-in's text of D28 is unchanged.

| Rule | File | `it` | Checks |
|---|---|---|---|
| D30 | `hook.test.ts` | send the end of the Monitor tool as a step in background, with the task ID of a monitor of a WebSocket that the lead started, and without it for a monitor of a command, a result without a task ID or a subagent's monitor | `(in background)`; `monitor: {start: "s1"}` for `ws` with a task ID only |
| D30 | `hook.test.ts` | send the IDs of the monitors among the background tasks at the end of the lead's turn, also none, and nothing without the list or for a teammate | `{running: ["s1", "s3"]}`, `{running: []}`, none, none |
| D30, D22 | `sessions.test.ts` | holds the reminder while a monitor of a WebSocket that Claude started runs and Claude Code is idle, showing working in the background, and sends it after the answer of a turn whose end lists the monitor no more, counting no monitor that Claude did not start | `⚙️ 1 · auth: working in the background`; reminder `held`; the reminder after a Stop without the monitor |
| D30 | `sessions.test.ts` | keeps a monitor whose start came after the start of the Stop hook of an earlier turn, when that hook's list arrives later | `⚙️ 1 · auth: working in the background` |
| D30 | `sessions.test.ts` | counts no monitor whose start arrives after the list of a later Stop hook without it | `🔴 1 · auth: idle` |
| D30, D22 | `sessions.test.ts` | sends a check-in after 30 minutes while only a monitor of a WebSocket that Claude started holds the reminder | the check-in's text |
| D30, D22 | `sessions.test.ts` | sends the reminder after the answer of a turn whose Stop hook lists the monitor no more, also from a read of Claude Code's record made before that answer | reminder `sending` |
| D30 | `sessions.test.ts` | keeps the monitors when the Claude Code process attaches again, and clears them at dropMonitors, which the service calls for another process | `⚙️`, then `🔴 1 · auth: idle` |
| D30 | `service.test.ts` | drops the monitors of a session when another process registers it, also one with the PID of an ended process and another start time, and keeps them when its process registers again | `dropMonitors` at the first registration and at another process only, by PID or by start time |

The checks in Claude Code of D30, made before the pull request is marked ready, as recorded with Claude Code 2.1.311 on 2026-12-07.

Method: a session `claude -p --input-format stream-json --output-format stream-json`, with Agent SDK hook callbacks for PostToolUse of `Monitor` and `TaskStop`, UserPromptSubmit and Stop, and a WebSocket server on `127.0.0.1`. Claude Code passes the hook input to a callback as the object whose JSON a command hook reads from stdin. On the machine of the checks, Claude Code runs no hooks of user or project settings, because its managed settings set `strictPluginOnlyCustomization` to `["hooks"]`. The record was read in an interactive session.

1. The PostToolUse of `Monitor` with `ws`, without `agent_id`:

   ```json
   "tool_input": {"description": "close", "timeout_ms": 600000, "ws": {"url": "ws://127.0.0.1:18765/close"}},
   "tool_response": {"taskId": "s7jud1dzx", "timeoutMs": 600000, "persistent": false}
   ```

2. The Stop input, without `agent_id`, at the monitor's start and at its end:

   | End | `background_tasks` at the Stop of the start's turn | `background_tasks` at the Stop of the end's turn |
   |---|---|---|
   | the socket's close | `[{"id": "s7jud1dzx", "type": "monitor", "status": "running", "description": "close"}]`, also at the Stop of the turn of a frame's notification | `[]`, in the turn of the notification `[WebSocket closed: 1000]` |
   | the timeout of 30 s | the entry of `sf9v1d1cq`, type `monitor` | `[]`, in the turn of the notification `[Monitor expired after 30s …]` |
   | `TaskStop` | the entry of `s2w76nuif`, type `monitor` | `[]`, in the turn of `TaskStop`, into which the notification `[Monitor stopped]` is queued as a prompt |

   The record's status in the interactive session is `idle` while only the monitor runs, `busy` in the turn of the notification of the socket's close, and `idle` after it. In a `-p` session, the status is `busy` while the monitor runs, as it is written from the state of the SDK session.

Both match the code: `monitorStart` returns `{start: taskId}` for a string `tool_response.taskId` when `tool_input.ws` is present, `runningMonitors` returns the string `id` of each entry of type `monitor`, the ID is removed by `Session.onMonitor` at the list `[]` of a later Stop, and `Session.status` returns `shell` for `idle` while a monitor is kept.
