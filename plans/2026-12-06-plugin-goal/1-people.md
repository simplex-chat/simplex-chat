# Goals in session groups

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Status: every rule follows from the decisions in part 2.

With a goal, Claude works towards a stated end, turn after turn, without a prompt for each step. After each answer the plugin reminds Claude to continue, until Claude reports with the plugin's `goal` tool that the goal is completed, blocked or failed; the plugin then posts the result in small print and sends no further reminders.

## 1. Problem

The owner keeps product programs as files of steps and wants Claude to work through a program by itself. In a session group, `/goal` is refused or passed to Claude as plain text, Claude stops after each answer, and the plugin shows only the state of Claude Code's own goal, which is set in the terminal and judged by a separate model that keeps prompting Claude when only the owner can unblock it.

![Today](images/1-01-today.svg)

| Event | Today | Code |
|---|---|---|
| `/goal TEXT` in one line, from an admin or owner | the reply `Unknown command.`; nothing is passed to Claude | [hub.ts:519](../../packages/simplex-chat-mcp/src/hub.ts#L519), [control.ts:261-271](../../packages/simplex-chat-mcp/src/control.ts#L261-L271), [control.ts:293-296](../../packages/simplex-chat-mcp/src/control.ts#L293-L296), [control.ts:1040-1058](../../packages/simplex-chat-mcp/src/control.ts#L1040-L1058) |
| the same from a moderator, member or author | the reply `Only admins and owners of this group can send / commands.`; nothing is passed to Claude | [hub.ts:518](../../packages/simplex-chat-mcp/src/hub.ts#L518), [hub.ts:1253-1255](../../packages/simplex-chat-mcp/src/hub.ts#L1253-L1255) |
| the same from `User` | ignored | [control.ts:266](../../packages/simplex-chat-mcp/src/control.ts#L266) |
| `/goal` with more lines | a prompt to Claude, as any message; Claude Code runs no command from a prompt | [control.ts:814-819](../../packages/simplex-chat-mcp/src/control.ts#L814-L819), [hub.ts:522](../../packages/simplex-chat-mcp/src/hub.ts#L522), [REFERENCE.md:665](../../packages/simplex-chat-mcp/REFERENCE.md#L665) |
| an edit into `/goal TEXT` | ignored | [hub.ts:509](../../packages/simplex-chat-mcp/src/hub.ts#L509) |
| Claude Code's own `/goal`, set in the terminal | `goal set`, `goal met` or `goal failed` in the group's short description and in the session's message on the board, from the transcript's `goal_status` entries, read every 2 s while Claude Code is attached | [claude-code.ts:82](../../packages/simplex-chat-mcp/src/claude-code.ts#L82), [claude-code.ts:156-159](../../packages/simplex-chat-mcp/src/claude-code.ts#L156-L159), [hub.ts:312-321](../../packages/simplex-chat-mcp/src/hub.ts#L312-L321), [hub.ts:335](../../packages/simplex-chat-mcp/src/hub.ts#L335), [hub.ts:349-353](../../packages/simplex-chat-mcp/src/hub.ts#L349-L353) |
| a reply to a command of the group | a normal message, neither silent nor important, with a quote of the command | [control.ts:269](../../packages/simplex-chat-mcp/src/control.ts#L269), [api.ts:481-483](../../packages/simplex-chat-nodejs/src/api.ts#L481-L483), [Controller.hs:2009](../../src/Simplex/Chat/Controller.hs#L2009) |
| a reaction | Claude sets none; a member's reaction is passed to Claude as a reply to the reacted message; while the group's preference "Message reactions" is off, the core refuses a reaction | [hub.ts:553-560](../../packages/simplex-chat-mcp/src/hub.ts#L553-L560), [REFERENCE.md:661](../../packages/simplex-chat-mcp/REFERENCE.md#L661), [Commands.hs:1048-1049](../../src/Simplex/Chat/Library/Commands.hs#L1048-L1049) |
| the plugin's tools in a session | `reply` is a tool of the session alone, beside the tools of every agent; no line of a step is posted for a tool use of the plugin | [session.ts:97](../../packages/simplex-chat-mcp/src/session.ts#L97), [tools.ts:715-746](../../packages/simplex-chat-mcp/src/tools.ts#L715-L746), [hook.ts:623](../../packages/simplex-chat-mcp/src/hook.ts#L623) |
| the end of a turn | at the Stop hook of the main conversation, with its `last_assistant_message`, the answer is posted: its last message with the end line important, its earlier parts silent; after a blank answer, the turn's opening message is filled with the end line, important | [hook.ts:235-236](../../packages/simplex-chat-mcp/src/hook.ts#L235-L236), [hub.ts:692](../../packages/simplex-chat-mcp/src/hub.ts#L692), [hub.ts:879-896](../../packages/simplex-chat-mcp/src/hub.ts#L879-L896), [hub.ts:1101-1110](../../packages/simplex-chat-mcp/src/hub.ts#L1101-L1110) |
| the end line of an answer | `Done in TIME · N output tokens · N tokens in context`, the plan's usage with the status line setting, then the machine's free memory and disk, in small print | [hook.ts:428](../../packages/simplex-chat-mcp/src/hook.ts#L428), [hub.ts:1619-1623](../../packages/simplex-chat-mcp/src/hub.ts#L1619-L1623), [status-line.ts:59-76](../../packages/simplex-chat-mcp/src/status-line.ts#L59-L76) |
| the Stop hook | runs in the background, and its output is `{}`: it can't keep Claude working | [hooks.json:12](../../packages/simplex-chat-mcp/hooks/hooks.json#L12), [hook.ts:250](../../packages/simplex-chat-mcp/src/hook.ts#L250) |
| the StopFailure hook | runs in the background and sends the failure without an answer; Claude posts `⛔ Claude Code stopped: TEXT` with what to do, important | [hooks.json:7](../../packages/simplex-chat-mcp/hooks/hooks.json#L7), [hook.ts:331-332](../../packages/simplex-chat-mcp/src/hook.ts#L331-L332), [hub.ts:701-719](../../packages/simplex-chat-mcp/src/hub.ts#L701-L719) |
| the PostCompact hook | runs in the background; for the main conversation only, it sends `⚙️ Context summarised …` once the summary is in the transcript, read up to 120 times 1 s apart; Claude posts it silent | [hooks.json:16](../../packages/simplex-chat-mcp/hooks/hooks.json#L16), [hook.ts:352-355](../../packages/simplex-chat-mcp/src/hook.ts#L352-L355), [hook.ts:454-461](../../packages/simplex-chat-mcp/src/hook.ts#L454-L461), [hub.ts:684](../../packages/simplex-chat-mcp/src/hub.ts#L684) |
| the SubagentStart and SubagentStop hooks | run in the background and send a subagent's start and end; a teammate's start is not sent. The service keeps one message per subagent and workflow, edited until its end | [hooks.json:14-15](../../packages/simplex-chat-mcp/hooks/hooks.json#L14-L15), [hook.ts:348-351](../../packages/simplex-chat-mcp/src/hook.ts#L348-L351), [hook.ts:632-645](../../packages/simplex-chat-mcp/src/hook.ts#L632-L645), [hub.ts:389-401](../../packages/simplex-chat-mcp/src/hub.ts#L389-L401), [agents.ts:81-83](../../packages/simplex-chat-mcp/src/agents.ts#L81-L83) |
| a prompt from the group | delivered to Claude through the channel, with its sender, its item and, for a reply, the first line of the quoted message, up to 200 characters | [hub.ts:822-840](../../packages/simplex-chat-mcp/src/hub.ts#L822-L840), [messages.ts:234-244](../../packages/simplex-chat-mcp/src/messages.ts#L234-L244), [session.ts:263-267](../../packages/simplex-chat-mcp/src/session.ts#L263-L267) |
| the first message of a turn started by a prompt from the group | a reply to the prompt when other messages came after it | [hub.ts:969-980](../../packages/simplex-chat-mcp/src/hub.ts#L969-L980), [REFERENCE.md:668](../../packages/simplex-chat-mcp/REFERENCE.md#L668) |
| a turn ended with Esc | Claude Code runs no Stop hook, so no answer is posted; within 2 s the session is shown as `🔴 idle` on the board | [TESTING.md:249](../../packages/simplex-chat-mcp/TESTING.md#L249), [REFERENCE.md:671](../../packages/simplex-chat-mcp/REFERENCE.md#L671) |

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An admin or owner of a session group, starting work on a program | Sets a goal with `/goal` and its text; Claude confirms the goal and starts working on it |
| U2 | The owner, while Claude works on a goal | Claude keeps working turn after turn, without a prompt for each step |
| U3 | The owner, when Claude needs answers | Sees Claude's questions as they come; reminders are held until the owner replies, and sent again after the reply |
| U4 | The owner, when the goal is completed or can't be completed | Gets an alert with Claude's answer and its result, and no further reminders |
| U5 | The owner, when Claude answers without doing anything | Reminders are paused after three such answers, with a line about the pause, and resumed by a message |
| U6 | The owner, while subagents, workflows, background commands or monitors work for Claude | Claude is not reminded until subagents and workflows end; while a background command or monitor runs, Claude checks on it at long intervals, without a loop of reminders |
| U7 | The owner, after Claude's context was summarised or cleared with `/clear`, or after a restart | Claude still works towards the whole goal |
| U8 | A member of "Claude Control" | Sees which sessions have a goal, and which goals wait for a person |
| U9 | An admin or owner of the session group | Checks the goal and its state with `/goal`, clears it with `/goal clear`, and replaces it with a new `/goal` or an edit of the goal's message |
| U10 | The owner, with Claude Code's own goal set in the terminal | Claude is not prompted by two goals at once, and `/goal` in the group says what to do |

## 3. Product surface

| Post | Poster | Mark | Stories |
|---|---|---|---|
| `/goal TEXT`, with TEXT on one line or more (D13); an edit of the goal's message into another `/goal TEXT` (D24) | an admin or owner (D14) | as any message | U1, U9 |
| a ✅ reaction on `/goal TEXT` and on `/goal clear` (D23) | Claude | a reaction | U1, U9 |
| `✅ Goal set` or `✅ Goal cleared`, a reply to the command, where the group's reactions are off (D23) | Claude | small print (D16), normal, as the replies to the group's commands | U1, U9 |
| `✅ Goal set`, a reply to an accepted edit of the goal's message into another `/goal TEXT` (D33); `✅ Goal cleared`, a reply to an edit of the goal's message into a text that is not `/goal TEXT`, or without a quote after its deletion (D31) | Claude | small print (D31, D33), normal, as the replies to the group's commands | U9 |
| for `/goal` alone, `goal active · 2 h 4 min · 9 turns`, with `blocked`, `paused`, `completed` or `failed` in place of `active`, a reply to the goal's message (D23); without a goal, `No goal set`, a reply to `/goal`, as in Claude Code (D13), or to `/goal clear` (D34) | Claude | small print (D16), normal | U9 |
| the refusals: of `/goal TEXT`, `Session N is not running.` and `A goal is limited to 4000 characters (got N).`; of `/goal` in any form, `Claude Code's own goal is set; clear it in its terminal with /goal clear.`; each a reply to the command (D15, D24, D34) | Claude | as today: `Session N is not running.` important ([hub.ts:831](../../packages/simplex-chat-mcp/src/hub.ts#L831)), the others normal | U1, U10 |
| the turn's opening message, steps and texts | Claude | silent, as today | U2 |
| the answer | Claude | important, as today (D7) | U3, U4 |
| `↻ goal reminder`, a reply to the goal's message, after an answer; while a background job runs, later, as a check-in (D4, D10, D22, D27) | Claude | small print, silent (D10) | U2, U6 |
| `goal completed`, `goal blocked` or `goal failed`, with `: ` and Claude's reason when Claude gave one, after the answer of the turn in which Claude called the `goal` tool, in place of the reminder (D12); a reply to the goal's message (D29) | Claude | small print, important (D16) | U3, U4 |
| `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.`, in place of the reminder (D8, D16); a reply to the goal's message (D29) | Claude | small print, important (D16) | U5 |
| `▶️ Goal resumed`, when a blocked or paused goal is resumed by a person's prompt (D16); a reply to the goal's message (D29) | Claude | small print, silent, as the other lines of a turn | U3, U5 |
| the session's message on the board | Claude, in "Claude Control" | with the goal's state (D18, D25) | U8 |

A goal: Claude confirms it with ✅, starts at once, and is reminded after each answer:

![A goal](images/1-02-loop.svg)

Blocked until the owner replies: Claude's answer, then the plugin's line with Claude's reason:

![Blocked](images/1-03-blocked.svg)

A background command: the reminder is held, and sent as a check-in:

![Background command](images/1-09-background.svg)

The pause:

![Paused](images/1-05-paused.svg)

The end of a goal, completed and failed:

![Completed and failed](images/1-04-completed-failed.svg)

The goal's state, and clearing it, in another session:

![/goal alone and /goal clear](images/1-08-status-clear.svg)

"Claude Control" at 10:15, when the goal of session 1 is blocked:

![Board](images/1-06-board.svg)

The session group's info, with its short description, as the iOS app shows it ([GroupChatInfoView.swift:339-345](../../apps/ios/Shared/Views/Chat/Group/GroupChatInfoView.swift#L339-L345)):

![Short description](images/1-07-short-description.svg)

## 4. Flows

A goal and its reminders:
```mermaid
sequenceDiagram
  participant A as alice, owner
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  A->>G: /goal TEXT
  G->>S: the message
  S->>G: a ✅ reaction on /goal, or "✅ Goal set", small, where reactions are off (D23)
  S->>C: the /goal message, a prompt from alice (D24)
  C-->>S: hooks: the turn's steps
  S->>G: the opening message and the steps, silent
  C-->>S: Stop hook: the answer and the turn's tool uses
  S->>G: the answer, important
  Note over S: active, no report, no subagent, workflow or background job at work (D9, D12, D22)
  S->>G: "↻ goal reminder", small, silent, a reply to the goal's message
  S->>C: the reminder, a prompt from Claude in reply to the goal's message (D28)
  C-->>S: hooks: the next turn
```

Blocked, resumed and paused:
```mermaid
sequenceDiagram
  participant A as alice, owner
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  C->>S: the goal tool: blocked, REASON (D12)
  C-->>S: Stop hook: the answer
  S->>G: the answer, important
  S->>G: "goal blocked: REASON", small, important, in place of the reminder (D16, D29)
  Note over S: blocked, no reminder
  A->>G: a reply with the answers
  G->>S: the message
  S->>G: "▶️ Goal resumed", small, silent (D16, D29)
  S->>C: the prompt, as today
  Note over S: active
  C-->>S: Stop hook: an answer, no report
  S->>G: the answer, important, then "↻ goal reminder"
  S->>C: the reminder
  C-->>S: Stop hook: the third answer in a row to a reminder without a tool use (D26)
  S->>G: the answer, important
  S->>G: the pause line, small, important, in place of the reminder (D16, D29)
  Note over S: paused until a person's prompt
```

The end of a goal:
```mermaid
sequenceDiagram
  participant A as alice, owner
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  participant M as Claude Control
  C->>S: the goal tool: completed, SUMMARY (D12)
  C-->>S: Stop hook: the answer
  S->>G: the answer, important
  S->>G: "goal completed: SUMMARY", small, important (D16, D29)
  Note over S: completed, the goal is ended, no reminder
  S->>M: "goal completed" in the session's message
  A->>G: What did you change?
  G->>S: the message
  S->>C: the prompt, as today
  C-->>S: Stop hook: the answer
  S->>G: the answer, important, and no reminder
```

The command:
```mermaid
sequenceDiagram
  participant A as alice, owner
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  A->>G: an edit of the goal's message into /goal NEW TEXT
  G->>S: the edit
  Note over S: the goal is NEW TEXT, active (D24)
  S->>C: the edited message, a prompt marked edited, as today
  S->>G: "✅ Goal set", small, a reply to the edited message (D33)
  A->>G: /goal
  G->>S: the message
  S->>G: "goal active · 2 h 4 min · 9 turns", small, a reply to the goal's message (D23)
  A->>G: /goal clear
  G->>S: the message
  S->>G: a ✅ reaction on /goal clear, or "✅ Goal cleared", small, where reactions are off (D23)
  Note over S: no goal, no reminders
  A->>G: /goal
  G->>S: the message
  S->>G: "No goal set", small, a reply to /goal (D13)
```

The goal's message edited into another text, or deleted:
```mermaid
sequenceDiagram
  participant A as alice, owner
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  alt an edit into a text that is not /goal TEXT
    A->>G: the edit of the goal's message
    G->>S: the edit
    Note over S: no goal, no reminders (D31)
    S->>G: "✅ Goal cleared", small, a reply to the edited message
    S->>C: the edited message, a prompt marked edited, as today
  else the deletion
    A->>G: the deletion of the goal's message
    G->>S: the deletion
    Note over S: no goal, no reminders (D31)
    S->>G: "✅ Goal cleared", small, without a quote
  end
```

Subagents and a summary of the context:
```mermaid
sequenceDiagram
  participant C as Claude Code
  participant S as plugin service
  participant G as session group
  C-->>S: SubagentStart
  S->>G: the subagent's message, silent, as today
  C-->>S: Stop hook: the answer
  S->>G: the answer, important
  Note over S: a subagent works, no reminder
  C-->>S: SubagentStop
  C->>C: a turn with Claude Code's notification of the subagent
  C-->>S: Stop hook: the answer
  S->>G: the answer, then "↻ goal reminder"
  S->>C: the reminder
  C-->>S: PostCompact hook: the context was summarised
  S->>G: "⚙️ Context summarised …", silent, as today
  Note over S: the next reminder contains the whole goal
  C-->>S: Stop hook: the answer
  S->>C: the reminder, then "The goal:" and its text (D28)
```

A background command or monitor:
```mermaid
sequenceDiagram
  participant G as session group
  participant S as plugin service
  participant C as Claude Code
  C-->>S: Stop hook: the answer
  S->>G: the answer, important
  Note over S: Claude Code's state is "working in the background": the reminder is held (D22, D30)
  Note over S: 30 minutes later
  S->>G: "↻ goal reminder", small, silent, a reply to the goal's message
  S->>C: the reminder as a check-in (D28)
  C-->>S: Stop hook: the answer, with the command still running
  S->>G: the answer, important
  Note over S: the reminder is held again: 1 hour, then every 2 hours, without a limit (D22, D27)
  C-->>S: hooks: Claude Code's own prompt at the command's end
  S->>G: "✅ Background command … completed", small, as today
  C-->>S: Stop hook: the answer
  S->>G: the answer, important, then "↻ goal reminder"
  S->>C: the reminder
```

## 5. Principles and rules

Only rules that follow from part 2.

| | Rule |
|---|---|
| R1 (U1, U8, U9) | A goal is set with a `/goal` message in the session group, by an admin or owner, and its state is shown in SimpleX (D1, D14, D18). |
| R2 (U2, U4) | Claude reports whether the goal is met; the plugin uses no model to judge it (D2). |
| R3 (U2, U3, U4) | Claude either continues, or reports with the plugin's `goal` tool: `completed`, `blocked` or `failed`, with an optional reason; Claude writes no special line. After the answer of a turn with a report, the plugin posts the line `goal completed`, `goal blocked` or `goal failed`, with `: ` and the reason when Claude gave one, in place of the reminder. While the goal is active, a reminder is sent after each end-of-turn answer of a turn without a report (D3, D6, D12). |
| R4 (U2) | The reminder is Claude's small silent line `↻ goal reminder`, a reply to the goal's `/goal` message; Claude gets it as a prompt in reply to the same message, with the text of D28 (D4, D10, D28). |
| R5 (U3) | After `blocked`, no reminder is sent until a person's next prompt: a message, a reply, a reaction or an edit in the group, or a prompt typed in the terminal; at it, `▶️ Goal resumed` is posted, and reminders are sent again (D5, D12, D16, D19). |
| R6 (U3, U4) | Every answer is posted with an alert, also in the turns of a goal (D7). |
| R7 (U5) | After three answers in a row to reminders and check-ins without a tool use, reminders are paused with the pause line, in small print and with an alert; the count is set to zero by any turn with a tool use; reminders are resumed as in R5 (D5, D8, D16, D26). |
| R8 (U6) | No reminder is sent after an answer while the session's subagents or workflows work (D9); the reminder is not held while teammates of an agent team work, until the plugin follows teammates (D34). While a background job runs, the goal is not stopped, and Claude checks on the job (D21): the reminder after an answer is held, and sent as a check-in, with the text of D28, after 30 minutes of waiting, then after 1 hour, then every 2 hours, without a limit; at the job's end, Claude Code starts a turn with its result, and the reminder is sent after that answer (D22, D27, D28). The reminder is held for a monitor of an MCP server or of a WebSocket too, and the session is shown as `⚙️ N · NAME: working in the background` while one runs, as for a background command; both are built in a second pull request, and until then a reminder is sent after each answer while only such a monitor runs (D30). |
| R9 (U7) | Every reminder is a reply to the goal's message; the first one after a summary of the context also contains the whole goal (D11, D28). The goal is kept across restarts and across `/clear` in the terminal; after a restart, no turn is started, and the first reminder after `/clear`, or after `/resume` of another conversation, also contains the whole goal (D20, D34). |
| R10 (U1, U9) | The goal is set with `/goal TEXT`, with TEXT on one line or more: Claude confirms it with a ✅ reaction, gets the goal at once and starts. Claude replies to `/goal` alone with the goal's state, as a reply to the goal's message, or with `No goal set` without a goal, also to `/goal clear`. At `/goal clear` the goal is cleared, and Claude confirms it with a ✅ reaction. Where the group's reactions are off, the confirmations are the small replies `✅ Goal set` and `✅ Goal cleared`. `/goal` is in the command menu. As in Claude Code, the goal is replaced by a new `/goal TEXT`, TEXT has up to 4,000 characters, and `stop`, `off`, `reset`, `none` and `cancel` work as `clear`; the goal is changed by an edit of the goal's message into another `/goal TEXT`, confirmed by the small reply `✅ Goal set` to the edited message. The goal is cleared, as by `/goal clear`, by an edit of the goal's message into a text that is not `/goal TEXT`, or by the deletion of that message, with the small reply `✅ Goal cleared` to the edited message, or without a quote after the deletion (D13, D23, D24, D31, D33, D34). |
| R11 (U4) | The goal is ended when Claude reports `completed` or `failed`: no reminders until a new `/goal`, and Claude answers later questions without a reminder (D5, D12). |
| R12 (U2, U3, U4, U5) | Every line of the goal is in small print: the confirmations where reactions are off, the reply with the goal's state, the reminder, the line of Claude's report, `▶️ Goal resumed` and the pause line; a reaction or a line is posted at each change of the goal's state (D16, D23). The reminder, the reply with the goal's state, the line of Claude's report, the pause line and `▶️ Goal resumed` are replies to the goal's message, so the goal is shown in each quote (D4, D23, D29). |
| R13 (U2) | No reminder is sent after a turn that ends in an error, as a message is already requested in the stop line (D17), or after a turn ended with Esc, which has no end-of-turn answer (D6). |
| R14 (U10) | While Claude Code's own goal is set, the plugin sends no reminders, and `/goal` in any form is refused with `Claude Code's own goal is set; clear it in its terminal with /goal clear.` (D15, D24, D34). |
| R15 (U8) | In the session's message on the board, while the goal is blocked or paused and Claude Code runs, the first line is `🟠 N · NAME: goal blocked` or `goal paused`, with `, K approvals` while approvals wait, and the line of details has no goal. While Claude Code does not run, such a session is shown as any stopped session, `⚪ N · NAME: stopped`, with `goal blocked` or `goal paused` in the line of details, and its message is deleted from the board 23 hours after its post (D32). Otherwise the line of details has `goal active`, `goal completed` or `goal failed`, or Claude Code's goal, as today, while the group has none or while Claude Code's own goal is set; the first line is `🟢 N · NAME: working` between an answer and its reminder, and Claude Code's own state otherwise, such as `⚙️ N · NAME: working in the background` while the reminder is held for a background job. In the short description, only `goal set`, `goal completed` or `goal failed` is shown (D18, D25). |

## 6. System design

```mermaid
flowchart LR
  subgraph CC["Claude Code"]
    H["hooks: Stop, StopFailure, PostCompact, SessionStart, SubagentStart, SubagentStop, UserPromptSubmit"]
    CH["channel"]
  end
  subgraph SV["plugin service"]
    SE["Session: the /goal command, the goal, reports, reminders and the goal's lines"]
    AG["Agents: subagents and workflows"]
    MG["Main group: the board"]
  end
  H -- "/turn: prompts, answers, tool uses, summary, failure, agents" --> SE
  H -- "/title: a start after /clear or /resume (D20, D34)" --> SE
  REC["Claude Code's record of its process"] -- "state: working in the background (D22)" --> SE
  AG -- "working agents" --> SE
  G["session group"] -- "/goal, /goal clear, edits, deletions, prompts" --> SE
  SE -- "reactions, replies to /goal, the reminder, report, pause and resumed lines" --> G
  SE -- "goal state" --> MG
  SE -- "the goal" --> CD["custom data of the session group"]
  SE -- "prompt line on /attach" --> SP["session process: the goal tool, beside reply"]
  SP -- "/call goal: completed, blocked or failed, and a reason (D12)" --> SE
  SP -- "notifications/claude/channel" --> CH
```

| Component | Part in a goal |
|---|---|
| Claude Code's hooks | The Stop hook also sends the number of the turn's tool uses, read from the transcript (D26); the PostCompact hook of the main conversation also sends that the context was summarised (D11); the SessionStart hook sends that the session starts after `/clear` (D20) or `/resume` (D34). |
| Session process | Registers the tool `goal` with the description of D28, as it registers `reply` ([session.ts:97](../../packages/simplex-chat-mcp/src/session.ts#L97)), and passes its calls to the service (D12). Claude gets a reminder as a prompt line, as it gets a prompt from the group; the paragraph of D28 is added to the channel instructions. |
| Session, in the service | Handles `/goal TEXT`, `/goal` alone, `/goal clear`, and the edits and the deletion of the goal's message, with the ✅ reaction or the replies (D13, D23, D24, D31, D33); keeps the goal in the custom data of its group, as it keeps the session's mode ([hub.ts:1268-1271](../../packages/simplex-chat-mcp/src/hub.ts#L1268-L1271)). Takes Claude's report from the `goal` tool; after each end-of-turn answer, posts the line of the report, a reminder, the pause line or nothing; posts the resumed line at a person's prompt (D12, D16). While Claude Code's state, read every 2 s, is `shell`, "working in the background" ([hub.ts:83](../../packages/simplex-chat-mcp/src/hub.ts#L83)), holds the reminder and sends it as a check-in after 30 minutes, 1 hour, then every 2 hours (D22, D27). Claude Code shows that state while a background command runs, a monitor of a shell command included; for monitors of MCP servers and WebSockets, the service follows Claude Code's Monitor tool and the notification of the monitor's end, in a second pull request (D30). The time of the wait is not stored; after a restart, the wait is started again at the next answer (D20, D22). |
| Main group | The goal's state in the session's message (D18, D25). |

The goal's states:
```mermaid
stateDiagram-v2
  [*] --> set: /goal TEXT, a ✅ reaction (D13, D23)
  state set {
    [*] --> active
    active --> active: an answer of a turn without a report, then a reminder (D3), later while a background job runs (D22)
    active --> blocked: the answer of a turn with a report of blocked (D12)
    active --> paused: the third answer in a row to a reminder without a tool use (D8, D26)
    paused --> blocked: the answer of a turn with a report of blocked (D12)
    blocked --> active: a person's prompt, Goal resumed (D5, D16, D19)
    paused --> active: a person's prompt, Goal resumed (D5, D16, D19)
  }
  set --> set: a new /goal TEXT with a ✅ reaction, or an edit of the goal's message with Goal set (D24, D33)
  set --> completed: the answer of a turn with a report of completed (D12)
  set --> failed: the answer of a turn with a report of failed (D12)
  set --> cleared: /goal clear, a ✅ reaction (D23)
  set --> cleared: the goal's message edited into a text that is not /goal TEXT, or deleted, with Goal cleared (D31)
  completed --> set: a new /goal TEXT with a ✅ reaction, or an edit of the goal's message with Goal set (D24, D33)
  failed --> set: a new /goal TEXT with a ✅ reaction, or an edit of the goal's message with Goal set (D24, D33)
  completed --> cleared: /goal clear (D24), or the goal's message edited into a text that is not /goal TEXT, or deleted (D31)
  failed --> cleared: /goal clear (D24), or the goal's message edited into a text that is not /goal TEXT, or deleted (D31)
  cleared --> [*]
```

- `set` contains `active`, `blocked` and `paused`, which are shown as `goal set` in the short description (D18). A new goal starts in `active`.
- A report of the `goal` tool is applied when its turn ends: the plugin posts its line after the answer, and changes the state (D12). While the goal is set, the state is changed by a report in `active`, and in `blocked` or `paused` at the answer to one of Claude Code's own prompts, such as the end of a background command. After the goal's end, and without a goal, a call of the tool is refused, and nothing is changed.
- No reminder is sent after an answer while subagents or workflows work (D9), or while Claude Code's own goal is set (D15); the state is unchanged. Once subagents and workflows end, a reminder is sent after the next answer of an active goal; after the end of Claude Code's own goal, the reminder of the last answer is sent.
- While a background job runs, the reminder after an answer of an active goal is held, and sent as a check-in after 30 minutes of waiting, then after 1 hour, then every 2 hours, without a limit; the state is `active` throughout (D22, D27).
- In `blocked`, the state is unchanged by a report of `blocked`; in `blocked` and in `paused`, it is unchanged by an answer of a turn without a report. Only answers to reminders and check-ins without a tool use are counted towards `paused`, and the count is set to zero by a turn with a tool use (D26).
- The service stores `active`, `blocked`, `paused`, `completed` and `failed`; after `/goal clear`, and after the goal's message is edited into a text that is not `/goal TEXT` or deleted, it stores no goal (D24, D31).
- After a turn that ends in an error, no reminder is sent, and the state is unchanged (D17). A turn ended with Esc has no end-of-turn answer, so no reminder is sent after it (D6), and the state is unchanged.

## 7. Core types

The plugin's types. Added lines of [protocol.ts](../../packages/simplex-chat-mcp/src/protocol.ts), [tools.ts](../../packages/simplex-chat-mcp/src/tools.ts) and [hub.ts](../../packages/simplex-chat-mcp/src/hub.ts) are marked `// new`.

```ts
// protocol.ts: hook → service

export interface TurnRequest {
  // master's fields
  takenAt?: number // new
  toolUses?: number // new
  compacted?: boolean // new
}

export interface TitleRequest {
  // master's fields
  newContext?: boolean // new
}

// tools.ts: session → service, the input of the session's tool goal, beside reply

export type ToolName = "connect" | "send" | "receive" | "search" | "download" | "list" | "leave" | "reply" | "goal" // new: "goal"

export interface GoalReport { // new
  status: "completed" | "blocked" | "failed"
  reason?: string
}

// protocol.ts: service → session, unchanged: a reminder is a prompt line from Claude, in reply to the goal's message

export interface AttachLine {
  prompt?: {text: string; from: string; item: number; file?: string; replyTo?: {item?: number; from?: string}; edited?: boolean}
  permission?: {requestId: string; behavior: "allow" | "deny"}
  tools?: ApprovedTool[]
}

// hub.ts: service, one goal per session, kept in the custom data of its group

interface SessionGroupData {
  session: number
  pending?: {connId: number; at: number}[]
  mode?: Mode
  goal?: Goal // new
}

type Goal = {text: string; item: number; from: string; at: number; turns: number} & ( // new
  | {state: "active"; resend: boolean; answersWithoutTools: number; report?: GoalReport; reminder?: Reminder}
  | {state: "blocked" | "paused"; resend: boolean; report?: GoalReport}
  | {state: "completed" | "failed"; endedAt: number}
)

type Reminder = // new
  | {state: "due"; checkIns: number; answeredAt: number}
  | {state: "held"; checkIns: number; answeredAt: number; until: number}
  | {state: "sending"; checkIns: number}
  | {state: "sent"; checkIns: number; item: number; started: boolean}
```

| Field | Meaning |
|---|---|
| `TurnRequest.takenAt` | at the UserPromptSubmit hook of a prompt typed during a turn: the time Claude Code took it as a turn of its own, read from the transcript, so that the reminder of the answer before it is not sent (D6) |
| `TurnRequest.toolUses` | at the Stop hook: the tool uses of the turn, read from the transcript (D26) |
| `TurnRequest.compacted` | at the PostCompact hook of the main conversation: the context was summarised (D11) |
| `TitleRequest.newContext` | at the SessionStart hook: the session starts after `/clear` (D20) or `/resume` (D34) |
| `ToolName` `"goal"`, `GoalReport` | the session's tool `goal` and its input: the status and the optional reason (D12, D28) |
| `text` | the goal: the text of the `/goal` message after `/goal`, also after an edit (D24); added to a reminder after a summary of the context, `/clear` or `/resume` (D11, D20, D28, D34) |
| `item`, `from` | the goal's `/goal` message and its sender: each reminder is a reply to it (D4), as is the reply to `/goal` alone (D23) |
| `at`, `turns` | the time of `/goal` and the goal's turns so far, for the reply to `/goal` alone (D23) |
| `state` | `blocked`, `completed` or `failed` at the answer of a turn with that report (D12); `paused` at the third answer in a row to a reminder without a tool use (D8, D26) |
| `report` | Claude's report in the turn under way, applied when the turn ends (D12) |
| `resend` | the next reminder contains the whole goal: after a summary of the context (D11), after `/clear` (D20), and after `/resume` (D34) |
| `answersWithoutTools` | the answers in a row to reminders and check-ins without a tool use, 0 to 2; at the third, the state is `paused` (D8, D26) |
| `reminder` | the reminder after an answer of an active goal: due, held while a background job runs, being posted, or sent; in memory only, so none after a restart (D20, D22); a due or held one is replaced by the answer of a later turn, and dropped after a turn ended with Esc (D6) |
| `endedAt` | the time of the answer that ended the goal, for the reply to `/goal` alone (D23) |
