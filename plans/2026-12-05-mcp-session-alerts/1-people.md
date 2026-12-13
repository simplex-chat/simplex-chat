# Claude session alerts

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

In a session group every message of Claude alerts in the same way: each step, each update of a text and each subagent line. With the group set to mentions only, nothing alerts, Claude's answer included. Messages that Claude keeps editing, the progress of subagents and the board of sessions in "Claude Control", stay where they were first posted, above later messages.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A member who follows a session, while Claude works | Sees each step, text and note as it comes, without a sound, a banner or a push; the chat's unread count is gray |
| U2 | A member, when Claude finishes a turn | Gets one alert with Claude's answer, also with the group set to mentions only |
| U3 | A member, when Claude Code stops or waits for a person in its terminal | Gets an alert, also in mentions only |
| U4 | An approver, when Claude asks for an approval, an answer to a question, a plan or a link | Gets an alert, also in mentions only |
| U5 | A member watching subagents or a workflow, while they work | Sees their progress message move to the end at each change, unread with a gray count, without an alert |
| U6 | A member of "Claude Control", when a session's state changes, such as from working to idle | Gets a notification that names the session and its new state; the summary of all sessions stays the last message, so the chat list shows every session's state |
| U7 | A member on iPhone with the app in the background | Silent messages do not wake the phone; the answer and messages that need a person do |
| U8 | A member with an app released before this change | Sees every message as a normal one, and edits in place; silent messages come without a push, as on new apps |

## 3. Product surface

| Message | Posted | Edited | Stories |
|---|---|---|---|
| Steps, Claude's texts, the opening message of a turn | silent | silent, in place | U1 |
| The answer with its end line | earlier parts silent, the last part important | the edit that adds the end line important, in place | U2 |
| Notes: model or effort changed, context summarised, Claude Code started, Claude Code ended with a new process started at once | silent | | U1 |
| ⏹️ Claude Code ended, with no new process | important | | U3 |
| ⛔ Claude Code stopped at the usage limit, at sign-in or at another error<br>⛔ it will not continue by itself after the usage limit<br>🔄 the usage limit has reset<br>⏸️ it waits in its terminal<br>⛔ a subagent or a workflow stopped at the usage limit, or a teammate stopped | important | | U3 |
| "Session N is not running.", the reply to a prompt that Claude Code did not get | important | | U3 |
| Cards: tool use, question, plan, link, mode, connect, send, download, leave; also in the control chat of `serve` | important | normal, in place | U4 |
| Subagent and workflow messages | silent | silent, moves down | U5 |
| "Claude Control": a session's message | silent | moves down; normal when the session's state changes, silent otherwise | U6 |
| "Claude Control": the summary of all sessions | silent | silent, moves down after the sessions' messages, so it stays last | U6 |
| Replies to members, the rights of a member's role, a file not received | normal | | |
| User's posts: prompts typed in the terminal | normal | | |

| Mark | What members see |
|---|---|
| silent | no sound, banner or push; a gray unread count |
| normal | as every message today |
| important | an alert as for a mention, also in mentions only; a bell in the chat list while unread |
| moves down | the edited message moves to the end of the chat and is unread again |

## 4. Flows

One turn, seen by a member of both groups:

```mermaid
sequenceDiagram
  participant C as Claude
  participant S as Session group
  participant K as Claude Control
  participant A as Member's app
  C->>K: session's message, 🟢 working: normal, moves down
  K-->>A: notification
  C->>K: summary: silent, moves down, last
  C->>S: steps and texts: silent
  S-->>A: gray count
  C->>S: subagent message edits: silent, move down
  S-->>A: the message at the end, gray count
  C->>S: card: important
  S-->>A: alert, bell
  C->>S: card decided by another approver: normal
  S-->>A: bell removed, blue count
  C->>S: answer with its end line: important
  S-->>A: alert, bell
  C->>K: session's message, 🔴 idle: normal, moves down
  K-->>A: notification
  C->>K: summary: silent, moves down, last
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U2, U3, U4) | A message that leaves Claude stopped until a person acts is important. |
| R2 (U5, U6) | Moving down depends only on the kind of message: every edit of a subagent or workflow message, of a session's message in "Claude Control" and of the summary moves it down; edits of steps, texts, the answer and cards never do. |
| R3 (U6) | A change of a session's state notifies through the session's message; the summary moves down silently and is the last message updated. |
| R4 (U4) | A card's edit at its decision makes it normal. |
| R5 (U1, U5, U7) | Steps, texts, notes and the progress of subagents are silent. |

## 6. System design

```mermaid
flowchart LR
  CC["Claude Code"] -- "hooks, channel" --> SV
  subgraph SV["Plugin service"]
    SE["Session: steps, texts, answer, notes, stop and wait lines"]
    AG["Agents: subagent and workflow messages"]
    CO["Control: cards"]
    MG["Main group: sessions' messages, summary"]
  end
  SV -- "send with priority<br>update with priority and as new" --> CORE["Core of npm simplex-chat"]
  CORE --> SG["Session groups"]
  CORE --> CT["Claude Control"]
```

Priority and moving down take effect once the plugin runs a core that has them: a release of npm `simplex-chat` with the core of master, and of `@simplex-chat/types` with the types below.

## 7. Core types

```ts
interface ComposedMessage {
  msgContent: MsgContent
  mentions: {[name: string]: number}
  priority?: number
}

interface UpdatedMessage {
  msgContent: MsgContent
  mentions: {[name: string]: number}
  priority?: number
}

interface APIUpdateChatItem {
  chatRef: ChatRef
  chatItemId: number
  liveMessage: boolean
  asNew: boolean
  updatedMessage: UpdatedMessage
}
```

| `priority` | Meaning |
|---|---|
| -1 | silent |
| 0, or absent | normal |
| 1 | important |
