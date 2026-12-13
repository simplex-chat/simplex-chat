# Withdraw a prompt

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

## 1. Problem

A member deletes their newest prompt in a session's group, but Claude Code already has it: Claude reads it at its next step, works on it, or keeps using it. The plugin tells Claude nothing of the deletion.

![Today](images/1-01-today.svg)

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A member who deletes their newest prompt before Claude reads it | Claude never reads it |
| U2 | A member who deletes their newest prompt while Claude works on it | Claude stops at once, and knows why |
| U3 | A member who deletes their newest prompt after Claude answered it | Claude knows it was withdrawn |
| U4 | Every member of the group | Sees that the prompt was withdrawn |

## 3. Product surface

| Where | What |
|---|---|
| A session's group | Delete for everyone, on the member's newest prompt: the app's own action. The prompt then shows "marked deleted" to every member, or is removed while the group's preference "Delete for everyone" is on. Session groups are created with it off. |
| Claude's answers | Only when Claude had the prompt: Claude says what it stopped, or that it will not use the prompt. |

| Not read yet | While Claude works on it | After the answer |
|---|---|---|
| ![Not read yet](images/1-02-not-read.svg) | ![While Claude works](images/1-03-while-working.svg) | ![After the answer](images/1-04-after-answer.svg) |

## 4. Flows

```mermaid
sequenceDiagram
  participant M as Member
  participant G as Session group
  participant P as Plugin
  participant C as Claude Code
  participant L as Claude
  M->>G: prompt
  G->>P: the message
  P->>C: the prompt, at once
  M->>G: delete for everyone
  G->>P: the deletion
  P->>C: withdrawn: item N
  alt Claude Code still holds it
    C->>C: drops it at the step or turn that would pass it to Claude
  else Claude works on it
    C->>C: stops the turn at once
    C->>L: the withdrawal, as the next turn
    L->>G: what it stopped
  else Claude answered it
    C->>L: the withdrawal, as the next turn
    L->>G: noted
  end
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U3) | Only a member's newest prompt is withdrawn, when the member deletes it for everyone. A deletion of an older prompt, a deletion for oneself and a moderation by another member withdraw nothing. |
| R2 (U1) | The plugin passes every prompt to Claude Code at once, as today, and holds no prompt. Claude Code drops a withdrawn prompt at the step or turn that would pass it to Claude (D5). |
| R3 (U2) | When Claude works on the withdrawn prompt, Claude Code stops the turn at once, as Esc does: its running commands and foreground subagents stop. Background agents and background commands keep running. Then Claude is told (D5). |
| R4 (U3) | When Claude answered the withdrawn prompt, Claude is told at once and confirms in short (D5). |
| R5 (U4) | A prompt withdrawn before it reached Claude gets no post: the app's own deletion shows it, marked deleted or removed as the group's preference "Delete for everyone" sets. Claude replies only when it had the prompt: its turn was stopped, or had ended. |
| R6 (U3) | A deletion while the session's Claude Code does not run is not passed to Claude. |
| R7 (U1) | Claude Code versions without hooks modules only tell Claude, as in R4. |

## 6. System design

The plugin gets a hooks module, which runs inside Claude Code. The session server, Claude Code's MCP server of the plugin, keeps the withdrawn items that the service sends it. The module asks it for them before each prompt, and polls it while a turn runs.

```mermaid
flowchart LR
  G["Session group"] -- "message, deletion" --> H["Plugin service"]
  H -- "prompt, withdrawn item" --> S["Session server"]
  S -- "channel: prompt, withdrawal" --> Q["Claude Code's queue"]
  subgraph CC["Claude Code"]
    Q -- "turn start, next step" --> K["Plugin's hooks module"]
    K -- "passes, or drops" --> L["Claude"]
    K -- "stops the turn" --> T["Running turn"]
  end
  K -- "withdrawn items" --> S
```

```mermaid
stateDiagram-v2
  [*] --> queued: the plugin passes it
  queued --> read: the module passes it
  queued --> dropped: withdrawn
  read --> stopped: withdrawn while its turn runs
  read --> told: withdrawn after the answer
  stopped --> told
  dropped --> [*]
  told --> [*]
```

## 7. Core types

```ts
interface AttachLine {
  prompt?: {text: string; from: string; item: number; file?: string; replyTo?: {item?: number; from?: string}; edited?: boolean; withdrawn?: boolean}
  withdrawn?: number
}
```

`withdrawn` is an item the member withdrew, from the service to the session server.
