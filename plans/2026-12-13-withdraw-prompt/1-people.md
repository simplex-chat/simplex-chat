# Withdraw a prompt

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). A rule marked Q6 follows the proposed design until Q6 is answered.

## 1. Problem

A member deletes a prompt in a session's group, but Claude Code already has it: Claude reads it at its next step, works on it, or keeps using it. The plugin tells Claude nothing of the deletion.

![Today](images/1-01-today.svg)

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A member who sent a prompt while Claude works, and deletes it before Claude reads it | Claude never reads it |
| U2 | A member who deletes a prompt while Claude works on it | Claude stops that work |
| U3 | A member who deletes a prompt that Claude answered | Claude does not use it again |
| U4 | Every member of the group | Sees what became of the withdrawn prompt |

## 3. Product surface

| Where | What |
|---|---|
| A session's group | Delete for everyone, on a prompt: the app's own action |
| Claude's line | `↩️ Withdrawn before Claude read it.` in small print (Q6) |
| Claude's answers | Claude says that it stopped, or that it will not use the prompt (Q6) |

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
  P->>C: the prompt, by the channel
  M->>G: delete for everyone
  G->>P: the deletion
  alt Claude Code holds it: not read yet
    P->>G: ↩️ Withdrawn before Claude read it.
    C->>P: the prompt hook, at Claude's next step or turn
    P-->>C: drop it
  else Claude read it
    P->>C: the withdrawal, by the channel
    C->>L: at Claude's next step, or as a new turn
    L->>G: stopped, or noted
  end
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U3) | A prompt is withdrawn when its message is deleted for everyone in the session's group by its sender, or moderated (Q6). The plugin checks no role: SimpleX accepts a moderation only from a moderator or a higher role. A deletion for oneself withdraws nothing: it stays on that device. |
| R2 (U1) | A withdrawn prompt that Claude has not read never reaches Claude, and its file is deleted from the session's folder (Q6). A prompt that starts a turn together with it still reaches Claude. |
| R3 (U2, U3) | When Claude has read it, Claude is told at once: at its next step while it works, or by a turn of its own. Claude stops work on it, and does not use it again (Q6). |
| R4 (U4) | A prompt withdrawn before Claude read it gets Claude's line `↩️ Withdrawn before Claude read it.`, in small print (Q6). Otherwise Claude's own answer says what it did. |
| R5 (U2, U3) | The goal's message is a prompt too: its deletion clears the goal, as today, and withdraws it (Q6). |
| R6 (U3) | A deletion while the session's Claude Code does not run is not passed to Claude (Q6). |
| R7 (U4) | Claude's earlier posts stay as they are; one that replied to the prompt keeps its quote of it, as SimpleX does not change a quote (Q6). |

## 6. System design

The plugin keeps the state of each prompt it passed: passed, read, dropped or withdrawn. Claude Code runs the plugin's prompt hook on every prompt before Claude reads it, at the start of a turn and at each step of a running turn. The hook asks the plugin, and the plugin drops a withdrawn prompt there. A prompt that Claude read is withdrawn by a channel message.

```mermaid
flowchart LR
  G["Session group"] -- "message, deletion" --> H
  subgraph P["Plugin service"]
    H["Session: prompts passed, read, dropped, withdrawn"]
  end
  H -- "prompt, withdrawal" --> S["Session server<br>(Claude Code's MCP server)"]
  S -- "channel" --> Q["Claude Code's queue"]
  Q -- "turn start, next step" --> K["Prompt hook"]
  K -- "withdrawn?" --> S
  S -- "withdrawn?" --> H
  K -- "passes" --> L["Claude"]
  H -- "↩️ line" --> G
```

```mermaid
stateDiagram-v2
  [*] --> passed: a member's message
  passed --> read: the prompt hook passes it
  passed --> dropped: deleted for everyone
  dropped --> [*]: the prompt hook drops it
  read --> withdrawn: deleted for everyone
  withdrawn --> [*]: Claude is told
```

## 7. Core types

```ts
interface AttachLine {
  prompt?: {text: string; from: string; item: number; file?: string; replyTo?: {item?: number; from?: string}; edited?: boolean; withdrawn?: boolean}
}

interface PromptCheck {
  id: string
  prompt: string
}

interface PromptVerdict {
  drop: boolean
}
```

`PromptCheck` is the prompt hook's prompt, from the session server to the service; `PromptVerdict` is the answer.
