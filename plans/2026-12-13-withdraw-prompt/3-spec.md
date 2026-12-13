# Withdraw a prompt: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions.

## 1. Types

```ts
// protocol.ts
interface Withdrawal {
  item: number
  from: string
}

interface AttachLine {
  prompt?: {text: string; from: string; item: number; file?: string; replyTo?: {item?: number; from?: string}; edited?: boolean}
  permission?: {requestId: string; behavior: "allow" | "deny"}
  tools?: ApprovedTool[]
  withdrawn?: Withdrawal
}

// session.ts
type ChannelMessage = {content: string; meta: {[key: string]: string}}

class Withdrawals {
  constructor(notify: (message: ChannelMessage) => void, waitMs?: number)
  passed(item: number, message: ChannelMessage): void
  withdrawn(withdrawal: Withdrawal): void
  submitted(items: number[]): {drop: boolean}
  checked(items: number[], stopped: number[]): {stop: number[]}
}

// hub.ts, Session
private readonly newest: Map<number, number>
onDeleted(deletion: T.ChatItemDeletion): void
private withdraw(deletion: T.ChatItemDeletion): void

// hooks/withdraw.ts, the hooks module
export const register: (on: On) => void
export function channelItems(text: string): number[]
```

## 2. State machines

The service, per member of a session's group:

```
newest      the item of the member's last message passed to the session as a prompt; an edit keeps it
deletion    by its sender: no toChatItem, a "deleted" mark, or a "moderated" mark by the sender
            withdrawn when its item is the sender's newest and the session is attached: {withdrawn} line
            any other deletion, or no attachment: nothing
```

The session server, per item:

```
state      event                                        next      effect
-          {prompt} line                                queued    channel prompt; message kept
queued     prompt_submit holds it, nothing withdrawn    read
queued     {withdrawn}, the module was heard            dropping
queued     {withdrawn}, the module was not heard        notified  notice now
dropping   prompt_submit holds it                       dropped   drop: true; the batch's other queued items sent again
read       {withdrawn}                                  pending   timer 2 s
-          {withdrawn} of an unknown item               pending   timer 2 s
pending    turn_check, its item in items                stopping  stop: [item]; timer 2 s
pending    turn_check, its item not in items            notified  notice now
pending    timer                                        notified  notice
stopping   turn_check stopped: [item]                   notified  notice with the stop
stopping   timer                                        notified  notice
```

The hooks module:

```
state     event                                                   next
idle      prompt.submit of this channel, no turnId                idle: starting = its items
idle      turn.start of the main loop                             running: items = starting, poll every 1 s
running   prompt.submit of this channel with the running turnId   running: items += its items
running   poll: stop not empty                                    $.turn.abort, turn_check stopped
running   turn.complete of the running turn                       idle: poll cancelled
any       prompt_submit answers drop                              the prompt dropped
```

## 3. Flows

```mermaid
sequenceDiagram
  participant H as Service
  participant S as Session server
  participant C as Claude Code
  participant M as Hooks module
  H->>S: {prompt} item 41
  S->>C: channel prompt 41
  H->>S: {withdrawn} 41
  alt 41 still queued
    C->>M: prompt.submit
    M->>S: prompt_submit [41]
    S-->>M: drop
    M-->>C: {drop}
  else 41 read, its turn runs
    M->>S: turn_check [41]
    S-->>M: stop [41]
    M->>C: $.turn.abort
    M->>S: turn_check stopped [41]
    S->>C: channel notice 41, stopped
  else 41 read, no turn runs
    S->>C: channel notice 41, after 2 s
  end
```

## 4. Protocol and API

- `/attach` line `{withdrawn: {item, from}}`: the sender withdrew the item. Older session servers ignore it.
- Tool `prompt_submit`, input `{items: number[]}`, text `{"drop":true}` or `{"drop":false}`.
- Tool `turn_check`, input `{items: number[], stopped?: number[]}`, text `{"stop":[...]}`.
- Both tools are described as for the plugin's hooks module only, like `pre_tool_use`.
- Channel notice: `content` `Withdrawn by its sender.`, or with ` Your turn that worked on it was stopped.`; `meta` `{from, item, withdrawn: "true"}`.
- `hooks/hooks.json`: `"modules": ["./withdraw.ts"]`.

## 5. Changes by module

| Module | Change |
|---|---|
| `protocol.ts` | `Withdrawal`; `AttachLine.withdrawn` |
| `hub.ts` | `Session.newest`, set in `deliver` for a message; `onDeleted` takes the deletion and queues `withdraw`; `Hub.onEvent` passes the deletion |
| `session.ts` | `Withdrawals`; the tools `prompt_submit` and `turn_check`; the channel instructions on `withdrawn`; `channelNotification` returns the message, and the link records prompts and withdrawals |
| `hooks/withdraw.ts` | the hooks module |
| `hooks/hooks.json` | `modules` |
| REFERENCE.md, spec | the rules of part 1, in master's phrase length |

## 6. Tests

| Rule | Test |
|---|---|
| R1 | sessions.test.ts: the sender's deletion of the newest prompt sends `{withdrawn}`; an older prompt, a moderation and a deletion by another member send nothing |
| R2 | session.test.ts: `prompt_submit` drops a withdrawn queued item and sends the batch's other items again; withdraw.test.ts: the module answers `{drop}` |
| R3 | session.test.ts: `turn_check` returns the withdrawn item of the turn, and the notice with the stop follows `stopped`; withdraw.test.ts: the module calls `$.turn.abort` and then `turn_check` with `stopped` |
| R4 | session.test.ts: a withdrawn read item gets its notice after 2 s without a check |
| R5 | sessions.test.ts: a withdrawal posts nothing in the group |
| R6 | sessions.test.ts: no `{withdrawn}` without an attachment |
| R7 | session.test.ts: without a call of the module, a withdrawn queued item gets its notice at once |
| docs | spec.test.ts, plugin.test.ts: hooks.json names the module |

## 7. Order of work

One pull request: the types, the service, the session server, the module, the tests and the docs.
