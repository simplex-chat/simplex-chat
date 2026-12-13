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
  constructor(notify: (message: ChannelMessage) => void, signal: () => void, waitMs?: number)
  passed(item: number, message: ChannelMessage): void
  withdrawn(withdrawal: Withdrawal): void
  submitted(items: number[]): {drop: boolean}
  checked(items: number[], stopped: number[]): {stop: number[]}
}

// files.ts
function withdrawalsFile(root: string, id: string): string
function touchWithdrawalsFile(file: string): void

// hub.ts, Session
private readonly newest: Map<number, number>
private readonly deleted: Set<number>
onDeleted(deletion: T.ChatItemDeletion): void
private withdraw(sender: T.GroupMember, item: number): void
function deletedBySender(deletion: T.ChatItemDeletion): T.GroupMember | undefined

// hooks/plugin.ts, the hooks module, the plugin's one entry point
export function register(on: On): void

// hooks/withdraw.ts
export function register(on: On): void
export function channelItems(text: string): number[]
```

## 2. State machines

The service, per member of a session's group:

```
newest      the item of the member's last message passed to the session as a prompt; an edit keeps it
deletion    by its sender: no toChatItem, a "deleted" mark, or a "moderated" mark by the sender
            its item kept in deleted: deliver passes and posts nothing for it; the wait for its file ends
            withdrawn when its item is the sender's newest and the session is attached: {withdrawn} line
            any other deletion, or no attachment: nothing
```

The session server, per item. An edit or a reaction is a `{prompt}` line with the item of its message.

```
state           event                                        next            effect
-               {prompt} line                                queued          channel prompt; message kept
read            {prompt} line                                read, queued    channel prompt; message kept
queued          prompt_submit holds it, nothing withdrawn    read
queued          {withdrawn}, the module was heard            dropping
read, queued    {withdrawn}, the module was heard            dropping, pending  timer 2 s; withdrawals file written
any             {withdrawn}, the module was not heard        notified        notice now
dropping        prompt_submit holds it                       dropping        drop: true; the batch's other queued items sent again, once each
read            {withdrawn}                                  pending         timer 2 s; withdrawals file written
-               {withdrawn} of an unknown item               pending         timer 2 s; withdrawals file written
pending         turn_check, its item in items                stopping        stop: [item]; timer 2 s
pending         turn_check, its item not in items            notified        notice now
pending         timer                                        notified        notice
stopping        turn_check stopped: [item]                   notified        notice with the stop
stopping        timer                                        notified        notice
```

The hooks module:

```
state     event                                                   next
idle      prompt.submit of this channel, no turnId                idle: starting += its items, notice tags skipped
idle      turn.start of the main loop                             running: items = starting, starting = [], poll every 1 s
running   prompt.submit of this channel with the running turnId   running: items += its items
running   poll: $.fs.read of the withdrawals file, text changed   turn_check items
running   turn_check: stop not empty                              $.turn.abort, turn_check stopped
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
    S->>S: write the withdrawals file
    M->>M: $.fs.read, text changed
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
- Tool `prompt_submit`, input `{items: number[]}`, text `{"drop":true}` or `{"drop":false}`, with `signal`, the path of the withdrawals file.
- Withdrawals file: `_sessions/<ID>/withdrawals` in the data folder; the session server writes it when a read item is withdrawn.
- Tool `turn_check`, input `{items: number[], stopped?: number[]}`, text `{"stop":[...]}`.
- Both tools are described as for the plugin's hooks module only, like `pre_tool_use`.
- Channel notice: `content` `Withdrawn by its sender.`, or with ` Your turn that worked on it was stopped.`; `meta` `{from, item, withdrawn: "true"}`.
- `hooks/hooks.json`: `"modules": ["./withdraw.ts"]`.

## 5. Changes by module

| Module | Change |
|---|---|
| `protocol.ts` | `Withdrawal`; `AttachLine.withdrawn` |
| `hub.ts` | `Session.newest`, set in `deliver` for a message; `Session.deleted`, which `deliver` skips; `onDeleted` takes the deletion and queues `withdraw`; `Hub.onEvent` passes the deletion |
| `files.ts` | `withdrawalsFile`, `touchWithdrawalsFile` |
| `session.ts` | `Withdrawals`; the tools `prompt_submit` and `turn_check`; the channel instructions on `withdrawn`; `channelNotification` returns the message, and the link records prompts and withdrawals |
| `hooks/plugin.ts` | the hooks module: one per plugin, so later modules register from it |
| `hooks/withdraw.ts` | the hooks of withdrawn prompts; `.catch` passes the prompt when `prompt.submit` fails |
| `hooks/hooks.json` | `modules: ["./plugin.ts"]` |
| REFERENCE.md, spec | the rules of part 1, in master's phrase length |

## 6. Tests

| Rule | Test |
|---|---|
| R1 | sessions.test.ts: the sender's deletion of the newest prompt sends `{withdrawn}`; an older prompt, a moderation and a deletion by another member send nothing |
| R2 | session.test.ts: `prompt_submit` drops a withdrawn queued item and every later copy, and sends the batch's other items again once; withdraw.test.ts: the module answers `{drop}` and skips notice tags; sessions.test.ts: a prompt deleted while its file is received is not passed, and the next prompt is passed at once; files.test.ts: each touch writes a new text |
| R3 | session.test.ts: the withdrawals file is written, `turn_check` returns the withdrawn item of the turn, also one queued again by an edit, and the notice with the stop follows `stopped`; withdraw.test.ts: the module checks a turn's items of all its prompts only after the file changed, calls `$.turn.abort` and then `turn_check` with `stopped` |
| R4 | session.test.ts: a withdrawn read item gets its notice after 2 s without a check |
| R5 | sessions.test.ts: a withdrawal posts nothing in the group, also for a prompt whose file is received |
| R6 | sessions.test.ts: no `{withdrawn}` without an attachment |
| R7 | session.test.ts: without a call of the module, a withdrawn queued item gets its notice at once |
| docs | spec.test.ts, plugin.test.ts: hooks.json names the module |

The hooks module's behaviour in Claude Code rests on its code, 2.1.311, until the manual checks of the pull request run on a machine that deploys the merged plugin. Byte offsets in `/usr/local/bin/claude`:

| Fact | Offset |
|---|---|
| a channel message is queued at once, with no hook and no ID | 276064320 |
| a queued prompt goes through the prompt hooks at the step that adds it to the turn, one at a time | 257320885 |
| a hook's drop removes the prompt from the queue | 249027924 |
| `$.turn.abort` cancels the running turn and its tools | 252391607, 275894116 |
| a background agent has an abort of its own | 253129016, 256787648 |
| a backgrounded command leaves the turn's abort | 248738757, 248735251 |
| hooks.json names a hooks module under `modules`, at most one (`oo=1`) | 239332000, 239331631 |
| two hooks files of a plugin that each name a module load neither | 252937614 |
| a queued prompt that starts a turn passes the prompt hooks without `turnId` | 257646140 |
| `$.mcp.call` runs `$.tool.call`, the tool pipeline with the settings hooks | 252375403, 252368066 |
| `$.fs.read` opens, reads and closes the file in the process, outside the tool pipeline | 252109865 |

## 7. Order of work

One pull request: the types, the service, the session server, the module, the tests and the docs.
