# Claude session alerts: specification

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

## 1. Types

From npm `simplex-chat` and `@simplex-chat/types` 7.2.0, with core 7.2.0.0:

```ts
class ChatApi {
  apiUpdateChatItem(chatType: T.ChatType, chatId: number, chatItemId: number, msgContent: T.MsgContent, liveMessage?: boolean, priority?: number, asNew?: boolean): Promise<T.ChatItem>
}

interface ComposedMessage {
  fileSource?: CryptoFile
  quotedItemId?: number
  msgContent: MsgContent
  mentions: {[name: string]: number}
  priority?: number
}

namespace CEvt {
  interface ChatItemUpdated {
    type: "chatItemUpdated"
    user: User
    chatItemUpdate: AChatItemUpdate
  }
}

interface AChatItemUpdate {
  chatInfo: ChatInfo
  chatItem: ChatItem
  prevChatItem: ChatItem
}
```

Plugin:

```ts
interface SessionLike {
  postNote(text: string, priority?: number): Promise<void>
}

class Session {
  postNote(text: string, priority = -1): Promise<void>
  private updateItem(itemId: number, text: string, live: boolean, priority = -1, asNew = false): Promise<T.ChatItem>
  private finalize(item: Promise<number | undefined>, text: string, kind: LineKind, priority?: number): Promise<void>
}

class Control {
  private postCardContent(action: Action, msgContent: T.MsgContent, priority?: number): Promise<number>
}

class MainGroup {
  private readonly shown: Map<number, BoardSession>
  private renderEntry(entry: BoardEntry, session: BoardSession, posted: number[], moved: number[]): Promise<BoardEntry | undefined>
  private renderSummary(text: string, postable: boolean, posted: number[], followed: boolean): Promise<BoardItem | undefined>
  private edited(item: number, text: string, priority: number): Promise<boolean>
}
```

## 2. State machines

A render of the board, every 2 s:

```
for each session, by number:
  no message, running, an owner          -> post, priority -1               posted += item
  message of a stopped session, 23 h old -> delete
  text = shown text                      -> nothing
  shown emoji known and different        -> edit, priority 0, as new        moved += item
  otherwise                              -> edit, priority -1, as new       moved += item
  edit refused                           -> delete; post again when running  posted += item
messages of sessions the hub does not have -> delete
summary:
  text = shown text, posted and moved empty -> nothing
  text changed, posted and moved empty      -> edit, priority -1, as new
  posted or moved not empty                 -> after 1 s: edit, priority -1, as new
  edit refused, or no summary               -> post, priority -1
```

`shown` is empty after a start, so the first render edits each message once, with priority -1.

## 3. Flows

```mermaid
sequenceDiagram
  participant H as Hub
  participant M as MainGroup
  participant C as Core
  H->>M: showBoard(sessions)
  M->>C: apiUpdateChatItem #Main, session's message, priority 0 or -1, asNew
  M->>C: apiUpdateChatItem #Main, summary, priority -1, asNew
  H->>C: apiUpdateChatItem #G, subagent message, priority -1, asNew
  H->>C: apiSendMessages #G, card, priority 1
  H->>C: apiUpdateChatItem #G, card at its outcome, no priority
```

## 4. Protocol and API

`apiUpdateChatItem` sends `/_update item #G ITEM [live=on] [as_new=on] json {"msgContent": …, "mentions": {}, "priority": P}`. An absent priority is normal.

| Message | Send | Edit |
|---|---|---|
| steps, texts, the opening message, notes | -1 | -1 |
| the answer's last part, stop and wait lines, notes with `alert` | 1 | 1 at the end line |
| `⏹️ Claude Code ended` from `noteExit` | 1 | |
| `Session N is not running.` | 1 | |
| cards, from `Control.postCard` | 1 | none: normal |
| outcome cards without an earlier card | none | none |
| a refusal in place of a post | none, 1 with the end line | 0, 1 with the end line |
| subagent and workflow messages | -1 | -1, as new |
| the board: a session's message | -1 | 0 at a new emoji, else -1, as new |
| the board: the summary | -1 | -1, as new |

## 5. Changes by module

| Module | Change |
|---|---|
| `package.json`, `package-lock.json` | `simplex-chat` ^7.2.0, `@simplex-chat/types` ^7.2.0 |
| `src/hub.ts` | `updateItem` by `apiUpdateChatItem` with the priority, -1 when not given, and `asNew`; `showCard` with `asNew`; `postNote` with a priority; `Session N is not running.` with priority 1; the empty answer's end line with priority 1; `chatItemUpdated` by `chatItemUpdate` |
| `src/control.ts` | `postCard` with priority 1 |
| `src/main-group.ts` | `edited` with the priority and `asNew`; `shown` by session; the summary edited after a posted or moved message |
| `src/service.ts` | `noteExit` with priority 1 |
| `src/tools.ts` | `chatItemUpdated` by `chatItemUpdate` |
| `spec/api.md`, `spec/architecture.md`, `spec/flows.md` | the priorities and moves of the table in section 4 |
| `REFERENCE.md` | the board's and the subagents' messages move down; what is important |

## 6. Tests

| Rule | Test |
|---|---|
| R1 | cards posted with priority 1; `Session N is not running.` with priority 1; `⏹️ Claude Code ended` of `noteExit` with priority 1 |
| R2 | subagent edits with priority -1 and `asNew`; board edits with `asNew` |
| R3 | a session's message edited with priority 0 at a new emoji and -1 otherwise, then the summary with -1 and `asNew`, also with the same text |
| R4 | card outcome edits without a priority |
| R5 | edits of steps, texts and the opening message with priority -1 |

## 7. Order of work

```mermaid
flowchart LR
  A["#8460: core 7.2.0.0, simplexmq 7.2.0.0, types 7.2.0"] --> B["prepare nodejs: npm simplex-chat 7.2.0"]
  B --> C["#8458: pins and code"]
```

1. simplex-chat/simplex-chat#8460, merged: its push publishes the libraries `core-7.2.0.0` and `@simplex-chat/types` 7.2.0.
2. `packages_release.py prepare nodejs --branch master --nodejs-version 7.2.0`, merged: npm `simplex-chat` 7.2.0.
3. #8458: the pins, the code, the tests and the specs.
