# SimpleX MCP: search messages, and reply to an earlier message of the session group

## Problem

A member who can't find an earlier message in the session's group can't have Claude point at it: Claude's posts quote only the turn's prompt, `reply` sends only files, and Claude finds an earlier message only in its context or by paging `receive` history. The turn's opening message quotes the prompt also while the prompt is the group's last message.

## Rule

- `search {text, chat?, limit?}` returns the newest messages of a chat whose text contains `text`, oldest first:
  - `chat` is checked as for `receive`; without `chat`, the session's group;
  - the core's search, `/_get chat CHAT count=100 search=TEXT`, which compares `LOWER(item_text)` with `LIKE '%' || LOWER(TEXT) || '%'`;
  - of the items found, the newest `limit` messages, 20 by default, not deleted;
  - each with `item`, `from`, `time` and the first line of its text;
  - no action, no approval, nothing marked read.
- `reply` sends `text`, or `file` with `text` as its caption; `text` is required without `file`.
- With `reply_to`, an item of the session's group, `reply` quotes that message, read and checked as for `reply_to` of `send`.
- The descriptions of `search` and `reply` and the channel instructions: when someone in the group can't find an earlier message, find it with `search` and reply to it.
- The opening message of a turn quotes the prompt only when the group's last item, read at the turn's start, is another item. A prompt that is still the group's last item is answered without a quote; a failed read quotes the prompt, as before.
- The core of the locked `simplex-chat` 7.1.4, `core-7.1.4.0`, has the search: v7.1.4 Commands.hs:6755 parses ` search=`, and Messages.hs:1610 applies it.

```mermaid
sequenceDiagram
  participant C as Claude
  participant S as Session server
  participant H as Hub
  participant G as Session group
  C->>S: search {text}
  S->>H: /call search
  H->>G: /_get chat #G count=100 search=TEXT
  H-->>C: {messages: item, from, time, first line}
  C->>S: reply {text, file?, reply_to: item}
  S->>H: /call reply
  H->>G: the quote of reply_to, as for send
  H->>G: send text or file, quoting reply_to
  H-->>C: {item}
```

```mermaid
flowchart LR
  P[prompt of a member starts a turn] --> R[read the group's last item]
  R -->|the prompt| N[opening message without a quote]
  R -->|another item, or a failed read| Q[opening message quotes the prompt]
```

## Changes

- `src/tools.ts`: `search`, with `SearchInput`, `searchSchema`, `searchOutput`, `searchDescription`, `searchLimit` and `AgentTools.search`; `replyTool` with `text` and `reply_to`; `AgentTools.reply` and `sendReply`, in place of `sendFile`; `instructions`.
- `src/messages.ts`: `searchChat`.
- `src/hub.ts`: `Session.openTurn` reads `lastItem`; `postFailure` reads `lastItem` in place of `lineFollowed`.
- `src/session.ts`: `channelInstructions`.
- `spec/api.md` 1.10, `spec/architecture.md`, `spec/flows.md`, `spec/README.md`, `REFERENCE.md`, `TESTING.md` check 21.

## Tests

`test/unit/sessions.test.ts`:
- `search` in the session group without `chat`, past an event and a deleted message, with `limit`, in a chat of the session, and refused for a chat of another session.
- `reply` with text alone, with `reply_to`, and refused for an item that the group does not have.
- The opening message without a quote while the prompt is the group's last item, and with it once another item follows.

`test/unit/session.test.ts`, `tools.test.ts`, `http.test.ts`, `test/e2e/mcp.test.ts`, `launch.test.ts`: the tool lists with `search`; the description of `reply` and the channel instructions.

`test/e2e/service.test.ts`: `search` of the session group by the real core and `reply` to a message found; the answers to prompts that were the group's last messages without a quote.
