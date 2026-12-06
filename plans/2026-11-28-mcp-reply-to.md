# SimpleX MCP: search messages, and reply to an earlier message of the session group

## Problem

A member who can't find an earlier message in the session's group can't have Claude point at it: Claude's posts quote only the turn's prompt, `reply` sends only files, and Claude finds an earlier message only in its context or by paging `receive` history. The turn's opening message quotes the prompt also while the prompt is the group's last message.

## Rule

- `search {text, chat?, limit?, before?}` returns the newest messages of a chat whose text contains `text`, oldest first:
  - `chat` is checked as for `receive`; without `chat`, the session's group;
  - `before`, an item ID of the chat: only older matches; the search continues with the oldest item returned. An item that the chat does not have is refused: `before: CHAT has no item N.`;
  - the core's search, `/_get chat CHAT count=100 search=TEXT`, or `before=BEFORE count=100` with `before`, then pages of `before=ITEM count=100`, which compares `LOWER(item_text)` with `LIKE '%' || LOWER(TEXT) || '%'`;
  - of the items found, the newest `limit` messages, 20 by default, not deleted: pages are read until `limit` messages, the chat's start or 10 pages;
  - each with `item`, `from`, `time` and the first line of its text;
  - no action, no approval, nothing marked read.
- `reply` sends `text`, or `file` with `text` as its caption; `text` is required without `file`.
- With `reply_to`, an item of the session's group, `reply` quotes that message, read and checked as for `reply_to` of `send`.
- `reply_to` of a deleted message is refused, in `send` and `reply`: `reply_to: item N in CHAT is deleted.`
- The descriptions of `search` and `reply` and the channel instructions: when someone in the group can't find an earlier message, find it with `search` and reply to it; when the message is not among the results, search again with `before` set to the oldest item returned.
- The opening message of a turn, an answer posted without one, and the refusal note of that answer quote the prompt only when the group's last item, read at their send, is another item. A prompt that is still the group's last item is answered without a quote; a failed read quotes the prompt, as before.
- The core of the locked `simplex-chat` 7.1.4, `core-7.1.4.0`, has the search: at tag v7.1.4, the `/_get chat` parser of `Commands.hs` takes ` search=`, and `getChatItemIDs` of `Store/Messages.hs` applies it with `last` and `before`.

```mermaid
sequenceDiagram
  participant C as Claude
  participant S as Session server
  participant H as Hub
  participant G as Session group
  C->>S: search {text, before?}
  S->>H: /call search
  H->>G: /_get chat #G count=100 search=TEXT, or before=BEFORE count=100
  loop until limit messages, the chat's start or 10 pages
    H->>G: /_get chat #G before=OLDEST count=100 search=TEXT
  end
  H-->>C: {messages: item, from, time, first line}
  opt the message is not among them
    C->>S: search {text, before: the oldest item returned}
  end
  C->>S: reply {text, file?, reply_to: item}
  S->>H: /call reply
  H->>G: the quote of reply_to, as for send; a deleted message refused
  H->>G: send text or file, quoting reply_to
  H-->>C: {item}
```

```mermaid
flowchart LR
  P[opening message of a member's prompt, an answer without one, or its refusal note] --> F{the quote fits}
  F -->|no| N[no quote]
  F -->|yes| R[read the group's last item at the send]
  R -->|the prompt| N
  R -->|another item, or a failed read| Q[quotes the prompt]
```

## Changes

- `src/tools.ts`: `search`, with `SearchInput`, `searchSchema` with `before`, `searchOutput`, `searchDescription`, `searchLimit` and `AgentTools.search`; `replyTool` with `text` and `reply_to`; `AgentTools.reply`, which reads the group only for a file, and `sendReply`, in place of `sendFile`; `quotedItem` refuses a deleted message; `instructions`.
- `src/messages.ts`: `getChat` with an optional search; `matchingItems`, before an item or from the chat's end.
- `src/hub.ts`: `Session.promptQuote`, for `openTurn`, `postAnswer` and the refusal of its post; `lastItemId`, for `promptQuote` and `postFailure`, in place of `lineFollowed`.
- `src/session.ts`: `channelInstructions`.
- `spec/api.md` 1.10, `spec/architecture.md`, `spec/flows.md`, `spec/README.md`, `REFERENCE.md`, `TESTING.md` check 21.

## Tests

`test/unit/sessions.test.ts`:
- `search` in the session group without `chat`, past an event and a deleted message, with `limit`, in a chat of the session, and refused for a chat of another session, the session's group and the Main group.
- `search` past 120 matching events, and not past 10 pages.
- `search` with `before` set to the oldest item returned, past more matching step lines than `limit`, and refused for an item that the chat does not have.
- `reply` with text alone, with `reply_to`, with a file and `reply_to`, and refused for an item that the group does not have, an event and a deleted message.
- The opening message without a quote while the prompt or the reacted message is the group's last item, with it once another item follows, and with it when the read fails.
- An answer without an opening message, and the refusal note of such an answer, without a quote while the prompt is the group's last item, and with it once another item follows.

`test/unit/messages.test.ts`: a failed read of a download's message, by `sendChatCmd`.

`test/unit/session.test.ts`, `tools.test.ts`, `http.test.ts`, `test/e2e/mcp.test.ts`, `launch.test.ts`: the tool lists with `search`; the description of `reply` and the channel instructions.

`test/e2e/service.test.ts`: `search` of the session group by the real core and `reply` to a message found; the answers to prompts that were the group's last messages without a quote.
