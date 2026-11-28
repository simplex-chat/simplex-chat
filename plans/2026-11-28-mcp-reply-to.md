# SimpleX MCP: reply to an earlier message of the session group

## Problem

A member who can't find an earlier message in the session's group can't have Claude point at it: Claude's posts quote only the turn's prompt, and `reply` sends only files. The turn's opening message quotes the prompt also while the prompt is the group's last message.

## Rule

- `reply` sends `text`, or `file` with `text` as its caption; `text` is required without `file`.
- With `reply_to_text`, the message replies to the newest message of the session group whose text contains that fragment:
  - the core's search, `/_get chat #G count=100 search=FRAGMENT`, which compares `LOWER(item_text)` with `LIKE '%' || LOWER(FRAGMENT) || '%'`;
  - of the items found, the newest message that is not deleted.
- No such message: the tool error `reply_to_text: no message of the group of this session has the text "FRAGMENT".`
- The tool's description and the channel instructions: when someone in the group can't find an earlier message, reply to it.
- The opening message of a turn quotes the prompt only when the group's last item, read at the turn's start, is another item. A prompt that is still the group's last item is answered without a quote; a failed read quotes the prompt, as before.
- The core of the locked `simplex-chat` 7.1.4, `core-7.1.4.0`, has the search: v7.1.4 Commands.hs:6755 parses ` search=`, and Messages.hs:1610 applies it.

```mermaid
sequenceDiagram
  participant C as Claude
  participant S as Session server
  participant H as Hub
  participant G as Session group
  C->>S: reply {text, file?, reply_to_text?}
  S->>H: /call reply
  opt reply_to_text
    H->>G: /_get chat #G count=100 search=FRAGMENT
    alt a message found
      H->>H: the newest message found, not deleted
    else none
      H-->>C: tool error: no message has the text
    end
  end
  H->>G: send text or file, quoting the found message
  H-->>C: {item}
```

```mermaid
flowchart LR
  P[prompt of a member starts a turn] --> R[read the group's last item]
  R -->|the prompt| N[opening message without a quote]
  R -->|another item, or a failed read| Q[opening message quotes the prompt]
```

## Changes

- `src/tools.ts`: `replyTool` with `text` and `reply_to_text`; `AgentTools.reply`, `repliedItem`, which reads the quote by `quotedItem`, and `sendReply`, in place of `sendFile`.
- `src/messages.ts`: `searchChat`.
- `src/hub.ts`: `Session.openTurn` reads `lastItem`; `postFailure` reads `lastItem` in place of `lineFollowed`.
- `src/session.ts`: `channelInstructions`.
- `spec/api.md`, `spec/architecture.md`, `spec/flows.md`, `REFERENCE.md`, `TESTING.md` check 21.

## Tests

`test/unit/sessions.test.ts`:
- `reply` with text alone, and with `reply_to_text`, quoting the newest message found, past a newer event and a deleted message.
- `reply_to_text` without a message: the tool error, nothing sent.
- The opening message without a quote while the prompt is the group's last item, and with it once another item follows.

`test/unit/session.test.ts`:
- The description of `reply` and the channel instructions tell to reply to a message that someone can't find.
</content>
</invoke>
