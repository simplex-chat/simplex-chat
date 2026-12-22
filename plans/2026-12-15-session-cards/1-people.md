# Session cards

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Specification: [3-spec.md](3-spec.md)

## 1. Problem

The board of sessions shows the week's usage in its summary, apart from the sessions.
To see a session's usage, the owner matches its account with a line of the summary.
Every line of a session's message is full size, so the less important lines take as much attention as the state.

![Today](images/1-01-today.png)

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An owner who looks at the board to choose where to work | Sees each session's weekly usage beside it |
| U2 | An owner who reads the board on a phone | Reads the state, the title and the recap first |

## 3. Product surface

The Main group of the plugin: each session's message on the board, and the summary.
Rendered by the desktop app, at a phone's width, in both themes:

![The card](images/1-02-card.png)

Measured on these renders:
- the four messages and the summary take 1,012 dp in place of 1,100 dp;
- every line of a message is 22 dp tall, a small one too.

## 4. Principles and rules

- R1 (U2): a session's message has these lines, each only when known:
  - the state, as today;
  - the title, in bold;
  - the recap, full size;
  - the agents line, in small print;
  - the details, in small print, as the last line.
- R2 (U1): the details line has, in this order:
  - the account, also when all sessions use one account;
  - the week's usage, as `week: 35% 2.3d` on the last line of an answer;
  - the model;
  - the effort;
  - the goal state.
- R3 (U1): the week's usage of a message is the newest report among the sessions of its account.
  - So all messages of an account show the same usage.
  - Without a report, as before the first one after a restart, the message has no week's usage.
- R4 (U1): the summary shows the count and the states of the sessions, without usage.
- R5 (U1): a message is edited when its week's usage changes, silently and in place.

## 5. System design

```mermaid
flowchart LR
  H["Hub: every 2 s"] -- "all sessions" --> S["Each session"]
  S -- "the newest report of its account" --> T["Its message's text"]
  T --> M["Main group: edits a changed message"]
```

## 6. Core types

```ts
interface BoardSession {
  session: number
  running: boolean
  emoji: string
  working: boolean
  attention: boolean
  text: string
}
```

The board's messages no longer pass the account and the usage to the Main group: each message's text contains them.
