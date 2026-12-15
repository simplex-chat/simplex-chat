# Session cards: specification

Part 3 of the plan.

## 1. Types

```ts
// src/main-group.ts
export interface BoardSession {
  session: number
  running: boolean
  emoji: string
  working: boolean
  attention: boolean
  text: string
}

// src/hub.ts
class Session {
  boardSession(sessions: Session[]): BoardSession
  private details(goal: string | undefined, week: string[]): string
}
```

`BoardSession` loses `account` and `limits`.
`boardSession` takes the sessions of the render, the session itself included.

## 2. Flows

```mermaid
sequenceDiagram
  participant H as Hub.showSessions
  participant S as Session N
  participant M as MainGroup
  H->>H: the sessions, by number
  H->>S: boardSession(sessions)
  S->>S: the newest limits among the sessions of its account
  S->>S: the text: state, title, recap, then the small lines
  S->>H: BoardSession
  H->>M: showBoard(the BoardSession of each session)
  M->>M: edits the messages whose text changed
```

## 3. Changes by module

`src/hub.ts`:
- `Session.boardSession(sessions)`:
  - the title is `**TITLE**`, as typed when it contains `*`;
  - the week is that of the newest `limits` among the sessions with the session's account,
    starting from the session's own, and the session's own without a known account;
  - the lines, each left out when unknown or empty:
    - the state;
    - the title;
    - the recap;
    - `agentsLine`, through `small`;
    - `details` with `weekParts` of that week, through `small`.
- `Session.details(goal, week)`: the week parts follow the account.
- `Session.describe`: `details` without week parts, so the short description stays as before.
- `Hub.showSessions`: passes the sorted sessions to each `boardSession`.

`src/main-group.ts`:
- `summaryText`: the first line only, as before the usage lines.
- `usageLines` and the fields `account` and `limits` of `BoardSession` are removed.

Docs:
- `spec/api.md`, section "Main group": the lines of a message, and the summary.
- `spec/architecture.md`: the rows of `Session.boardSession` and `details`.
- `spec/flows.md`, flow 38: the board's messages in place of the summary.
- `REFERENCE.md`: the board's example and its lines.
- `TESTING.md`: the unit and end-to-end tests, and the manual check of the usage.

## 4. Tests

In `test/unit/sessions.test.ts`:
- R1: "shows a session's message as its state, its title in bold, its recap, …":
  the whole text with its marks.
- R1: the tests of the goal, the agents and the stall: the details and the agents line in small print.
- R2 and R3: "shows the weekly usage in each session's message after the account, …":
  - the newest report of the account's sessions;
  - none without a report.
- R4: the same test: the summary `3 sessions ▶️ ▶️ ▶️`.
- R5: the same test:
  - a report with the same text edits nothing;
  - a new week edits only its account's message.

In `test/e2e/service.test.ts`, the Main group test:
- R1: the core parses the agents line as small print.

## 5. Order of work

One pull request, on the branch of the board's edits, `ep/plugin-load`.
Master is merged in once that branch is merged.
