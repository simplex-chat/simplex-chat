# Sign in from the chat

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

When a Claude Code session reaches its usage limit or its sign-in is refused, its owner has to go to the computer to sign in with another account, and the stop line in the session's group does not link to more usage.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An owner of a session's group, away from the computer, when the session stops at a usage limit | Signs Claude Code in to another account from the phone, and the session continues after a message |
| U2 | An owner, when Claude Code's sign-in is refused | Signs in again from the phone |
| U3 | An owner, at a usage limit | Opens the page of more usage from the stop line |
| U4 | An admin or a member of a session's group | Can't change the account that the sessions use |

## 3. Product surface

| Where | What |
|---|---|
| A session's group | `/login`, from its command menu or typed |
| The reply to `/login` | a sign-in link and the sessions that switch; the link message turns into the result |
| The owner's code | moderated at once: marked deleted, its text kept in the chat databases |
| The stop line at a usage limit | a link to more usage and `/login`; while Claude Code shows its usage menu, that it waits for Esc in the terminal |
| The stop line at a refused sign-in | `/login` |

The texts are in [questions.md](questions.md), Q7.

## 4. Flows

```mermaid
sequenceDiagram
  participant O as Owner
  participant G as Session group
  participant P as Plugin service
  participant L as claude auth login
  participant W as claude.ai, on the phone
  O->>G: /login
  G->>P: the command
  P->>L: start, with the session's config folder
  L-->>P: the sign-in link
  P->>G: 🔑 link, and the sessions that switch
  O->>W: open the link, sign in
  W-->>O: the code
  O->>G: the code
  P->>G: moderate the code's message
  P->>L: the code
  L-->>P: signed in, or refused
  P->>G: the link message turns into the result, at the end
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U4) | Only owners of a session's group start a sign-in. |
| R2 (U1, U2) | The code is taken only from the owner who started the sign-in, in that group, when the message is exactly the code of that link. Its message is moderated at once: it is marked deleted, its text stays in the chat databases, and a quote of it can be passed to Claude. The code is useless without the verifier of that sign-in's process, which uses it at once. |
| R3 (U1, U2) | One sign-in at a time. A new `/login` replaces a sign-in that waits for its code; while a code is checked, a new `/login` is refused. |
| R4 (U1) | The sign-in is Claude Code's own `claude auth login`, with the session's config folder. Every Claude Code session of that folder uses the new account from its next request; the reply names the running sessions of the folder. |
| R5 (U1, U2) | Without a code in 10 minutes, or without a result 1 minute after the code, the sign-in ends. |
| R6 (U1, U2) | The link message turns into the result and moves to the end. |
| R7 (U3) | The stop line at a usage limit links to more usage: the organization's page for Team and Enterprise accounts, the personal page otherwise. While Claude Code shows its usage menu, the line says that the menu waits for Esc in the terminal. |
| R8 (U2) | The stop line at a refused sign-in points to `/login`. |
| R9 (U1) | `/login` is in the command menu of session groups. |
| R10 (U1) | No browser opens on the computer. |

## 6. System design

```mermaid
flowchart LR
  SS["Session server<br>(Claude Code's MCP server)"] -- "/session: config folder" --> SV
  subgraph SV["Plugin service"]
    H["Session: /login, the code, the result"]
    S["SignIn: the process and its output"]
  end
  H --> S
  S -- "spawn, stdin" --> L["claude auth login"]
  L -- "credentials, account" --> CF["Claude Code's config folder"]
  CF -- "read at the next request" --> CC["Claude Code sessions of the folder"]
  H -- "post, update, moderate" --> G["Session group"]
```

## 7. Core types

```ts
interface SessionRequest {
  configDir?: string
}

type SignInEnd = {outcome: "signedIn"} | {outcome: "failed"; error: string} | {outcome: "exited"; exit: string} | {outcome: "missing"}
```
