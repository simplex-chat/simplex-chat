# Sign in from the chat: specification

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

## 1. Types

`protocol.ts`:

```ts
interface SessionRequest {
  configDir?: string
}
```

`configDir` is `CLAUDE_CONFIG_DIR` of the session server as set, and absent when it is unset or empty. It is passed to `claude auth login` unchanged, and the process runs in the session's project folder, so that the sign-in writes where the session reads: Claude Code names its keychain item with a hash of that string, and resolves a relative value in its working folder.

`claude-code.ts`:

```ts
interface SignInLink {
  url: string
  state: string
}

type SignInEnd = {outcome: "signedIn"} | {outcome: "failed"; error: string} | {outcome: "exited"; exit: string} | {outcome: "missing"}

class SignIn {
  readonly link: Promise<SignInLink | undefined>
  readonly ended: Promise<SignInEnd>
  constructor(command: string[], configDir: string | undefined, cwd: string)
  enter(code: string): void
  stop(): void
}

function signInCode(text: string, state: string): string | undefined
```

`hub.ts`:

```ts
interface SignInRun {
  session: Session
  starter: number
  command: number
  process: SignIn
  shown: Promise<void>
  timer?: NodeJS.Timeout
  stage: SignInStage
}

type SignInStage = {kind: "starting"} | {kind: "waiting"; link: number; state: string} | {kind: "checking"; link: number}

class Hub {
  claudeCommand: string[]
  signIn?: SignInRun
  sharing(session: Session): number[]
  endSignIn(run: SignInRun, text: string, asNew: boolean): Promise<void>
}

class Session {
  configDir?: string
  private readonly project: string
  showSignInEnd(run: SignInRun, text: string, asNew: boolean): Promise<void>
}
```

`Hub.endSignIn` is the only end of a run: when the run is current, it unsets `Hub.signIn`, clears the deadline, kills the process and shows the text. The deadline, a replacement, the service's stop and the end of the process call it; the end of the process computes its text first.

## 2. State machines

One sign-in, at most one per service:

| Event | From | To | Posts |
|---|---|---|---|
| `/login` of an owner, the session attached, no sign-in checking a code, the project folder present | | starting; a waiting sign-in ends as replaced | |
| the process prints a URL with `state` | starting | waiting | the link, replying to `/login` |
| the starter's message is exactly `CODE#STATE` in the group | waiting | checking | the message moderated: marked deleted, its text kept |
| the process exits 0 | starting, waiting, checking | ended | signed in |
| the process exits otherwise, with stderr | starting, waiting, checking | ended | refused, with Claude Code's text |
| the process exits otherwise, without stderr | starting, waiting, checking | ended | ended, with the exit code or signal |
| the process can't start | starting | ended | missing |
| 10 min in starting or waiting, 1 min in checking | | ended, the process killed | timed out |
| a new `/login` | starting, waiting | ended, the process killed | replaced |
| the service stops | any | ended, the process killed | service stopped |

The outcome replaces the link's text, as new, except replaced; without a link, or when the update fails, it replies to `/login`.

```
on /login in a session group (one line, no words after it):
  sender User                              -> ignored
  sender not an owner                      -> reply "only owners"
  the session not attached                 -> reply "Session N is not running."
  a sign-in checking a code                -> reply "finishing"
  the project folder missing               -> reply "missing project folder"
  otherwise                                -> end the running sign-in as replaced; start
on a message in the group of a waiting sign-in:
  from its starter, exactly CODE#STATE     -> moderate; write to the process; checking
  otherwise                                -> handled as before
```

## 3. Flows

```mermaid
sequenceDiagram
  participant G as Session group
  participant S as Session (hub)
  participant P as SignIn
  participant L as claude auth login
  participant W as watcher
  G->>S: /login
  S->>P: new SignIn(claudeCommand, configDir, project)
  P->>L: spawn in project: auth login, BROWSER=true, CLAUDE_CONFIG_DIR when set
  P->>W: spawn node killOnClose PID, stdin a pipe from the service
  L-->>P: stdout: the URL
  P-->>S: link {url, state}
  S->>G: link, replying to /login
  G->>S: CODE#STATE from the starter
  S->>G: apiDeleteMemberChatItem
  S->>P: enter(code)
  P->>L: stdin: CODE#STATE, then end
  L-->>P: exit 0
  P->>W: kill
  P-->>S: ended {outcome: signedIn}
  S->>S: read the email of the global config
  S->>G: update the link message as new: signed in
```

## 4. Protocol and API

| Route | Change |
|---|---|
| `POST /session` | the body has `configDir` |

The process: `claude auth login`, from the service's `PATH`, in the session's project folder, with the service's environment, `BROWSER=true` and `CLAUDE_CONFIG_DIR` set to `configDir` or unset. Its stdout is read for the first `https://` URL whose `state` parameter is set; its stderr for the line after `Login failed: `. The code is written as one line, then stdin ends.

The watcher: `node -e killOnClose PID`, its stdin a pipe from the service. At every exit of the service, SIGKILL and crashes included, the kernel closes the pipe, and the watcher kills the process with SIGKILL. The service kills the watcher when the process closes. Claude Code's own end of stdin ends its wait only on a terminal, so the process can't bound itself.

## 5. Changes by module

| Module | Change |
|---|---|
| `src/protocol.ts` | `SessionRequest.configDir` |
| `src/session.ts` | sends `configDir` |
| `src/service.ts` | `SessionLike.configDir`, set at `/session` |
| `src/claude-code.ts` | `SignIn` with its watcher, `SignInLink`, `SignInEnd`, `signInCode`, `loginEnd` |
| `src/hub.ts` | the texts in one block, `signInTexts` and `limitTexts`; `sessionNotRunning`; `/login` and the code in `Session.pass`; `signInCommand`, `showLink`, `enterCode`, `setSignInDeadline`, `signInEndText`, `showSignInEnd`; `Hub.signIn`, `sharing`, `endSignIn`, the end at `Hub.stop` within the wait for the last edits; `failureLine` with the usage page and the keypress |
| `src/control.ts` | `/login` in `sessionCommands` |
| `test/unit/fixtures.ts` | `apiDeleteMemberChatItem` of the fake chat; `until` with a number of tries |
| `spec/api.md`, `spec/architecture.md`, `spec/flows.md` | `/login`, the stop lines, `SignIn`, `configDir`, flow 46 |
| `REFERENCE.md` | `/login` and the stop lines |

## 6. Tests

A fake `claude`, a Node.js script started by `Hub.claudeCommand`, prints a URL, reads the code and exits; the real `claude auth login` is never run.

| Rule | Test |
|---|---|
| R1 | `/login` of an admin gets the refusal and starts no process; of User, nothing; in a session that is not running, `Session N is not running.` |
| R2 | the starter's code is moderated and reaches the process; another member's code and a code with another state are prompts |
| R3 | a second `/login` replaces a waiting sign-in; one during checking is refused |
| R4 | the process runs in the project folder and gets `CLAUDE_CONFIG_DIR` and `BROWSER`, or no `CLAUDE_CONFIG_DIR`; the reply names the running sessions of the folder, not the detached ones |
| R5 | with fake timers: no code 10 min after `/login`, and no result 1 min after the code, each kill the process, timed out |
| R6 | the link message is updated as new to the result; a failure before the link replies to `/login` |
| R7 | the stop line at a usage limit with each usage page, for `claude_team` and `claude_enterprise` each, and with the usage menu |
| R8 | the stop line at a refused sign-in |
| R9 | the session group's command menu has `/login` |
| R10 | the process gets `BROWSER=true` |
| | `/session` sets `configDir`; the session server sends it |
| | the service's stop ends the sign-in and kills its process, and ends within the wait for the last edits while `claude` shows no link and ignores SIGTERM |
| | an exit without a link and without stderr replies with the exit code |
| | a missing project folder gets its reply and starts no process |
| | the watcher kills a process that ignores SIGTERM, with SIGKILL, at the end of its stdin |

## 7. Order of work

One pull request: this plan, then the code, the tests and the specs.
