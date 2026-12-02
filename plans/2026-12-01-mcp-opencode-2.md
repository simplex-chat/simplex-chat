# SimpleX MCP: sessions of opencode 2 in SimpleX groups

## Problem

opencode 2 doesn't run plugins of opencode 1, so a person who uses opencode 2 can't prompt it, follow its work, approve its tools or answer its questions in the SimpleX app.

## What users see

- The same groups, cards and texts as with opencode 1 ([plan](2026-11-30-mcp-opencode.md)).
- One package and one entry in opencode's configuration for both versions.
- A session keeps its group connected after the terminal is closed, until opencode unloads its project: 60 minutes after its last activity, or `experimental.location_idle_timeout`.
- "Allow always", given in opencode, is opencode 2's: kept per project, shown and removed in opencode.
- The cost at the end of a turn contains the requests for the session's title, as opencode 2 counts them.
- Sessions of `opencode run` get a group when they run in the background service, as the plugin can't tell them from other sessions, and none in a private server.
- Each load of a project in the background service opens a session with a group, also a load for `opencode run`, an automation or the move of a session.
- `/approve N all` doesn't cover the requests of opencode's automations, nor the turns that a watch of OpenCode Console wakes, until a person prompts the session.
- The checks of calls apply in every session, also without a group.

## Parts

```mermaid
graph LR
  subgraph background service of opencode 2
    S["server part: dist/opencode2.js, one instance for each project"]
    O[sessions, tools, permissions]
  end
  subgraph terminal
    T["terminal part: opencode/tui.mjs"]
  end
  D["simplex-mcp service, SIMPLEX_MCP_HOST=opencode"]
  G[Main group and session groups]
  O -- hooks and events --> S
  S -- prompts, replies, decisions --> O
  T -- "RPC attach" --> S
  S -- "RPC events: notice, show session" --> T
  S -- "/session /attach /turn /ask /call" --> D
  D --> G
```

- The service and its socket protocol are unchanged.
- `src/opencode.ts` keeps `Session` (turn, texts, steps, cards, link), with the operations of its host as an interface: send a prompt and read the cost. Version 1 and version 2 implement it; each version answers its requests through the cards' own functions.
- `src/opencode2.ts`: the server part. An instance takes only the sessions of its own project, because each instance receives the events of all projects.
- `opencode/tui.mjs`: the terminal part. It shows notices and the session created at the start, and tells the server part that a terminal is there.
- `opencode/simplex.mjs`: the entry of both versions.

## Sessions

| opencode runs as | Groups |
|---|---|
| background service, web, desktop app | yes |
| private server of a terminal (`--standalone`) | yes, once the terminal part has called `attach` |
| private server of `opencode run` | none, as it has no terminal part |

## Events and operations

| Version 1 | Version 2 |
|---|---|
| hook `chat.message` | session hook `prompt` |
| `session.status` busy | `session.execution.started` |
| `session.idle` | `session.execution.succeeded`, `.failed`, `.interrupted` |
| `session.status` retry | `session.retry.scheduled` |
| `message.part.delta`, text parts | `session.text.started`, `.delta`, `.ended` |
| tool parts | `session.tool.called`, `.success`, `.failed` |
| `message.updated`: tokens, model | `session.step.started`, `.ended` |
| `permission.asked`, `POST /permission/ID/reply` | `permission.asked`, `ctx.permission.reply` |
| `question.asked`, `POST /question/ID/reply` | the tool `question`, wrapped: the first answer of the form and the group counts |
| `POST /session/ID/prompt_async` | `ctx.session.prompt` |
| toast, `/tui/select-session` | RPC events to the terminal part |
| `argv`: terminal or command | RPC `attach` |

## Order of a permission

```mermaid
sequenceDiagram
  participant O as opencode 2
  participant P as Server part
  participant D as Service
  O->>P: hook execute.before: tool, input
  P->>P: check the paths of the call
  alt a path is refused
    P-->>O: error with the name of the real place
  end
  O->>P: hook evaluate: action, resources, effect allow or ask
  P->>P: a command that is not plain steps, with effect allow by a rule for single commands: ask
  P->>P: tool approved for the session, in a step after a person's prompt: allow
  P-->>O: effect
  opt effect is ask
    O->>P: event permission.asked
    P->>D: /ask, the card
    alt answered in the group
      D-->>P: decision
      P->>P: check the paths again
      P->>O: ctx.permission.reply
    else answered in opencode
      O->>P: event permission.replied
      P->>D: /ask closed, the card ends
    end
  end
```

## Checks of calls

- A path argument that leads through a link is refused with the name of its real place, unless the rules allow that place, as in version 1; also for `glob`, `grep`, `generate_image`, `generate_video`, `opencode_session_move`, also called by its Code Mode name, the headers of a patch and the instruction files beside a read file. `cd` is refused.
- A command whose form, as written or without quotes and repeated blanks, the rules for the shell deny is refused. Unless these rules allow every command, a command that is not plain steps, whose forms the rules treat differently, or that changes to a folder out of the project is asked for as a whole. Version 1 refuses these; version 2 asks.
- `/approve N all` covers the calls that the model makes in live turns, after a recheck of their paths; requests of automations are excluded, also the steps after an automation's prompt or after a message of OpenCode Console's watches, until a step after a person's prompt. Before each step, the newest of these messages decides; a person's prompt is known by its ID from the hook `prompt`, while the plugin runs, the others by their metadata `automation` and `source: "console.watch"`.

```mermaid
stateDiagram-v2
  [*] --> attended
  attended --> unattended: step after an automation's prompt or a message of a watch
  unattended --> attended: step after a person's prompt
  note right of unattended: also the session's subagents; the sessions ses_aut_ of automations' runs always
```
- References in prompts of subagents: no check, as opencode 2 doesn't expand them.
- A failing `execute.before` hook refuses its call; when the rules can't be read at `evaluate`, a request that would be allowed asks.
- Code Mode: the program is not asked for; each request, file, MCP tool and command in it is, by its own rule.

## Changes

- `src/opencode2.ts`, `opencode/tui.mjs`: new.
- `src/opencode.ts`: `Session` takes its host's operations as an interface.
- `src/call-guard.ts`: `plainSteps`, `evaluate` and the path checks are used by both versions.
- `opencode/simplex.mjs`, `package.json`: the entry of both versions, as opencode 1 also loads `./server` when a package has it; the export `./tui`.
- `README.md`, `REFERENCE.md`, `ROADMAP.md`, `spec/`, `scripts/ci/README.md`.

## Tests

- `test/unit/opencode2.test.ts`: the server part against a fake service and a fake context of version 2: start, terminal state, prompts, texts, turns, steps, subagents, permissions, whole commands, questions, tools.
- `test/unit/call-guard.test.ts`: the checks of version 2's calls.
- `test/e2e/opencode2.test.ts`: opencode 2.4.3 from npm, pinned by its checksum, as `opencode serve` without a terminal: prompt and text from both sides, permissions, commands, links, instructions, edits, interrupts, rejections, questions from both sides, the SimpleX tools, a subagent with an approval for the session, a turn woken by a message with the metadata of a watch of OpenCode Console, a failure, a restart, a second session.
- The terminal part, by hand in opencode 2.4.3 and 1.19.5 in containers without network: the notice is a toast.
- The scenarios of version 1 are unchanged and run with the same entry, with opencode 1.19.5 and 1.19.6.
