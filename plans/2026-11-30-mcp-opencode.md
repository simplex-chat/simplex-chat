# SimpleX MCP: opencode sessions in SimpleX groups

## Problem

A person who runs opencode can't prompt it, follow its work, approve its tools or answer its questions in the SimpleX app. The plugin gives these only to Claude Code sessions.

## What users see

- Each opencode session has its own group in the Main group "opencode Control", as a Claude Code session has in "Claude Control".
- Prompts sent in the group run in the session. Prompts typed in opencode are posted there by `User`.
- The agent's text is posted as it is written, with one line for each step, a message for each subagent, and the end line of each turn.
- The end line shows the accumulated cost of the session with its subagents, from opencode, in place of the limits of a plan.
- A permission request of opencode is a card: `/approve N`, `/approve N all`, `/reject N`.
- A question of opencode is a card: one tap for one of its options, or a reply in the person's own words.
- The first answer applies, in opencode or in the group; the card ends when opencode is answered first.
- The agent has the seven SimpleX tools and `reply`.

## Parts

```mermaid
graph LR
  subgraph opencode process
    P["plugin opencode/simplex.mjs, dist/opencode.js"]
    O[opencode server]
  end
  S["simplex-mcp service, SIMPLEX_MCP_HOST=opencode"]
  G[Main group and session groups]
  O -- hooks and events --> P
  P -- prompts, replies to permissions and questions --> O
  P -- "/session /attach /turn /ask /call" --> S
  S --> G
```

- The plugin runs in opencode's process and is the only new client of the service; the socket protocol gets one field, `host` of `/status`.
- The service of opencode has its own data folder, `~/.simplex-mcp-opencode`, so one computer can run both.
- The names shown in the groups, the profile and the Main group come from the service's host (`src/host.ts`).

## Sessions

- Session ID of the service: a UUID from the SHA-256 of opencode's session ID.
- A subagent's session has no group; its steps and permission requests are shown in the group of the session that started it.
- A group is opened when a session is created, when it gets a prompt, and at the start of opencode for the newest session of the project that has a group. Without such a session, the plugin creates one, so that the first prompt can come from the group, and shows it in the terminal interface 2 s later, unless a session was prompted or created before.
- Prompts of the group run with the session's agent, model and variant.
- Only the terminal interface, `opencode serve` and `opencode web` open groups; `opencode run` and the other commands open none.
- An opencode process can have several sessions. For this host the service doesn't map the sessions of one process to one session.

## Order of a turn

```mermaid
sequenceDiagram
  participant G as Session group
  participant D as Service
  participant P as Plugin
  participant O as opencode
  G->>D: message of a member
  D->>P: /attach line: prompt
  P->>O: POST /session/ID/prompt_async, the prompt in a channel tag
  O->>P: hook chat.message
  P->>D: /turn prompt
  O->>P: events message.part.updated, message.part.delta
  P->>D: /turn text, step, agent
  O->>P: event permission.asked or question.asked
  alt tool approved for the session
    P->>O: POST /permission/ID/reply once
  else
    P->>D: /ask
    alt answered in the group
      D-->>P: decision
      P->>O: POST /permission/ID/reply, /question/ID/reply or /question/ID/reject
    else answered in opencode
      O->>P: event permission.replied, question.replied or question.rejected
      P->>D: /ask closed, the card ends
    end
  end
  O->>P: event session.idle
  P->>D: /turn answer, with the usage
```

## Security

- The rights in a group are those of Claude Code sessions: admins and owners approve and answer, other members prompt.
- A rejected permission is passed to opencode with the refusal, so the turn goes on without the tool. opencode then rejects the other pending permissions of that session.
- An approval with `all` is kept by the service for the session, as for Claude Code, and is applied by the plugin. opencode's own rules apply first: a tool that its configuration denies never asks.
- The link of the Main group is never passed to the model; `SIMPLEX_MCP_HOST=opencode simplex-mcp link` prints it in a terminal.
- A client refuses the service of another host, and leaves it running.
- Files of both hosts' data folders are not sent.
- The card of a permission shows the command, the file, the folders or the fields of the call's input.
- The variable `SIMPLEX_MCP_HOST` is set only in the service's environment, so that a Claude Code started from opencode uses its own service.

## Changes

- `src/host.ts`: the names and rules of the two hosts.
- `src/opencode.ts`, `opencode/simplex.mjs`: the plugin.
- `src/hub.ts`, `src/service.ts`, `src/control.ts`, `src/main-group.ts`, `src/config.ts`, `src/owner.ts`, `src/paths.ts`: names and data folder of the host; no wait for Claude Code's permission relay, and no mapping of a process to one session, for opencode.
- `src/client.ts`: the service is started with the environment that the caller gives, by Node.js when the caller runs in another runtime.
- `src/client.ts`, `src/protocol.ts`, `src/service.ts`: the check of the service's host.
- `src/session.ts`, `src/hook.ts`, `src/tools.ts`: exports used by the plugin.
- `src/log.ts`: errors written to `service.log` in opencode.
- `src/tools.ts`: the data folders of both hosts among the refused files.
- `package.json`: `main` and `files`.
- `README.md`, `REFERENCE.md`, `ROADMAP.md`, `spec/`.

## Tests

- `test/unit/opencode.test.ts`: prompts, texts, steps, subagents, permissions, questions, answers, failures, approved tools, the start, against a fake service and a fake opencode client.
- `test/unit/host.test.ts`: the names of both hosts.
- `test/e2e/opencode.test.ts`: prompts, steps, permissions, questions, a subagent, the SimpleX tools, a failure and a restart with opencode 1.19.5, the service and a local smp-server. The test downloads opencode by its checksum; `OPENCODE` names another executable.
