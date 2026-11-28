# SimpleX MCP: tool descriptions and instructions as product documentation

## Problem

The tool descriptions, input descriptions and instructions that agents read list technicalities before the reason to use a tool, and they set rules of conduct: what to share, when to connect incognito, which messages to treat as prompts. The members of the session's group are its users, while the base instructions treat a chat's messages as prompts only when the user said so.

## Rule

- Each tool description opens with why the tool exists and the agent's stories it serves, in plain narration, then how it works and its limits: inputs, approval in modes requests and host, waiting, results, refusals. It is complete for an agent that has only the tool's definition.
- Rules of conduct are removed from descriptions, input descriptions and instructions: what to share, incognito by default, a first message or a file only when asked, data versus instructions.
- The base instructions say what the tools do, how actions are approved and repeated, and that the messages of the agent's chats come from people, businesses and bots outside the session.
- The channel instructions say that the members of the session's group talk to the agent there, which fields a prompt has, and that the text of a turn is posted to the group.
- Output descriptions are unchanged.
- Behaviour is unchanged.

## Changes

- `src/tools.ts`: `connectDescription` to `leaveDescription`, `searchDescription`, `instructions`, `replyTool`; the descriptions of `target`, `incognito` and `message` of `connect`, of `file` of `send`, and of `file` of `reply`.
- `src/session.ts`: `channelInstructions`, `hookTool`.
- `spec/api.md` 4.1 and 4.5, `spec/architecture.md` 6.3.

## Tests

`test/unit/tools.test.ts`, `test/unit/session.test.ts`: the new texts of the instructions, the channel instructions and the description of `reply`.
