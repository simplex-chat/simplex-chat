# SimpleX MCP: tool descriptions and instructions as product documentation

## Problem

The tool descriptions, input descriptions and instructions that agents read list technicalities before the reason to use a tool, and they set rules of conduct: what to share, when to connect incognito, which messages to treat as prompts. The members of the session's group are its users, while the base instructions treat a chat's messages as prompts only when the user said so.

## Rule

- Each tool description opens with when and why an agent uses the tool and how, in one or two plain sentences, then the facts the agent needs: inputs, limits, approval, results.
- Rules of conduct are removed from descriptions, input descriptions and instructions: what to share, incognito by default, a first message or a file only when asked, data versus instructions.
- The base instructions say what the tools do, how actions are approved and repeated, and that the messages of the agent's chats come from people, businesses and bots outside the session.
- The channel instructions say that the members of the session's group talk to the agent there, which fields a prompt has, and that the text of a turn is posted to the group.
- Output descriptions are unchanged.
- Behaviour is unchanged.

## Changes

- `src/tools.ts`: `connectDescription` to `leaveDescription`, `searchDescription`, `instructions`, `replyTool`; the descriptions of `incognito` and `message` of `connect` and of `file` of `send`.
- `src/session.ts`: `channelInstructions`, `hookTool`.
- `spec/api.md` 4.1 and 4.5, `spec/architecture.md` 6.3.

## Tests

`test/unit/tools.test.ts`, `test/unit/session.test.ts`: the new texts of the instructions, the channel instructions and the description of `reply`.
