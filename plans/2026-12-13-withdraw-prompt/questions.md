# Withdraw a prompt: open questions

Q2, Q5, Q4 and Q8 are answered: D2, D3 and D4. Q1 and Q3 came back with notes; Q7 answers them. Q6 is withdrawn.

## What Claude Code 2.1.311 allows

Offsets are bytes in `/usr/local/bin/claude` 2.1.311.

- A channel message goes into Claude Code's queue at once, with no hook and no ID (276064320).
- Nothing outside Claude Code removes a queued prompt:
  - the channel has no such message;
  - the hooks module interface has no queue;
  - its `session.receive` covers no channel messages;
  - removal is reached only from the terminal, the SDK host and Remote Control's cancel by ID (275915706).
- The earliest point is the handover: before Claude reads a queued prompt, Claude Code runs the prompt hooks on it, at a turn's start and at each step. A hook's drop removes it from the queue (257320885, 249027924).
- A hooks module can stop the running turn, its running tools included, as Esc does (252391607, 275894116).
- Background agents get their own abort, not the turn's (253129016, 256787648), and Esc keeps them (274832197).
- A plugin ships a hooks module beside its hooks (239332000). Claude Code calls that interface early access: it changes between releases.

The plugin today:

- A deletion reaches the session, which only clears a goal whose message was deleted ([hub.ts:1065](../../packages/simplex-chat-mcp/src/hub.ts#L1065)).
- A message deleted for everyone is removed while the group's preference "Delete for everyone" is on, and marked deleted otherwise ([Subscriber.hs:2590](../../src/Simplex/Chat/Library/Subscriber.hs#L2590)). Session groups are created without it ([hub.ts:2074](../../packages/simplex-chat-mcp/src/hub.ts#L2074)), so it is off by default ([Preferences.hs:606](../../src/Simplex/Chat/Types/Preferences.hs#L606)); owners can turn it on.

## Q7. The design

Open: the design that answers the notes of Q1 and Q3. D2: only the newest prompt. D4: Claude replies only when it had the prompt.

| Case | Design |
|---|---|
| Not read yet | The plugin holds nothing: every prompt goes to Claude Code at once, as today. Claude Code drops the withdrawn one at the step or turn that would pass it to Claude. |
| Claude works on it | Claude Code stops the turn at once, as Esc does: running commands and foreground subagents stop; background agents keep running. Then Claude is told, and says what it stopped. |
| Claude answered it | Claude is told at once and confirms in short. |

Consequences:
- A new part, a hooks module of the plugin inside Claude Code, on an early-access interface of Claude Code.
- Claude Code without hooks modules: Claude is only told.
- When the plugin's service is down, its deletions are not seen, as today. When the session server is down, the check fails and the prompt reaches Claude.
- A withdrawn prompt that starts a turn with others drops them too; the plugin passes them again.
- A stopped turn stops work on other prompts in it too.

| Option | Consequences |
|---|---|
| A. Confirm | Built as above. |
| B. Change, with a note | Shown again before the build. |

Recommendation: A.
