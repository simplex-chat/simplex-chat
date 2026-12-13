# Withdraw a prompt: open questions

Q2 and Q5 are answered: D2 and D3. Q1, Q3 and Q4 came back with notes; Q7 and Q8 answer them. Q6 is withdrawn.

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
- The group shows no read state of a prompt.
- A deleted message shows "marked deleted" to every member, because session groups keep full deletion off ([hub.ts:2074](../../packages/simplex-chat-mcp/src/hub.ts#L2074), [Preferences.hs:606](../../src/Simplex/Chat/Types/Preferences.hs#L606), [Subscriber.hs:2587](../../src/Simplex/Chat/Library/Subscriber.hs#L2587)).
- The plugin marks only its own messages unread, by moving them as new ([hub.ts:1743](../../packages/simplex-chat-mcp/src/hub.ts#L1743)); it can't change a member's message.

## Q7. The design

Open: the design that answers the notes of Q1 and Q3. D2: only the newest prompt.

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

## Q8. What the group shows

Open: the note of Q4. A deleted prompt already shows "marked deleted" to every member.

| Option | Consequences |
|---|---|
| A. "marked deleted" alone | No post of the plugin. Claude's answer confirms when it had read the prompt. |
| B. Also `↩️ Withdrawn before Claude read it.` for a dropped prompt | A small silent post; members see that Claude never read it. |

Recommendation: A.
