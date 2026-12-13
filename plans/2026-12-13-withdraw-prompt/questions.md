# Withdraw a prompt: open questions

D1 is the request: a member who deletes their latest prompt withdraws it, and Claude knows it. Q1 to Q5 are merged into Q6, the proposed design.

Today, the core reports a deletion for everyone as `chatItemsDeleted` ([Subscriber.hs:2497](../../src/Simplex/Chat/Library/Subscriber.hs#L2497), [2508](../../src/Simplex/Chat/Library/Subscriber.hs#L2508), [2597](../../src/Simplex/Chat/Library/Subscriber.hs#L2597)). The plugin routes it to the session ([hub.ts:2096](../../packages/simplex-chat-mcp/src/hub.ts#L2096)), which only clears a goal whose message was deleted ([hub.ts:1065](../../packages/simplex-chat-mcp/src/hub.ts#L1065)). Nothing reaches Claude. An edited prompt does reach Claude, with `edited="true"` ([hub.ts:798](../../packages/simplex-chat-mcp/src/hub.ts#L798), [session.ts:274](../../packages/simplex-chat-mcp/src/session.ts#L274)). A deletion for oneself stays on that device ([Commands.hs:941](../../src/Simplex/Chat/Library/Commands.hs#L941)).

Claude Code 2.1.311 queues each channel message as a prompt. While Claude works, it passes queued prompts to Claude at Claude's next step, after the running tool calls end, or at the next turn; when Claude is idle, at once. It runs the UserPromptSubmit hooks on each before Claude reads it, at a turn start and at a step, and a hook's block drops that prompt. Several queued prompts can start one turn together: the plugin already finds several of its messages in one turn's prompt ([hub.ts:1809](../../packages/simplex-chat-mcp/src/hub.ts#L1809)). Claude Code's channel has three messages: a prompt, and the request and answer of a tool's permission; none removes a queued prompt or stops a turn. The plugin's UserPromptSubmit hook runs in the background today ([hooks.json:11](../../packages/simplex-chat-mcp/hooks/hooks.json#L11)).

## Q6. The design

Open: the design as a whole. Proposed:

| Part | Design | Merged |
|---|---|---|
| Not read yet | It never reaches Claude: the plugin's prompt hook drops it, and Claude Code waits for that hook's local answer before every prompt. Its file is deleted from the session's folder. A prompt that starts a turn together with it is passed again, after the prompts queued since. The group shows `↩️ Withdrawn before Claude read it.`, in small print and silent. | Q1, Q4 |
| Already read | Claude is told at once. While Claude works, it stops that work at its next step and says so; a running command finishes first. After the answer, Claude confirms in short, in a turn of its own. | Q3 |
| What counts | Any prompt deleted for everyone by its sender, or moderated. The plugin checks no role: the core accepts a moderation only from a moderator or a higher role, not below the sender's role ([Subscriber.hs:2567](../../src/Simplex/Chat/Library/Subscriber.hs#L2567)). The goal's message as well: the goal is cleared, as today, and Claude is told. A removed reaction stays as today: Claude is not told. | Q2 |
| What stays | Claude's earlier posts; one that replied to the prompt keeps its quote, as SimpleX does not change a quote. | Q4 |
| A detail | A deletion while the session's Claude Code does not run is not passed to Claude; after `claude --resume`, Claude still has the prompt. | Q5 |

| Option | Consequences |
|---|---|
| A. Confirm | The design is built as proposed. |
| B. Change, with a note | The changed parts are shown again before the build. |

Recommendation: A.

The main alternatives, for a change:
- Not read yet: the prompt reaches Claude marked withdrawn; a secret sent by mistake then reaches Claude.
- Already read: Claude Code stops the turn at once, as Esc does, through a hooks module, an early-access interface of Claude Code; work on the other prompts of that turn stops too.
- Already read: Claude is told with the next message in the group; until then, a goal's reminder can still act on the prompt.
- What counts: moderation by admins and owners only, deletions by the sender only, or the sender's newest prompt only.
- The group: no line for a prompt Claude never read.
- A detail: the withdrawal is kept and passed when the session's Claude Code runs again.
