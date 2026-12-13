# Withdraw a prompt: open questions

D1 is the request: a member who deletes their latest prompt withdraws it, and Claude knows it. Principles first: Q1 and Q2. Then Q3 and Q4, under them, and Q5, a detail.

Today, for every question: the core reports a deletion for everyone as `chatItemsDeleted` ([Subscriber.hs:2497](../../src/Simplex/Chat/Library/Subscriber.hs#L2497), [2508](../../src/Simplex/Chat/Library/Subscriber.hs#L2508), [2597](../../src/Simplex/Chat/Library/Subscriber.hs#L2597)). The plugin routes it to the session ([hub.ts:2096](../../packages/simplex-chat-mcp/src/hub.ts#L2096)), which only clears a goal whose message was deleted ([hub.ts:1065](../../packages/simplex-chat-mcp/src/hub.ts#L1065)). Nothing reaches Claude. An edited prompt does reach Claude, with `edited="true"` ([hub.ts:798](../../packages/simplex-chat-mcp/src/hub.ts#L798), [session.ts:274](../../packages/simplex-chat-mcp/src/session.ts#L274)).

Claude Code 2.1.311 queues each channel message as a prompt. While Claude works, it passes queued prompts to Claude at Claude's next step, after the running tool calls end, or at the next turn; when Claude is idle, at once. It runs the UserPromptSubmit hooks on each before Claude reads it, at a turn start and at a step, and a hook's block drops that prompt. Several queued prompts can start one turn together: the plugin already finds several of its messages in one turn's prompt ([hub.ts:1809](../../packages/simplex-chat-mcp/src/hub.ts#L1809)). Claude Code's channel has three messages: a prompt, and the request and answer of a tool's permission; none removes a queued prompt or stops a turn. The plugin's UserPromptSubmit hook runs in the background today ([hooks.json:11](../../packages/simplex-chat-mcp/hooks/hooks.json#L11)).

## Q1. A prompt deleted before Claude reads it

Open: whether its text may still reach Claude. A member may delete a prompt because it holds a secret sent by mistake.

| Option | Consequences |
|---|---|
| A. It never reaches Claude | The plugin's prompt hook drops it; Claude Code waits for that hook's local answer before every prompt. Its file is deleted from the session's folder. A prompt that starts a turn together with it is passed again, after the prompts queued since. |
| B. It reaches Claude, marked withdrawn | Claude ignores its request; its text, a secret too, reaches Claude and Anthropic. No new hook. |

Recommendation: A.

## Q2. Which deletions withdraw a prompt

Open: whose deletions, and of which prompts. Today a deletion for oneself stays on that device ([Commands.hs:941](../../src/Simplex/Chat/Library/Commands.hs#L941)). A member deletes their own message for everyone within a day by default, or the time the group's preference "Message editing" sets ([Messages.hs:579](../../src/Simplex/Chat/Messages.hs#L579)). Admins and owners moderate other members' messages at any time ([Subscriber.hs:2508](../../src/Simplex/Chat/Library/Subscriber.hs#L2508)).

| Option | Consequences |
|---|---|
| A. Any prompt deleted by its sender, or moderated by an admin or owner | A moderated prompt is withdrawn too. The goal's message as well: the goal is cleared, as today, and Claude is told. A removed reaction stays as today: Claude is not told. |
| B. Any prompt deleted by its sender | A moderated prompt stays with Claude. |
| C. Only the sender's newest prompt | A deleted older prompt stays with Claude. |

Recommendation: A.

## Q3. A prompt Claude already read

Open: how Claude learns of it. Under D1, Claude has to know.

| Option | Consequences |
|---|---|
| A. Claude is told at once | While Claude works: at its next step Claude stops that work and says so; a running command finishes first. After the answer: a turn of its own, and Claude confirms in short. No new part of the plugin. |
| B. Claude Code stops the turn at once, as Esc does, then Claude is told | Running commands stop too, and so does work on the other prompts of that turn. Needs a hooks module, an early-access interface of Claude Code that changes between releases. |
| C. Claude is told with the next message in the group | No extra answer. Until then, a goal's reminder or a finished background task can still start work on the withdrawn prompt. |

Recommendation: A.

## Q4. What the group shows

Open: what members see when a prompt is withdrawn. Claude's answers say what Claude did with a prompt it read (Q3).

| Option | Consequences |
|---|---|
| A. `↩️ Withdrawn before Claude read it.`, in small print and silent, for a prompt Claude never read | Members see that the text did not reach Claude. Claude's earlier posts stay; one that replied to the prompt keeps its quote, as SimpleX does not change a quote. |
| B. Nothing more | The deleted message alone; members can't tell whether Claude read it. Claude's earlier posts stay, as in A. |

Recommendation: A.

## Q5. A deletion while the session's Claude Code does not run

Open: a detail. Today a prompt sent then gets `Session N is not running.` ([hub.ts:1402](../../packages/simplex-chat-mcp/src/hub.ts#L1402)).

| Option | Consequences |
|---|---|
| A. Not passed to Claude | After `claude --resume`, Claude still has the prompt. Nothing kept. |
| B. Passed when the session's Claude Code runs again | The service keeps withdrawals across its restarts, in the group's data. |

Recommendation: A.
