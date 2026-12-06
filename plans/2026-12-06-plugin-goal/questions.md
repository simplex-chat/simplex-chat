# Goals in session groups: open questions

Q1 to Q22 are answered in [2-decisions.md](2-decisions.md). Q23 to Q26 are details left open by the answers, independent of each other. The mockups and flows of [1-people.md](1-people.md) are drawn with the recommendations of Q23 and Q24 accepted, and [3-spec.md](3-spec.md) is written with all four accepted.

```mermaid
flowchart TD
  subgraph D["Details"]
    Q23["Q23. The quote of the report, pause and resumed lines"]
    Q24["Q24. Monitors of MCP servers and WebSockets"]
    Q25["Q25. The goal's message stops being /goal TEXT"]
    Q26["Q26. A blocked or paused goal while Claude Code does not run"]
  end
```

## Q23. The quote of the report, pause and resumed lines

- Open: whether the line of Claude's report, `goal completed`, `goal blocked` or `goal failed` with its reason, the pause line and `▶️ Goal resumed` are replies to the goal's message.
- Today: a reply in the group is shown with the first line of the replied message above its text. The plugin's replies to the group's commands are posted with a quote of the command ([control.ts:269](../../packages/simplex-chat-mcp/src/control.ts#L269)); its lines of steps and of Claude Code's own prompts have no quote ([hub.ts:926](../../packages/simplex-chat-mcp/src/hub.ts#L926), [REFERENCE.md:675](../../packages/simplex-chat-mcp/REFERENCE.md#L675)).
- Decided: the reminder is a reply to the goal's message, so the goal is not repeated in full (D4); the reply to `/goal` alone is a reply to the goal's message, "so user can read it" (D23); the three lines are in small print, the report and pause lines with an alert (D12, D16).
- A. Each of the three lines is a reply to the goal's message, as the reminder is: the goal is shown in the quote of every line of the goal, and each of the three is two lines taller, for the quote.
- B. The three lines have no quote: each is one line high, and the goal is shown in the quotes of the reminders before them.
- Recommendation: A: every line of the goal has one form, and the ended goal is shown above the line that ends it.

## Q24. Monitors of MCP servers and WebSockets

- Open: whether the reminder is held while a monitor of an MCP server or of a WebSocket runs.
- Today: Claude Code 2.1.311 sets its state `shell` while it waits for a prompt and a background command runs, a monitor of a shell command included; on the board, that state is shown as `⚙️ N · NAME: working in the background` ([hub.ts:83](../../packages/simplex-chat-mcp/src/hub.ts#L83)). A monitor of an MCP server or of a WebSocket is a task of another kind, and while only such a monitor runs, the state is `idle`, shown as `🔴 N · NAME: idle` on the board. In Claude Code's binary, `/usr/local/bin/claude`, the state is `shell` only for running tasks of the kind `local_bash`, and these monitors are of the kinds `monitor_mcp` and `monitor_ws`.
- Decided: while a background job runs, the reminder is held, and sent as a check-in after 30 minutes, 1 hour, then every 2 hours; the plugin finds that a job runs from Claude Code's state "working in the background" (D22). Check-ins have no limit (D27). Answers to reminders and check-ins without a tool use are counted towards the pause (D26). The owner asked about such jobs: "won't it drive it crazy if plugin keeps polling?" (D21).
- A. As decided: while only such a monitor runs, a reminder is sent after each answer. When Claude checks the monitor with a tool at each reminder, reminders are sent until Claude reports or a person writes; when Claude only answers, the goal is paused after three answers.
- B. The reminder is also held while such a monitor runs, with the check-ins of D22 and D27: the plugin follows these monitors from the start of Claude Code's Monitor tool and the notification of the monitor's end, and part 3 checks both in Claude Code.
- Recommendation: B: the reminder is held for every background job, in line with the owner's question of D21.
- Part 3: option B needs two checks in Claude Code first, of the start of such a monitor and of a hook input at each of its ends ([3-spec.md](3-spec.md), section 8). It is the second pull request; until then the reminder is sent as in option A.

## Q25. The goal's message stops being `/goal TEXT`

- Open: what happens to the goal when its message is edited into a text that is not `/goal TEXT`, or deleted.
- Today: an edit into a `/` command reaches neither the commands nor Claude ([hub.ts:509](../../packages/simplex-chat-mcp/src/hub.ts#L509)); an edit of another prompt reaches Claude marked edited; a deletion reaches no session.
- Decided: an edit of the goal's message into another `/goal TEXT` changes the goal (D24). The reminder and the reply to `/goal` alone are replies to the goal's message, so that its quote shows the goal (D4, D23). A reaction or a line is posted at each change of the goal's state (D16, D23).
- A. The goal stays. The reminders quote the edited text, or no message after the deletion, while Claude works on the text it got with `/goal`. Claude gets the edit marked edited, as today.
- B. The goal is cleared, as by `/goal clear`. Claude replies `✅ Goal cleared` to the edited message, or posts it without a quote after the deletion, and sends no more reminders. Claude gets the edit marked edited, as today.
- Recommendation: B: the goal is its message, as the owner's note of D24 treats it, so a reminder never quotes a text that is not the goal.

## Q26. A blocked or paused goal while Claude Code does not run

- Open: the board's line of a session whose goal is blocked or paused while its Claude Code does not run.
- Today: a stopped session shows `⚪ N · NAME: stopped`, and its message is deleted 23 hours after its post. A session with pending cards shows 🟠 and counts as running whatever Claude Code's state, until the cards are decided or expire within 23 hours ([hub.ts:340-346](../../packages/simplex-chat-mcp/src/hub.ts#L340-L346), [main-group.ts:195](../../packages/simplex-chat-mcp/src/main-group.ts#L195)).
- Decided: while the goal is blocked or paused, the first line is `🟠 N · NAME: goal blocked` or `goal paused` (D25). While Claude Code does not run, a member's message gets `Session N is not running.` (D24), so it resumes nothing ([hub.ts:830-833](../../packages/simplex-chat-mcp/src/hub.ts#L830-L833)).
- A. While Claude Code does not run, the session shows `⚪ N · NAME: stopped`, with `goal blocked` or `goal paused` in its line of details, and its message is deleted 23 hours after its post, as for any stopped session.
- B. The session shows `🟠 N · NAME: goal blocked` also then. It counts as running: its message stays on the board, and its line among the running sessions of `/sessions`, until the goal is resumed, replaced or cleared.
- Recommendation: A: 🟠 asks for a person's message, which resumes the goal only while Claude Code runs.
