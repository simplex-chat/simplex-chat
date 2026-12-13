# Goals in session groups: decisions

The owner's decisions, each with the owner's words, made on 2026-12-06. A place is a message in the SimpleX group of the Claude Code session, named by its item, an answer saved on the plan's page, https://app.simplex.chat/artifacts/p/ep/plugin-goal, named by its question and, from its third draft, by the time of the answer in UTC, or a line of the page's panel "Decided" (D34). Words in quotation marks are as written, by the owner, on the page or by the lead; restated words, condensed, have no quotation marks. On what the owner left open, the lead decided the whole goal after a summary of the context (D11), and the owner confirmed it.

## Scope

### D1. A goal set and seen in SimpleX
- Decision: a goal is set with a `/goal` message in the session group, and the owner sees in SimpleX when Claude works on a goal.
- Date: 2026-12-06
- Place: the session's SimpleX group, items 36664, 36941 and 36993
- Words: "… the idea is to create a self-perpetuating goal in append-only files to work towards program completion step by step, being assisted by a goal. …"; "help me understand how goals work. The point of these programmes is to use them as self-perpetuating goals. But currently I can neither set the goal via plugin nore see when agent runs on goal. What is the goal?"; "This message can be sent in reply to user's /goal message"
- Shapes: R1

### D2. Claude judges the goal
- Decision: Claude itself reports whether the goal is met; the plugin uses no model of its own to judge it.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 36993
- Words: "claude judging goal being met is actually better, because evaluator model seems stupid enough to hit claude to make progress when progress is completely blocked by user's answers. Plugin can do better than that if auto-prompt from plugin itself somehow allows claude to reply that it: 1) completed. 2) cannot make further progress until user replies. 3) cannot complete for some other reasons."
- Shapes: R2

## The command

### D14 (Q1). Admins and owners set and clear a goal
- Decision: `/goal` is a command of the session group, for its admins and owners, as every command of the group.
- Date: 2026-12-06
- Place: the plan's page, Q1
- Words: A. The option, condensed: admins and owners, as every group command, because with a goal Claude works unattended for hours.
- Shapes: R1

### D13 (Q5). The command, as in Claude Code
- Decision: the goal is set with `/goal TEXT`, with TEXT on one line or more; Claude confirms it (D23), gets the goal at once and starts working. Claude replies to `/goal` alone with the goal's state (D23). At `/goal clear` the goal is cleared, and Claude confirms it (D23). `/goal` is in the group's command menu. The command is handled as Claude Code handles its own `/goal`; its other details are in D24.
- Date: 2026-12-06
- Place: the session's SimpleX group, items 37534 and 37549; the plan's page, Q5
- Words: "Also there should be confirmation when goal is set, /goal should reply with the set goal, and /goal clear should clear the goal - same as claude code works."; then 👍 to the lead's reply, condensed: as in Claude Code, Claude replies to `/goal TEXT` with a confirmation of the goal and its text, to `/goal` alone with the current goal and its state, and clears the goal at `/goal clear` and confirms it. On the page, A. The option, condensed: `/goal TEXT`, with TEXT on more lines; Claude gets it at once and starts; `/goal` alone for the state; `/goal clear`; in the command menu.
- Shapes: R10

### D23 (Q12, Q18). Confirmations by a ✅ reaction; the goal's state in reply to its message
- Decision: Claude confirms `/goal TEXT` and `/goal clear` with a ✅ reaction on the command's message, and posts no message. Where the group's owners turned reactions off, Claude replies to the command with `✅ Goal set` or `✅ Goal cleared`, in small print. Claude replies to `/goal` alone with the goal's state in small print, such as `goal active · 2 h 4 min · 9 turns`, as a reply to the goal's own `/goal` message, in whose quote the goal is shown, and not as a reply to `/goal`.
- Date: 2026-12-06
- Place: the plan's page, Q12, 19:02:03 UTC, and Q18, answered between 19:11 and 19:14 UTC
- Words: Q12, without an option, with the note "repeating the goal seems excessive, I'd just reply to the message with "✅ Goal set", or if we have reaction tool (is it on roadmap) just set ✅ reaction."; Q18, A, "A ✅ reaction by Claude on the /goal message and on /goal clear; no message. Where the group's owners turned reactions off: a small reply “✅ Goal set” or “✅ Goal cleared”. /goal alone gets a small reply to the goal's message, whose quote shows the goal: “goal active · 2 h 4 min · 9 turns”.", with the note "/goal - I think this command should send the reply to the original current goal message so user can read it. So yes to status message, but as reply to the original goal message, not to /goal. The point of this command is to check what is the current goal, that's what claude code does"
- Shapes: R10, R12

### D24 (Q13). The rest of the command; the goal changed by an edit of its message
- Decision: as in Claude Code, the goal is replaced by a new `/goal TEXT` in every state; TEXT is limited to 4,000 characters, and a longer one is refused with `A goal is limited to 4000 characters (got N).`; `stop`, `off`, `reset`, `none` and `cancel` work as `clear`. Claude gets the `/goal` message as a prompt from the member who sent it. After the goal's end, the ended goal is removed from the board and the short description at `/goal clear`. While Claude Code does not run, `/goal TEXT` is refused with `Session N is not running.`, and `/goal` alone and `/goal clear` are handled, as the group's other commands are. While Claude Code's own goal is set, `/goal TEXT` is refused with `Claude Code's own goal is set; clear it in its terminal with /goal clear.` (D15). The menu entry is `/goal`, labelled `Set a goal for Claude`. An edit of the goal's `/goal` message is accepted, and the goal is changed by it.
- Date: 2026-12-06
- Place: the plan's page, Q13, 19:02:56 UTC
- Words: A, "As Claude Code: a new /goal TEXT replaces the goal in every state, with “Goal set: TEXT”; up to 4,000 characters …; stop, off, reset, none and cancel work as clear; …; refused with “Session N is not running.” while Claude Code is not running, and with “Claude Code's own goal is set; …” while that is set; an edit of the /goal message is ignored; menu entry “Set a goal for Claude”.", with the note "why would you ignore an edit to the goal message? I think it should be accepted." The parts of the option left out of the quote, as the plan's question Q13 stated them, condensed: a longer TEXT is refused with `A goal is limited to 4000 characters (got N).`; Claude gets the `/goal` message as a prompt from its sender; after the goal's end, the ended goal is removed from the board and the short description at `/goal clear`; while Claude Code does not run, `/goal` alone and `/goal clear` are handled. The reply `Goal set: TEXT` of the option is replaced by the ✅ reaction of D23.
- Shapes: R10, R14

### D33 (Q27). An accepted edit, confirmed by `✅ Goal set`
- Decision: an accepted edit of the goal's message into another `/goal TEXT` is confirmed by a small reply `✅ Goal set` to the edited message.
- Date: 2026-12-06
- Place: the plan's page, Q27, 23:05:52 UTC
- Words: A, "A small “✅ Goal set” reply to the edited message.", to the question "Confirming an edit of the goal's message", whose line "Today" was "Claude's ✅ is already on the /goal message, so a second ✅ shows nothing new."
- Shapes: R10

### D31 (Q25). The goal cleared by an edit of its message into another text, or by its deletion
- Decision: when the goal's message is edited into a text that is not `/goal TEXT`, or deleted, the goal is cleared, as by `/goal clear`, and no more reminders are sent. Claude replies `✅ Goal cleared` in small print to the edited message, or posts it without a quote after the deletion. Claude gets the edit marked edited, as today.
- Date: 2026-12-06
- Place: the plan's page, Q25, 23:05:29 UTC
- Words: B, "The goal is cleared, as by /goal clear, with a small “✅ Goal cleared” reply to the edited message, or without a quote after a deletion." The parts of the option left out of the quote, as the plan's question Q25 stated them, condensed: no more reminders are sent; Claude gets the edit marked edited, as today.
- Shapes: R10

### D15 (Q4). No reminders while Claude Code's own goal is set
- Decision: while Claude Code's own goal is set, the plugin sends no reminders, and Claude replies to `/goal` in the group that Claude Code's goal is cleared in its terminal.
- Date: 2026-12-06
- Place: the plan's page, Q4
- Words: A, with the note "can you know when goal is set in terminal? I thought you said no?". The option, condensed: the plugin holds its reminders, and Claude replies to `/goal` in the group that Claude Code's goal is cleared in the terminal. The lead's answer to the note, condensed: the plugin reads Claude Code's goal from the transcript and shows it, and can't set or clear it.
- Shapes: R14

## Reporting

### D12 (Q2, Q14, Q19). Claude reports with the `goal` tool
- Decision: Claude reports the result of its work on the goal with the plugin's tool `goal`: the status `completed`, `blocked` or `failed`, and an optional reason. Claude writes no special line, because the plugin does all formatting. The plugin posts the line `goal completed`, `goal blocked` or `goal failed` in small print itself, followed by `: ` and the reason when Claude gave one, and stops the reminders, or holds them after `blocked` (D5).
- Date: 2026-12-06
- Place: the plan's page, Q14, 19:04:32 UTC, and Q19, answered between 19:11 and 19:14 UTC; the session's SimpleX group, items 37783, 37785 and 37787
- Words: Q14, without an option, with the note "asking claude to do formatting is a bad idea, all formatting should be done by plugin. The instruction should be clearer than what you propose - review the current instructions. Propose better"; Q19, A, condensed: a tool `goal` with completed, blocked or failed and an optional reason; the plugin posts the small line `goal blocked: REASON` itself and stops or holds the reminders; Claude writes no special line. With the note "Your instruction to claude is still confusing and hard to parse. Read in a way a human and you yourself can understand. If I find this instruction hard to follow, claude will have more difficulty too, and would guess (= infer)". Then "q22 - ah you now propose interacting via a tool? that may be a good idea actually. You think it would work?"; the lead's answer, condensed: yes, because Claude already uses the plugin's tools, a report is structured, and the cost of a forgotten call is at most three reminders and a pause; Claude Code may show a tool by name only until its first use, and the tool is named in the reminder; the build includes a test that Claude calls it. Then "ok, cool, and plugin itself then would post small size messages to show goal status, correct?"; the lead's answer, condensed: yes, with `goal blocked: REASON`, `goal completed: REASON` and `goal failed: REASON` when Claude calls the tool. Then "yes, approved, I think you need to write implementation plan first? or is it done already?"
- Shapes: R3, R5, R11

### D28 (Q22). The texts that Claude reads
- Decision: these texts, as written:
  - the description of the `goal` tool:
    ```
    Report the result of your work on the goal.
    A member of the SimpleX group gave you a goal with /goal. Call this tool when one of these is true:
    - the goal is done: status `completed`;
    - you cannot continue until a member answers you: status `blocked`;
    - the goal cannot be done: status `failed`.
    In `reason`, say briefly why. Members see it.
    Until you call this tool, you get a reminder after each of your answers.
    ```
  - the paragraph added to the channel instructions:
    ```
    A member can give you a goal with /goal. You receive the goal as a message.
    Work on the goal step by step. Do not wait for more messages.
    After each of your answers, you receive a reminder to continue. The reminder is a reply to the goal message.
    When the goal is done, when you cannot continue until a member answers, or when the goal cannot be done, call the `goal` tool. Then the reminders stop.
    If you reported `blocked`, the reminders start again when a member writes.
    ```
  - each reminder, followed by `The goal:` and the goal's text after a summary of the context and after `/clear`:
    ```
    Continue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool.
    ```
  - a check-in, while a background job runs:
    ```
    A background command is still running. Check its output now. If it is stuck, fix it or stop it. Then continue working on the goal in the quoted message, or call the `goal` tool.
    ```
- Date: 2026-12-06
- Place: the plan's page, Q22; the session's SimpleX group, items 37783, 37785 and 37787
- Words: A, with these texts; "q22 - ah you now propose interacting via a tool? that may be a good idea actually. You think it would work?"; then, after the lead's answers of D12, "yes, approved, I think you need to write implementation plan first? or is it done already?"
- Shapes: R4, R8, R9

## Reminders

### D3. A reminder after each turn, until "completed" or "blocked"
- Decision: while a goal is set, the plugin sends Claude a reminder after each turn; no further reminders are sent after Claude reports "completed" or "blocked" with the `goal` tool of D12.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 36993
- Words: "All we need is this: if goal is set, send claude some message, from some group member that is different from User or members that joined - we can call it system - and say something like - "Thank you for making progress. Please continue towards the quoted goal where you are not blocked by the user, and if you completed or blocked please reply exactly "completed" or "blocked" so system sends no further reminders."" The sender is set by D10, and the text by D28.
- Shapes: R3

### D4. The reminder, a reply to `/goal`
- Decision: the reminder is a reply to the `/goal` message, so the goal is not repeated in full.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 36993
- Words: "This message can be sent in reply to user's /goal message, to avoid repeating it in full."
- Shapes: R4

### D6. Only after the end of a turn
- Decision: a reminder is sent only after an end-of-turn answer, the important message of a turn, and never after Claude reported "blocked".
- Date: 2026-12-06
- Place: the session's SimpleX group, item 36993
- Words: "Such messages would only be sent to end of turn (priority) messages, and not to "blocked" messages."
- Shapes: R3, R13

### D9. No reminder while subagents or workflows work
- Decision: no reminder is sent after an answer while the session's subagents or workflows work.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37018
- Words: "4 - yes", to the lead's proposal, condensed: no reminder while the session's subagents or workflows work.
- Shapes: R8

### D21 (Q7). Reminders are sent while background commands run
- Decision: while background commands and monitors run, reminders are still sent, as check-ins, unlike while subagents or workflows work, when none is sent (D9); Claude gets them and checks on the commands itself. How often: D22 and D27.
- Date: 2026-12-06
- Place: the plan's page (draft 1), Q7; the session's SimpleX group, item 37641
- Words: A; to the lead's explanation of it, "those jobs do not pause the reminders. Claude keeps getting reminders and checks on the job itself", the owner's "yes, but maybe less frequently? won't it drive it crazy if plugin keeps polling?"
- Shapes: R8

### D22 (Q16). The reminder is held while a background job runs
- Decision: while a background job runs, the reminder after an answer is held, and sent as a check-in after 30 minutes of waiting, then after 1 hour, then every 2 hours, the intervals of the check-ins of Claude Code's own `/goal`. When the job ends, Claude Code starts a turn with its result, and reminders are sent again after that answer. The plugin finds that a job runs from Claude Code's state "working in the background".
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37650
- Words: "yes, that's ok.", to the lead's proposal after item 37641, condensed: when Claude checks the job with a tool call every turn, the 3-turn pause is never reached, and Claude loops; instead, while a background job runs, the reminder is held and sent as a check-in after 30 minutes, then after 1 hour, then every 2 hours, the intervals of the check-ins of Claude Code's own /goal; when the job ends, Claude Code itself starts a turn with the job's result, and reminders are sent again from there; the plugin already reads Claude Code's state "working in the background" (hub.ts:83). The lead's question: "Should reminders wait like this while background jobs run (30 minutes, 1 hour, then every 2 hours)?"
- Shapes: R8

### D27 (Q21). Check-ins without a limit
- Decision: the check-ins of D22 have no limit: after the first two, one is sent every 2 hours for as long as the background job runs, because a stalled job can be unstalled by a check-in. By the check-in's text, Claude is asked to check the job, and not only to reply that it waits (D28).
- Date: 2026-12-06
- Place: the plan's page, Q21, answered between 19:11 and 19:14 UTC
- Words: B, "No limit: a check-in every 2 hours for as long as the job runs.", with the note "background job can be stalled, reminder would unstall it. I'd change reminder text to make sure claude checks it and not just replies "waiting"."
- Shapes: R8

### D30 (Q24). The reminder held for monitors of MCP servers and WebSockets, in a second pull request
- Decision: while a monitor of an MCP server or of a WebSocket runs, the reminder is held, as for a background command, with the check-ins of D22 and D27; the plugin follows such a monitor from the start of Claude Code's Monitor tool to the monitor's end. Such a monitor is also reported as background work: the session is shown as `⚙️ N · NAME: working in the background`, as for a background command. Both are built in a second pull request, after two checks in Claude Code that the plugin sees the monitor's end; until then, a reminder is sent after each answer while only such a monitor runs.
- Date: 2026-12-06
- Place: the plan's page, Q24, 23:06:37 UTC
- Words: B, "They hold reminders too, as shell commands, tracked from the Monitor tool's start to its end; in a second pull request, after two checks in Claude Code that the end is visible to the plugin. Until then, A.", with the note "so we need to add these tasks as reported too." The question's line "Today", by the lead: "Claude Code reports “working in the background” only for background shell commands, also shell monitors; monitors of MCP servers and WebSockets are other task types it does not report." Option A: "They do not hold reminders: a reminder follows each answer while one runs."
- Shapes: R8

### D10. Claude's own small silent line
- Decision: Claude's profile posts the reminder in the group, as a small silent line `↻ goal reminder` replying to the `/goal` message; no separate member posts it.
- Date: 2026-12-06
- Place: the session's SimpleX group, items 37016, 37018 and 37024
- Words: "you mean system's answer to goal is silent? probably shouldn't be. Or what?"; the lead's answer, condensed: the reminder is proposed silent, since Claude's answer right before it is already posted with an alert. Then "I like B without system reminder indeed. Agent is self-disciplined :)" and "I mean I agree with your proposal that agent sends the reminder itself, from user's point of view", to the lead's option B, condensed: Claude's profile posts a small silent line `↻ goal reminder` replying to `/goal`.
- Shapes: R4

### D11. The whole goal after a summary of the context
- Decision: each reminder is a reply to the `/goal` message; Claude gets the whole text of the goal only in the first reminder after Claude Code summarised the context. The lead decided it on what the owner left open, and the owner confirmed it.
- Date: 2026-12-06
- Place: the session's SimpleX group, items 37018 and 37029
- Words: "5 - probably, but not sure it's better? maybe. Would you like being hammered with what you remember anyway, or can find via a message ID? I am genuinely not sure", to the lead's proposal, condensed: Claude gets the full goal in each reminder, as only its first line, up to 200 characters, is in a reply's quote; then "yes, cool. Do onto others what you want done to yourself in action.", to the lead's "Only the first reminder after a compaction carries the full text, and the plugin's compaction hook tells it when that happens."
- Shapes: R9

### D20 (Q9). The goal kept across restarts and `/clear`
- Decision: the goal is kept across restarts, and across `/clear` in Claude Code's terminal. After a restart, the plugin starts no turn: a reminder is sent after the next answer, as after any turn. After `/clear`, the whole goal is added to the next reminder, as after a summary of the context, because Claude no longer remembers it.
- Date: 2026-12-06
- Place: the plan's page (draft 1), Q9; the session's SimpleX group, item 37641
- Words: "ok", on Q9, "Restarts and /clear", whose option A is "The goal is kept; nothing starts by itself; after /clear the next reminder carries the whole goal."; the lead's explanation, condensed: the plugin's goal is kept at `/clear`, and the next reminder contains the whole goal, since Claude no longer remembers it.
- Shapes: R9

### D17 (Q8). No reminder after a turn that ends in an error
- Decision: after a turn that ends in an error, no reminder is sent; a message is already requested in the stop line.
- Date: 2026-12-06
- Place: the plan's page, Q8
- Words: A. The option, condensed: no reminder, because a message is already requested in the stop line.
- Shapes: R13

## Blocked, paused and the end

### D5 (Q3). Reminders resumed by a person's message; the goal ended at completed and failed
- Decision: after Claude reports `blocked`, the reminders are resumed by a person's next message, and after the pause too (D16, D19). When Claude reports `completed` or `failed`, the goal is ended: no reminders are sent until a new `/goal`, and Claude answers a later question without a reminder.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 36993; the plan's page, Q3; for the pause, the plan's page, Q6 and Q11
- Words: "Then, after any user's message the "reminder" would resume."; on the page, Q3 A, with a note now superseded by D12. The option, condensed: the goal is ended; no reminders until a new `/goal`; a later question, such as what Claude changed, is answered without a reminder. For the pause: a message to continue is requested in the pause line of D16 (Q6), and the prompts after which reminders are resumed are named in D19 (Q11).
- Shapes: R5, R7, R11

### D19 (Q11). Reminders resumed by every prompt of a person
- Decision: the reminders are resumed by any prompt of a person: a message, a reply, a reaction or an edit in the group, or a prompt typed in the terminal.
- Date: 2026-12-06
- Place: the plan's page, Q11
- Words: A. The option, condensed: any prompt of a person: a message, a reply, a reaction, an edit, a prompt typed in the terminal.
- Shapes: R5

### D8. A pause after three turns without a tool use
- Decision: after three turns in a row without a tool use, reminders are paused, with a line about the pause. The turns counted: D26.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37018
- Words: "3 - ok", to the lead's proposal, condensed: a pause after 3 turns in a row without a tool call, with a line saying so.
- Shapes: R7

### D26 (Q17). Only answers to reminders and check-ins are counted towards the pause
- Decision: the turns counted towards the pause of D8 are Claude's answers to reminders and check-ins without a tool use; the count is set to zero by any turn with a tool use.
- Date: 2026-12-06
- Place: the plan's page, Q17, answered between 19:11 and 19:14 UTC
- Words: A, "Only Claude's answers to reminders and check-ins; any turn with a tool use starts the count again."
- Shapes: R7

## Lines and alerts

### D7. Every answer with an alert
- Decision: every answer of Claude is posted with an alert, also in the turns of a goal; answers followed by a reminder are not silent.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37014
- Words: "I am fine with goal alerting on every turn actuall, it's helpful to see questions as they happen, not when model is completely blocked", to the lead's proposal, condensed: answers that a reminder follows are silent.
- Shapes: R6

### D16 (Q6, Q14). The goal's lines, in small print; the pause line with an alert
- Decision: the plugin shows the goal in the group with its own posts, each line in small print: the ✅ reaction on `/goal` and `/goal clear`, or its reply (D23); the silent reminder `↻ goal reminder` (D10); `goal completed`, `goal blocked` or `goal failed`, with the reason, when Claude reports with the `goal` tool (D12); `▶️ Goal resumed`, when the goal is resumed by a person's prompt; the pause line; the reply with the goal's state to `/goal` alone (D23). The pause line is `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.`, with an alert, as every line posted while Claude is stopped until a person acts (D1 of [the session alerts plan](../2026-12-05-mcp-session-alerts/2-decisions.md)).
- Date: 2026-12-06
- Place: the plan's page (draft 1), Q6; the session's SimpleX group, items 37785 and 37787; the session alerts plan, D1
- Words: A, with the note "goal status should be small print. Show all statuses.". The option, condensed: the pause line `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.`, with an alert; the option's text of the reminder is replaced by D28. Then "ok, cool, and plugin itself then would post small size messages to show goal status, correct?"; the lead's answer, condensed: yes: the ✅ reaction on `/goal` and `/goal clear`; `↻ goal reminder`, silent; `goal blocked: REASON`, `goal completed: REASON` and `goal failed: REASON` when Claude calls the tool; `▶️ Goal resumed`; the pause line with an alert; the status reply to the goal's message for `/goal` alone. The owner: "yes, approved, I think you need to write implementation plan first? or is it done already?" D1 of the session alerts plan, condensed: a message is important when Claude stops progressing until a person acts.
- Shapes: R5, R7, R12

### D29 (Q23). Every line of the goal, a reply to the goal's message
- Decision: the line of Claude's report, the pause line and `▶️ Goal resumed` are replies to the goal's message, as the reminder (D4) and the reply to `/goal` alone (D23) are, so the goal is shown in the quote of every line of the goal.
- Date: 2026-12-06
- Place: the plan's page, Q23, 23:04:33 UTC
- Words: A, "All of them reply to the goal's message. Every goal line carries the goal in its quote; tapping it jumps to the goal.", to the question "Which goal lines reply to the goal's message"; the lines are named in its line "Decided": "the plugin posts the report line, the pause line and “▶️ Goal resumed” in small print."
- Shapes: R12

## The board

### D18 (Q10). The goal's state on the board and in the short description
- Decision: in the session's message in "Claude Control", `goal active`, `goal blocked`, `goal paused`, `goal completed` or `goal failed` is shown; its emoji is 🟢 between an answer and its reminder, and 🟠 while the goal is blocked or paused. In the short description of the session group, only `goal set`, `goal completed` or `goal failed` is shown. Their lines on the board: D25.
- Date: 2026-12-06
- Place: the plan's page, Q10
- Words: A. The option, condensed: on the board, `goal active|blocked|paused|completed|failed`, with 🟢 between an answer and its reminder and 🟠 when blocked or paused; in the description, `goal set|completed|failed` only; today the board has 🔴, then 🟢, at an idle moment, each with a notification (`hub.ts:82`, `main-group.ts:198`).
- Shapes: R1, R15

### D25 (Q15, Q20). A blocked or paused goal in the first line
- Decision: while the goal is blocked or paused and Claude Code runs (D32), the first line of the session's message is `🟠 N · NAME: goal blocked` or `🟠 N · NAME: goal paused`, and the line of details has no goal; with pending approvals, both are in the first line, as `🟠 N · NAME: goal blocked, 1 approval`. Otherwise the first line is `🟢 N · NAME: working` between an answer and its reminder, and Claude Code's own state, `⚙️ N · NAME: working in the background`, while the reminder is held for a background job, as today; the line of details has the group's goal, and Claude Code's goal, as today, while the group has none or while Claude Code's own goal is set.
- Date: 2026-12-06
- Place: the plan's page, Q15, 19:05:10 UTC, and Q20, answered between 19:11 and 19:14 UTC
- Words: Q15, B, "“🟠 N · NAME: goal blocked” or “goal paused” as the first line, and no goal in the details line. The reason shows in the first line, which the chat list previews; approvals and a blocked goal at once need a rule for which one the first line names." The option B differs from the option A only while the goal is blocked or paused; the rest of A, condensed: between an answer and its reminder, `🟢 N · NAME: working`; while the reminder is held for a background command, `⚙️ N · NAME: working in the background`, as today; the line of details has the group's goal, and Claude Code's goal, as today, while the group has none or while Claude Code's own goal is set. Q20, A, "Both in the first line: “🟠 N · NAME: goal blocked, 1 approval”."
- Shapes: R15

### D32 (Q26). A blocked or paused goal while Claude Code does not run
- Decision: while Claude Code does not run, a session whose goal is blocked or paused is shown as any stopped session: `⚪ N · NAME: stopped`, with `goal blocked` or `goal paused` in its line of details, and its message is deleted from the board 23 hours after its post.
- Date: 2026-12-06
- Place: the plan's page, Q26, 23:05:47 UTC
- Words: A, "“⚪ N · NAME: stopped”, with “goal blocked” or “goal paused” in the details line, leaving the board after 23 hours as any stopped session."
- Shapes: R15

## Details accepted on the page

### D34. Details as in Claude Code or as decided above
- Decision: these details:
  - Claude replies `No goal set` to `/goal clear` without a goal;
  - while Claude Code's own goal is set, `/goal` in any form, `/goal` alone and `/goal clear` included, is refused with `Claude Code's own goal is set; clear it in its terminal with /goal clear.`;
  - after `/resume` of another conversation, the whole goal is added to the next reminder, as after `/clear` (D20);
  - after a restart, the plugin starts no turn (D20);
  - the reminder is not held while teammates of an agent team work, until the plugin follows teammates.
- Date: 2026-12-06
- Place: the plan's page, the last line of its panel "Decided"; accepted without a note, with the answers to Q23 to Q27, 23:04:33 to 23:06:37 UTC
- Words: the line, by the lead: "Details, as Claude Code or as decided above (say so in the note if any is wrong): /goal clear without a goal replies “No goal set”; while Claude Code's own goal is set, /goal in any form replies “Claude Code's own goal is set; clear it in its terminal with /goal clear.”; after /resume of another conversation the next reminder carries the goal, as after /clear; after a restart no turn starts by itself; teammates do not hold reminders until the plugin follows them." The owner left no note.
- Shapes: R8, R9, R10, R14
