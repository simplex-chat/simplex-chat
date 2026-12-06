# Claude session alerts: decisions

The user's decisions, each with the words it follows. All were made in the SimpleX group of the Claude Code session.

## Scope

### D7. Silent tool calls, an important end of turn
- Decision: tool calls are sent silent, and the end of a turn as an important message.
- Date: 2026-12-04
- Words: "There are simple and valuable change - send tool calls as silent, and end of turn as priority messages."
- Shapes: R1, R5

### D9. Teammates
- Decision: teammates as members of session groups are outside this change.
- Date: 2026-12-04
- Words: "I just meant not to bundle team members as it requires some additional thinking."

### D10. The release of the core
- Decision: a library release from master as core 7.2.0.0, with simplexmq 7.2.0.0; 7.1.x stays the stable stream.
- Date: 2026-12-05
- Words: "yes, open, but it will be 7.2.0.0 in master, 7.1.x is stable stream, and it should update simplexmq too to 7.2.0.0 just tagged"

## Alerts

### D1 (Q1). Everything that stops Claude is important
- Decision: a message is important when Claude stops progressing until a person acts: the usage limit, the end of a turn, an approval card, a wait for input in the terminal.
- Date: 2026-12-05
- Words: "1 - yes, important of course - everything that blocks further progress - stopped for subscription limit, end of turn, approval card, blocked waiting terminal impot - everything that results in agent not working should be important"
- Shapes: R1

### D5 (Q2). A decided card
- Decision: a card's edit at its decision makes it normal.
- Date: 2026-12-05
- Words: "q2 - b normal"
- Shapes: R4

## Moving down

### D8. What moves down
- Decision: every edit of subagent work, of the sessions' status in "Claude Control" and of the list of sessions is sent as new.
- Date: 2026-12-04
- Words: "ah, yes, and also asNew can be adopted in the same PR - so every edit of subagent work and of session status in control chat, and of the list of sessions, is sent asNew"
- Shapes: R2

### D2 (Q3). By the kind of message, at every edit
- Decision: moving down depends only on the kind of message; cards never move; subagent messages and the messages of "Claude Control" always move. A change of a session's state notifies; subagent progress is unread and silent.
- Date: 2026-12-05
- Words: "I'd simply do it with all. Change of status in control chat deserves notification and unread status. So does subagent progress - it becomes unread silent."; "I see no reason to apply asNew based on position - it should only depend on category. E.g., editing tool card is never "as new". Editing subagent live session or control chat messages are always as new"
- Shapes: R2, R3, R5

### D3 (Q4). The summary is last
- Decision: the summary of all sessions is the last message updated, and its every edit moves it down.
- Date: 2026-12-05
- Words: "the summary with all session statuses should be the last message to be updated, and it's always edited asNew"
- Shapes: R2, R3

### D4. The status in "Claude Control"
- Decision: the status in "Claude Control" is the sessions' messages and the summary of all sessions.
- Date: 2026-12-05
- Words: "not just session's messsage, but the message that summarizes all sessions, as it should remain the last one."
- Shapes: R2, R3

### D6 (Q5). Which message notifies
- Decision: at a change of a session's state, the session's message notifies, and the summary moves silently.
- Date: 2026-12-05
- Words: "yes, this makes more sense - this way notification shows what changed and chat list shows the current state of all sessions (so that if multiple sessions changed you still see all - the game is to keep all green)"
- Shapes: R3

### D11. The summary moves 1 s after the sessions' messages
- Decision: after a render posts or moves a session's message, the plugin waits 1 s before it moves the summary, so that the summary's move is in a later second; the core is unchanged.
- Date: 2026-12-06
- Words: "I'd do that. Adding one second in the core seems hacky, plus it's more complex and expensive - you need to read. Better just to hold off sending the update."
- Shapes: R3
