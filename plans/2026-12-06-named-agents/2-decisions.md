# Named agents in session groups: decisions

The owner's decisions, each with the words it follows. An entry without a place was made in the SimpleX group of the Claude Code session.

## Scope

### D1. The UX first
- Decision: the UX of named agents is proposed to the owner before anything is designed further or built.
- Date: 2026-12-06
- Words: "yes, start named agents, but propose me the UX first"

### D2. Its own work
- Decision: named agents and team members are planned and completed as their own work, apart from other changes.
- Date: 2026-12-04, 2026-12-06
- Words: "I just meant not to bundle team members as it requires some additional thinking."; "we need to plan and complete named agents/team members, and maybe some other simpler things."

## Core

### D3. The core is unchanged
- Decision: named agents are built in the plugin, with no change of the core.
- Date: 2026-12-03
- Words: "What we could have done instead is a much simpler thing: claude sending such messages with a special mark, just in the text: **@reviewer**: message text; plugin interpreting @reviewer as something to pass to the reviewer, without it being a member. Which is zero change in core, 100% in plugin..."
- Shapes: R5

### D4. Not a separate core per session
- Decision: agents' profiles are not kept in a separate chat core per session.
- Date: 2026-11-22
- Words: "> Where the profiles live: a separate chat core per session, as built, or users in Claude's own core? | certainly not a separate core, it's bad design... I think users... It's messy though, right, as we'd have to know which profiles are "owned" by each session, and we might as well had core per session."
- Shapes: the costs of option A

## Marks

### D5 (Q1). The plugin marks an agent's messages with its name
- Decision: an agent's messages are Claude's messages that the plugin marks with the agent's name, as `**@reviewer**: message text`.
- Date: 2026-12-03
- Words: "Longer term fix is to have plugin run as chat relay for its own groups, in which case instead of having a fully connected group, team members would use plugin level fan out - the blocker for that is multi-owner feature that is much needed for channels anyway. And represented members that we spend so much time on is a crutch that only very few users would benefit from, in some non-obvious way. What we could have done instead is a much simpler thing: claude sending such messages with a special mark, just in the text: **@reviewer**: message text; plugin interpreting @reviewer as something to pass to the reviewer, without it being a member. Which is zero change in core, 100% in plugin..."; "> claude sending such messages with a special mark, just in the text: @reviewer: message text | I mean plugin, not claude"; "> build teammates in the plugin as Claude's messages marked @name | yes, once 8314 is merged."; "it's better to not put good money after bad money, as they say - cutting the loss is a smarter approach."
- Earlier words, superseded on 2026-12-03: 2026-11-14, in the session's earlier SimpleX group (the current group's items start on 2026-11-16): item 1594, "wow. No, teammates should all get profiles."; item 1596, "> Do a teammate's tool steps show under its own profile? | yes". Members with their own profiles are later work, through the plugin as a chat relay for its groups, which waits for groups with several owners.
- Shapes: R6, the choice against option A

### D14 (Q3). Agents' messages in full, Claude's as summary lines
- Decision: an agent's message to Claude, and the result of each of its turns, are posted in full, as Claude's message starting **@reviewer:**, silent; a result that repeats the agent's last message is posted once. Claude's message to an agent, and one agent's message to another, are one small line with the summary, `→ @tester: SUMMARY`. An agent's stop is `⛔ @tester stopped: REASON`, an alert. A long report is a long message until "Read more".
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:15:40 UTC
- Words: option A of Q3, chosen on the page: "Agents' messages and turn results in full, as Claude's message starting @reviewer:, silent; a result that repeats the last message is posted once. Claude's message to an agent, and one agent's to another, as one small line with its summary, `→ @tester: SUMMARY`. A stop: `⛔ @tester stopped: REASON`, alert. A long report is a long message until “Read more”."
- The line of one agent's message to another, and a teammate's message to all: D29.
- Shapes: R10, the choice of option D over C

### D29 (Q18). The sender in a line between agents, a message to all in full, the idle time in UTC
- Decision: one agent's message to another is one small line that names both, `@reviewer → @tester: SUMMARY`; Claude's message to an agent stays `→ @tester: SUMMARY` (D14). A teammate's message to all teammates is posted in full, as Claude's message starting **@reviewer:**. A teammate's progress message shows the idle time in UTC: `idle since 13:52 UTC`.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved between 09:37 and 09:41 UTC
- Words: option A of Q18, chosen on the page: "@reviewer → @tester: SUMMARY between agents, → @tester: SUMMARY for Claude's; a message to all as **@reviewer:** TEXT; idle since 13:52 UTC."
- Shapes: R9, R10

## Addressing

### D6. People address an agent directly
- Decision: people in the session group address a named agent directly.
- Date: 2026-11-14, 2026-11-19
- Place: 2026-11-14, the session's earlier SimpleX group, item 1596; 2026-11-19, the session's SimpleX group, item 2024
- Words: "> Can people address a teammate directly | yes, of course, that's the whole point"; "what about team? pass messages to named subagents via mentions?"
- Shapes: R1

### D7. A reply goes to the agent of the replied message
- Decision: the plugin knows which agent each of its posts belongs to, and routes a reply by the replied message.
- Date: 2026-12-03
- Words: "> Mentions are recoverable in the plugin. It knows which teammate each of Claude's items belongs to, because it sent them. So replies route reliably by item ID, without parsing quoted text. | yes, and plugin could even reply with a warning that it wasn't interpreted as a mention, and ask if you want to send it to claude, e.g. if the user makes typo"
- Shapes: R2

### D8. The plugin confirms each forward
- Decision: when the plugin passes a message to an agent, it replies "forwarded to @NAME". To a held message, it replies as D19 states.
- Date: 2026-12-03
- Words: "we can have plugin reply - forwarded to @reviewer, in which case the user would know about typos."
- Shapes: R3

### D9. A message to an agent reaches Claude too
- Decision: a message addressed to an agent reaches both the agent and Claude, and Claude is told that it need not pass the message on; the plugin's tool documentation explains this. How the message reaches the agent: D17; how Claude gets its copy: D20.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, the note to Q4, saved at 17:21:42 UTC
- Words: "I think claude should see messages sent to the agents, and tool docs should explain it, so "@name explain xyz" should reach both claude and agent, in a way that would make claude understand that no forwarding is required."
- Earlier decision, superseded on 2026-12-06: a person's message reaches an agent through Claude, the lead, which passes it on with SendMessage. Its words, 2026-11-22: "Q4 yes", to "Q4 routing through the lead" of the members-via review; that plan's Q4 A: "through the lead, with `to`".
- Shapes: R4

### D15 (Q4). A reply or a leading @name addresses agents
- Decision: a reply to any message posted for an agent, or a message that starts with one or more `@names`, goes to those agents, and to Claude (D9); every other message goes to Claude only, as today, so "What did @reviewer find?" stays Claude's. A stopped teammate or a finished named agent is resumed with a message for it (D17). A message that starts with a mention of a member goes to Claude (D18); one with a leading name of no agent and no member is held (D16).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:21:42 UTC
- Words: option A of Q4, chosen on the page: "A reply to any message posted for an agent, or a message that starts with one or more `@names`, goes to those agents; everything else goes to Claude, as today. “What did @reviewer find?” stays Claude's."
- Superseded: the page stated for both options of Q4, "a message for an agent that ended goes to Claude with its name"; the owner's choice of Q5 A at 17:47:06 UTC replaces it (D17).
- Shapes: R2, R11

### D16. A leading name of no agent is held
- Decision: a message whose text, trimmed, starts with an `@name` of no agent and no member (D18) is held: Claude does not get it, and the plugin replies with a question, with the closest agent's name by fuzzy matching, or with the list of the session's named agents (D19, D24).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, the note to Q4, saved at 17:21:42 UTC
- Words: "also, unknown team member name in the beginning of the stream (trimmed) should get reply from plugin with confirmation if it should be sent to claude, and the list of known named agents (maybe with fuzzy matching, then no list needed) - "Claude" (plugin) would offer - "/forward @correct_name 123", "/answer 123" - or can you offer better?"; earlier, 2026-12-03, in the words of D7: "plugin could even reply with a warning that it wasn't interpreted as a mention, and ask if you want to send it to claude, e.g. if the user makes typo".
- It replaces the plan's rule, stated on the page for both options of Q4, that a name of no agent goes to Claude without "forwarded", so the typo shows. The commands of its words, "/forward @correct_name 123" and "/answer 123", are replaced by D19: the plugin's reply has no commands.
- Shapes: R12

### D17 (Q5). The plugin delivers the message to the agent
- Decision: the plugin delivers a message addressed to an agent to the agent itself, through Claude Code's plugin API for sending to an agent (`$.session.send` of a hooks module), and the plugin decides whom it goes to; Claude only reads it (D9, D20). An idle teammate reads it within about half a second, a busy one at the end of its turn, and a stopped teammate or a finished named agent is resumed with it. The agent reads it as Claude's message, so the sender is named in its text. When Claude Code refuses to send the plugin's message, as after Esc in the terminal until a person's next input, Claude passes that message on. The API is early access and changes between releases.
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37608, 17:47 UTC; the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, option A of Q5, saved at 17:47:06 UTC
- Words: option A of Q5, chosen on the page: "The plugin delivers it to the agent itself, Claude only reads it. An idle teammate reads it within about half a second, a busy one at the end of its turn; a stopped teammate or a finished named agent is resumed with it. The agent reads it as the lead's, so the text names you. Early-access API that changes between releases; after Esc in the terminal, plugin sends are refused until your next input, and then Claude forwards that message (B)." Item 37608: "> The obstacle: today the plugin can only send to Claude, the lead. It has no way to reach reviewer, so the only route would be Claude forwarding the message, which you said should not be needed. | didn't know that, I thought plugin decides who to forward to. Then why plugin should parse it at all?"; "> What I found: Claude Code has a new plugin feature that lets a plugin send a message to an agent itself. So the plugin sends "explain xyz" straight to reviewer. It also tells Claude "alice wrote to @reviewer: explain xyz (already delivered)", and Claude only reads it. | erm. So it can be done... so it's not an obstacle then."; "> One exception: after you press Esc in the terminal, Claude Code blocks such plugin sends until you type something. For a message sent in that window, the plugin asks Claude to pass it on instead. | edge case".
- It replaces the page text of Q4 that D15 records as superseded.
- A Claude Code that cannot send the plugin's messages, a refused copy and Claude's goal: D27. An earlier agent after a restart: D28.
- Shapes: R4, R9, R15

### D18 (Q6). A leading mention of a member reaches Claude
- Decision: a message that starts with a SimpleX mention of a member reaches Claude without the plugin's question, as "@Claude what next?" and "@alice can you check?". Picking a member from the app's `@` menu makes a mention, which the message contains (`ChatItem.mentions`, keyed by the name in the text); agents are not members, so an agent's `@name` is plain text. A leading `@name` of no agent and no member is held (D16).
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:47:56 UTC
- Words: option A of Q6, chosen on the page: "Only a name of no agent and no member is held. “@Claude what next?” and “@alice can you check?” reach Claude without a question."; the note: "I'd say not name, but rather a mention, right?"
- Shapes: R11, R12

### D19 (Q7). The plugin only asks, and sends the held message on after an edit
- Decision: the plugin replies to a held message with a question only, with no commands: with one close match, "@reviwer is not an agent of this session. Did you mean @reviewer?"; with none, the list of the session's agents. When the person edits the held message to fix the name, the plugin sends it on to that agent, with no command; members below admin, whose `/` commands are refused, send it on the same way. The words of the question, and a reaction that confirms it: D24.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:49:09 UTC
- Words: option B of Q7, chosen on the page: "Send to Claude is /claude 123; with one close match: “@reviwer is not an agent of this session. Did you mean @reviewer? /forward @reviewer 123 · /claude 123”; with none, the list of agents. Editing the held message to fix the name sends it on, with no command, also for members below admin."; the note: "then just ask, and not offer commands at all in this case - editing is simpler."
- With the note, the owner removed the commands `/claude 123` and `/forward @reviewer 123` of option B, and with them the commands of D16's words.
- Shapes: R12, R13

### D20 (Q8). Claude's copy is added without a turn
- Decision: Claude's copy of a message that the plugin delivered to an agent is added to Claude's conversation without a turn, with Claude Code's plugin API `$.session.append`: Claude reads it at its next turn, with no extra turn and no extra alert. A test in part 3 checks that Claude Code starts no turn for an appended row.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:49:26 UTC
- Words: option B of Q8, chosen on the page: "Added to Claude's conversation without a turn (Claude Code's plugin API $.session.append): Claude reads it at its next turn; no extra turn, no extra alert. Confirmed by a test in part 3."
- Shapes: R4

### D21 (Q12). A member's or Claude's exact name counts as a mention
- Decision: a message that starts with a mention, or with the exact name of a member or of Claude, typed or picked from the app's `@` menu, goes to Claude: "@Claude what next?", typed without the menu, reaches Claude without a question. A message that starts with an agent's name goes to that agent; one that starts with any other `@word` is held (D16).
- Date: 2026-12-06
- Place: the session's SimpleX group, item 37654, 18:32 UTC; the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, its list "Decided", shown beside Q13 to Q15, which the owner answered from 23:07 to 23:09 UTC
- Words: item 37654: "> I will put this to you as a question, recommending that an exact member's or Claude's name counts like a mention. | the problem is that there can be several members with the same name. Mentions clarifies which. But ok, it will then be just sent to claude if some member name matches."; shown as decided on the page: "Leading names: a mention, or the exact name of a member or of Claude, goes to Claude; an agent's name goes to the agent; anything else is held."; item 38809, 23:09 UTC: "answered. All good questions."
- Letter case, a name of both an agent and a member, and Claude named beside agents: D30.
- Shapes: R11, R12

### D22 (Q13). The agent gets what Claude gets
- Decision: the agent's copy of a message has the sender's name, the quoted line of a reply, the text and the path of the message's file, so "@reviewer check this screenshot" reaches reviewer with the screenshot. A reaction to an agent's post goes only to Claude, as today: a 👍 on reviewer's report does not wake reviewer.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 23:07:26 UTC
- Words: option A of Q13, chosen on the page: "What Claude gets: the sender's name, the quoted line of a reply, the text and the file's path. A reaction to an agent's post goes only to Claude, as today."; its consequence on the page: "“@reviewer check this screenshot” reaches reviewer with the screenshot; a 👍 on reviewer's report does not wake reviewer."
- Shapes: R4

### D23 (Q14). One rule for messages, replies and edits
- Decision: the names at the start of a message decide where it goes (D15, D21). Without them, a reply to an agent's post goes to that agent, and every other message goes to Claude. An agent's posts are its marked messages, its progress message, Claude's `→ @NAME` line to it, its `⛔` stop alert and the plugin's `forwarded to @NAME` reply. "@tester fix the second issue", in reply to reviewer's report, goes to tester only. An edit is routed by its new text: editing "@reviewer" to "@tester" sends the new text to tester, so a wrong name is fixed by an edit.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 23:07:54 UTC
- Words: option A of Q14, chosen on the page: "One rule for messages, replies and edits: names at the start decide; without them, a reply to an agent's post (its messages, its progress message, Claude's line to it, its stop alert, the “forwarded” reply) goes to that agent, everything else to Claude. An edit is routed by its new text: editing “@reviewer” to “@tester” sends the new text to tester."; its consequence on the page: "“@tester fix the second issue”, as a reply to reviewer's report, goes to tester only; a wrong name is fixed by an edit."
- Shapes: R2, R11, R13

### D24 (Q15). The plugin's question has no instruction, and a reaction confirms it
- Decision: the plugin's question about a held message has no instruction: "@reviwer is not an agent of this session. Did you mean @reviewer?"; with several close agents, it names them, and with none close, every agent of the session. A 👍 or ✅ on the question confirms it: with one close agent, the plugin sends the held message to that agent, as after an edit (D19); with several close agents or none, a reaction cannot choose an agent, and only an edit sends the message on. A reply "yes" to the question goes to Claude (D23), which never got the held message.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 23:09:24 UTC
- Words: option B of Q15, chosen on the page: "Without the instruction: “… Did you mean @reviewer?”"; its consequence on the page: "Shorter; a “yes” in reply reaches Claude, which never got the held message."; the note: "Shorter is better, and thumbs up or check reaction should also be treated as a confirmation." Option A, which B shortens: "One question that says what to do: “@reviwer is not an agent of this session. Did you mean @reviewer? Edit your message to send it.”; with several close agents, it names them; with none close, it names every agent of the session."
- Read from the note: a reaction confirms the one close agent that the question suggests; it cannot choose one of several agents that the question names.
- Whose reaction confirms, and where other reactions on the question go: D27.
- Shapes: R12, R13

### D25. "forwarded to @NAME" is silent, the question is normal
- Decision: the plugin's reply `forwarded to @NAME` is posted silent, and its question about a held message is posted with normal priority.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, its list "Decided", shown beside Q13 to Q15, which the owner answered from 23:07 to 23:09 UTC; the session's SimpleX group, item 38809, 23:09 UTC
- Words: shown as decided on the page, "from your Q3 and Q8 answers": "Details: “forwarded to @NAME” is silent and the plugin's question is normal; “@alice @reviewer …” goes to reviewer, and Claude gets a copy without a turn."; item 38809: "answered. All good questions."
- Shapes: R3, R12

### D26. A member named beside an agent: Claude gets a copy
- Decision: a message that starts with a member's and an agent's names, as "@alice @reviewer ...", goes to reviewer, and Claude gets a copy without a turn (D20), not a prompt. D30 applies it also when Claude is named beside agents.
- Date: 2026-12-06
- Place: as D25
- Words: as D25
- Shapes: R4, R11

### D27 (Q16). What Claude gets of messages for agents
- Decision: when Claude Code cannot send the plugin's messages to agents, as a Claude Code without the plugin's hooks module (an older version, or plugins' hooks turned off), Claude gets each message to pass it on, as when Claude Code refuses a send (D17). When Claude Code refuses to add Claude's copy, Claude gets the message as a prompt marked as already delivered, with a turn. A message to agents does not resume Claude's blocked or paused goal: the goal stays blocked or paused until someone writes to Claude (goal D19). Any member's 👍 or ✅ on the plugin's question sends the held message on when one agent is close (D24); no reaction on the question reaches Claude.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved between 09:37 and 09:41 UTC
- Words: option A of Q16, chosen on the page: "(1) Claude gets the message to pass it on, as when a send is refused; (2) Claude gets it as a prompt marked as already delivered; (3) the goal stays blocked until someone writes to Claude; (4) any member's 👍 or ✅ confirms when one agent is close, and no reaction on the question reaches Claude."; its consequence, as Q16 stated it: "messages to agents work with every Claude Code version; a refused copy costs a turn; "@reviewer …" never restarts Claude's work on a goal; anyone in the group can confirm."
- Shapes: R4, R12, R13

### D30 (Q19). Names at the start of a message, as part 1 states
- Decision: the names at the start of a message are read as part 1 states them. A message that names Claude beside agents, as "@Claude @reviewer check the tests", goes to the agents, and Claude gets only the copy without a turn (D20, D26). Letter case is ignored in every name. A typed name of both an agent and a member addresses the agent; that member is reached by a mention from the app's `@` menu.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved between 09:37 and 09:41 UTC
- Words: option C of Q19, chosen on the page: "Part 1 as written: Claude named beside agents gets only the copy; letter case ignored; the agent's name wins."; the note: "is it about an edge case when both claude and team member is named? I think it's fine as is."
- It replaces, for these three details, the reading of the owner's words for D21 ("exact" name; "it will then be just sent to claude if some member name matches") that Q19 offered as options A and B.
- Shapes: R4, R11

## Agents

### D10. Unnamed subagents unchanged
- Decision: unnamed subagents keep their small-print progress messages.
- Date: 2026-11-22
- Words: "> Unnamed subagents: keep them as the small-print live messages | yes."
- Shapes: R7

### D11. Blocking one agent is not needed
- Decision: muting or blocking a single agent is not a requirement.
- Date: 2026-12-03
- Words: "> Blocking: a noisy teammate can be blocked or hidden on its own. | that I don't see as a concern"

### D12. Every agent's stop is shown
- Decision: the group shows when any agent stops.
- Date: 2026-11-28
- Words: "yes, also in small fonts - I need to know when it got stuck, doesn't matter if agent or subagent"
- Shapes: R8

### D13 (Q2). One progress message per agent
- Decision: each named agent has one progress message, as subagents have, `🤖 @reviewer · TASK`, moved to the end at each edit, silent. Between turns it shows "idle since HH:MM", without a clock and a stall warning, and stays in place; at its end, ✅ and its last result. A reply to it reaches the agent.
- Date: 2026-12-06
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved at 17:14:32 UTC
- Words: option A of Q2, chosen on the page: "One progress message per agent, as subagents, `🤖 @reviewer · TASK`, moved to the end at each edit, silent. Between turns “idle since HH:MM”, without a clock and a stall warning, and it stays in place; at the end ✅ and its last result. A reply to it reaches the agent. With 20 working agents the end of the group is their 20 messages."
- The idle time is in UTC: D29.
- Shapes: R9, R14, the choice of option D over B

### D28 (Q17). The agents' names are kept in the group's data
- Decision: the plugin keeps the names of the session's named agents and teammates in the group's data, for the session's life, also across a restart of the plugin's service and a new Claude Code process of the session. "@reviewer" then goes to the earlier agent: Claude Code resumes it, or refuses, and then Claude passes the message on (D17). The group's data is written when the set of known agents changes, not per post.
- Date: 2026-12-07
- Place: the plan's page on pagehost, https://app.simplex.chat/artifacts/p/ep/named-agents, saved between 09:37 and 09:41 UTC
- Words: option B of Q17, chosen on the page: "Names kept in the group's data: "@reviewer" goes to the earlier agent; Claude Code resumes it or refuses, and then Claude passes it on."; the note: "it's not per post, it's only per post that adds known agent or removes agent, right? how team members are removed btw?"
- Read from the note: the group's data is written only when the set of known agents changes, as at the first post of an agent with a new name, not at every post of an agent; so the agent of a post is not stored per post. Option B's text on the page, "one more write of the group's data per post of an agent", is replaced by it.
- Shapes: R2, R12, R15
