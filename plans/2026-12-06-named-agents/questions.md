# Named agents in session groups: open questions

Answered: Q1 by D5, Q2 by D13, Q3 by D14, Q4 by D15, Q5 by D17, Q6 by D18, Q8 by D20, Q12 by D21, Q13 by D22, Q14 by D23, Q16 by D27, Q17 by D28, Q18 by D29, Q19 by D30 and Q21 by D31; Q7 and Q15, on held messages, by D31, which replaced them. The owner's note to Q4 is entered as D9, and the details shown as decided beside Q13 to Q15 as D25 and D26. Q9 is merged into Q15, and Q10 and Q11 into Q14. With them, the owner chose option D of [1-people.md](1-people.md#3-product-surface) and its addressing.

Q22 and Q23 are open. Both are on the plan's page, https://app.simplex.chat/artifacts/p/ep/named-agents, beside the simpler design that it shows.

## Q22. Agents after restarts

- Open: whether the plugin keeps the agents' names in the group's data.
- Decided around it: D28 keeps the names of the session's named agents and teammates in the group's data, so `@NAME` and a reply to an agent's post reach an earlier agent after a restart of the plugin's service or of Claude Code; Claude Code resumes it, or refuses, and then Claude passes the message on (D17).
- A, recommended. Nothing stored: messages go to agents by name, as in the simpler design of the page, and Claude Code finds the agent itself, so after `claude --resume` `@NAME` and replies still reach it. After a plugin update, a reply to an agent's post still reaches it; its progress message comes back at its next event; `@NAME` for an agent silent since the update goes to Claude, which passes it on. Consequence: the same outcome in almost every case, with about 80 lines and 3 tests less.
- B. The names kept in the group's data, as D28 states. Consequence: `@NAME` also reaches an agent that was silent since a plugin update.

## Q23. Rare stops and day-old progress messages

- Open: whether the plugin keeps two additions of part 3 for rare cases.
- Decided around it: D12 shows the stop of every agent in the group. Part 3 adds a `⛔ @NAME stopped` alert when a teammate ends at an API error (section 0, "an agent's stop"), and posts a progress message anew when the core no longer edits it, after a day (section 0, "a progress message the core no longer edits").
- A, recommended. Today's behaviour: a teammate that ends at an API error shows it in its own progress message, in small print; usage limits keep today's alerts; a progress message ends after 23 hours, and the agent's next event posts a new one. Consequence: about 65 lines, 3 tests and one hard check in a real session less.
- B. Part 3's alert and posting anew. Consequence: a teammate's API error is an alert of its own.
