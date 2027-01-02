# Questions

Q1 to Q3 and Q5 to Q12 are answered: the decisions D10 to D17 and D19 to D23 in [2-decisions.md](2-decisions.md).

## Q13. The cap on a report's distinct links

Decisions around it: D19 (the report type), D7 (one post per server). The app plan caps the report to SimpleX Chat
at 20 distinct links, the link joined through first, then the description's links in their order, while every
link is posted to its server; the bot refuses a report with more (R6). The cap is built unless decided otherwise.

- Option A, recommended: 20 distinct links, in both plans.
- Option B: the bot accepts any number of links, and the message lists them all.

## Q14. The defaults of the bot's network options

Decisions around it: D20 (the CLI's options). Without the options, the bot's core runs with the agent's defaults,
private routing `never` and fallback `yes` (`src/Simplex/Chat.hs:106`, `Mobile.hs:289-297`; simplexmq
`Client.hs:438-444`), while the CLI sets `unknown` and `protected` beside its options
(`src/Simplex/Chat/Terminal.hs:58-63`).

- Option A, recommended: the CLI's `unknown` and `protected` when the options are absent.
- Option B: the core's `never` and `yes`.
