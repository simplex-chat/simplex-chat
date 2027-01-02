# Questions

Q1 to Q3 and Q5 to Q13 are answered: the decisions D10 to D17 and D19 to D24 in [2-decisions.md](2-decisions.md).

## Q14. The defaults of the bot's network options

Decisions around it: D20 (the CLI's options). Without the options, the bot's core runs with the agent's defaults,
private routing `never` and fallback `yes` (`src/Simplex/Chat.hs:106`, `Mobile.hs:289-297`; simplexmq
`Client.hs:438-444`), while the CLI sets `unknown` and `protected` beside its options
(`src/Simplex/Chat/Terminal.hs:58-63`).

- Option A, recommended: the CLI's `unknown` and `protected` when the options are absent.
- Option B: the core's `never` and `yes`.
