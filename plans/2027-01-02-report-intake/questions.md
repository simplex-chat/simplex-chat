# Questions

Q1 to Q3 and Q5 to Q8 are answered: the decisions D10 to D17 in [2-decisions.md](2-decisions.md). Q4 fell away
with the withdrawal of D6.

## Q9. Through which route the bot reads the reported links

Decisions around it: D13 (the bot tries every link and shows the state of each). Reading a link's data is a
request to the link's server. The bot's core runs with the agent's default network settings, in which requests to
a server go to that server directly (simplexmq `Simplex.Messaging.Client`, `defaultNetworkConfig`,
`smpProxyMode = SPMNever`); the bot sets no network configuration today
(`apps/simplex-support-bot/src/index.ts:96-121`).

- Option A, recommended: at start, the bot sets the SMP proxy mode `unknown` (`apiSetNetworkConfig`,
  `packages/simplex-chat-nodejs/src/api.ts:1011`), so that a server the bot has no queues on is reached through
  the bot's own servers, for the links it reads and for everything else it sends to such servers. The bot's address
  is seen by its own servers only; customers' messages already go to the bot's servers.
- Option B: read links directly, as the bot's core does today. The server of a reported link sees the bot's
  address with each read.

## Q10. How often a pending report's message is updated as new

Decisions around it: D16 (a pending report's message is updated as new, unchanged, until its checkmark), D17 (a
report message has the important priority). Each update makes the message last in the chat and unread for every
member, and, as it keeps the important priority, alerts as a new important message does. The period is an option
of the bot; its default is asked here.

- Option A, recommended: every 24 hours. A report left unprocessed comes back once a day, about the hour it
  arrived.
- Option B: every 12 hours. Twice the alerts for a report left over a weekend.
- Option C: every 6 hours. A report left for a day alerts four times.

## Q11. Whether the report form's reason and comment travel in the report

Decisions around it: D19 (the report type: the link joined through, the profile, the results per server), D5 (the
message names the person's reason and comment). The question is asked with the app plan's type; the bot's message
and checks follow the answer.

- Option A, recommended: the reason and the comment travel in the report. The message ends with the line
  `reason: … · comment: …` (R3, R8), and a comment over the server form's limit is refused (R6). The comment is
  the one text the person wrote for a reader, and the support team is its reader when the servers' reports fail.
- Option B: the reason and the comment go to the servers only. The message ends with the last server line, and
  R8 falls away.
