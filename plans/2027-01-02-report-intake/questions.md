# Questions

Q1 to Q3, Q5 to Q8 and Q11 are answered: the decisions D10 to D17 and D19 in [2-decisions.md](2-decisions.md). Q4
fell away with the withdrawal of D6.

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

## Q12. How the bot treats a report it receives twice for the same group

Decisions around it: D8 (one message per report), D16 (a pending message is updated as new with its content
unchanged), D19 (the report type). The app plan lets a person send a report again to the servers where it failed,
and sends it to SimpleX Chat again only while SimpleX Chat has not accepted it (the app plan's section 4 at
`95544a12f`, lines 373-374). A service request gives the bot a request ID, the report and, for a signed
request, the signer's key (`events.ts:477-483`; `Library/Subscriber.hs:1447-1450`); the app sends the report
unsigned (the app plan's section 4, "Core command": `sendServiceRequestTo ... Nothing report`), each request
arrives on its own one-time connection (R1), and the agent drops only a retransmission of the same request
(simplexmq `Agent.hs:4036-4042`). So two reports from one person are two requests, alike only in their content,
and a report reaches the bot again only when its earlier answer `accepted` was lost after the message was posted,
or when the person reports the group again.

- Option A, recommended: every report is a new message (D8), and the bot adds nothing. The team sees two messages
  with the same links; the daily limit counts both.
- Option B: the joined link of a new report is compared with the pending entries; on a match, the new message
  starts with a line naming the earlier report's time. Cost: the joined link stored in each entry; one more line
  in the message; a match only while the earlier report is pending.
- Option C: on a match, the pending message is updated as new with the new report's text in place of a second
  message. Cost: the content of a pending message changes, against D16, and the earlier answers leave the chat.
