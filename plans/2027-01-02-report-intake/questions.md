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
