# Directory search over streamed service replies: decisions

The owner's decisions, each with its date and place.

## Scope

### D1. Directory search over streamed replies; MCP paused

- Decision: the directory search is built on streamed service replies, without the constraints of MCP.
  The design of MCP over service RPC is paused.
- Date: 2026-12-16
- Place: the SimpleX group of the cc Claude Code session, the owner's message of about 20:40 UTC.
- Shapes: R1, R6

### D4. Up to 10 results

- Decision: a directory search returns up to 10 results for one request.
- Date: 2026-12-15
- Place: the SimpleX group of the cc Claude Code session, the owner's message about MCP and service RPC.
- Shapes: U1, R6

### D5. Results fill in

- Decision: the results of a directory search are shown in the app as they arrive,
  so that something is shown sooner on a slow network.
- Date: 2026-12-15
- Place: the SimpleX group of the cc Claude Code session, the owner's reply about service RPC.
- Shapes: U1, R3

## Service requests in the chat core

### D2. The first reply returned, the others as events

- Decision: a service request command returns the first reply; each later one is an event.
  How the replies are used is decided above the RPC layer.
- Date: 2026-12-15; it replaces the decision of 2026-07-22 that the command waits for the response.
- Place: the SimpleX group of the cc Claude Code session, the owner's message about MCP and service RPC;
  before it, [plans/2026-07-22-service-rpc-chat.md](../2026-07-22-service-rpc-chat.md), D1.
- Shapes: R4

### D3. Nothing stored

- Decision: the chat core stores no service request; the agent's invitation ID is passed to the bot and back.
- Date: 2026-07-22
- Place: [plans/2026-07-22-service-rpc-chat.md](../2026-07-22-service-rpc-chat.md), D2, confirmed there.
- Shapes: R11

## Encoding of responses

### D6. Lines, with the cursor as a line

- Decision: a streamed response is encoded as lines of JSON, one value each, decoded as each line is complete;
  the cursor of a search is a line of the response, the first or the last.
- Date: 2026-12-16
- Place: the SimpleX group of the cc Claude Code session, the owner's message on JSONL.
- Shapes: R1, R6

### D7. Each entity compressed alone

- Decision: each entity is compressed on its own, and as many as fit are sent in one message;
  an entity can be split between messages.
- Date: 2026-12-16
- Place: the SimpleX group of the cc Claude Code session, the owner's message of about 20:40 UTC.
- Shapes: R2

### D8. Blob encoding in the service and the app

- Decision: how a response is encoded into blobs is decided by the directory service and the apps;
  the RPC layer sends and delivers the blobs and does not read them.
- Date: 2026-12-16
- Place: the SimpleX group of the cc Claude Code session, the owner's message on block encodings.
- Shapes: R2, R3
