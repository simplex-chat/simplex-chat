# Requests about names, signed on the transport layer: open questions

Three questions are open: where an SMP service request carries the binding, what a key in a link may do, and how long a page session lasts.

## Open

### Q3. Where does an SMP service request carry the binding?

- Problem: the binding goes with every request (D8), outside the request's data (D1). simplexmq's service request has a signature with its public key (`RequestSignature`, `Agent/Protocol.hs:928`) and no place for a credential of that key.
- Options:
  - a. In simplexmq's `RequestSignature`, an optional credential beside the key and the signature, opaque to the agent and handed to the service with the key the agent verified: the binding is on the transport layer; simplexmq changes, with an agent version.
  - b. In the chat's envelope `StoreServiceRequest`, beside the badges' purchase key, which the service compares with the key that signed (`Service.hs:654-660`): no change to simplexmq; the binding sits in the payload the agent signs, outside the command.
- Recommendation: a; the binding is the request key's credential, so it belongs with its signature.
- Sources: D1, D8.

### Q1. What may the key the app hands to the page do?

- Problem: the key in the link (R7) can be read wherever the link is: browser history, sync, extensions. Its binding's expiry ends it (D13); until then it acts on the order.
- Proposal: the binding names what the key may do; a link's key reads and pays the order, and neither cancels it nor chooses another name.
- Recommendation: as proposed, with a link's binding expiring after an hour.
- Sources: D7, D11, D13.

### Q2. How long does a page session last?

- Problem: a session binds the page's requests to it (D1). While it lasts, a copied request works on it again.

| Session | For | Against |
|---|---|---|
| Short, such as 10 minutes | A copied request works for at most that long; less state in the service | The page renews sessions and retries refused requests; long polls of an order's status, a card check with 3-D Secure and a wait for a crypto payment cross the limit |
| Never expiring | No renewals | A copied request works while the page is open; the service's sessions only grow |
| Expiring after 1 hour without a request | Polls and slow payments keep it; abandoned sessions are dropped | A copied request works while the page is in use |

- Copying a request needs access to an endpoint, which usually reaches the session and the page as well; a short lifetime gains little, and mostly bounds the service's state.
- Optional: a counter signed with each request stops a copied request even within its session, at the cost of ordering concurrent requests and long polls, and a counter per session.
- Recommendation: expiry after 1 hour without a request, with no hard limit.
- Sources: D1.
