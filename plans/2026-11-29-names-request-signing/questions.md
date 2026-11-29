# Requests about names, signed on the transport layer: open questions

Two questions are open: what a binding limits, and how long a page session lasts.

## Open

### Q1. What does a request key's binding limit?

- Problem: the service keeps no request keys (D8, D11), so it cannot revoke one. A key the app hands to the page in a link (R7) can be read wherever the link is: browser history, sync, extensions.
- Proposal:
  - an expiry inside the signed binding, `RequestKey(owner, scheme, key, expires)`, chosen by the client: about an hour for a key in a link, longer for a key the app keeps;
  - optionally, what the key may do: a link's key reads and pays the order, and neither cancels it nor chooses another name.
- Recommendation: the expiry, and the limit for a link's key.
- Sources: D7, D8, D11.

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
