# Requests about names, signed on the transport layer: open questions

One question is open: how long a page session lasts.

## Open

### Q2. How long does a page session last?

- Problem: every page request is signed over a session value the service issues (D1), so a request copied from one session is refused on another; within its session, a copied request works again while the session lasts.

| Session | For | Against |
|---|---|---|
| Short, such as 10 minutes | A copied request works for at most that long; less state in the service | The page renews sessions and retries refused requests; long polls of an order's status, a card check with 3-D Secure and a wait for a crypto payment cross the limit |
| Never expiring | No renewals | A copied request works while the page is open; the service's sessions only grow |
| Expiring after 1 hour without a request | Every request, polls included, extends it; abandoned sessions are dropped | A copied request works while the page is in use |

- Copying a request needs access to the browser or a TLS proxy, which reaches the session as well; a short lifetime gains little, and mostly bounds the service's state.
- Optional: a counter signed with each request stops a copied request even within its session, at the cost of ordering concurrent requests and long polls, and a counter per session.
- Recommendation: expiry after 1 hour without a request, with no hard limit.
- Sources: D1.
