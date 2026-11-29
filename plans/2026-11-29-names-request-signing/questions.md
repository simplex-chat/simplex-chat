# Requests about names, signed on the transport layer: open questions

One question is open, and one detail has a default that applies unless the owner objects.

## Open

### Q1. How does the page pay an order the app placed?

- Problem: in names in the apps, a person pays the app's order on simplex.domains. The page holds no key for that order, and a request the app signed is bound to the app's connection, so the page cannot send it again.
- Proposal: the app asks the store service over SMP, signed and bound as every request, to open a page session for its order. The link the app opens holds only that session value. On that session the page can only pay that one order.
- Recommendation: as proposed.
- Sources: D1, D8; simplex-chat/simplex-chat#8355, its D63 and D65.

## Details

### Q2. How long does a page session last?

- Default: until 30 minutes pass without a request on it; the page asks for a new one when it is refused.
- Sources: D1.
