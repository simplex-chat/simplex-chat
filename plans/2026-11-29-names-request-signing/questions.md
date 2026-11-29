# Requests about names, signed on the transport layer: open questions

## What people see

### Q11. How does a name code without an order appear in Your names?

- Problem: a name code added to the page is kept when find lists no order for it (D21). Your names has a row for a code saved at checkout before its order existed: the name, with "Checkout not finished", "No order was made" or "Not checked", and Find again. A code entered in Check your code has no name.
- Options:
  - a. That row, with the code in place of the name and "No order was made"; Find again stays.
  - b. A new row of its own.
- Recommendation: a, rendered before it is built.
- Sources: D21.

## Details

### Q10. When are the old forms removed?

- Problem: until then, an order's id alone reads it (R1), and the old messages of the name key are taken (P2).
- Options:
  - a. In a later pull request, once no page loaded before the change can be in use; its date decided then.
  - b. Never.
- Recommendation: a.
- Sources: D25, D27.

### Q12. What does the request signature cover?

- Problem: a read's binding and parameters are in its query, and a path with its query can pass 255 bytes, the limit of `Encoding`'s byte strings.
- Proposal: SHA-256 of `smpEncode (session, method, sha256 (path <> query), sha256 body)`, signed by the request key.
- Recommendation: as proposed.
- Sources: D1, D26.
