# Requests about names, signed on the transport layer: open questions

Questions found while part 3 was written. The work follows each recommendation until it is answered.

## What people see

### Q3. What does an order link show in a browser without the order's name code?

- Problem: every read of an order is signed by its name code (R1), so a browser without the code cannot read the order its link names. Today such a browser shows the order: its payment details, its stage, its outcome.
- Options:
  - a. A browser holding other name codes asks find with each; one that lists the order opens it. Otherwise the existing screen "The name code is not in this browser", with "Enter your name code", is shown before any read. The order's screens without the code are no longer reached.
  - b. The order's id alone keeps a read of its stage, unsigned, as today: contradicts R1 and D9.
- Recommendation: a.
- Sources: R1, D9.

## Details

### Q4. One session per page load, or one per name code?

- Problem: a page that holds several name codes makes requests for each.
- Options:
  - a. One session per page load: the requests of one load reach the service on one connection anyway.
  - b. One session per name code: a session request per code at each load, and more sessions for the service to keep.
- Recommendation: a.
- Sources: D5, D17.

### Q5. How far ahead may a binding expire?

- Problem: a binding's expiry is the only end of its key's authority (D13).
- Options:
  - a. The service refuses an expiry more than 24 hours ahead; the page binds for 1 hour and binds again with 5 minutes left. A link's binding of 2 hours or more (D16) fits.
  - b. No limit: a client may bind a key for years.
- Recommendation: a.
- Sources: D13, D16.

### Q6. Which EIP-712 domain does the binding use?

- Problem: simplexmq's EIP-712 domain always names a verifying contract.
- Options:
  - a. Name `SimplexNameRequests`, version `1`, the deployment's chain id, verifying contract the sponsor: a binding is good on one deployment only.
  - b. A domain without a verifying contract: a change to simplexmq.
- Recommendation: a.
- Sources: part 1, section 5.

### Q7. How does the service read the request key?

- Problem: simplexmq parses no secp256k1 public key.
- Options:
  - a. The binding holds the key's 33 compressed bytes; the service recovers the public key from the request's signature and compares its compressed bytes with them.
  - b. A key parser added to simplexmq.
- Recommendation: a.
- Sources: part 1, section 5.

### Q8. One command type per route, or one sum of all commands?

- Problem: part 1 sketches one sum of commands; on HTTPS each route already names its command.
- Options:
  - a. One record per route, inside one `NameRequest` envelope; the sum of commands is added with a channel that needs it.
  - b. One sum now, each route refusing every command but its own.
- Recommendation: a.
- Sources: P4, D14.

### Q9. What happens to a page left open when the service changes?

- Problem: the page and the service are deployed together; a tab loaded before has the old page.
- Options:
  - a. The old page's order requests are refused until the tab is loaded again; nothing of an order is lost, as orders are kept by the service.
  - b. The service keeps the old requests for a while: unsigned reads, against R1.
- Recommendation: a.
- Sources: R1.
