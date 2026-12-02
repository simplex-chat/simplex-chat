# SimpleX names launch: open questions

## Q1. A waiting order whose name someone else buys first

- At its turn, the service finds the name held by a paid order (P5, R7).
- Options:
  - a. The order ends; its page says the name was taken while waiting, with a link to search again, as a new order at the back of the queue.
  - b. The order keeps its place for another name, as a paid order chooses another name today.
- Recommendation: a.

## Q2. Leaving the queue

- Options:
  - a. No cancel for a waiting order; its invoice, when it comes, can be left to expire.
  - b. A cancel on the waiting order's page.
- Recommendation: a.

## Q3. An invoice that expires after the order's turn came

- Today's page offers "Get a new invoice".
- Options:
  - a. During the sale, the new invoice comes through the queue, at the back.
  - b. At once, ahead of the queue.
- Recommendation: a.

## Q4. Pages loaded before this change

- The presale needs `codes_only` off; a page loaded before this change cannot show a waiting order (P2).
- Options:
  - a. Accept it: register.simplex.domains redirects before the presale (D3), and cached pages update at their next load.
  - b. Answer old requests as before: an invoice at once, past the queue.
- Recommendation: a.

## Q5. The texts

The countdown strip, the waiting order's page in each state, the name taken while waiting, and the count of waiting orders. They come to the owner as screens.
