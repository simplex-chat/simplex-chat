# SimpleX names launch: open questions

Q1 to Q3 follow what the service already does in the same cases; they stay here until the owner confirms them.

## Q1. A waiting order whose name someone else buys first

- Another order holds the name, by its payment, by a code or as the name selected for it; or, at its turn, the service finds the name held or not available on chain (P5, R7, D23).
- Built: the order is closed as cancelled at once, as the other orders' open invoices for the name are; its page says the name was reserved before its invoice was ready, with a link to search again.

## Q2. Leaving the queue

- Built: no cancel for a waiting order, as cancelling works on invoices; its invoice, when it comes, can be left to expire.

## Q3. An invoice that expires after the order's turn came

- Today's page offers "Get a new invoice", which places a new order.
- Built: the new order follows the rule of any order: an invoice at once when nobody waits, otherwise a place at the back.

## Q4. Pages loaded before this change

- The presale needs `codes_only` off; a page loaded before this change cannot show a waiting order (P2).
- Recommendation: accept it: register.simplex.domains redirects before the presale (D3), and cached pages update at their next load.

## Q5. The texts

The sale line, the waiting order's page in each state, the name no longer available, and the queue's chip on Your names. They come to the owner as screens.
