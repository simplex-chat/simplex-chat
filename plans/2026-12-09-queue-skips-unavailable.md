# Queued orders of an unavailable method

Merge after [plans/2026-12-08-unavailable-methods](2026-12-08-unavailable-methods/1-people.md) (#8499), whose `names.methods` this uses. Its question Q6.

## Problem

In the presale queue, an order of an unavailable method takes a token of the BTCPay ceiling, 30 invoices a minute for all clients, and calls BTCPay, which refuses it. During a Monero outage, queued Monero orders spend the tokens that Bitcoin orders share.

## Rule

| | Rule |
|---|---|
| Q1 | At its turn, after the name checks, an order whose method is not in `names.methods` is kept: no provider call and no ceiling token. |
| Q2 | It keeps its place: its `created_at` and its place on its page are unchanged. |
| Q3 | The orders behind it are invoiced in their turn meanwhile, as behind an order whose invoice was not made. |
| Q4 | A minute later it is due again, first among the due orders, so it is invoiced in its turn once its method is listed again. |

## Flow

```mermaid
flowchart TD
  P[queue pass: earliest waiting orders, past the kept ones] --> N{name checks}
  N -->|name unavailable or taken| C[closed]
  N -->|chain read failed| K[kept a minute]
  N -->|free| M{method in names.methods}
  M -->|no| K
  M -->|yes| T{ceiling token}
  T -->|none| L[pass waits the ceiling]
  T -->|taken| I{provider invoice}
  I -->|made| W[invoiced]
  I -->|failed| F[method unlisted, kept a minute]
```

## Change

- `invoiceWaiting` in `Web/Names/Orders.hs`: reads `msAvailable` and answers `INKept` for an unlisted method before `takeToken`.
- README, Presale; `docs/names.md` 3.14.

## Tests

| Rule | Test (NamesOrdersTests) |
|---|---|
| Q1 | `testUnlistedOrderSkipped`: with the ceiling spent, the pass keeps the order, makes no provider call, and the order waits |
| Q2–Q4 | `testUnlistedOrderWaits`: the order behind is invoiced, nothing is due within the minute after the method returns, then the skipped order is invoiced |
