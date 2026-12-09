# Queued orders of an unavailable method

Merge after [plans/2026-12-08-unavailable-methods](2026-12-08-unavailable-methods/1-people.md) (#8499), whose `names.methods` this uses. Its question Q6.

## Problem

In the presale queue, an order of an unavailable method takes a token of the BTCPay ceiling, 30 invoices a minute for all clients, and calls BTCPay, which refuses it. During a Monero outage, queued Monero orders spend the tokens that Bitcoin orders share.

## Rule

| | Rule |
|---|---|
| Q1 | A pass reads only waiting orders whose method is in `names.methods`: an order of an unlisted method makes no provider call and takes no ceiling token. |
| Q2 | It keeps its place: its `created_at` and its place on its page are unchanged. |
| Q3 | The orders behind it are invoiced in their turn, in the same pass, however many unlisted orders are ahead. |
| Q4 | Once its method is listed again, the next pass takes it in its turn. |
| Q5 | An order whose method is unlisted between the pass's read and its turn is kept as an order whose invoice is not made, and tried again a minute later. |
| Q6 | A method unlisted by mistake holds only its own waiting orders. |
| Q7 | Waiting orders of a method without a configured provider are passed over too; the first pass that finds them logs their count as a warning and tells the group, once while they wait. |

## Flow

```mermaid
flowchart TD
  P[queue pass: earliest waiting orders of the listed methods, past the kept ones] --> N{name checks}
  N -->|name unavailable or taken| C[closed]
  N -->|chain read failed| K[kept a minute]
  N -->|free| M{method still listed}
  M -->|no| K
  M -->|yes| T{ceiling token}
  T -->|none| L[pass waits the ceiling]
  T -->|taken| I{provider invoice}
  I -->|made| W[invoiced]
  I -->|failed| F[method unlisted, kept a minute]
```

## Other kept orders

A kept order is out of the pass's window until its minute ends, then first again. A pass that moves nothing waits 5 s, so kept orders that keep failing hold the window at about (60 s / 5 s + 1) × `invoices_at_once` orders deep, as on master:

| Kept because | Effect |
|---|---|
| the provider failed the invoice | the method is unlisted at once (#8499), so its other orders leave the window until the next check |
| the provider fails invoices while its check succeeds | each check, every 15 s, lets one pass take up to `invoices_at_once` of that method's orders; other methods' orders are invoiced between |
| the chain read of the name failed | holds the window only when it fails for that many orders, that is, for nearly every name |
| the order changed while its invoice was made | one order at a time |

Unchanged here.

## Change

- `nextWaiting` in `Names/Store.hs`: `method IN` the listed methods; none listed reads nothing.
- `queuePass` in `Web/Names/Queue.hs`: passes `msAvailable` to `nextWaiting`; counts the waiting orders by method (`waitingByMethod`, in place of the waiting count it read) and alerts the methods without a provider not alerted while their orders wait (`ssUnprovided` in `SaleState`).
- `invoiceWaiting` in `Web/Names/Orders.hs`: answers `INKept` for a method unlisted after the read, before `takeToken`.
- README, Presale and Payment methods; `docs/names.md` 3.14.

## Tests

| Rule | Test (NamesOrdersTests) |
|---|---|
| Q1, Q5 | `testUnlistedOrderSkipped`: with the ceiling spent, the pass takes nothing and makes no provider call, the order waits, and `invoiceWaiting` for its unlisted method answers `INKept` before the ceiling |
| Q2–Q4 | `testUnlistedOrderWaits`: with two unlisted orders ahead and one order a pass, the order behind is invoiced in the first pass; once the method is listed, the two are invoiced in their order |
| Q3 | `testUnlistedOrdersLeaveWindow`: with 14 unlisted orders ahead, more than 13 times what a pass takes, the order behind is invoiced in the first pass |
| Q5 | `testKeptOrderPassed`: an order whose invoice was not made is tried again a minute later once its method is listed |
| Q7 | `testUnprovidedOrdersAlerted`: two waiting card orders without a card provider are passed over, with one report in two passes |
