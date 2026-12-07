# SimpleX names launch: specification of the presale, the queue and testers

Part 3 of the plan: the second pull request, in two parts, the store service (simplex-chat) and the page (simplex.domains). Parts 1 and 2 hold the reasons and decisions.

## 1. Types

```haskell
-- [names] settings, StoreService.Config.NamesConfig: added
nSale :: Maybe SaleConfig

data SaleConfig = SaleConfig
  { scStart :: UTCTime,
    scPresaleHours :: Int,
    -- tester's name, token
    scTestingTokens :: [(Text, Text)],
    scInvoicesAtOnce :: Int
  }

-- the sale switch, kept in the database
saleOn :: Bool

-- StoreService.Names.Store.OrderPhase: added before OUnpaid
| OWaiting

-- StoreService.Names.Store.OrderPayment: added
| OPAwaiting ServicePaymentMethod

-- StoreService.Names.View.PhaseView: added
| PVWaiting {place :: Int, waiting :: Int}

-- GET /api/config, NamesSite: added
sale :: Maybe SaleView

data SaleView = SaleView
  { presaleAt :: SystemSeconds,
    opensAt :: SystemSeconds,
    open :: Bool,
    waiting :: Int
  }

-- the order command NCOrder: added
testingToken :: Maybe Text
testingOpensAt :: Maybe SystemSeconds

-- StoreService.Group.Command.GroupCmd: added
| GCSale SaleCmd

data SaleCmd
  = SCStatus
  | SCSale Bool
```

## 2. The rule

A waiting order gets its invoice when:

```
(saleOn && now >= saleStart) || (order has a valid testing token && now >= its testingOpensAt, or its placing without one)
```

An order is taken:

```
codesOnly                                   -> refused, codes_only, as today
the rule above holds, and no order waits    -> its invoice at once, as today
token valid                                 -> waits, at any time
now >= saleStart - presaleHours             -> waits
otherwise                                   -> refused, codes_only, as today
```

A token that is not in `testing_tokens` counts as none.

```mermaid
flowchart LR
  P["Pay"] --> T{"taken?"}
  T -- "no" --> R["refused: codes only"]
  T -- "yes" --> W["waiting: no invoice"]
  W --> Q{"the rule holds, and the order is first in the queue?"}
  Q -- "no" --> W
  Q -- "yes" --> F{"the name is free?"}
  F -- "no" --> X["closed: taken while waiting"]
  F -- "yes" --> U["unpaid: its invoice made"]
  U --> REST["the phases of today: paid, queued, committing, ..."]
```

## 3. State machines

The order, in the service:

| From | To | When |
|---|---|---|
| (new) | waiting | an order taken by the rule above |
| waiting | unpaid | its turn comes and its invoice is made |
| waiting | closed | another order holds its name, or at its turn its name is held or not available on chain |
| waiting | closed, unavailable | `/unavailable` matches its name, or at its turn the unavailable list does |
| unpaid | (as today) | |

The order's page:

| Service phase | The page shows |
|---|---|
| waiting, the sale time ahead | the countdown, the order's place and how many wait |
| waiting, the sale time past, the sale off | the sale as about to open, and the order's place |
| waiting, the sale open | the order's place, until its invoice comes |
| unpaid | the payment, as today |
| closed by a take while waiting | the name taken while waiting, and a link to search again |

## 4. Protocol and API

- `GET /api/config`: `names.sale` is present when `sale_start` is set.
- An order's view: `phase` `{"type": "waiting", "place": n, "waiting": m}`.
- `NCOrder`: optional `testingToken` and `testingOpensAt`, in seconds. A wrong token counts as none; `testingOpensAt` without a valid token is ignored.
- An order's view: `payment.invoiceId` once the order has an invoice; `phase` `{"type": "closed", "closedBy": "unavailable"}` for a waiting order closed by `/unavailable`.
- The testing link: `/register#token=<token>&opens=<ISO 8601 UTC time>`. The page keeps both for the tab's session, shows the presale as if it had started, and counts down to `opens`.
- The answer to a waiting order is `{"registrationId": ...}`, as to a code order. When its invoice is made, the page reads the invoice id from the order's view, `payment.invoiceId`.
- Old requests and answers keep working (P2).

## 5. Database

One migration, for SQLite and PostgreSQL, dated after master's newest:

```sql
CREATE TABLE sx_badge_service_name_sale (
  sale_on SMALLINT NOT NULL
);
INSERT INTO sx_badge_service_name_sale VALUES (1);
-- the name of the testing token a waiting order came with, and its opening time
ALTER TABLE sx_badge_service_name_registrations ADD COLUMN tester TEXT;
ALTER TABLE sx_badge_service_name_registrations ADD COLUMN tester_opens_at TIMESTAMPTZ;
DROP INDEX sx_badge_service_idx_name_registrations_held_label;
CREATE UNIQUE INDEX sx_badge_service_idx_name_registrations_held_label
  ON sx_badge_service_name_registrations (label_hash)
  WHERE live = 1 AND phase NOT IN ('unpaid', 'waiting');
```

## 6. Changes by module

| Module | Change |
|---|---|
| `Config.hs` | the four settings |
| `Names/Store.hs` | `OWaiting`, `OPAwaiting`, the switch's read and write, the queue's order, testers' orders past their opening time |
| `Names/Sale.hs` | the rule for taking an order, the sale's opening, testers' tokens |
| `Web/Names/Orders.hs` | a waiting order written without an invoice; the invoice of a waiting order at its turn |
| `Web/Names/Queue.hs` | the queue lane: waiting orders in arrival order, `invoices_at_once` at a time, within the shared ceilings |
| `Names/View.hs` | `PVWaiting` |
| `Web/Server.hs` | `sale` in the config answer |
| `Group/Command.hs`, `Group.hs`, `Service.hs` | `/sale`, `/sale on`, `/sale off`, for owners; `/sale` answers the sale's state, the times, the count of testers, and the counts of waiting and unpaid orders |
| page `config.ts`, `screens/order.ts`, `views/order.ts`, `views/search.ts`, the home | the presale home, the waiting order's page, the counts, the testing link |

## 7. Tests

| Rule | Test |
|---|---|
| R4 | a code order registers while the sale is off |
| R5 | before the sale, an order waits with no invoice; a token order gets one from its opening time |
| R6 | waiting orders get invoices in arrival order, at most `invoices_at_once` at a time |
| R7 | two waiting orders for one name both get invoices; the second payment gets "taken" |
| R8 | a token order is invoiced from its opening time while public orders wait for the sale; a wrong token is refused as `codes_only` |
| R10 | `/sale off` leaves open invoices payable and their orders registering |
| D13 | the switch kept across a restart; the sale opens at its time with no command |

## 8. Order of work

1. simplex-chat: the service, with its tests.
2. simplex.domains: the page, on the service's API, with its screens.
3. simplex-chat: the page's pin.
