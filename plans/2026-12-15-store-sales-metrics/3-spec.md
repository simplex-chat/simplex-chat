# Store sales in the metrics: specification

Part 3 of the plan. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

## 1. Types

`StoreService.Store`:

```haskell
data SaleKind = SKNew | SKRenewal
  deriving (Eq, Show)

data RefundKind = RKRefund | RKDispute
  deriving (Eq, Show)

-- TextEncoding: "balance", "card_refund", "card_dispute"
data NameRefundSource = NRBalance | NRCardRefund | NRCardDispute
  deriving (Eq, Show)

data Booking k = Booking
  { bookedAt :: UTCTime,
    bookedProduct :: InvoiceKind,
    bookedProvider :: PaymentProvider,
    bookedKind :: k,
    bookedAmount :: Maybe (Int64, Text)
  }
  deriving (Eq, Show)

sales :: DB.Connection -> IO [Booking SaleKind]
refunds :: DB.Connection -> IO [Booking RefundKind]
```

`StoreService.Metrics`:

```haskell
shownDays :: Integer
shownDays = 30

salesText :: UTCTime -> [Booking SaleKind] -> Text
refundsText :: UTCTime -> [Booking RefundKind] -> Text
periodText :: Text -> Text -> (k -> Text) -> UTCTime -> [Booking k] -> Text
```

`StoreService.StoreReceipts`:

| Field of `StoreCharge` | Before | After |
|---|---|---|
| refund | `revoked :: Bool` | `revokedAt :: Maybe UTCTime` |

| Store | `revokedAt` |
|---|---|
| App Store | `revocationDate` of the signed transaction, in milliseconds |
| Google Play | `Nothing` |
| mock | `Nothing` |

`StoreService.Names.Store`:

```haskell
recordReversal :: DB.Connection -> Text -> InvoiceId -> Reversal -> UTCTime -> IO (Maybe USDCents)
```

## 2. State machines

A row of `subscription_charges`, by `(payment_id, provider_charge_ref)`:

| Report of the store | Row before | Row after |
|---|---|---|
| charge, no revocation | none | `revoked_at` NULL |
| charge, revoked at T | none | `revoked_at` T |
| charge, no revocation | `revoked_at` NULL | `revoked_at` NULL |
| charge, no revocation | `revoked_at` T | `revoked_at` T |
| charge, revoked at T | `revoked_at` NULL | `revoked_at` T |
| charge, revoked at T2 | `revoked_at` T | `revoked_at` T |

```
insertSubscriptionCharge:
  INSERT the charge with revoked_at
  ON CONFLICT (payment_id, provider_charge_ref)
    DO UPDATE SET revoked_at = excluded.revoked_at
    WHERE sx_badge_service_subscription_charges.revoked_at IS NULL AND excluded.revoked_at IS NOT NULL
```

The service records the store's latest charge at these subscription checks, also when the check ends the coverage:

| Check | Records the latest charge |
|---|---|
| `renewSubscription` | unless its period does not end after its start |
| `checkStoreBeforeMonth` | always |
| `checkStoreDuringCoverage` | when the charge is granted<br>when it is not grantable<br>when the check ends the coverage |

Rows of `name_refunds`:

| Writer | Event | Row |
|---|---|---|
| `refundBalance` | the balance is refunded | `balance`, the cents, now |
| `recordReversal` | a new Stripe dispute | `card_dispute`, the dispute's cents, now |
| `recordReversal` | a new Stripe refund total | `card_refund`, the rise of the total, now |
| `recordReversal` | the same event again | none |
| `recordReversal` | a refund total that rises by 0 | none |

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Prometheus
  participant M as metricsApp
  participant D as Database
  P->>M: GET /metrics
  M->>D: sales and refunds, in the scrape's transaction
  D-->>M: settled payments
  D-->>M: later charges
  D-->>M: revoked charges
  D-->>M: name refunds
  M->>M: count and sum by day and by month
  M-->>P: simplex_store_sales_*<br>simplex_store_refunds_*
```

## 4. Protocol and API

Eight gauges on the metrics page, after the service gauges:

| Gauge | Value |
|---|---|
| `simplex_store_sales_daily` | count |
| `simplex_store_sales_daily_amount` | sum of minor units |
| `simplex_store_sales_monthly` | count |
| `simplex_store_sales_monthly_amount` | sum of minor units |
| `simplex_store_refunds_daily` | count |
| `simplex_store_refunds_daily_amount` | sum of minor units |
| `simplex_store_refunds_monthly` | count |
| `simplex_store_refunds_monthly_amount` | sum of minor units |

Labels of the daily gauges:

| Label | Values |
|---|---|
| `day` | `YYYY-MM-DD`, the last `shownDays` UTC days |
| `product` | `badge`<br>`name` |
| `provider` | `crypto`<br>`stripe`<br>`apple`<br>`google` |
| `kind` | sales: `new`<br>sales: `renewal`<br>refunds: `refund`<br>refunds: `dispute` |
| `currency` | the payment's currency in lower case, amount gauges only |

The monthly gauges have `month`, `YYYY-MM`, in place of `day`, from the month of the first sale or refund to the current month.

Each label set with a sale or refund in a period shown has a sample in every period shown, 0 where it has none.
A sale without an amount is counted and left out of the amount gauges.
For an empty list, the four gauges of the list are omitted.

## 5. Database

Migration `20261215_refunds`.

SQLite, up:

```sql
ALTER TABLE sx_badge_service_subscription_charges ADD COLUMN revoked_at TEXT;

CREATE TABLE sx_badge_service_name_refunds(
  name_refund_id INTEGER PRIMARY KEY AUTOINCREMENT,
  registration_id TEXT NOT NULL REFERENCES sx_badge_service_name_registrations(registration_id) ON DELETE CASCADE,
  source TEXT NOT NULL,
  cents INTEGER NOT NULL CHECK (cents > 0),
  created_at TEXT NOT NULL
) STRICT;

CREATE INDEX sx_badge_service_idx_name_refunds_registration ON sx_badge_service_name_refunds(registration_id);
```

Postgres, up: the same with `TIMESTAMPTZ` for times and `BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY` for the id.

Both, down:

```sql
DROP INDEX sx_badge_service_idx_name_refunds_registration;
DROP TABLE sx_badge_service_name_refunds;
ALTER TABLE sx_badge_service_subscription_charges DROP COLUMN revoked_at;
```

`sales` reads, settled payments:

```sql
SELECT CASE WHEN p.invoice_id IS NULL THEN p.created_at ELSE p.updated_at END,
       COALESCE(i.product, 'badge'), p.provider, p.amount, LOWER(p.currency)
FROM sx_badge_service_payments p
LEFT JOIN sx_badge_service_invoices i ON i.invoice_id = p.invoice_id
WHERE p.status = 'settled'
```

Renewals:

```sql
SELECT c.period_start, 'badge', p.provider, c.amount, LOWER(c.currency)
FROM sx_badge_service_subscription_charges c
JOIN sx_badge_service_payments p ON p.payment_id = c.payment_id
WHERE c.created_at > p.created_at
```

`refunds` reads, revoked charges, as `refund`:

```sql
SELECT c.revoked_at, 'badge', p.provider, c.amount, LOWER(c.currency)
FROM sx_badge_service_subscription_charges c
JOIN sx_badge_service_payments p ON p.payment_id = c.payment_id
WHERE c.revoked_at IS NOT NULL
```

Name refunds, `card_dispute` as `dispute` and the others as `refund`:

```sql
SELECT r.created_at, r.source, p.provider, r.cents, LOWER(p.currency)
FROM sx_badge_service_name_refunds r
JOIN sx_badge_service_name_invoices ni ON ni.registration_id = r.registration_id
JOIN sx_badge_service_invoices i ON i.invoice_id = ni.invoice_id
JOIN sx_badge_service_payments p ON p.invoice_id = ni.invoice_id
WHERE r.source <> 'balance' OR i.payment_crypto_currency IS NOT NULL
```

`updated_at` of a settled invoice payment is fixed at settlement.
A store payment's first charge has the payment's `created_at`.
A name order has at most one invoice.

## 6. Changes by module

| Module | Change |
|---|---|
| `StoreService.StoreReceipts` | `StoreCharge.revokedAt` |
| `StoreService.StoreReceipts.Apple` | `revocationDate` read as milliseconds |
| `StoreService.StoreReceipts.Google`, `.Mock` | `revokedAt = Nothing` |
| `StoreService.Store` | `SaleKind`<br>`RefundKind`<br>`NameRefundSource`<br>`Booking k`<br>`sales`<br>`refunds`<br>`insertSubscriptionCharge` stores `revoked_at` |
| `StoreService.Names.Store` | `refundBalance` and `recordReversal` write `name_refunds` |
| `StoreService.Names.Balances` | `reverseOrder` passes its time to `recordReversal` |
| `StoreService.Service` | `grantableCharge` and `coverageEnded` read `revokedAt`<br>`checkStoreDuringCoverage` and `checkStoreBeforeMonth` record the latest charge when the check ends the coverage |
| `StoreService.Metrics` | `salesText`<br>`refundsText`<br>`periodText`<br>`metricsApp` reads `sales` and `refunds` in the scrape's transaction |
| `StoreService.Store.SQLite.Migrations` | `20261215_refunds` |
| `StoreService.Store.Postgres.Migrations` | `20261215_refunds` |
| `store_service_schema.sql`, both | the column `revoked_at`<br>the table `name_refunds` |
| `apps/simplex-store-service/README.md` | the eight gauges in the metrics table |

## 7. Tests

| Rule | Test |
|---|---|
| R1 | `testSales`: an open invoice's payment and each first charge are left out |
| R2 | `testSales`: a name invoice created on 11-19 and settled on 11-20 is on 11-20<br>a renewal recorded on 11-21 is on its period's start, 11-20 |
| R3 | `testSales`: 30 samples per series<br>the first day shown, 10-23, at 0<br>10-22 absent |
| R4 | `testSales`: sales months 2026-09 to 2026-11<br>refund months from 2026-11 |
| R5 | `testSales`: the samples by product, provider, kind and currency |
| R6 | `testSales`: euro amounts in cents<br>the Google purchase in the counts only |
| R7 | `testSales`: the Apple purchase as `new`<br>its renewal as `renewal` |
| R8 | `testSales`: a purchase and a renewal, both later revoked, counted on their own days<br>`testRevokedChargeRefunded`: a granted charge revoked while coverage runs is marked |
| R9 | `testSales`: periods without sales or refunds at 0<br>no output for empty lists |
| R10 | `testSales`: refunds on Apple's revocation dates, 11-06 and 11-10, not on the checks' days<br>a second report keeps the first date<br>`testDatedRefunds`: a crypto balance refund, a card refund and a card dispute dated by their writes<br>a card order's balance refund left out<br>a repeated Stripe event and a refund rise of 0 add none<br>`testAppleSubscriptionCharges`: `revocationDate` read, `null` read as none<br>`testUnpaidCleanup`: an unpaid order's dispute deleted with the order |
| R11 | `testSales`: the amount gauges |
| R12 | `testDatedRefunds`: the dispute as `dispute` |
| Migration | "verify and overwrite schema dump" and "verify schema down migrations", SQLite and Postgres<br>the lists of migrations in `testMigrationOrder` and `testNamesDownUp`<br>`name_refunds` in `namesTables` |

## 8. Order of work

One pull request.
