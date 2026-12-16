# Store sales in the metrics: specification

Part 3 of the plan. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

## 1. Types

`StoreService.Store`:

```haskell
data SaleKind = SKNew | SKRenewal
  deriving (Eq, Ord, Show)

data Sale = Sale
  { saleAt :: UTCTime,
    saleProduct :: InvoiceKind,
    saleProvider :: PaymentProvider,
    saleKind :: SaleKind,
    saleAmount :: Maybe (Int64, Text)
  }
  deriving (Eq, Show)

sales :: DB.Connection -> IO [Sale]
```

`StoreService.Metrics`:

```haskell
salesDays :: Integer
salesDays = 30

salesText :: UTCTime -> [Sale] -> Text
```

`StoreCharge` of `StoreService.StoreReceipts` is unchanged; its field `revoked :: Bool` is stored.

## 2. State machines

A row of `subscription_charges`, by `(payment_id, provider_charge_ref)`:

| Report of the store | Row before | Row after |
|---|---|---|
| charge, not revoked | none | `revoked = 0` |
| charge, revoked | none | `revoked = 1` |
| charge, not revoked | `revoked = 0` | `revoked = 0` |
| charge, not revoked | `revoked = 1` | `revoked = 1` |
| charge, revoked | `revoked = 0` | `revoked = 1` |
| charge, revoked | `revoked = 1` | `revoked = 1` |

```
insertSubscriptionCharge:
  INSERT the charge with revoked
  ON CONFLICT (payment_id, provider_charge_ref)
    DO UPDATE SET revoked = excluded.revoked WHERE excluded.revoked = 1
```

The service records the store's latest charge at every subscription check, also when the check ends the coverage:

| Check | Records the latest charge |
|---|---|
| `renewSubscription` | always |
| `checkStoreBeforeMonth` | always |
| `checkStoreDuringCoverage` | when the charge is granted<br>when it is not grantable<br>when the check ends the coverage |

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Prometheus
  participant M as metricsApp
  participant D as Database
  P->>M: GET /metrics
  M->>D: sales, in the scrape's transaction
  D-->>M: settled payments
  D-->>M: later charges, not revoked
  M->>M: count and sum by day and by month
  M-->>P: simplex_store_sales_*
```

## 4. Protocol and API

Four gauges on the metrics page, after the service gauges:

| Gauge | Value |
|---|---|
| `simplex_store_sales_daily` | count |
| `simplex_store_sales_daily_amount` | sum of minor units |
| `simplex_store_sales_monthly` | count |
| `simplex_store_sales_monthly_amount` | sum of minor units |

Labels of the daily gauges:

| Label | Values |
|---|---|
| `day` | `YYYY-MM-DD`, the last `salesDays` UTC days |
| `product` | `badge`<br>`name` |
| `provider` | `crypto`<br>`stripe`<br>`apple`<br>`google` |
| `kind` | `new`<br>`renewal` |
| `currency` | the payment's currency in lower case, amount gauges only |

The monthly gauges have `month`, `YYYY-MM`, in place of `day`, from the month of the first sale to the current month.

Each label set with a sale in a period shown has a sample in every period shown, 0 where it has none.
A sale without an amount is counted and left out of the amount gauges.
For an empty list of sales, the four gauges are omitted.

## 5. Database

Migration `20261215_charge_revoked`.

SQLite, up:

```sql
ALTER TABLE sx_badge_service_subscription_charges ADD COLUMN revoked INTEGER NOT NULL DEFAULT 0;
```

Postgres, up:

```sql
ALTER TABLE sx_badge_service_subscription_charges ADD COLUMN revoked SMALLINT NOT NULL DEFAULT 0;
```

Both, down:

```sql
ALTER TABLE sx_badge_service_subscription_charges DROP COLUMN revoked;
```

`sales` reads, settled payments:

```sql
SELECT CASE WHEN p.invoice_id IS NULL THEN p.created_at ELSE p.updated_at END,
       COALESCE(i.product, 'badge'), p.provider, p.amount, LOWER(p.currency)
FROM sx_badge_service_payments p
LEFT JOIN sx_badge_service_invoices i ON i.invoice_id = p.invoice_id
WHERE p.status = 'settled'
  AND NOT EXISTS (
    SELECT 1 FROM sx_badge_service_subscription_charges c
    WHERE c.payment_id = p.payment_id AND c.created_at = p.created_at AND c.revoked = 1
  )
```

Renewals:

```sql
SELECT c.period_start, 'badge', p.provider, c.amount, LOWER(c.currency)
FROM sx_badge_service_subscription_charges c
JOIN sx_badge_service_payments p ON p.payment_id = c.payment_id
WHERE c.created_at > p.created_at AND c.revoked = 0
```

`updated_at` of a settled invoice payment is fixed at settlement.
A store payment's first charge has the payment's `created_at`.

## 6. Changes by module

| Module | Change |
|---|---|
| `StoreService.Store` | `SaleKind`<br>`Sale`<br>`sales`<br>`insertSubscriptionCharge` stores `revoked` |
| `StoreService.Service` | `checkStoreDuringCoverage` and `checkStoreBeforeMonth` record the latest charge when the check ends the coverage |
| `StoreService.Metrics` | `salesText`<br>`metricsApp` reads `sales` in the scrape's transaction |
| `StoreService.Store.SQLite.Migrations` | `20261215_charge_revoked` |
| `StoreService.Store.Postgres.Migrations` | `20261215_charge_revoked` |
| `store_service_schema.sql`, both | the column `revoked` |
| `apps/simplex-store-service/README.md` | the four gauges in the metrics table |

## 7. Tests

| Rule | Test |
|---|---|
| R1 | `testSales`: an open invoice's payment and each first charge are left out |
| R2 | `testSales`: a name invoice created on 11-19 and settled on 11-20 is on 11-20<br>a renewal recorded on 11-21 is on its period's start, 11-20 |
| R3 | `testSales`: 30 samples per series<br>the first day shown, 10-23, at 0<br>10-22 absent |
| R4 | `testSales`: months 2026-09 to 2026-11 |
| R5 | `testSales`: the samples by product, provider, kind and currency |
| R6 | `testSales`: euro amounts in cents<br>the Google purchase in the counts only |
| R7 | `testSales`: the Apple purchase as `new`<br>its renewal as `renewal` |
| R8 | `testSales`: a renewal recorded, then reported revoked, left out<br>a store purchase whose first charge is reported revoked, left out<br>a repeated report counted once<br>`testRevokedChargeRefunded`: a granted charge revoked while coverage runs is marked<br>schema dumps: `DEFAULT 0` for rows before the migration |
| R9 | `testSales`: periods without sales at 0<br>no output for an empty list |
| R10 | none: refunds are outside the queries of `sales` |
| R11 | `testSales`: the amount gauges |
| Migration | "verify and overwrite schema dump" and "verify schema down migrations", SQLite and Postgres<br>the lists of migrations in `testMigrationOrder` and `testNamesDownUp` |

## 8. Order of work

One pull request.
