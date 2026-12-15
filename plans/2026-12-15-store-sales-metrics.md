# Store sales in the metrics

## Problem

The metrics count open invoices, badge purchases and name orders, with no dates, amounts or providers of sales.
Sales by day, by calendar month and for the last 30 days, by payment source, cannot be shown.

## Fix

Each scrape reads the sales from the database and answers them by UTC day for the last 30 days and by UTC calendar month since the first sale.

| Sale | Rows | Date | Amount |
|---|---|---|---|
| `new` | settled payments: paid invoices, App Store and Google Play purchases | invoice: payment's `updated_at`, fixed at settlement; store: `created_at`, its credit | `payments.amount`, `currency` |
| `renewal` | subscription charges recorded after the payment's credit | `period_start` | `subscription_charges.amount`, `currency` |

A store payment's first charge is recorded in its credit's transaction, at the same time, so it is not counted again.

A subscription check records the store's latest charge also when it grants no months for it.
Migration `20261215_charge_flags` adds to `subscription_charges`:

| Column | Value |
|---|---|
| `revoked` | 1 once the store reports the charge revoked |
| `offer` | 1 for an offer charge |

A renewal counts when `revoked = 0` and, for an offer, its amount is unknown or above 0.
Charges recorded before the migration have 0 in both.

```mermaid
stateDiagram-v2
  [*] --> recorded: store reports charge
  recorded --> recorded: reported again, not revoked
  recorded --> revoked: reported revoked
  recorded --> [*]: counted, unless a free offer
  revoked --> [*]: not counted
```

```mermaid
sequenceDiagram
  participant P as Prometheus
  participant M as metricsApp
  participant D as Database
  P->>M: GET /metrics
  M->>D: sales: settled payments, later charges
  D-->>M: rows
  M->>M: count and sum by day and month, 0 for a period without
  M-->>P: simplex_store_sales_*
```

| Gauge | Labels |
|---|---|
| `simplex_store_sales_daily` | `day`, `product`, `provider`, `kind` |
| `simplex_store_sales_daily_amount` | `day`, `product`, `provider`, `kind`, `currency` |
| `simplex_store_sales_monthly` | `month`, `product`, `provider`, `kind` |
| `simplex_store_sales_monthly_amount` | `month`, `product`, `provider`, `kind`, `currency` |

Google Play reports no price, so its sales are counted with no amount.
Refunds are not subtracted.

## Tests

`testSales`:
- a paid crypto name invoice and a paid Stripe badge invoice in another month;
- an open invoice holding money, not counted;
- an Apple purchase with its first charge and a renewal, its row updated later by a check;
- an Apple renewal revoked after it was recorded, a free offer and a paid offer;
- a Google offer with no price, counted;
- a Google purchase with no price;
- the days and months between sales at 0.
