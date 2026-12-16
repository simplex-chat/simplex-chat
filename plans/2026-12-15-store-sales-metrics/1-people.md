# Store sales in the metrics

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

The store's owners see open invoices, badge purchases and name orders in Grafana.
They cannot see sales or refunds by day, by calendar month or for the last 30 days, by payment source.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An owner, on the store's dashboard | Sees the sales of each of the last 30 days, by payment source |
| U2 | An owner, on the store's dashboard | Sees the sales of each calendar month since the first sale, by payment source |
| U3 | An owner, on the store's dashboard | Sees the count and the amount of the last 30 days, by payment source |
| U4 | An owner, on the store's dashboard | Sees new sales apart from subscription renewals |
| U5 | An owner, on the store's dashboard | Sees refunds on the days they were made, and net sales |

## 3. Product surface

| Where | What |
|---|---|
| The store service's metrics page | `simplex_store_sales_daily`<br>`simplex_store_sales_daily_amount`<br>`simplex_store_sales_monthly`<br>`simplex_store_sales_monthly_amount`<br>`simplex_store_refunds_daily`<br>`simplex_store_refunds_daily_amount`<br>`simplex_store_refunds_monthly`<br>`simplex_store_refunds_monthly_amount` |
| The store's Grafana dashboard, changed apart from this pull request | "Sales, last 30 days"<br>"USD sales, last 30 days"<br>"Sales per day"<br>"Sales per month"<br>"Last 30 days by payment source"<br>refunds and net sales beside them |

## 4. Flows

```mermaid
sequenceDiagram
  participant O as Owner
  participant G as Grafana
  participant P as Prometheus
  participant S as Store service
  P->>S: GET /metrics, at each scrape
  S-->>P: sales and refunds by day and by month
  O->>G: open the store's dashboard
  G->>P: the panels' queries
  P-->>G: the last scrape's values
  G-->>O: stats, charts and the table
```

```mermaid
sequenceDiagram
  participant A as App Store
  participant St as Stripe
  participant Su as Support
  participant S as Store service
  S->>A: subscription check
  A-->>S: latest charge, with its revocation date
  S->>S: charge row: revoked_at
  St->>S: charge.refunded or charge.dispute.created of a name order
  S->>S: name_refunds row: card_refund or card_dispute
  Su->>S: //record_refund or //close
  S->>S: name_refunds row: balance
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U3) | A sale is a settled payment or a later subscription charge. |
| R2 (U1, U2) | A paid invoice is dated by its settlement.<br>A store purchase is dated by its credit.<br>A renewal is dated by its period's start. |
| R3 (U1, U3, U5) | Days are the last 30 UTC days, today included. |
| R4 (U2, U5) | Months are UTC calendar months, from the month of the first sale or refund. |
| R5 (U1, U2, U3, U5) | Sales and refunds are counted by product.<br>They are counted by provider.<br>They are counted by kind.<br>Amounts are also summed by currency. |
| R6 (U3) | Amounts are in the currency's minor units, as paid.<br>Google Play sales are counted without an amount. |
| R7 (U4) | Kind `new` is the first payment.<br>Kind `renewal` is a subscription charge after the first. |
| R8 (U1, U2, U5) | A refunded sale stays counted on its own day. |
| R9 (U1, U2, U5) | A period without sales or refunds is 0 for a series with them in another period shown. |
| R10 (U5) | A refund is dated by the day it was made.<br>An App Store refund by Apple's revocation date.<br>A name order's card refund or dispute by Stripe's notice.<br>A name order's crypto refund by support's record.<br>A card order's balance refund by Stripe's notice only.<br>Google Play refunds, badge card and crypto refunds, and refunds before the migration are not counted. |
| R11 (U3) | Amounts are published in the metrics. |
| R12 (U5) | Refund kinds are `refund` and `dispute`.<br>Net sales are sales less refunds, in Grafana. |

## 6. System design

```mermaid
flowchart LR
  subgraph S["Store service"]
    D[("payments<br>invoices<br>subscription_charges<br>name_refunds")]
    M["metrics page"]
  end
  D -- "sales and refunds, read at each scrape" --> M
  M -- "scrape" --> P["Prometheus"]
  P -- "queries" --> G["Grafana dashboard"]
```

A subscription charge:

```mermaid
stateDiagram-v2
  [*] --> recorded: the store reports a charge
  [*] --> revoked: the store reports it with a revocation date
  recorded --> recorded: the store reports it again
  recorded --> revoked: the store reports a revocation date
  revoked --> revoked: the store reports it again, the first date kept
  recorded --> [*]: a sale
  revoked --> [*]: a sale, and a refund on its revocation date
```

## 7. Core types

```haskell
data SaleKind = SKNew | SKRenewal

data RefundKind = RKRefund | RKDispute

data NameRefundSource = NRBalance | NRCardRefund | NRCardDispute

data Booking k = Booking
  { bookedAt :: UTCTime,
    bookedProduct :: InvoiceKind,
    bookedProvider :: PaymentProvider,
    bookedKind :: k,
    bookedAmount :: Maybe (Int64, Text)
  }
```
