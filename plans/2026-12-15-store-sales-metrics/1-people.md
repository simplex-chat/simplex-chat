# Store sales in the metrics

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

The store's owners see open invoices, badge purchases and name orders in Grafana.
They cannot see sales by day, by calendar month or for the last 30 days, by payment source.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An owner, on the store's dashboard | Sees the sales of each of the last 30 days, by payment source |
| U2 | An owner, on the store's dashboard | Sees the sales of each calendar month since the first sale, by payment source |
| U3 | An owner, on the store's dashboard | Sees the count and the amount of the last 30 days, by payment source |
| U4 | An owner, on the store's dashboard | Sees new sales apart from subscription renewals |

## 3. Product surface

| Where | What |
|---|---|
| The store service's metrics page | `simplex_store_sales_daily`<br>`simplex_store_sales_daily_amount`<br>`simplex_store_sales_monthly`<br>`simplex_store_sales_monthly_amount` |
| The store's Grafana dashboard, changed apart from this pull request | "Sales, last 30 days"<br>"USD sales, last 30 days"<br>"Sales per day"<br>"Sales per month"<br>"Last 30 days by payment source" |

## 4. Flows

```mermaid
sequenceDiagram
  participant O as Owner
  participant G as Grafana
  participant P as Prometheus
  participant S as Store service
  P->>S: GET /metrics, at each scrape
  S-->>P: sales by day and by month
  O->>G: open the store's dashboard
  G->>P: the panels' queries
  P-->>G: the last scrape's values
  G-->>O: stats, charts and the table
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U3) | A sale is a settled payment or a later subscription charge. |
| R2 (U1, U2) | A paid invoice is dated by its settlement.<br>A store purchase is dated by its credit.<br>A renewal is dated by its period's start. |
| R3 (U1, U3) | Days are the last 30 UTC days, today included. |
| R4 (U2) | Months are UTC calendar months, from the month of the first sale. |
| R5 (U1, U2, U3) | Sales are counted by product.<br>Sales are counted by provider.<br>Sales are counted by kind.<br>Amounts are also summed by currency. |
| R6 (U3) | Amounts are in the currency's minor units, as paid.<br>Google Play sales are counted without an amount. |
| R7 (U4) | Kind `new` is the first payment.<br>Kind `renewal` is a subscription charge after the first. |
| R8 (U1, U2, U3) | A charge revoked by the store is left out, also when it is revoked after it is recorded.<br>A store purchase whose first charge is revoked is left out.<br>Charges recorded before the migration are counted. |
| R9 (U1, U2) | A period without sales is 0 for a series with sales in another period shown. |
| R10 (U3) | Refunds of settled payments are not subtracted. |
| R11 (U3) | Amounts are published in the metrics. |

## 6. System design

```mermaid
flowchart LR
  subgraph S["Store service"]
    D[("payments<br>invoices<br>subscription_charges")]
    M["metrics page"]
  end
  D -- "sales, read at each scrape" --> M
  M -- "scrape" --> P["Prometheus"]
  P -- "queries" --> G["Grafana dashboard"]
```

```mermaid
stateDiagram-v2
  [*] --> recorded: the store reports a charge
  recorded --> recorded: the store reports it again
  recorded --> revoked: the store reports it revoked
  recorded --> [*]: counted
  revoked --> [*]: left out
```

## 7. Core types

```haskell
data SaleKind = SKNew | SKRenewal

data Sale = Sale
  { saleAt :: UTCTime,
    saleProduct :: InvoiceKind,
    saleProvider :: PaymentProvider,
    saleKind :: SaleKind,
    saleAmount :: Maybe (Int64, Text)
  }
```
