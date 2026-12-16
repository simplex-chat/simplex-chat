# Store sales in the metrics: decisions

The user's decisions, made in conversation with the agent on 2026-12-15 and 2026-12-16.

## Scope

### D1. Sales by day, by calendar month and for 30 days, by payment source
- Decision: the metrics show sales per calendar month, sales per day and sales of the last 30 days, by payment source.
- Words: "all sales metrics - sales per month (on month calendar boundaries), sales per day, sales last 30 days, by payment source. if not - we need to create pr"
- Shapes: R1, R3, R4, R5

## Data

### D2. Amounts in the metrics
- Decision: the metrics publish the amounts of sales beside their counts.
- Words: "proceed", to the recommendation of amounts
- Shapes: R6, R11

### D3. Gauges from the store service
- Decision: the store service computes the sales gauges from its database at each scrape.
- Words: "proceed", to the recommendation of gauges from the store service
- Shapes: R2, R9

### D4. Renewals as a kind of their own
- Decision: App Store and Google Play renewals are sales of kind `renewal`, apart from kind `new`.
- Words: "proceed", to the recommendation of a separate kind
- Shapes: R7

## Subscription charges

### D5. Revoked charges left out
- Decision: a migration adds a revoked mark to subscription charges, for SQLite and Postgres. Revoked charges are left out of the sales. Charges recorded before the migration are counted.
- Words: "ok, add"
- Shapes: R8
- Replaced by D8.

### D6. Charges without an offer mark
- Decision: subscription charges are recorded without an offer mark.
- Words: "But we don't have offers"
- Shapes: R8

### D7. Store refunds the service sees
- Decision: the revoked mark is written at each subscription check that records the latest charge, and also at one that ends the coverage. A store purchase whose first charge is revoked is left out of the sales.
- Words: "fix", to the proposal of these fixes
- Shapes: R8
- Its second sentence is replaced by D8.

## Refunds

### D8. Refunds as gauges of their own, on the refund's day
- Decision: a refunded sale stays counted on its own day. Refunds are gauges of their own, dated by the day of the refund. A migration records each refund's date: Apple's revocation date on the charge, and a dated row for each name refund. A name order's card refund or dispute is counted from Stripe's notice, and its crypto refund from support's record.
- Words: "What's the correct way? Can you research the internet?", then "yes", to the recommendation of refund gauges with a migration that records refund dates
- Shapes: R8, R10, R12
