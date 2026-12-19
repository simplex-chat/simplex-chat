# Store sales in the metrics: open questions

## Q1. The sales read at each scrape

Under D3, the store service computes the gauges from the database at each scrape.
Every settled payment, every later charge and every refund is read at each scrape.
A local scrape of 31 seeded sales took 6 ms.

| Option | Consequence for owners |
|---|---|
| Keep the full read | Monthly figures since the first sale; a scrape slower by the rows read |
| Read from the first day of a fixed number of months ago | A constant scrape; monthly figures limited to those months |

Recommendation: keep the full read.
