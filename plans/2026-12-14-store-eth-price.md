# Store service: ETH price in the metrics

## Problem

The store metrics show the registrar key's balance in wei only.
Its USD value requires an ETH price that the operators enter by hand.

## Fix

On mainnet, chain id 1, the service reads `latestRoundData()` of Chainlink's ETH / USD feed, `0x5f4eC3Df9cbd43714FE2740f5E3616155c5b8419`, in its chain read every minute, as a part of its own.
The feed's answer has 8 decimals; it is divided by 10^6 into cents.
On other chains the service does not read the feed.

```mermaid
sequenceDiagram
  participant R as chain read
  participant N as node
  R->>N: eth_getBalance and registrarAllowance, the funds
  opt chain id 1
    R->>N: latestRoundData() of the feed
  end
  R->>N: latest block, terms links
  N-->>R: answers
  R->>R: keep each part, or its last value when its read fails
```

New gauge:

| Metric | Value |
|---|---|
| `simplex_store_names_eth_price_cents` | the ETH price in cents, rounded down, as last read; absent off mainnet |

A failed price read keeps the last price and sets `simplex_store_names_chain_read_ok` to 0; the funds are updated.

## Tests

`testChainRead`:

- off mainnet the gauge is absent;
- on chain id 1 the fake node answers the feed, and the gauge shows its price in cents, rounded down;
- when the feed reverts, the price keeps its last value, the balance is updated, and `chain_read_ok` is 0.
