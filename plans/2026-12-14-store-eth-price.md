# Store service: ETH price in the metrics

## Problem

The store metrics show the registrar key's balance in wei only.
Its USD value requires an ETH price that the operators enter by hand.

## Fix

On mainnet, chain id 1, the minute's read of the registrar's funds also reads `latestRoundData()` of Chainlink's ETH / USD feed, `0x5f4eC3Df9cbd43714FE2740f5E3616155c5b8419`.
The feed's answer has 8 decimals; it is divided by 10^6 into cents.
On other chains the feed is not read.

```mermaid
sequenceDiagram
  participant R as chain read
  participant N as node
  par
    R->>N: eth_getBalance registrar
  and
    R->>N: registrarAllowance(registrar), sponsor
  and on chain id 1
    R->>N: latestRoundData(), feed
  end
  N-->>R: balance, allowance, price
  R->>R: keep the funds, or the last ones when a read fails
```

New gauge:

| Metric | Value |
|---|---|
| `simplex_store_names_eth_price_cents` | the ETH price in cents, rounded down, as last read; absent off mainnet |

A failed price read fails the funds read, as a failed allowance read does: `simplex_store_names_chain_read_ok` is 0.

## Tests

`testChainRead`: off mainnet the gauge is absent; on chain id 1 the fake node answers the feed and the gauge shows its price in cents.
