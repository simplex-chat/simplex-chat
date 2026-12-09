# store, contracts, page: names resolution price and direct registration switch

## Problem

The names contracts, the store service and the names page call the price a name's rent (`rentPriceUSD`) and the switch of registration paid from the registrant's own wallet a public sale (`publicSalesOpen`). Master: e76b323e2 (2026-12-08). Branch: `ep/names-resolution-rename` in simplex-network/ens-contracts (base `simplex`), simplex-chat/simplex.domains and simplex-chat/simplex-chat.

## Renames

| Before | After | Where |
|---|---|---|
| `rentPriceUSD(string,uint256)` | `resolutionPriceUSD(string,uint256)` | SimplexController; its calls in SimplexSponsor, the store service, the page's mock and browser tests |
| `_rentPrice` | `_resolutionPrice` | SimplexController, internal |
| `publicSalesOpen` | `directRegistrationOpen` | SimplexController, the variable at slot 167, offset 20, and its getter |
| `setPublicSalesOpen(bool)` | `setDirectRegistrationOpen(bool)` | SimplexController |
| `PublicSalesOpenChanged(bool)` | `DirectRegistrationOpenChanged(bool)` | SimplexController |
| `PublicSalesClosed()` | `DirectRegistrationClosed()` | SimplexController; the store service's revert names |

Kept: `rentPrice`, `register`, `renew`, `commit`, `makeCommitment`, `available`, `NameRegistered`, `NameRenewed`, `nameExpires`, `GRACE_PERIOD`, the duration constants and `priceByLabelLength`.

`rentPriceUSD` stays in the controller beside `resolutionPriceUSD`, with the same answer, until a later upgrade drops it.

## Deployment order

```mermaid
sequenceDiagram
  participant C as ens-contracts
  participant S as admin Safe
  participant D as simplex.domains
  participant X as simplex-chat
  participant V as store service
  C->>C: merge
  C->>S: candidates of SimplexController and SimplexSponsor
  S->>S: one batch: controller upgrade, then sponsor upgrade
  D->>D: dev contracts pinned to the merged commit, merge
  X->>X: apps/simplex-domains pinned to the merged page commit, merge
  X->>V: deploy, which reads resolutionPriceUSD
  C->>S: a later controller upgrade drops rentPriceUSD
```

- The batch's `INTENDED` names `publicSalesOpen()`, `setPublicSalesOpen(bool)`, `PublicSalesOpenChanged(bool)` and `PublicSalesClosed()`.
- The store service is deployed after the batch is executed.
- The upgrade that drops `rentPriceUSD` is sent after the store service is deployed; its `INTENDED` names `rentPriceUSD(string,uint256)`.

## Tests

- ens-contracts: the layout snapshot with the renamed variable at the same slot, offset and type; the switch tests under the new names; `resolutionPriceUSD` and `rentPriceUSD` answering the same price.
- store service: calls and reverts encoded with the new selectors (`dabe67ab`, `45ad38f9`); the page's cases against the service on the pinned contracts (`names-e2e`).
- page: its browser tests on the pinned contracts.
