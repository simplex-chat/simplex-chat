# store, contracts, page: names resolution price and direct registration switch

## Problem

The names contracts call the price a name's rent (`rentPriceUSD`) and the switch of registration paid from the registrant's own wallet a public sale (`setPublicSalesOpen`, `publicSalesOpen`). The store service and the names page's dev backend read the price as `rentPriceUSD`. Master: e76b323e2 (2026-12-08). Branch: `ep/names-resolution-rename` in the forks evgeny-simplex/simplex-chat and evgeny-simplex/simplex.domains, for simplex-chat/simplex-chat and simplex-chat/simplex.domains; for simplex-network/ens-contracts, base `simplex`, in the fork evgeny-simplex/ens-contracts, which is pending.

## Renames

| Before | After | This upgrade | Later upgrade |
|---|---|---|---|
| `rentPriceUSD(string,uint256)` | `resolutionPriceUSD(string,uint256)` | both, same answer | `rentPriceUSD` dropped |
| `_rentPrice` | `_resolutionPrice` | renamed | |
| `setPublicSalesOpen(bool)` | `setDirectRegistrationOpen(bool)` | both set the switch | `setPublicSalesOpen` dropped |
| `publicSalesOpen()` | `directRegistrationOpen()` | both read the switch | `publicSalesOpen()` dropped |
| `PublicSalesOpenChanged(bool)` | `DirectRegistrationOpenChanged(bool)` | renamed | |
| `PublicSalesClosed()` | `DirectRegistrationClosed()` | kept | renamed |

- The stored variable `publicSalesOpen`, slot 167, offset 20, keeps its name in both upgrades (docs/upgrades.md, invariant 2); the later upgrade makes it private.
- Kept: `rentPrice`, `register`, `renew`, `commit`, `makeCommitment`, `available`, `NameRegistered`, `NameRenewed`, `nameExpires`, `GRACE_PERIOD`, the duration constants and `priceByLabelLength`.

## Deployed contracts, 2026-12-09

- Mainnet runs simplex-mainnet-v2.1 (6e035ad):
  - the controller's implementation (0x7e33b4ac0eca8b19c4051ae6151d519fa1da38cf) has `renewSponsored(string,uint256,bytes32,address)` (#49) and lacks the 14-day dispute period of `register` (#56);
  - the name policy's implementation (0xf0f7f7769ea2bb6b7d41af8c7a2424f45eb87b50) lacks `ReservedNameSkipped` (#55).
- The ProxyAdmins of the controller and of the sponsor are owned by the admin Safe 0xf38920389740e46a7f4160daf1672f3df2754df4, 2 of 4 owners.
- Callers of the old names on mainnet:
  - the store service: `rentPriceUSD`;
  - the dApp at app.simplex.domains (simplex-chat/simplex-domains-app-v3, branch `simplex`): `rentPriceUSD` (`src/hooks/useRegistrarAllowance.ts:60`), `publicSalesOpen()` (`src/hooks/useControllerLimits.ts:67`), `PublicSalesClosed()` decoded (`src/utils/errors.ts:63`); its visual tests' chain, `setPublicSalesOpen` (`e2e/visual/chain.ts:150`);
  - the owner's and the guardian's runbooks: `setPublicSalesOpen`.
- Sepolia: the tags `simplex-sepolia-v1` and `simplex-sepolia-testing-v1` (28ca71b) hold a controller without `rentPriceUSD` and `publicSalesOpen`; the dApp is built with mainnet addresses only (`.github/workflows/deploy-pages.yml:65`). No Sepolia deployment needs this upgrade.

## Deployment order

```mermaid
sequenceDiagram
  participant C as ens-contracts
  participant S as admin Safe
  participant D as simplex.domains
  participant X as simplex-chat
  participant V as store service
  participant A as dApp
  S->>S: precondition: the batch of #56, controller with the new Names Conditions
  C->>C: merge
  C->>S: candidates of SimplexController and SimplexSponsor
  S->>S: one batch: controller upgrade, then sponsor upgrade
  D->>D: dev contracts pinned to the merged commit, merge
  X->>X: apps/simplex-domains pinned to the merged page commit, merge
  X->>V: deploy, which reads resolutionPriceUSD
  A->>A: new names read, both reverts decoded, deploy
  C->>S: a later controller upgrade drops the old names
```

1. Precondition: the batch of #56, the controller's implementation with `setGeneralTerms` and `setCommunityTerms` of the Names Conditions version that states the dispute period of a paid registration, as #56 states; this upgrade's candidate contains #56.
2. ens-contracts: merge; the admin Safe executes one batch: the controller's upgrade, then the sponsor's, whose new code calls `resolutionPriceUSD`. `INTENDED` of the controller: `PublicSalesOpenChanged(bool)`.
3. simplex-chat/simplex.domains#59: the dev contracts pinned to the merged commit, then merged.
4. simplex-chat/simplex-chat#8506: `apps/simplex-domains` pinned to the merged commit of #59, then merged after the batch is executed, and the store service deployed.
5. dApp: `directRegistrationOpen()` and `resolutionPriceUSD` read, `DirectRegistrationClosed()` decoded beside `PublicSalesClosed()`, its visual tests' chain on `setDirectRegistrationOpen`; deployed. The runbooks call `setDirectRegistrationOpen`.
6. A later controller upgrade: `rentPriceUSD`, `setPublicSalesOpen` and `publicSalesOpen()` dropped, `PublicSalesClosed()` renamed `DirectRegistrationClosed()`; its `INTENDED` names the four. The store service names `DirectRegistrationClosed()` among its reverts in the same release as that upgrade.

## Merge order with the wording branch

simplex-chat/simplex-chat#8505 (`ep/names-wording`) is merged first. Master is then merged into this branch: `apps/simplex-store-service/README.md:1276` from this branch, `:1277-1278` from #8505.

## Tests

- ens-contracts: the switch tests under the new names; `setPublicSalesOpen` and `publicSalesOpen()` on the same switch as the new names; `resolutionPriceUSD` and `rentPriceUSD` with the same answer through the proxy; the layout snapshot unchanged.
- store service: the price reads' calldata with the selector `dabe67ab`; the page's cases against the service on the pinned contracts (`names-e2e`).
- page: its browser tests on the pinned contracts.

## Questions

- Q1. The upgrade test of the pre-upgrade checklist (docs/upgrades.md, item 2) is absent from ens-contracts. It deploys SimplexController and SimplexSponsor at the deployed tag, copied to `contracts/test/upgrades/` under other names, behind `TransparentUpgradeableProxy`, writes every stored variable (`publicSalesOpen` through `setPublicSalesOpen`), upgrades through the ProxyAdmin, and asserts every value, `directRegistrationOpen()`, `publicSalesOpen()`, and `resolutionPriceUSD` equal to `rentPriceUSD`. Options: in this pull request, from the tag that the batch of #56 makes; or in brenzi/simplex-namespace-contract beside `scripts/prepare-upgrade.mjs`. Recommendation: in this pull request, once that tag exists.
- Q2. `PublicSalesClosed()` is kept in this upgrade because the deployed dApp decodes it and shows its name. Option: renamed in this upgrade, after a dApp release that decodes `DirectRegistrationClosed()`. Recommendation: kept, so this batch depends on no client release.
- Q3. The comment of `chainPriceCents` (`Names/Contracts.hs:228-229`) says a node "would sell names below" the floor. Option: "would price names below" it. Recommendation: changed with the wording of the store service.
- Q4. The resolver service (`snrc-resolve.py`) is outside these repositories and was not searched for the old names.
- Q5. `PublicSalesOpenChanged(bool)` is renamed in this upgrade; no listener was found in these repositories or the dApps, and the runbooks' repository was not searched. Option: both events emitted until the later upgrade, at the cost of one more log per switch. Recommendation: renamed, unless the runbooks name a listener.
- Q6. The deployed dApp says "Public sales are not open yet" and "Names can't be registered here until public sales open." (`Pricing.tsx:781-782`), texts outside the wording decisions. Recommendation: "Direct registration is not open yet" and "Names can't be registered here until direct registration opens.", with the dApp's switch to the new names (step 5).
- Q7. The controller's deployed size against the 24,576-byte limit (`hardhat.config.ts:67`) is unknown until the contracts' CI runs: the change adds three external functions.
