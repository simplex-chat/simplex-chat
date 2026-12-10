# store, contracts, page: names resolution price and direct registration switch

## Problem

The names contracts call the price a name's rent (`rentPriceUSD`). They call the switch of registration paid from the
registrant's own wallet a public sale (`setPublicSalesOpen`, `publicSalesOpen`). The store service and the names page's
dev backend read the price as `rentPriceUSD`.

- Master: e76b323e2 (2026-12-08).
- Branch `ep/names-resolution-rename`:
  - in the forks evgeny-simplex/simplex-chat and evgeny-simplex/simplex.domains, for simplex-chat/simplex-chat and
    simplex-chat/simplex.domains;
  - in the fork evgeny-simplex/ens-contracts, for simplex-network/ens-contracts, base `simplex`.
- Pull requests:
  - simplex-network/ens-contracts#59, merged as f404e32;
  - simplex-chat/simplex.domains#59;
  - simplex-chat/simplex-chat#8506.

## Renames

| Before | After | This upgrade | Later upgrade |
|---|---|---|---|
| `rentPriceUSD(string,uint256)` | `resolutionPriceUSD(string,uint256)` | both, same answer | `rentPriceUSD` dropped |
| `_rentPrice` | `_resolutionPrice` | renamed | |
| `setPublicSalesOpen(bool)` | `setDirectRegistrationOpen(bool)` | renamed | |
| `publicSalesOpen()` | `directRegistrationOpen()` | both read the switch | `publicSalesOpen()` dropped |
| `PublicSalesOpenChanged(bool)` | `DirectRegistrationOpenChanged(bool)` | renamed | |
| `PublicSalesClosed()` | `DirectRegistrationClosed()` | kept | renamed |

- The stored variable `publicSalesOpen`, slot 167, offset 20, keeps its name in both upgrades
  (docs/upgrades.md, invariant 2). The later upgrade makes it private.
- Kept: `rentPrice`, `register`, `renew`, `commit`, `makeCommitment`, `available`, `NameRegistered`, `NameRenewed`,
  `nameExpires`, `GRACE_PERIOD`, the duration constants and `priceByLabelLength`.

## Deployed contracts, 2026-12-09

- Mainnet runs simplex-mainnet-v2.1 (6e035ad):
  - The controller's implementation is 0x7e33b4ac0eca8b19c4051ae6151d519fa1da38cf.
    It has `renewSponsored(string,uint256,bytes32,address)` (#49).
    It lacks the 14-day dispute period of `register` (#56).
  - The name policy's implementation is 0xf0f7f7769ea2bb6b7d41af8c7a2424f45eb87b50.
    It lacks `ReservedNameSkipped` (#55).
- The ProxyAdmins of the controller and of the sponsor are owned by the admin Safe
  0xf38920389740e46a7f4160daf1672f3df2754df4, with 2 of 4 owners.
- Callers of the old names on mainnet:
  - the store service: `rentPriceUSD`;
  - the dApp at app.simplex.domains (simplex-chat/simplex-domains-app-v3, branch `simplex`):
    - `rentPriceUSD` (`src/hooks/useRegistrarAllowance.ts:60`);
    - `publicSalesOpen()` (`src/hooks/useControllerLimits.ts:67`);
    - `PublicSalesClosed()`, decoded (`src/utils/errors.ts:63`);
    - on its visual tests' own chain, `setPublicSalesOpen` (`e2e/visual/chain.ts:150`,
      `e2e/visual/chain/dump-state.mjs:166`);
  - the owner's and the guardian's transaction templates: `setPublicSalesOpen`.
- The store service and the names page do not call `setPublicSalesOpen`.
- Sepolia: no deployment needs this upgrade.
  - The tags `simplex-sepolia-v1` and `simplex-sepolia-testing-v1` (28ca71b) hold a controller without `rentPriceUSD`
    and `publicSalesOpen`.
  - The dApp is built with mainnet addresses only (`.github/workflows/deploy-pages.yml:65`).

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
  C->>C: merged as f404e32
  D->>D: #59 merged into names-launch as 4ec9057
  C->>C: follow-up pull request: the upgrade test from the deployed tag
  C->>S: candidates of SimplexController and SimplexSponsor
  S->>S: one batch: controller upgrade, then sponsor upgrade
  X->>X: #8506 merged into names-launch, apps/simplex-domains at f70ed96
  S->>S: owner's and guardian's templates on setDirectRegistrationOpen
  X->>X: names-launch merged into master after both batches
  X->>V: deploy from master, which reads resolutionPriceUSD
  A->>A: new names read, both reverts decoded, deploy
  C->>S: a later controller upgrade drops the old names
```

1. Precondition: the batch of #56.
   - It upgrades the controller's implementation and sets, with `setGeneralTerms` and `setCommunityTerms`, the Names
     Conditions version that states the dispute period of a paid registration, as #56 states.
   - This upgrade's candidate contains #56.
2. ens-contracts: simplex-network/ens-contracts#59, merged as f404e32.
   - A follow-up pull request in ens-contracts adds the upgrade test (D1) before the batch.
   - The admin Safe executes one batch: the controller's upgrade, then the sponsor's. The sponsor's new code calls
     `resolutionPriceUSD`.
   - `INTENDED` of the controller: `setPublicSalesOpen(bool)` and `PublicSalesOpenChanged(bool)`.
   - From the batch's execution, the owner's and the guardian's transaction templates call
     `setDirectRegistrationOpen`. `setPublicSalesOpen` then reverts without data.
3. simplex-chat/simplex.domains#59: the dev contracts pinned to f404e32.
   - It is merged into `names-launch` as 4ec9057, without waiting for the batch. It changes only the dev backend and
     the browser tests.
   - The merge of `names-launch` into master carries the guard.
4. simplex-chat/simplex-chat#8506: merged into `names-launch` of simplex-chat.
   - `apps/simplex-domains` is at f70ed96, the head of simplex.domains `names-launch`, with #59, #60, #55 and #56.
   - The README's Caddy policy has the first frame hash of #60.
   - The merge of simplex-chat `names-launch` into master happens only after two batches have executed: the batch of
     #56 with the signed-off Names Conditions, and the batch of step 2.
   - The store service is deployed from that master. At that merge, `apps/simplex-domains` follows simplex.domains
     `names-launch`.
5. dApp, then deployed:
   - `directRegistrationOpen()` and `resolutionPriceUSD` read;
   - `DirectRegistrationClosed()` decoded beside `PublicSalesClosed()`;
   - its visual tests' chain on `setDirectRegistrationOpen` when it takes the new contracts.
6. A later controller upgrade:
   - `rentPriceUSD` and `publicSalesOpen()` dropped, `PublicSalesClosed()` renamed `DirectRegistrationClosed()`;
   - its `INTENDED` names the three;
   - the store service names `DirectRegistrationClosed()` among its reverts in the same release as that upgrade.

## Merge order

- simplex-chat: #8497, then #8505 (`ep/names-wording`), then #8506, into the branch each targets.
  Merging #8506 after both has two conflicts, resolved at that merge:
  - `apps/simplex-store-service/README.md`, the first three lines of "Price floor" (1277-1279 on master today):
    the first line from #8506 (`resolutionPriceUSD`), the next two from #8505.
    The other changes of #8497 and #8505 to the README merge without conflict.
  - `apps/simplex-domains`: the pin #8497 sets against #8506's f70ed96. It is resolved to a commit that contains
    f70ed96.
- simplex.domains: #55, #58, #59 and #60 are independent and merge in any order.
  `names-launch` has #59 (4ec9057), #60, and #55 and #56 through master (f70ed96).

## Tests

- ens-contracts:
  - the switch tests under the new names;
  - `DirectRegistrationOpenChanged` emitted, and `publicSalesOpen()` on the same switch as
    `directRegistrationOpen()`;
  - `resolutionPriceUSD` and `rentPriceUSD` with the same answer through the proxy;
  - the layout snapshot unchanged;
  - the controller within 24,576 bytes: CI's compiler output has no code-size warning, and the tests deploy it with
    `allowUnlimitedContractSize: false`.
- store service: the price reads' calldata with the selector `dabe67ab`; the page's cases against the service on the
  pinned contracts (`names-e2e`).
- page: its browser tests on the pinned contracts.

## Decisions

- D1 (Q1). The upgrade test of the pre-upgrade checklist (docs/upgrades.md, item 2) is added in a follow-up pull
  request in ens-contracts, before the batch of simplex-network/ens-contracts#59. It starts from the tag that the
  batch of #56 makes:
  - SimplexController and SimplexSponsor at that tag, copied to `contracts/test/upgrades/` under other names, behind
    `TransparentUpgradeableProxy`;
  - every stored variable written, `publicSalesOpen` through `setPublicSalesOpen`;
  - upgraded through the ProxyAdmin;
  - every value, `directRegistrationOpen()`, `publicSalesOpen()`, and `resolutionPriceUSD` equal to `rentPriceUSD`
    asserted.
- D2 (Q2). `PublicSalesClosed()` is kept in this upgrade and renamed `DirectRegistrationClosed()` in the later one.
- D3 (Q5). `PublicSalesOpenChanged(bool)` is renamed in this upgrade, without a second event.
- D4. `setPublicSalesOpen` is removed in this upgrade. The owner's and the guardian's templates call
  `setDirectRegistrationOpen` from the batch. `rentPriceUSD` calls the public `resolutionPriceUSD`.
- D5. simplex-chat/simplex.domains#59 and simplex-chat/simplex-chat#8506 are merged into the `names-launch` branches.
  The merge of simplex-chat `names-launch` into master waits for two batches: the batch of #56 with the signed-off
  Names Conditions, and the batch of simplex-network/ens-contracts#59.

## Questions

- Q4. The resolver service (`snrc-resolve.py`) is outside these repositories and was not searched for the old names.
- Q6. The deployed dApp says "Public sales are not open yet" and "Names can't be registered here until public sales
  open." (`Pricing.tsx:781-782`). These texts are outside the wording decisions. Recommendation: "Registration is not
  open yet." and "Names can't be registered here until registration opens.", with the dApp's switch to the new names
  (step 5).
