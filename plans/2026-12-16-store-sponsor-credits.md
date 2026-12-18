# Store service: sponsor credits beside the allowance

## Problem

The sponsor's upgrade in simplex-network/ens-contracts#57 replaces the registrar's allowance in attoUSD with credits,
one per name-year:

| Before | After |
|---|---|
| `registrarAllowance(address)` | `registrarCredits(address)` |
| `setRegistrarAllowance(address,uint256)` | `setRegistrarCredits(address,uint32)` |
| `InsufficientAllowance(uint256,uint256)` | `InsufficientCredits(uint256,uint256)` |

On the upgraded sponsor:

- a register's dry run reverts `InsufficientCredits`, which the service reads as the unnamed revert `0x685c5370`, and
  its log line gives that selector in place of the cause;
- `registrarAllowance(address)` reverts, so the funds read fails each minute and `simplex_store_names_chain_read_ok`
  stays 0.

## Fix

The service works with either sponsor.

| Revert of a register's dry run | Order | Failure cap | Log line |
|---|---|---|---|
| `InsufficientAllowance` | waits, retried every 15 s | not counted | the allowance is used up; `setRegistrarAllowance` raises it |
| `InsufficientCredits` | waits, retried every 15 s | not counted | the credits are used up; `setRegistrarCredits` raises them |

The registrar's funds on the sponsor are read in the chain read every minute:

```mermaid
flowchart TD
  R[chain read] --> C["registrarCredits(registrar)"]
  C -->|answer| GC[simplex_store_names_sponsor_credits]
  C -->|revert| A["registrarAllowance(registrar)"]
  A -->|answer| GA[simplex_store_names_sponsor_allowance_cents]
  C -->|node failure| F[last funds kept, chain_read_ok 0]
  A -->|revert or node failure| F
```

```haskell
data RegistrarFunds = RegistrarFunds {rfBalanceWei :: Integer, rfSponsor :: SponsorFunds}

data SponsorFunds = SponsorCredits Integer | SponsorAllowanceCents Integer
```

| Metric | Value |
|---|---|
| `simplex_store_names_sponsor_credits` | the registrar key's credits left on the sponsor; absent while `registrarCredits` reverts |
| `simplex_store_names_sponsor_allowance_cents` | its allowance left, in cents; absent once the credits are read |

README, docs/names.md and both `store_service.ini.example` give the credits as the sponsor's unit, and the allowance
for a sponsor not yet upgraded.

## Tests

- `testRevertSelectors` and `testRevertText`: `InsufficientCredits` by its selector `685c5370`, and its name as text.
- `testAllowanceUsedUp`, for each revert: 5 dry runs stalled with its failure, none counted, the order unchanged and
  nothing sent; registered after a top-up.
- `testChainRead`: the allowance while `registrarCredits` reverts; the credits once it answers; the last credits kept
  and `chain_read_ok` 0 when the node fails the credits read.
