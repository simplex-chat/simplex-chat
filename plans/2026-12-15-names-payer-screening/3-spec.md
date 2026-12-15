# Specification

Parts 1 and 2 decide; this part follows Q5 A and Q6 A of the questions, the recommended details.

## 1. Types

```haskell
-- StoreService.Names.Chain
data Log = Log
  { logAddress :: Address,
    logTopics :: [Hex32],
    logData :: ByteString,
    logBlock :: Word64,
    logTx :: TxHash,
    logIndex :: Word64
  }

-- StoreService.Names.Store
data EthPayment = EthPayment
  { epKind :: EthPaymentKind,
    epController :: Address,
    epLabel :: Text,
    epRecorded :: Address,
    epSender :: Address,
    epCost :: Integer,
    epTx :: TxHash,
    epLogIndex :: Word64,
    epBlock :: Word64,
    epPaidAt :: UTCTime
  }

data EthPaymentKind = EPRegistration | EPRenewal

-- StoreService.Names.Census
data Holding = Holding {hLabel :: Text, hLabelHash :: LabelHash, hHolder :: Address, hExpires :: SystemSeconds}

-- StoreService.Providers.BitcoinNode
data NodeState = NodeState {nsPrunedBelow :: Maybe Int64, nsTxIndex :: Bool}

-- StoreService.Providers, a field of Provider: the payers of many invoices, by reference and creation time
pPayersOf :: Maybe ([(Text, UTCTime)] -> IO [Either ProviderError (Maybe [ListedHash])])
```

- A report's subject in `@screening_reports`: `eth-payment:<tx>:<log index>`, `holding:<label hash>` or `btc-invoice:<invoice id>`.

- `epRecorded`: a registration's owner from the controller's `NameRegistered`; a renewal's holder from `GeneralTermsAccepted` or `CommunityTermsAccepted` of the same transaction; else the transaction's sender.
- `epSender`: the transaction's sender, from `eth_getTransactionByHash`.
- `epCost`: wei; a registration's `baseCost` plus `premium`, a renewal's `cost`.
- `nsPrunedBelow`: `pruneheight` when `pruned` is true. `nsTxIndex`: `getindexinfo`'s `txindex` is present and `synced`.
- `Address` is `Simplex.Messaging.Eth.Address`, `LabelHash` `Simplex.Messaging.SimplexName.LabelHash`, `TxHash` and `Hex32` `StoreService.Names.Chain`'s.

## 2. State machines

### An ether payment

```
read     the controller's or name policy's log is read past the source's cursor, at the confirmation depth
stored   a row of @eth_payments; the cursor of its source moves past its block in the same transaction
checked  its payers screened with the current lists
```

```
sources: each earlier controller, alone; the current controller with its name policy, read together
on pass (every 5 minutes):
  to = confirmedNumber(latest)
  for each source, for each range [cursor + 1 .. to] in chunks of log_blocks:
    logs <- eth_getLogs of the source's contracts over the range
    within one transaction: insert the range's payments; cursor = range end
    screen the new payments
on a new version of the lists, or 24 hours after the last full check:
  screen every row of @eth_payments
screen payment:
  listed <- screenHashes [LHEvm recorded, LHEvm sender]
  for each listed address: report (RSEthPayment tx logIndex, address, entries) when new or its entries changed
```

The current controller and its name policy are read over the same range, so a `NameRenewed` row takes as `recorded` the holder of the acceptance event with the same transaction hash, else the transaction's sender. A cursor is kept per source, under the controller's address.

### A holding

```
on a new version of the lists, or 24 hours after the last full check:
  every live name of the current registrar, as Census.registeredNames reads them: totalSupply, tokenByIndex, nameExpires, labelOf
  its holder by ownerOf at the same block
  listed <- screenHashes [LHEvm holder]
  for each listed address: report (RSHolding labelHash, address, entries) when new or its entries changed
  the report's "since": the block time of the registrar's last Transfer of the token to the holder, by eth_getLogs with the token id as topic
```

### A Bitcoin invoice outside settlement screening

`@invoices.payers_due_since`, a new column, marks the invoice for the Bitcoin payer check:

| State | screening_since | payers_due_since | screened_at |
|---|---|---|---|
| settled with screening (unchanged) | set | null | set when screened |
| due | null | set | null or older |
| checked | null | null | set |

```
migration: payers_due_since = now for every Bitcoin invoice, paid or expired, with a @payments row and screening_since null
settlement: a new payment figure written to an invoice that stays or becomes expired sets payers_due_since, when null
           (an open invoice is screened at its settlement, so it is not marked)
on pass (every 5 minutes, its own lane):
  due <- invoices with payers_due_since, oldest first
  state <- getblockchaininfo, getindexinfo
  txids <- each due invoice's payments from BTCPay
  scripts <- with nsTxIndex: each transaction by id; else one walk for all txids, from the newest block back to
             11 blocks past the first one older than two hours before the oldest due invoice was created
  for each invoice whose payers were read:
    within one transaction: screened_at = now, sanctions_read_at, payers_due_since = null
    for each listed address: report (RSBitcoinInvoice invoiceId, address, entries) when new or its entries changed
  for each invoice whose payers were not read: told once while the reason lasts, as screenPass tells it
```

## 3. Flows

```mermaid
sequenceDiagram
  participant L as Checks lane
  participant N as Ethereum node
  participant D as Database
  participant F as Sanctions file
  participant G as Operators' group
  L->>N: eth_getLogs, controllers and name policy, past each cursor
  N-->>L: NameRegistered, NameRenewed, terms acceptances
  L->>N: eth_getTransactionByHash: senders
  L->>D: payments and cursors, in one transaction
  L->>F: screened: recorded and sender
  alt listed, new or entries changed
    L->>D: report row
    L->>G: message
  end
  Note over L,F: on a new list version or a day after the last full check
  L->>D: every payment, screened again
  L->>N: every live name: labelOf, nameExpires, ownerOf
  L->>F: every holder screened
```

```mermaid
sequenceDiagram
  participant P as Bitcoin payer lane
  participant D as Database
  participant V as BTCPay
  participant B as Bitcoin node
  participant G as Operators' group
  P->>D: invoices with payers_due_since
  P->>B: getblockchaininfo, getindexinfo
  P->>V: each invoice's payments
  alt transaction index
    P->>B: getrawtransaction by id, then verbosity 2 in its block
  else
    P->>B: getblock from the newest block back, once for all
    P->>B: getrawtransaction verbosity 2 in each found block
  end
  P->>D: screened_at, payers_due_since cleared
  P->>G: listed payers; payments whose payers could not be read
```

## 4. Protocol and API

- `eth_getLogs` with `address`, `topics[0]` the event's keccak-256 signature hash, `fromBlock` and `toBlock`; the answer's `address`, `topics`, `data`, `blockNumber`, `transactionHash` and `logIndex`. A range is at most `[chain] log_blocks` blocks, and an answer is within the client's 1 MB limit; an answer over it halves the range once more, down to one block.
- Event signatures: `NameRegistered(string,bytes32,address,uint256,uint256,uint256,bytes32)`, `NameRenewed(string,bytes32,uint256,uint256,bytes32)`, `GeneralTermsAccepted(string,address,bytes32)`, `CommunityTermsAccepted(string,address,bytes32)`, `Transfer(address,address,uint256)`.
- Bitcoin node: `getblockchaininfo` (`pruned`, `pruneheight`), `getindexinfo` (`txindex.synced`), and the calls `payerHashes` makes now.
- app.simplex.domains: `POST /api/name/check` with `{label, wallet}` before `acceptRenewalTerms` and `extendNames`, `label` of the renewal's first name and `wallet` the connected account; unchanged on the service.
- Group messages, one line each:
  - `sanctions: <name> was paid from a listed address in transaction <tx> on <date>, a <registration|renewal> of <ETH> ETH[; it can be ended until <date>]: <address>: <entries>`
  - `sanctions: <name> is held by a listed address since <date>, until <expiry>: <address>: <entries>`
  - `sanctions: <badge|name> invoice <ref> was paid from a listed address: <address>: <entries>`
  - `sanctions: the payers of <badge|name> invoice <ref> could not be read: <reason>`

## 5. Database

One migration, `M20261216_payer_checks`, in the SQLite and the PostgreSQL lists, with its down migration:

```
@chain_log_cursors
  source         address of the controller, PRIMARY KEY
  last_block     the last block read

@eth_payments
  tx_hash        PRIMARY KEY with log_index
  log_index
  controller
  kind           registration or renewal
  label
  recorded       address
  sender         address
  cost           wei, as decimal text
  block
  paid_at

@screening_reports
  subject        PRIMARY KEY with address
  address
  entries        as the list gave them when reported
  reported_at

@invoices.payers_due_since   TIMESTAMPTZ or TEXT, null
index @idx_invoices_payers_due ON @invoices(payers_due_since) WHERE payers_due_since IS NOT NULL
```

- `kind` is plain text, its values set by the code.
- The migration sets `payers_due_since` as section 2 states.

## 6. Changes by module

simplex-chat, `apps/simplex-store-service`:

| Module | Change |
|---|---|
| `Config.hs` | `[chain]` `payments_from_block` (default 0), `earlier_controllers` (`<address>:<block>` entries, default none) and `log_blocks` (default 1000); with the other `[chain]` keys and their checks |
| `Names/Chain.hs` | `Log`; `getLogs`; `transactionSender`, from `eth_getTransactionByHash`'s `from` |
| `Names/Abi.hs` | `uintAt` exported, and `stringAt`, for the events' data |
| `Names/PayerChecks.hs`, new | the ether payments' pass, the full checks of payments and holders, their reports |
| `Names/Census.hs` | `liveNames`, the enumeration of `registeredNames`, shared with `holdings`, which reads each name's holder |
| `Names/Store.hs` | `EthPayment`; `logCursor`, `storeEthPayments`, `ethPayments` |
| `Providers.hs` | `pPayersOf` |
| `Providers/BitcoinNode.hs` | `nodeState`; `payerHashesOf`, the walk for many transactions at once |
| `Providers/BTCPay.hs` | `invoicesPayers`, the payers of many invoices, as `pPayersOf` |
| `Store/Invoices.hs` | `markPayersDue`, `payersDueInvoices`, `recordPayerCheck`, `claimReport` |
| `Orders.hs` | the settlement of an expired Bitcoin invoice with a new payment figure marks it due |
| `Poller.hs` | `runBitcoinPayerChecks`, its own lane, every 5 minutes |
| `Service.hs` | the two lanes in `serviceLanes`, with `[names]` and `[sanctions]` set |
| `Store/*/Migrations.hs`, `*_schema.sql` | section 5 |
| README, "Sanctioned addresses"; both `store_service.ini.example` | the checks, their messages and the new keys |

simplex-chat/simplex-domains-app-v3:

| Module | Change |
|---|---|
| `src/components/@molecules/TransactionDialogManager/stage/query.ts` | `createTransactionRequestUnsafe` checks the connected account before `acceptRenewalTerms` and `extendNames`, as `requireUnrefusedOwner` does |

## 7. Tests

| Rule | Test |
|---|---|
| R1, R2 | the fake Ethereum node answers `eth_getLogs`: a registration and a renewal on the current controller and one on an earlier controller are stored with their owner, holder and sender; a listed sender with an unlisted owner is reported |
| R2, Q6 | a second pass reads only blocks past the cursor; a new list version screens every stored payment again |
| R3, R12 | a listed address is reported once; the same entries on the next list version are not reported; changed entries are reported again |
| R3 | a registration's message gives its dispute day; a first-controller registration's message gives none |
| R10, R11 | a transferred name's new holder is checked and reported with the date of its transfer; an expired name's holder is not checked |
| R6 | the migration marks a paid badge invoice settled without screening; the lane checks it once, and its code, status and view are unchanged |
| R7 | a late payment written to an expired name invoice marks it due again; its listed payer is reported |
| R8 | a pruned node below an invoice's block: the invoice is told once with its reason and stays due |
| Q5 A | without a transaction index, one walk reads the blocks once for two invoices |
| R9 | a Bitcoin node that does not answer leaves the ether pass on time |
| R5 | dApp: `query.test.ts`, `acceptRenewalTerms` and `extendNames` with a refused wallet throw the refusal, and with no answer the unchecked message |

## 8. Order of work

1. simplex-chat, one pull request to master: this plan, then the chain logs and the ether payments, the holders, the Bitcoin payer check, the docs; core test selection `/SimpleX store service/` and the schema dumps.
2. simplex-chat/simplex-domains-app-v3, one pull request to simplex: the renewal check.

## Facts this plan rests on

Read at simplex-chat master 8ffd10cff6; ens-contracts tags simplex-mainnet-v1 and simplex-mainnet-v2.2 (f404e32), and branch simplex after #62 (5297bed); simplex-domains-app-v3 branch simplex (2e8ff6e, after its #50); Ethereum mainnet, read on 2026-12-15; Bitcoin Core 28.0 RPC documentation.

### Contracts

| Fact | Source |
|---|---|
| The current controller's proxy `0x68fab655a0204865a2f3ab3a607037e09648c92b` was created in block 26,456,860, and its name policy's proxy `0x5147b65f547b766dbaf520127e8f59834475021e` in block 26,456,881. The first controller's proxy `0x8005011c6e966656cdb9a222e9a4792600a37219` was created in block 26,332,359, on 3 November 2026, and its name policy's proxy `0xf7054e2fb9ebfd49dd68caffdbe661c03a59b823` in block 26,332,391. | Ethereum mainnet, the creation transactions `0x75ae167d4e4f4cbdcfa2da5b1f2c13be1adb2ae3ffb6c1e902cee1c982860425`, `0x6d1eeeb3f00771c61c9462bdcb1a751c48514a21a42bb715a22bbd08b58bdd39`, `0x70de84d962246b90f6197a389a0e255f4f37b1f076f9ea257a71dc42d2bd1885` and `0x00688221996ae67c5826fc82f43cc5a388b68325c7252d349b782f40efef5865`, by `eth_getTransactionReceipt` |
| A registration on the first controller has no dispute period. | ens-contracts tag simplex-mainnet-v1: `disputeUntil` and `DisputePeriodOver` appear in neither `BaseRegistrarImplementation.sol` nor `SimplexController.sol` |
| A paid registration reverts unless its owner is the caller (`OwnerMustBeCaller`), and starts a dispute period of `MIN_DISPUTE_DAYS`, 14 days. | ens-contracts `contracts/simplex/SimplexController.sol`, `register`, same in v2.2 and the simplex branch |
| A renewal is paid by the caller, who has to hold the name. | `SimplexController.renew`, which passes the caller as the holder; `contracts/simplex/SimplexNamePolicy.sol`, `consumeRenewal`, which reverts `NotHolder` otherwise |
| A registration can be ended only before its dispute period ends, by a controller of the registrar: the controller's owner or its beneficiary, the guardian, through `SimplexController.unregister`, or a controller that the registrar's owner adds. | `SimplexController.unregister` with `onlyOwnerOrBeneficiary`; `contracts/ethregistrar/BaseRegistrarImplementation.sol`, `unregister` with `onlyController`, reverting `DisputePeriodOver`, and `addController` with `onlyOwner` |
| A renewal has no dispute period of its own, and a renewal reverts until the registration's dispute period has ended. | `BaseRegistrarImplementation.registerWithLabel` sets `disputeUntil`; `BaseRegistrarImplementation.renew` reverts `DisputePeriodNotOver` |
| A registration's event includes its owner and its cost, and a renewal's event its cost; a renewal's holder is included in the terms acceptance event that `consumeRenewal` emits in the same transaction. The first controller's events have the same fields; its renewal is paid by any caller, without a holder's check or a terms acceptance. | `SimplexController` events `NameRegistered`, `NameRenewed`, in v1 and v2.2; `SimplexNamePolicy.consumeRenewal`, `_confirmAcceptance`, events `GeneralTermsAccepted`, `CommunityTermsAccepted`; v1 `SimplexController.renew`, `_renewCore` |

### app.simplex.domains

| Fact | Source |
|---|---|
| The name's owner is checked before the commit, the registration and the terms acceptance, and a listed owner is refused. In the ether path, the owner is the connected wallet. | `src/components/@molecules/TransactionDialogManager/stage/query.ts`, `requireAvailableName`, `requireUnrefusedOwner`, `createTransactionRequestUnsafe`; `src/hooks/useNameCheck.ts`, `checkName`; `src/components/pages/profile/[name]/registration/steps/Info.tsx`, `owner: credit?.owner ?? address`; merged by #50 on 2026-12-10, authored by the agents' account |
| The check runs in a build that sets `NEXT_PUBLIC_NAMES_SERVICE_URL`. A registration and a terms acceptance wait for its answer; a commit waits for it unless an unexpired commitment is already made. | `useNameCheck.ts`, `checkName`; `query.ts`, `requireAvailableName`, `requireUnrefusedOwner` |
| A renewal is sent as up to two transactions: `acceptRenewalTerms`, only while the renewal's terms are not yet accepted, then `extendNames`. So the check of R5 runs before `extendNames` in every case, and before `acceptRenewalTerms` when it is sent. The check runs before `commitName`, `registerName` and `acceptTerms`. | `createTransactionRequestUnsafe`; `src/transaction-flow/input/ExtendNames/ExtendNames-flow.tsx`, `needsTermsAcceptance`, `acceptanceItem` |

### Store service

| Fact | Source |
|---|---|
| The wallet check is answered from the sanctions file. It takes `{label, wallet}` and answers `unavailable` and `walletRefused`. | `StoreService/Web/Names.hs`, `nameCheckApp`, `NameCheck`, `NameCheckAnswer` |
| A new version of the lists is read when the file's modification time changes. | `StoreService/Sanctions.hs`, `readChanged`, `sFileTime` |
| Every live name of the current registrar is read by `totalSupply`, `tokenByIndex`, `nameExpires` and `labelOf`, at one block. | `StoreService/Names/Census.hs`, `registeredNames` |
| The registrar's holder of a live name is read by `ownerOf`, which reverts once the name has expired; the registrar's address is `[chain] base_registrar`. | `StoreService/Names/Contracts.hs`, `ownerOfToken`; ens-contracts `BaseRegistrarImplementation.ownerOf`; `StoreService/Names/Chain.hs`, `ChainConfig`, `cBaseRegistrar` |
| The registrar is an `ERC721Enumerable`: a registration mints the token and a transfer moves it, each with a `Transfer` event. | ens-contracts `BaseRegistrarImplementation.sol`, its enumeration note and `_beforeTokenTransfer` |
| A payment row's `updated_at` is written with each new payment figure; an expired invoice takes a new figure with its status unchanged. | `StoreService/Store/Invoices.hs`, `upsertPayment`; `StoreService/Orders.hs`, `decide` (`ISExpired`, `SigClosed`), `settle` |
| The sanctions file is read every 5 minutes; a file that cannot be read, or a list older than 2 days, is told to the operators' group. The timer rewrites the file every 6 hours with each source's read time. | `StoreService/Sanctions.hs`, `runSanctionsReads`, `sanctionsPass`, `passInterval`, `maxListAge`; README, "Sanctioned addresses" |
| Reports go to the operators' group, and the service's work runs as lanes side by side. | `StoreService/Group.hs`, `reportToGroup`; `StoreService/Service.hs`, `serviceLanes` |
| The chain client's configuration includes the controller, and blocks, receipts and calls are read through it; event logs are not read. | `StoreService/Names/Chain.hs`, `ChainConfig`, `rpc`; `eth_getLogs` appears nowhere in `apps/simplex-store-service/src` |
| A Bitcoin payment is screened when it is received: at its invoice's move to paid, when `settleMoved` marks the invoice by `screening_since`, and, by R7, also when it arrives in a closed invoice. Screening runs with a node set in the invoice's BTCPay section and the sanctions file set. | `StoreService/Poller.hs`, `settleMoved` (`screens`); `StoreService/Providers/BTCPay.hs`, `pPayers = invoicePayers env <$> bNode cfg`; `StoreService/Config.hs`, `nodeSettings`; `StoreService/Orders.hs`, `settleOrderAs`, which calls `setScreeningSince` only when screening |
| The screening pass, every 5 seconds, reads the marked invoices without `screened_at`, one after another. | `StoreService/Store/Invoices.hs`, `qScreeningInvoices`; `StoreService/Poller.hs`, `screenPass`, `screeningInterval` |
| The payers of an invoice are read at any age: its payments from BTCPay's `invoices/{id}/payment-methods`; each transaction by `getrawtransaction`, else in a block found by `getblock`, walking from the newest block, for each transaction apart, back to 11 blocks past the first one older than two hours before the invoice was created; then the spent output scripts by `getrawtransaction` verbosity 2. | `StoreService/Providers/BTCPay.hs`, `invoicePayers`; `StoreService/Providers/BitcoinNode.hs`, `payerHashes`, `blockOf`, `blockTimeSlack`, `blocksPastBound` |
| For an invoice marked for that pass after its settlement: `screening: true` is returned in its invoice view until it is screened, and for ever with a listed payer; the badge page then waits for the check; a listed badge is reported with "its badge code is not issued"; a name order still taken, credited its price at settlement, is credited the price again when its payers are not listed, as the balance is added to. | `StoreService/Store/Invoices.hs`, `invoiceRowSelect`; `StoreService/Web/Http.hs`, `invoicePairs`; `web/src/flow.ts`, `run`; `StoreService/Orders.hs`, `nameSettled`, `finishScreening`; `StoreService/Names/Store.hs`, `creditBalance` |

### Bitcoin Core

| Fact | Source |
|---|---|
| `getrawtransaction` returns a transaction by its id alone only from the mempool, or from any block with `-txindex`; with a block hash, only when that block is available. | `getrawtransaction` |
| Verbosity 2 gives each input's `prevout`, omitted when the block's undo data is not available. | `getrawtransaction` |
| `getblockchaininfo` gives `pruned` and `pruneheight`; `getindexinfo` gives each index's `synced` and `best_block_height`. | `getblockchaininfo`, `getindexinfo` |
