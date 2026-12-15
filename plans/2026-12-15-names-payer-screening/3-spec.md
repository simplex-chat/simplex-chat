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

data BlockTag = Latest | Pending | Finalized | AtBlock Word64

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
    epPaidAt :: UTCTime,
    epDisputeUntil :: Maybe UTCTime
  }

data EthPaymentKind = EPRegistration | EPRenewal

-- StoreService.Names.Census
data Holding = Holding
  { hLabel :: Text,
    hLabelHash :: LabelHash,
    hExpires :: SystemSeconds,
    hTokenHolder :: Address,
    hRecordsOwner :: Address,
    hSubnames :: [(Text, Address)]
  }

-- StoreService.Providers, a field of Provider: the payers of many invoices, by reference and creation time
pPayersOf :: Maybe ([(Text, UTCTime)] -> IO [Either ProviderError (Maybe [ListedHash])])
```

- `epRecorded`:
  - a registration's owner, from the controller's `NameRegistered`;
  - a renewal's holder, from the `GeneralTermsAccepted` or `CommunityTermsAccepted` of the same transaction and label with the highest log index below the `NameRenewed`;
  - else the transaction's sender.
- `epSender`: the transaction's sender, from `eth_getTransactionByHash`.
- `epCost`: wei, above 0; a registration's `baseCost` plus `premium`, a renewal's `cost`.
- `epDisputeUntil`: a registration's block time plus the controller's `MIN_DISPUTE_DAYS()` days; `Nothing` for a renewal, and for a controller whose `MIN_DISPUTE_DAYS()` reverts.
- `hTokenHolder`: the registrar's `ownerOf`. `hRecordsOwner`: the registry's `owner(node)`.
- `hSubnames`: every subname under the name, its name without the TLD, with the holder that the subname registrar's `ownerOf(node)` names.
- The listed text of a payment, an invoice or a name: `<address>: <entries>` for each listed address, distinct, joined by `; `, as `held_for` is written. For a name, each address is followed by its roles.
- `Address` is `Simplex.Messaging.Eth.Address`, `LabelHash` `Simplex.Messaging.SimplexName.LabelHash`, `TxHash` and `Hex32` `StoreService.Names.Chain`'s.

## 2. State machines

### An ether payment

| State | Where |
|---|---|
| read | a log of the source's controller or of its name policy, in a range past the source's cursor, up to the finalized block |
| stored | a row of `@name_eth_payments`; the source's cursor at the range's end, written in the same transaction |
| alerted | the row's `listed_alerted`: the listed text last told; null while none is listed |

```
sources: [chain] controller from payments_from_block; each of [chain] earlier_controllers from its block
on pass, every 5 minutes:
  to = the finalized block
  for each source, apart from the others:
    days = MIN_DISPUTE_DAYS() of the controller; none when it reverts
    for each range [cursor + 1 .. to], at most log_blocks blocks:
      policy = namePolicy() of the controller at the range's end block; none when zero
      logs <- eth_getLogs of the controller and the policy over the range
      payments = registrations with baseCost + premium > 0, renewals with cost > 0
      each payment: its sender, its block's time (one read per block), its dispute day
      in one transaction: insert the payments; cursor = range end
      check each new payment
    a failed read: told once while it lasts, with the source and the range; the source waits for the next pass
on a new version of the lists, or 24 hours after the last full check:
  check every stored payment
  check every name's holders
check payment:
  listed = the listed text of [recorded, sender]
  listed /= listed_alerted: listed_alerted = listed; a message when listed is not empty
```

### The holders of a name

| State | Where |
|---|---|
| alerted | a row of `@name_holder_alerts`: the name's listed text last told |
| not alerted | no row |

```
full check of holders, at the latest block:
  names = every name whose nameExpires is after the block's time, as Census.registeredNames reads them
  each name: its token holder (ownerOf), its records' owner (the registry's owner(node)), its subnames and their holders (the subname registrar)
  listed = the listed text of these addresses, each with its roles
  listed /= the row's: the row written; a message
  after a complete read: the rows of names without a listed holder deleted
  a message's "since", for a listed token holder: the time of the newest block with a Transfer of the token to it,
    searched from the census block back to payments_from_block, newest range first, stopping at the first found
```

### A Bitcoin invoice outside settlement screening

| State | Condition |
|---|---|
| due | Bitcoin, not open, with a `@payments` row, and either `screening_since` null with `payers_read_at` null or not after the row's `updated_at`, or `extra_received_at` set with `payers_read_at` null or not after it |
| read | `payers_read_at` set and the invoice not due; `listed_alerted` the listed text last told, or null |
| waiting | in memory: a failed read's next try, its delay and its reason |

```
settlement (unchanged): each new payment figure writes the @payments row's updated_at
money after paid: a paid Bitcoin invoice whose provider reads more units received than recorded: extra_received_at = now
on pass, every 5 minutes, its own lane:
  start = now
  due <- the due invoices, oldest first, less those waiting for their next try
  for each account whose provider reads payers: each invoice's payments from BTCPay
  pruned <- getblockchaininfo
  each transaction by its id, getrawtransaction: in a block, or in the mempool
  the others: one walk from the newest block back to 11 blocks past the first block older than two hours
    before the oldest of their invoices was created, stopping at the pruned height
  read: in one transaction: payers_read_at = start, listed_alerted = listed, or null when none is listed
        a message when listed is not empty and differs from listed_alerted
  spending an unconfirmed output: the invoice stays due, untold
  failed: waits 5 minutes, then twice its last delay after each failure, at most a day; told when its reason is new
```

## 3. Flows

```mermaid
sequenceDiagram
  participant L as Payer checks lane
  participant N as Ethereum node
  participant D as Database
  participant F as Sanctions file
  participant G as Operators' group
  L->>N: the finalized block
  L->>N: MIN_DISPUTE_DAYS, namePolicy at each range's end
  L->>N: eth_getLogs, controller and its policy, past the cursor
  N-->>L: NameRegistered, NameRenewed, terms acceptances
  L->>N: senders, block times
  L->>D: payments and cursor, in one transaction
  L->>F: recorded and sender
  alt listed text changed
    L->>D: listed_alerted
    L->>G: message
  end
  Note over L,F: on a new list version or a day after the last full check
  L->>D: every payment, checked again
  L->>N: every live name: labelOf, nameExpires, ownerOf, owner(node), subnames and their holders
  L->>F: every holder
  L->>D: @name_holder_alerts
  L->>G: names whose listed holders changed
```

```mermaid
sequenceDiagram
  participant P as Bitcoin payer lane
  participant D as Database
  participant V as BTCPay
  participant B as Bitcoin node
  participant G as Operators' group
  P->>D: due invoices
  P->>V: each invoice's payments
  P->>B: getblockchaininfo
  P->>B: getrawtransaction by id
  opt transactions not found by id
    P->>B: getblock from the newest block back, once for all
  end
  P->>B: getrawtransaction verbosity 2 in each block
  P->>D: payers_read_at, listed_alerted
  P->>G: listed payers; reads that failed
```

```mermaid
stateDiagram-v2
  [*] --> due: a payment figure, money after paid, or never read
  due --> read: payers read
  due --> waiting: read failed
  waiting --> due: next try
  read --> due: a new figure or money after paid
```

## 4. Protocol and API

- `eth_getLogs` with `address` the controller and its policy, `topics[0]` one of the events' keccak-256 signature hashes, `fromBlock` and `toBlock`; the answer's `address`, `topics`, `data`, `blockNumber`, `transactionHash` and `logIndex`. A range is at most `[chain] log_blocks` blocks.
- `eth_getBlockByNumber` with `finalized`.
- `eth_call`: the controller's `namePolicy()` and `MIN_DISPUTE_DAYS()`; the registry's `owner(bytes32)`; the subname registrar's `childrenLength`, `getChildren` and `ownerOf`, as `Census.registeredNames` reads them.
- Event signatures: `NameRegistered(string,bytes32,address,uint256,uint256,uint256,bytes32)`, `NameRenewed(string,bytes32,uint256,uint256,bytes32)`, `GeneralTermsAccepted(string,address,bytes32)`, `CommunityTermsAccepted(string,address,bytes32)`, `Transfer(address,address,uint256)`.
- Bitcoin node: `getblockchaininfo` (`pruned`, `pruneheight`), and the calls `payerHashes` makes now.
- app.simplex.domains: `POST /api/name/check` with `{label, wallet}` before `acceptRenewalTerms` and `extendNames`, `label` of the renewal's first name and `wallet` the connected account; unchanged on the service.
- Group messages, one line each:
  - `sanctions: <name> was paid from a listed address in transaction <tx> on <date>, a <registration|renewal> of <ETH> ETH[; it can be ended until <date>|; it could be ended until <date>]: <listed text>`
  - `sanctions: <name>, registered until <expiry>, is held by a listed address: <address> (<roles>): <entries>[; ...]`, the roles `the name since <date>`, `its records` and `its subnames <names>`
  - `sanctions: <badge|name> invoice <ref> was paid from a listed address: <listed text>`
  - `sanctions: the payers of <badge|name> invoice <ref> could not be read: <reason>`
  - `names: the payer checks could not read the payments to controller <address> in blocks <from>-<to>: <error>`
  - `names: the payer checks could not read the names' holders: <error>`

## 5. Database

One migration, `20261216_payer_checks` (`m20261216_payer_checks`), in the SQLite and the PostgreSQL lists, with its down migration. SQLite types; PostgreSQL has `BYTEA`, `BIGINT` and `TIMESTAMPTZ`. The tables are STRICT.

```
@name_log_cursors
  source           BLOB PRIMARY KEY, the controller
  last_block       INTEGER

@name_eth_payments
  tx_hash          BLOB, PRIMARY KEY with log_index
  log_index        INTEGER
  controller       BLOB
  kind             TEXT
  label            TEXT
  recorded         BLOB
  sender           BLOB
  cost             TEXT, wei in decimal
  block_number     INTEGER
  paid_at          TEXT
  dispute_until    TEXT, null
  listed_alerted   TEXT, null

@name_holder_alerts
  label_hash       BLOB PRIMARY KEY
  listed_alerted   TEXT

@invoices
  payers_read_at     TEXT, null
  extra_received_at  TEXT, null
  listed_alerted     TEXT, null
```

- `kind` is plain text, its values set by the code.
- The migration writes no data.

## 6. Changes by module

simplex-chat, `apps/simplex-store-service`:

| Module | Change |
|---|---|
| `Config.hs` | `[chain]` `payments_from_block`, required with `[sanctions] addresses_file`; `earlier_controllers` (`<address>:<block>` entries, default none) and `log_blocks` (default 1000) |
| `Names/Chain.hs` | `Log`; `getLogs`; `transactionSender`, from `eth_getTransactionByHash`'s `from`; `Finalized`, `finalizedBlock` |
| `Names/Abi.hs` | `uintAt` and `stringAt` exported, for the events' data |
| `Names/PayerChecks.hs`, new | the ether payments' pass, the full checks of payments and holders, their messages |
| `Names/Census.hs` | `liveNames`, the enumeration of `registeredNames`, shared with `holdings`; `childrenOf` returns each subname's holder, which it reads now |
| `Names/Store.hs` | `EthPayment`; `logCursor`, `storeEthPayments`, `ethPayments`, `setPaymentAlerted`, `holderAlerts`, `setHolderAlerts` |
| `Providers.hs` | `pPayersOf` |
| `Providers/BitcoinNode.hs` | `payerHashesOf`, by id, then one walk for the rest; the per-transaction reads shared with `payerHashes` |
| `Providers/BTCPay.hs` | `invoicesPayers`, the payers of many invoices, as `pPayersOf` |
| `Store/Invoices.hs` | `payersDueInvoices`, `recordPayersRead`, `setExtraReceived` |
| `Poller.hs` | `runBitcoinPayerChecks`, its own lane, every 5 minutes; `moneyAfterPaid` sets `extra_received_at` of a Bitcoin invoice |
| `Service.hs` | the ether lane with `[names]` and `[sanctions]`; the Bitcoin lane with `[sanctions]` |
| `Store/*/Migrations.hs`, `*_schema.sql` | section 5 |
| README, "Sanctioned addresses"; both `store_service.ini.example` | the checks, their messages and the new keys |

`Orders.hs` is unchanged.

simplex-chat/simplex-domains-app-v3:

| Module | Change |
|---|---|
| `src/components/@molecules/TransactionDialogManager/stage/query.ts` | `createTransactionRequestUnsafe` checks the connected account before `acceptRenewalTerms` and `extendNames`, as `requireUnrefusedOwner` does |

## 7. Tests

| Rule | Test |
|---|---|
| R1, R2 | the fake Ethereum node answers `eth_getLogs` and `eth_getTransactionByHash`'s `from`: a registration and a renewal on the current controller and one on an earlier controller are stored with their owner, holder and sender; a listed sender with an unlisted owner is told |
| R1 | a registration and a renewal at cost 0, as the store service sends them, are not stored |
| R1 | one transaction renewing two names takes each holder from the acceptance with its label; a renewal after the controller's policy changes takes its holder from the new policy |
| R2, Q6 | a second pass reads only blocks past the cursor, up to the finalized block |
| R3 | a payment is told once with every listed payer; the same entries on the next list version are not told; changed entries are told again |
| R3 | a registration's message gives its dispute day, worded as past once passed; an earlier controller's, whose `MIN_DISPUTE_DAYS()` reverts, gives none |
| R4 | the node receives no transaction |
| R8 | a failing `eth_getLogs` is told once with the controller and the blocks, and not again while it lasts |
| R10, R12 | a name's token holder, its records' owner and its subnames' holder are checked; a listed holder is told with its roles and the date of its transfer; a name in its grace period and a name never registered are not checked |
| R11 | a full check runs 24 hours after the last one without a new list version |
| R13 | an address that leaves the lists and is listed again is told again, for a payment and for a name |
| R6 | a badge invoice settled before screening, and a part-paid invoice that then expired, are read once; their status, badge code, name order and view are unchanged |
| R6 | an expired invoice read by the lane and settled later is screened at its settlement, and its badge code is issued |
| R7 | a payment figure written after the lane's read makes the invoice due again; money after paid makes a paid invoice due |
| R8 | a failed read is told once, waits for its next try, and is read again then |
| Q5 A | the payers of many invoices: by id when the node finds the transactions, else by one walk that reads each block once; the pruned blocks are named |
| R5 | dApp: `query.test.ts`, `acceptRenewalTerms` and `extendNames` with a refused wallet throw the refusal, and with no answer the unchecked message |

## 8. Order of work

1. simplex-chat, one pull request to master: this plan, then the chain logs and the ether payments, the holders, the Bitcoin payer check, the docs; core test selection `/SimpleX store service/` and the schema dumps.
2. simplex-chat/simplex-domains-app-v3, one pull request to simplex: the renewal check.

## Facts this plan rests on

Read at simplex-chat master 93d90fa155; ens-contracts tags simplex-mainnet-v1 and simplex-mainnet-v2.2; simplex-domains-app-v3 branch simplex (2e8ff6e, after its #50); Ethereum mainnet, read on 2026-12-15; Bitcoin Core 28.0 RPC documentation.

### Contracts

| Fact | Source |
|---|---|
| The current controller's proxy `0x68fab655a0204865a2f3ab3a607037e09648c92b` was created in block 26,456,860, and its name policy's proxy `0x5147b65f547b766dbaf520127e8f59834475021e` in block 26,456,881. The first controller's proxy `0x8005011c6e966656cdb9a222e9a4792600a37219` was created in block 26,332,359, on 3 November 2026, and its name policy's proxy `0xf7054e2fb9ebfd49dd68caffdbe661c03a59b823` in block 26,332,391. | Ethereum mainnet, the creation transactions `0x75ae167d4e4f4cbdcfa2da5b1f2c13be1adb2ae3ffb6c1e902cee1c982860425`, `0x6d1eeeb3f00771c61c9462bdcb1a751c48514a21a42bb715a22bbd08b58bdd39`, `0x70de84d962246b90f6197a389a0e255f4f37b1f076f9ea257a71dc42d2bd1885` and `0x00688221996ae67c5826fc82f43cc5a388b68325c7252d349b782f40efef5865`, by `eth_getTransactionReceipt` |
| A registration on the first controller has no dispute period, and its controller has no `MIN_DISPUTE_DAYS`. Both controllers have `namePolicy()`. | ens-contracts tag simplex-mainnet-v1: `disputeUntil` and `DisputePeriodOver` appear in neither `BaseRegistrarImplementation.sol` nor `SimplexController.sol`; `SimplexController.sol`, `address public namePolicy`, in v1 and v2.2 |
| A paid registration reverts unless its owner is the caller (`OwnerMustBeCaller`), and its dispute period ends `MIN_DISPUTE_DAYS` days, 14, after its block's time. | `SimplexController.register`, `_registerCore(..., MIN_DISPUTE_DAYS * 1 days)`; `BaseRegistrarImplementation.registerWithLabel`, `disputeUntil[id] = block.timestamp + disputePeriod` |
| The store service's registrations and renewals emit the same events at cost 0. | `SimplexController.registerSponsored` and `renewSponsored`, `NameRegistered` and `NameRenewed`, in v1 and v2.2 |
| A renewal is paid by the caller, who has to hold the name. | `SimplexController.renew`, which passes the caller as the holder; `contracts/simplex/SimplexNamePolicy.sol`, `consumeRenewal`, which reverts `NotHolder` otherwise |
| A registration can be ended only before its dispute period ends, by a controller of the registrar: the controller's owner or its beneficiary, the guardian, through `SimplexController.unregister`, or a controller that the registrar's owner adds. | `SimplexController.unregister` with `onlyOwnerOrBeneficiary`; `contracts/ethregistrar/BaseRegistrarImplementation.sol`, `unregister` with `onlyController`, reverting `DisputePeriodOver`, and `addController` with `onlyOwner` |
| A renewal has no dispute period of its own, and a renewal reverts until the registration's dispute period has ended. | `BaseRegistrarImplementation.registerWithLabel` sets `disputeUntil`; `BaseRegistrarImplementation.renew` reverts `DisputePeriodNotOver` |
| A registration's event includes its owner and its cost, and a renewal's event its cost; a renewal's holder is included in the terms acceptance event that `consumeRenewal` emits in the same transaction, with the name's label. The first controller's events have the same fields; its renewal is paid by any caller, without a holder's check or a terms acceptance. | `SimplexController` events `NameRegistered`, `NameRenewed`, in v1 and v2.2; `SimplexNamePolicy.consumeRenewal`, `_confirmAcceptance`, events `GeneralTermsAccepted(label, holder, accepted)`, `CommunityTermsAccepted`; v1 `SimplexController.renew`, `_renewCore` |
| A token transfer moves the name's registry ownership to the new holder. An operator that the registry owner approves can take the registry ownership for itself. The resolver lets the registry owner of a name edit its records. | `BaseRegistrarImplementation._beforeTokenTransfer`, `ens.setSubnodeOwner`; `ENSRegistry.setOwner`, `OwnerMustBeCaller`, `authorised`; `PublicResolver.isAuthorised`, `ens.owner(node)` |
| A subname is owned in the registry by the subname registrar, and the holder that the subname registrar names is the registry owner of its name, while the name's registration lasts. | `SubnameRegistrar.ownerOf`, `_controller`, `_lapsed` |
| A name's token holder cannot change in its grace period: the registrar's `ownerOf` reverts from its expiry, and its transfers call it. | `BaseRegistrarImplementation.ownerOf`, `_isApprovedOrOwner` |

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
| Every live name of the current registrar is read by `totalSupply`, `tokenByIndex`, `nameExpires` and `labelOf`, at one block, and every subname by the subname registrar's `childrenLength`, `getChildren` and `ownerOf`. | `StoreService/Names/Census.hs`, `registeredNames`, `childrenOf` |
| The registrar's holder of a live name is read by `ownerOf`, which reverts once the name has expired; the registrar's address is `[chain] base_registrar`. | `StoreService/Names/Contracts.hs`, `ownerOfToken`; ens-contracts `BaseRegistrarImplementation.ownerOf`; `StoreService/Names/Chain.hs`, `ChainConfig`, `cBaseRegistrar` |
| The registrar is an `ERC721Enumerable`: a registration mints the token and a transfer moves it, each with a `Transfer` event. | ens-contracts `BaseRegistrarImplementation.sol`, its enumeration note and `_beforeTokenTransfer` |
| A payment row's `updated_at` is written with each new payment figure, and kept once the row is settled; an expired invoice takes a new figure with its status unchanged; a paid invoice takes none. | `StoreService/Store/Invoices.hs`, `qUpsertPayment`; `StoreService/Orders.hs`, `decide`, `settle` |
| Money that a paid invoice receives later is logged for a name invoice only. A Bitcoin payment into a paid invoice reaches the service by BTCPay's `InvoiceReceivedPayment` webhook and the read it hints. | `StoreService/Poller.hs`, `moneyAfterPaid`, `settleMoved`, `readHint`; `StoreService/Providers/BTCPay.hs`, `actedOnEventTypes` |
| The sanctions file is read every 5 minutes; a file that cannot be read, or a list older than 2 days, is told to the operators' group. The timer rewrites the file every 6 hours with each source's read time. | `StoreService/Sanctions.hs`, `runSanctionsReads`, `sanctionsPass`, `passInterval`, `maxListAge`; README, "Sanctioned addresses" |
| Reports go to the operators' group, and the service's work runs as lanes side by side. | `StoreService/Group.hs`, `reportToGroup`; `StoreService/Service.hs`, `serviceLanes` |
| The chain client's configuration includes the controller, and blocks, receipts and calls are read through it; event logs are not read. | `StoreService/Names/Chain.hs`, `ChainConfig`, `rpc`; `eth_getLogs` appears nowhere in `apps/simplex-store-service/src` |
| A Bitcoin payment is screened when its invoice moves to paid, when `settleMoved` marks the invoice by `screening_since`. Screening runs with a node set in the invoice's BTCPay section and the sanctions file set; without a node the invoice is settled and its product released. | `StoreService/Poller.hs`, `settleMoved` (`screens`); `StoreService/Providers/BTCPay.hs`, `pPayers = invoicePayers env <$> bNode cfg`; `StoreService/Config.hs`, `nodeSettings`; `StoreService/Orders.hs`, `settleOrderAs`, which calls `setScreeningSince` only when screening |
| The screening pass, every 5 seconds, reads the marked invoices without `screened_at`, one after another. | `StoreService/Store/Invoices.hs`, `qScreeningInvoices`; `StoreService/Poller.hs`, `screenPass`, `screeningInterval` |
| The payers of an invoice are read at any age: its payments from BTCPay's `invoices/{id}/payment-methods`; each transaction by `getrawtransaction`, else in a block found by `getblock`, walking from the newest block back to 11 blocks past the first one older than two hours before the invoice was created; then the spent output scripts by `getrawtransaction` verbosity 2. | `StoreService/Providers/BTCPay.hs`, `invoicePayers`; `StoreService/Providers/BitcoinNode.hs`, `payerHashes`, `blockOf`, `blockTimeSlack`, `blocksPastBound` |
| A failed read of an invoice is kept in memory with its time, and an alert is told once while it lasts. | `StoreService/Poller.hs`, `peReadFailed`, `ReadFailure`; `screenPass`, `peScreenAlerted` |

### Bitcoin Core

| Fact | Source |
|---|---|
| `getrawtransaction` returns a transaction by its id alone only from the mempool, or from any block with `-txindex`; with a block hash, only when that block is available. | `getrawtransaction` |
| Verbosity 2 gives each input's `prevout`, omitted when the block's undo data is not available. | `getrawtransaction` |
| `getblockchaininfo` gives `pruned` and `pruneheight`. | `getblockchaininfo` |
