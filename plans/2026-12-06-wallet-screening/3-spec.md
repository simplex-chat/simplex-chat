# Wallet screening: specification

Part 3, for the agents who implement and review the work. Parts 1 and 2: [1-people.md](1-people.md), [2-decisions.md](2-decisions.md).

## 1. Types

`StoreService.Sanctions`, used by names and badges:

```haskell
data ListedHash
  = LHEvm ByteString -- 20 bytes: an EVM or TRON key hash
  | LHBtc ByteString -- a Bitcoin-family key or script hash, or a witness program
  deriving (Eq, Ord, Show)

data ListedAddress = ListedAddress
  { laAddress :: Text, -- as the list writes it
    laEntries :: Text -- "ofac:<uid> uk:<UniqueID> seco:<ssid>"
  }
  deriving (Eq, Show)

data SanctionsList = SanctionsList
  { slSources :: [(Text, UTCTime)], -- each source and the time it was read
    slHashes :: Map ListedHash [ListedAddress]
  }

data Sanctions = Sanctions
  { sFile :: FilePath,
    sList :: TVar SanctionsList,
    sFileTime :: TVar (Maybe UTCTime), -- modification time of the file last read
    sAlerted :: TVar (Set Text) -- alerts already sent, by their text
  }

-- | The oldest source's read time, or the entries that list the address.
data Screening = Screened (Maybe UTCTime) | Listed [ListedAddress]
```

Config:

```haskell
data ServiceConfig = ServiceConfig {..., sanctionsFile :: Maybe FilePath}
```

```ini
[sanctions]
addresses_file = /var/lib/sanctioned-addresses/sanctioned-addresses.txt
```

Orders:

```haskell
data OrderRefusal = ... | ORAddressListed
data NameRefusal = ... | NRAddressRefused -- {"type": "address_refused"}, 403
data NewRegistration = NewRegistration {..., nrgListsAt :: Maybe UTCTime}
data OrdersEnv = OrdersEnv {..., oeSanctions :: Maybe Sanctions}
data NamesEnv = NamesEnv {..., neSanctions :: Maybe Sanctions}
```

## 2. State machines

The list in memory:

| State | Event | Next | Action |
|---|---|---|---|
| not configured | start | not configured | log a warning; every address is screened as not listed |
| configured | start or a pass every 300 s, file read | read | `sList` replaced, `sFileTime` set |
| configured | file missing, unreadable, not UTF-8, without a source line, or with a malformed line | kept | previous `sList` kept; alert once while it lasts |
| read | a source older than 2 days, or one of ofac, seco and uk absent | read | alert once while it lasts; sales continue |

Pass, every 300 s:

```
mtime <- modification time of sFile
if mtime /= sFileTime: parse sFile; Right l -> write sList l, sFileTime; Left e -> alert e
for (source, at) in slSources: when now - at > 2 days -> alert "<source> read at <at>"
for source in [ofac, seco, uk] absent from a non-empty slSources -> alert "<source> not in the file"
when slSources is empty -> alert "no list read"
an alert is sent when first seen, again only after a pass without it
```

An order (POST /api/invoice of a name, POST /api/name/register):

```
screenOwner owner:
  Listed entries -> report to the group; refuse ORAddressListed
  Screened at    -> the order's checks as before; the new registration, or a waiting order sent again with another method, holds nrgListsAt = at
```

## 3. Flows

```mermaid
sequenceDiagram
  participant T as Timer
  participant F as Addresses file
  participant S as Store service
  participant P as Page
  participant O as Operators
  T->>F: written every 6 hours
  loop every 300 s
    S->>F: modification time, then read when changed
    S->>O: a source older than 2 days, or the file unreadable
  end
  P->>S: POST /api/invoice or /api/name/register
  alt owner listed
    S->>O: refused order, owner, list entries
    S-->>P: 403 address_refused
  else not listed
    S-->>P: the order as before; the list time recorded
  end
```

## 4. Protocol and API

- `403 {"type": "address_refused"}` answers an order whose owner address is listed, before any invoice.
- The file format is that of [1-people.md](1-people.md), section 7, in UTF-8. A line is `<hash> TAB <address> TAB <entries>`; `<hash>` is `evm:<40 hex>` or `btc:<4 to 80 hex>`, a witness program of 2 to 40 bytes included. A header line is `# <source> <ISO 8601 time> <count>`. A file without a header line, or with any other line, is malformed.

## 5. Database

Migration `20261206_sanctions`, SQLite and PostgreSQL:

```sql
ALTER TABLE @name_registrations ADD COLUMN sanctions_read_at TEXT;        -- PostgreSQL: TIMESTAMPTZ
-- down
ALTER TABLE @name_registrations DROP COLUMN sanctions_read_at;
```

`sanctions_read_at`: the oldest source read time of the list the owner was screened against; NULL without a list.

## 6. Changes by module

- `StoreService.Sanctions` (new): the types, `parseSanctions`, `newSanctions`, `screenOwner`, `runSanctionsReads`.
- `StoreService.Config`: `[sanctions] addresses_file`, `sanctionsFile`.
- `StoreService.Service`: `newSanctions` at start; `runSanctionsReads` among the service lanes; passed to `startNames`.
- `StoreService.Names.Env`, `StoreService.Names.Orders`: `neSanctions`, `oeSanctions`, `ORAddressListed`.
- `StoreService.Names.View`: `NRAddressRefused`.
- `StoreService.Web.Names.Orders`: `screenOwner` before `answerOrder` in `nameInvoiceHandler` and `codeOrderHandler`; `nrgListsAt` in each new registration; 403 for `NRAddressRefused`.
- `StoreService.Names.Store`: `nrgListsAt` written to `sanctions_read_at`.
- Migrations and schema dumps; README, docs/names.md, `store_service.ini.example`.

## 7. Tests

| Rule | Test |
|---|---|
| R6 | the file parsed: headers, both hash kinds, several addresses of one hash, a malformed line, a file without a header line |
| R6, R9 | an owner listed as `evm:` refused with 403 `address_refused` for a paid and a code order, before any invoice or code reservation, with the answers recorded as fixtures; an owner of another hash placed |
| R8 | a paid and a code order's `sanctions_read_at` is the oldest source time; NULL for an order placed without a list |
| R5 | a pass re-reads a changed file; a source older than 2 days and an absent source alert once; a malformed or empty file keeps the previous list and alerts once; a missing file alerts once |
| config | `[sanctions] addresses_file` read; an unknown key refused |

## 8. Order of work

1. This pull request: the list, the owner check, the record, the alerts.
2. simplex.domains: `address_refused` shown as "Please contact support."
3. Bitcoin payers of name and badge invoices, held orders and invoices: needs each BTCPay's node (section 9).
4. The dApp check with the wallet (#8405).
5. The daily check of wallet registrations within the dispute period.

## 9. Bitcoin payers

### Types

```haskell
-- StoreService.Providers.BitcoinNode
data NodeConfig = NodeConfig {ncUrl :: Text, ncUser :: Text, ncPassword :: Text}
payerHashes :: NodeClient -> UTCTime -> [Text] -> IO (Either ProviderError [ListedHash]) -- txids, the time the payment arrived
scriptHash :: ByteString -> Maybe ListedHash -- a spent output's script: P2PK, P2PKH, P2SH, a witness program

data BTCPayConfig = BTCPayConfig {..., bNode :: Maybe NodeConfig}
data CryptoReceived = CryptoReceived {..., crTxIds :: [Text]} -- the Bitcoin transactions of the invoice's payments
data Provider = Provider {..., pPayers :: Maybe (UTCTime -> [Text] -> IO (Either ProviderError [ListedHash]))}
data InvoiceRow = InvoiceRow {..., irHeldFor :: Maybe Text}
screenHashes :: Maybe Sanctions -> [ListedHash] -> IO Screening
```

```ini
[btcpay]  ; and [names_btcpay]
node_rpc_url = https://btcpay.example.org/node
node_rpc_user = screening
node_rpc_password = <password>
```

### State machines

A Bitcoin invoice, as stored; the buyer's pages read it as before:

| State | Event | Next | Action |
|---|---|---|---|
| open | settled, the node read, no input listed | paid | as before; `sanctions_read_at` written |
| open | settled, an input listed | open, held | the payment written as received and not settled, as a funded signal writes it; `held_for` and `sanctions_read_at` written; the group told |
| open | settled, the node not read | open | the pass leaves it; the group told once after 30 minutes |
| open, held | any signal | open, held | nothing |

Pass, for a signal that settles a Bitcoin invoice:

```
if irHeldFor: skip
if no list or no pPayers: settle as before
hashes <- pPayers receivedAt crTxIds        -- Left e: skip; alert once when unread for 30 min
case screenHashes sanctions hashes of
  Listed listed -> settleOrder with SigFunded received PaidInFull; write held_for, sanctions_read_at; report
  Screened at   -> settleOrder; write sanctions_read_at
```

Node reads, per transaction:

```
tip <- getbestblockhash
walk back with getblockheader while a block's time >= receivedAt - 2 hours, at most 50 blocks
block <- the first whose getblock (verbosity 1) lists the txid
tx <- getrawtransaction txid 2 block           -- each vin's prevout.scriptPubKey.hex
hashes = map scriptHash prevout scripts        -- a script of no known kind is an error
```

### Protocol and API

- The node: Bitcoin Core JSON-RPC 1.0 over https, HTTP basic auth.
- The invoice views, the registration views and both pages are unchanged.

### Database

```sql
ALTER TABLE @invoices ADD COLUMN sanctions_read_at TEXT;   -- PostgreSQL: TIMESTAMPTZ
ALTER TABLE @invoices ADD COLUMN held_for TEXT;            -- the listed hash, its address and entries
```

### Tests

| Rule | Test |
|---|---|
| R6 | the script of each kind reduced to its hash; an unknown script refused |
| R1, R2 | a settled Bitcoin invoice with a listed input held, for a name and a badge: the views as before the settlement, no code, no queue, no credit, `held_for` written, the group told; later passes leave it |
| R1, R8 | an unlisted payment settled as before, with `sanctions_read_at` |
| R1 | the node unreachable: the invoice stays open, alerted once after 30 minutes, settled when the node answers |
| R1 | the node client against a fake node: the block walk, the prevouts, basic auth |

