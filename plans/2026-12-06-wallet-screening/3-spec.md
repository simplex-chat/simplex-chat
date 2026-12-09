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
4. The dApp check with the owner (#8405 continued, with the dApp's pull request): section 10.
5. The daily check of wallet registrations within the dispute period, after the launch (D19).

## 9. Bitcoin payers

### Types

```haskell
-- StoreService.Providers.BitcoinNode
data NodeConfig = NodeConfig {ncUrl :: Text, ncUser :: Text, ncPassword :: Text}
scriptHash :: ByteString -> Maybe ListedHash -- a spent output's script: P2PK, P2PKH, P2SH, a witness program

data BTCPayConfig = BTCPayConfig {..., bNode :: Maybe NodeConfig}
data Provider = Provider {..., pPayers :: Maybe (Text -> UTCTime -> IO (Either ProviderError [ListedHash]))} -- an invoice's provider ref and creation time
data OrderPhase = ... | OScreening | OHeld -- "screening", "held"
data PhaseView = ... | PVScreening -- OScreening and OHeld
screenHashes :: Maybe Sanctions -> [ListedHash] -> IO (Maybe UTCTime, Screening) -- the list's read time and the result
```

```ini
[btcpay]  ; and [names_btcpay]
node_rpc_url = https://btcpay.example.org/node
node_rpc_user = screening
node_rpc_password = <password>
```

### State machines

The settlement is recorded when the provider settles; the product is released after screening. Screening applies to an invoice of a provider with `pPayers` while a list is configured; otherwise everything is released at settlement, as before.

A name order:

| State | Event | Next | Action |
|---|---|---|---|
| unpaid | settled, screening applies | screening | invoice paid, payment settled, `screening_since` written; the name held by the held-name index |
| unpaid | settled, screening applies, the name held by another order | taken | nothing credited until screened |
| screening | screened, nothing listed | queued | `screened_at` and `sanctions_read_at` written |
| screening | an input listed | held | not live, so the name is free; `screened_at`, `sanctions_read_at` and `held_for` written; the group told |
| taken | screened, nothing listed | taken | the price credited |
| taken | an input listed | taken | nothing credited; the group told |
| screening, taken | the node not read | unchanged | each invoice and reason told to the group at once, once while it lasts; retried each pass |

A badge invoice:

| State | Event | Next | Action |
|---|---|---|---|
| open | settled, screening applies | paid, screening | payment settled, `screening_since` written; the code not marked paid |
| paid, screening | screened, nothing listed | paid | the code marked paid; `screened_at` and `sanctions_read_at` written |
| paid, screening | an input listed | paid, held | the code never marked paid; `screened_at`, `sanctions_read_at` and `held_for` written; the group told |
| paid, screening | the node not read | paid, screening | as for a name order |

Pass:

```
poller: settle each moved invoice as before, with screening: names to screening in place of queued, taken without credit, badges without the code
screening lane, every 5 seconds:
for each invoice with screening_since and without screened_at:
  hashes <- pPayers ref created_at             -- Left e or an exception: alert once per invoice and reason while it lasts; next pass
  (at, result) <- screenHashes sanctions hashes
  case result of
    Screened _    -> release: order queued, taken order credited, or code marked paid; screened_at = now; sanctions_read_at = at
    Listed listed -> order held, taken order credited nothing; screened_at = now; sanctions_read_at = at; held_for = listed; report
```

Node reads, for each Bitcoin payment of the invoice (BTCPay's payment id is `<txid>-<vout>`):

```
no payments, or a payment without an id      -> Left
getrawtransaction txid 1                       -- the node holds it: in the mempool or indexed
  with blockhash    -> getrawtransaction txid 2 blockhash
  without blockhash -> gettxout spent_txid vout false for each input; an output not in the chain -> not yet: retried next pass, alerted once after an hour of screening
  refused           -> walk back from getbestblockhash with getblock (verbosity 1) to the block that lists the txid,
                       stopping 11 blocks past the first block older than the invoice's created_at less 2 hours -> Left
                       then getrawtransaction txid 2 block
hashes = mapMaybe scriptHash spent scripts     -- a script of another kind is of no address, so of no list
```

### Protocol and API

- The node: Bitcoin Core JSON-RPC 1.0 over https, HTTP basic auth.
- The registration view: `screening` for a screening and a held order, and for a taken order whose invoice is screening or held; the order list: `screening` for a screening and a held order; the names page shows it as "payment received".
- The badge invoice view: `screening: true` while screening or held; the badge page shows "payment received" in place of the code.

### Database

```sql
ALTER TABLE @invoices ADD COLUMN screening_since TEXT;     -- PostgreSQL: TIMESTAMPTZ
ALTER TABLE @invoices ADD COLUMN screened_at TEXT;         -- PostgreSQL: TIMESTAMPTZ
ALTER TABLE @invoices ADD COLUMN sanctions_read_at TEXT;   -- PostgreSQL: TIMESTAMPTZ
ALTER TABLE @invoices ADD COLUMN held_for TEXT;            -- the listed hashes, their addresses and entries
```

`screening` and `held` are values of `name_registrations.phase`; the held-name index covers `screening`.

### Tests

| Rule | Test |
|---|---|
| R6 | the script of each kind reduced to its hash; another script ignored |
| R1, R2 | a settled Bitcoin invoice with a listed input: a name order held, its name free, not queued; a badge code not marked paid; `held_for` written; the group told |
| R1, R8 | an unlisted payment released: the order queued, the code marked paid, `sanctions_read_at` written |
| R1 | the node unreachable: the order stays screening, its name held, the group told at once; released when the node answers |
| R1 | a second order's settlement for a name being screened ends taken |
| R1 | the node client against a fake node: the block walk, the prevouts, basic auth |

## 10. The dApp check

### Types

```haskell
-- StoreService.Web.Names
data NameCheck = NameCheck {ncLabel :: Text, ncWallet :: Address, ncDeclaration :: DeclarationVersion} -- {"label", "wallet", "declaration"}
data NameCheckAnswer = NameCheckAnswer {ncaUnavailable :: Bool, ncaWalletRefused :: Bool} -- {"unavailable", "walletRefused"}

-- StoreService.Names.Store: the owner, the label, the declaration, the lists' read time, the check's time
recordNameCheck :: DB.Connection -> Address -> Text -> DeclarationVersion -> Maybe UTCTime -> UTCTime -> IO ()
nameChecksSince :: DB.Connection -> UTCTime -> IO Int
data NamesCounts = NamesCounts {..., ncNameChecks :: Int}

-- StoreService.Config: [names] name_checks_per_day, at least 1
data NamesConfig = NamesConfig {..., nNameChecksPerDay :: Int} -- 5000 when absent

-- StoreService.Names.Worker: every 5 minutes, a names lane
alertNameChecks :: Worker -> TVar Bool -> IO ()
runNameCheckAlerts :: Worker -> IO ()
```

`DeclarationVersion` is #8498's.

```ts
// simplex-domains-app-v3, src/hooks/useNameCheck.ts
type NameCheckAnswer = { unavailable: boolean; walletRefused: boolean }
type NameCheckStatus = 'unasked' | 'loading' | 'error' | 'walletRefused' | 'unavailable' | 'available'
```

### State machines

The service, for a body with an address and a declaration from 1 to 2^31 - 1; any other body is `400 bad_request`:

```
unavailable   <- label over 63 characters, or listed, or held by a paid order    -- as #8405
recorded      <- not unavailable, and validLabel tld label
screening     <- screenOwner sanctions wallet
Listed _      -> walletRefused = true
Screened at   -> walletRefused = false; when recorded: upsert name_checks (wallet, label, declaration_version),
                 sanctions_read_at = at, checked_at = now on insert only
```

The growth of `name_checks`, every 5 minutes:

```
checks  <- rows with checked_at >= now - 24 hours
over    <- checks > name_checks_per_day
alerted <- over                                    -- in memory, false at start
over and not alerted before -> log a warning, tell the group the count
```

| alerted | checks | Next alerted | Told |
|---|---|---|---|
| false | at most name_checks_per_day | false | no |
| false | over it | true | yes |
| true | over it | true | no |
| true | at most name_checks_per_day | false | no |

The dApp, by step; the owner is the registration's owner (`credit.owner`, else the connected account). Every check needs the declaration box of the register page ticked; a registration without it, begun before the box, shows the box on its transactions step, and its commit and register wait for it:

| Step | Answer | Shown |
|---|---|---|
| register page, box not ticked | not asked | Next disabled |
| register page | walletRefused | the refusal in place of Next |
| register page | unavailable | "<name> is not available", as #46 |
| register page | none | "The name could not be checked." with Try Again, as #46 |
| commit request | walletRefused | the refusal; Send disabled, also with the commit on chain |
| commit request | unavailable, or none | refused unless the commit is on chain and not expired, as #46 |
| register request | walletRefused | the refusal; Send disabled |
| register request | none | "could not be checked", asked again at the next block |
| register request | unavailable | sent, as #46 |

An answer with both false is kept 5 minutes per label and owner; the declaration version is one constant of the page's build, `SANCTIONS_DECLARATION_VERSION`.

### Protocol and API

- `POST /api/name/check` with `{"label", "wallet", "declaration"}`; the answer `{"unavailable", "walletRefused"}`.
- A refused owner is neither logged, recorded nor told to the group.
- The metric `simplex_store_names_checks`: the rows of `name_checks`.
- The group message: "names: <count> name checks of the dApp were first recorded in the last 24 hours, more than [names] name_checks_per_day, <number>".

### Database

```sql
-- 20261209_name_checks, after #8498's 20261208_declaration
CREATE TABLE @name_checks(
  wallet BLOB NOT NULL,                   -- PostgreSQL: BYTEA
  label TEXT NOT NULL,
  declaration_version INTEGER NOT NULL,
  sanctions_read_at TEXT,                 -- PostgreSQL: TIMESTAMPTZ
  checked_at TEXT NOT NULL,               -- PostgreSQL: TIMESTAMPTZ
  PRIMARY KEY (wallet, label, declaration_version)
) STRICT;                                 -- SQLite only
CREATE INDEX @idx_name_checks_checked_at ON @name_checks(checked_at);
-- down
DROP INDEX @idx_name_checks_checked_at;
DROP TABLE @name_checks;
```

### Tests

| Rule | Test |
|---|---|
| R3, R6 | a listed owner refused with a free and an unavailable label, in checksum and lower case, and listed for another chain under the same hash |
| R3 | a body without an owner or a declaration, a malformed owner, a wrong checksum, declaration 0 and 2^31 answered 400; the owner absent from the log; a listed owner not refused without `[sanctions]` |
| R8 | an unlisted owner's checks of an available, valid label recorded once per label and declaration with the lists' read time, keeping the first check's time; an unavailable or invalid label and a listed owner not recorded |
| R8 | the metric counts the rows of `name_checks`, a check repeated counted once; the group told once when the checks first recorded in 24 hours go over `name_checks_per_day`, and again after they fall to it and go over again; the setting 5000 when absent and refused below 1 |
| R3 | the dApp: the request's body; the answers kept per label and owner; the box required on every path; each row of the table above, in unit tests and the screens of the three refusals, the box and its restrictions dialog |

