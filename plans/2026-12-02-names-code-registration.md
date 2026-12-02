# A SimpleX name registered with a code, in the CLI and the Android and desktop app

Story U2 of [names in the apps](2026-11-26-names-in-app/1-people.md) (#8423): a person with a prepaid code from SimpleX registers a name with it, sees what the code registers and no price, and the name opens their SimpleX address. One pull request into `app-names`, built on part 3 of #8423 (`3-spec.md`), cut to the code path.

## 1. Scope

| In | Out, with the pull request of part 3 that adds it |
|---|---|
| the CLI and the Android and desktop app | iOS (PR12) |
| a name that opens the profile's address, or nothing | a channel's name (PR11, PR12) |
| the code check, the search, the recovery key at the first Register, the order, its stages, the two-way check | payment in a store or the browser (PR15 to PR29) |
| a taken name, shown with its order reference | another name for a taken order, U5 (PR8) |
| | SimpleX names in settings, Remove name (PR13, PR14) |
| | a name bought on the site moved in (PR20 to PR24) |

## 2. Decisions

Part 3's recommendations are applied: Q47 b, Q55 a, Q51 a, Q39 b, Q50 a, Q53 a, Q54 a, Q58 a, Q41 a. Decisions of this pull request:

| | Decision |
|---|---|
| C1 | The Welcome screen offers I have a code alone; Register a name comes with payment. |
| C2 | 2·4 Taken shows the order reference for support; the code stays with the order (R7) until U5. |
| C3 | The address row of a profile with a name set by hand keeps today's screen (Q42 is decided with PR13). |
| C4 | The search reads the terms from the store service, as the lookup answers none (`snrc-resolve.py` sends no terms). |
| C5 | A test build pins the local chain's deployment and takes the dev store service's address by #8223's `/_store service`, in a commit of a test branch that is never merged. |
| C6 | A reveal the service clears is signed again by the worker when its terms are the ones signed and its deployment is pinned (Q40 a); otherwise the order reads Not registered. |

## 3. Types

Moved into the library, unchanged, as part 3 section 1.1 lists, with FromJSON beside ToJSON and an unknown alternative for each sum the service may extend:

| Module | Types |
|---|---|
| `Simplex.Chat.Names.Abi` | `AbiValue` and the encoder, `Hex32`, `TxHash` |
| `Simplex.Chat.Names.Registration` | `Registration`, `RegisterIntent`, `DisputeDays`, `TermsAcceptance`, `LinkKind`, `makeCommitment`, `registerIntentDigest`, `acceptanceDigest`, the domains |
| `Simplex.Chat.Names.Service` | `RegistrationId`, `AgreedTerms`, `NameCommandTag`, `RequestKeyBinding`, `SentFields`, `RevealRequest`, `RevealLinks`, `NameRequest`, `NameCommand`, `RegistrationView`, `PhaseView`, `Signing`, `ToSign`, `PaidWith`, `BalanceView`, `NameRefusal`, `FailReason`, `InvoiceClose`, `LateWait`, `Community`, `TermsLink`, `AcceptanceAsked`, `CodeState`, `NamesDeployment` |

The service's modules re-export what moved (Q50 a).

The store service's SMP commands, in `Simplex.Chat.StoreService`:

```haskell
data StoreServiceCommand
  = ...
  | STCNameRequest {nameRequest :: NameRequest}
  | STCCheckNameCode {code :: Text}
  | STCGetNamesConfig
  | STCGetNameToSign {labelHash :: Hex32, owner :: Address}
  | STCGetNameTerms {labelHash :: Hex32}

data StoreServiceResponse
  = ...
  | STPNameOrdered {registrationId :: RegistrationId}
  | STPNameRegistration {registration :: RegistrationView}
  | STPNameRefused {refusal :: NameRefusal}
  | STPNameCode {minLength :: Int, years :: Int, state :: CodeState}
  | STPNamesConfig {now :: UTCTime, deployment :: NamesDeployment, termStart :: UTCTime, years :: Int, codesOnly :: Bool}
  | STPNameToSign {toSign :: ToSign}
  | STPNameTerms {community :: Bool, terms :: TermsLink, text :: Text}
```

`STCNameRequest` is signed by the request key, which `purchaseKey` names; the reads are unsigned. Over SMP the service answers `NCCodeOrder`, `NCReadRegistration`, `NCReveal` and `NCRetry`; a read is answered at once.

The app API, in `Simplex.Chat.Names.Types`:

```haskell
data NameOrder = NameOrder
  { nameOrderId :: Int64,
    simplexDomain :: SimplexDomain,
    opens :: NameOpens,
    account :: WalletAddress,
    kind :: NameOrderKind,
    stage :: NameOrderStage,
    until :: Maybe UTCTime,
    terms :: NameTermsText,
    createdAt :: UTCTime
  }

data NameOpens = NOAddress | NONothing

data NameOrderKind = NOKCode {codeShown :: Text, years :: Int}

data NameOrderStage
  = NOSDraft
  | NOSPlaced {registrationId :: RegistrationId, registration :: RegistrationStage}
  | NOSRefused {refusal :: Text}

data RegistrationStage
  = RGOrdering
  | RGWaiting {registerAfter :: UTCTime}
  | RGRegistering
  | RGRegistered {expiresAt :: UTCTime}
  | RGTaken
  | RGNotRegistered {reason :: Text}

data NameSearch = NameSearch {simplexDomain :: SimplexDomain, availability :: NameAvailability}

data NameAvailability
  = NAAvailable {terms :: Maybe NameTermsText}
  | NARegistered
  | NAReserved
  | NATooShort {minLength :: Int}

data NameTermsText = NameTermsText {community :: Bool, link :: Text, termsHash :: Hex32, text :: Text}

data NameCodeCheck = NameCodeCheck {minLength :: Int, years :: Int, state :: CodeState}
```

## 4. Order of an app's name

```mermaid
stateDiagram-v2
  [*] --> draft: APICreateNameOrder, a new wallet account
  draft --> draft: APICreateNameOrder for another name, the same account
  draft --> placed: APIRegisterNameWithCode, STPNameOrdered
  draft --> refused: a refusal of the code or the name
  state placed {
    [*] --> ordering
    ordering --> waiting: committed, before revealAfter
    waiting --> registering: revealAfter
    registering --> registered: registered on chain, the claim set and read back
    ordering --> taken
    waiting --> taken
    registering --> taken
    waiting --> not_registered: failed
    registering --> not_registered: failed
  }
```

| Phase of the service's view | Stage |
|---|---|
| unpaid, queued, committing | ordering |
| committed, signed, before revealAfter | waiting |
| committed after revealAfter, registering | registering |
| committed, lapsed | registering; the worker sends `NCRetry` |
| committed, awaiting a signature | registering; the worker sends `NCReveal` (C6) |
| registered, the claim not set | registering; the worker sets the claim |
| registered, the claim set | registered |
| taken | taken |
| failed, ended, closed | not registered, with the reason |

```mermaid
sequenceDiagram
  participant A as App
  participant C as Core
  participant R as SMP router
  participant S as Store service
  participant N as Names contracts
  A->>C: APICheckNameCode (2·1)
  C->>S: STCCheckNameCode
  S-->>C: STPNameCode
  A->>C: APISearchName (2·2)
  C->>R: name lookup
  C->>S: STCGetNameTerms
  A->>C: APICreateWallet on the first Register (1·4), APIExportWalletMnemonic on Show (1·4a)
  A->>C: APICreateNameOrder (2·3)
  C->>S: STCCheckNameCode, STCGetNamesConfig
  A->>C: APIRegisterNameWithCode, the terms' hash
  C->>S: STCGetNamesConfig, STCGetNameToSign
  C->>C: order, reveal and acceptance signed by the account key; a request key bound
  C->>S: STCNameRequest NCCodeOrder, signed by the request key
  S-->>C: STPNameOrdered
  S->>N: commit, accept the terms, register
  loop worker
    C->>S: STCNameRequest NCReadRegistration
    C-->>A: CEvtNameOrderChanged (1·7)
  end
  C->>R: name lookup: the name opens the address
  C->>C: the claim set on the address
  C-->>A: CEvtNameOrderChanged: registered (1·8)
```

## 5. Core

| Command | CLI |
|---|---|
| `APICheckNameCode {userId, code}` → `CRNameCodeCheck` | `/_name code <userId> <code>` |
| `APISearchName {userId, simplexDomain}` → `CRNameSearch` | `/_name search <userId> <name>` |
| `APICreateNameOrder {userId, simplexDomain, opens, code}` → `CRNameOrder` | `/_name order <userId> <name> <address\|nothing> <code>` |
| `APIRegisterNameWithCode {userId, nameOrderId, termsHash}` → `CRNameOrder` | `/_name register <userId> <nameOrderId> <termsHash>` |
| `APIGetNameOrders {userId}` → `CRNameOrders {nameOrders, wordsShown}` | `/_name orders <userId>` |

The CLI forms of the active profile: `/name code <code>`, `/name search <name>`, `/name register <name> <code> [nothing] terms=<hash>`, `/name orders`.

- Event `CEvtNameOrderChanged {user, nameOrder}`; error `CENameOrderError {nameOrderError}`.
- A hidden profile is refused, and a profile whose address has no short link with data.
- From a paired device, every names command is refused.
- `APIExportWalletMnemonic` records `words_shown_at`; `WalletInfo` gains `wordsShown`.
- Signing, `Simplex.Chat.Names.Sign`: the account key from the wallet; the account's seed HMAC-SHA256 of the BIP-39 seed and `SimpleX names account <index>` (Q39 b); the commitment secret and `sealed` as the page derives them from a seed; the request key bound for 3600 s by the service's clock, held in memory per order.
- The worker, one per profile, started by `APIGetNameOrders` and at chat start, reads each placed order at once, at `revealAfter`, and every 10 s while it registers, every 60 s otherwise.

Table `name_orders`:

```sql
CREATE TABLE name_orders (
  name_order_id INTEGER PRIMARY KEY AUTOINCREMENT,
  user_id INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  wallet_account_id INTEGER NOT NULL REFERENCES wallet_accounts(wallet_account_id) ON DELETE CASCADE,
  label TEXT NOT NULL,
  opens TEXT NOT NULL,
  contact_link TEXT,
  code TEXT NOT NULL,
  years INTEGER NOT NULL,
  until TEXT,
  terms TEXT NOT NULL,
  sent_order TEXT,
  stage TEXT NOT NULL,
  registration_id TEXT,
  last_view TEXT,
  shown INTEGER NOT NULL DEFAULT 0,
  refusal TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;
ALTER TABLE wallet_seeds ADD COLUMN words_shown_at TEXT;
```

## 6. Android and desktop

| Screen | View |
|---|---|
| 1·1 the address row: Get SimpleX name, or the name and its stage | `UserAddressView` |
| Welcome | `NamesWelcomeView` |
| 2·1 Enter your code | `NameCodeSheet` |
| 2·2 the search with the code | `NameSearchView` |
| 1·4, 1·4a the recovery key | `RecoveryKeyView` |
| 2·3 Check your order, 1·5a the conditions | `NameOrderView` |
| 1·7, 1·8, 2·4 | `NameRegistrationView` |

## 7. Tests

| Test | Checks |
|---|---|
| store service, over SMP in process | each names command and refusal |
| core, `ChatTests/Names.hs` | the code path from the CLI against a test client answering as the service (Q53 a); the recordings of `tests/fixtures/api/names` |
| core, `WalletTests.hs` | the page's signing vectors reproduced |
| Kotlin, `NamesTest.kt` | the views on the recordings |
| desktop snapshots | each view's previews |
| local run | anvil with the names contracts, simplexmq's resolver behind an SMP server, the store service with issued codes (#8249's `names-chain`), the CLI and the Android app in an emulator: a name registered with a code, a screenshot of each screen |
