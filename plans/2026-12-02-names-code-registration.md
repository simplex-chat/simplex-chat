# A SimpleX name registered with a code, in the CLI and the Android and desktop app

Story U2 of names in the apps, `plans/2026-11-26-names-in-app/1-people.md` of #8423: a person with a prepaid code from SimpleX registers a name with it, sees what the code registers and no price, and the name opens their SimpleX address. One pull request into `app-names`, built on part 3 of #8423 (`3-spec.md`), cut to the code path.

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
| C4 | The core takes an order's terms from the store service; a search takes none. |
| C5 | A test build pins the local chain's deployment, the local store service and the local SMP server with the names role, in a commit of a test branch that is never merged. |
| C6 | A reveal the service clears, or a failed read, is signed again by the worker when its terms are the ones signed and its deployment is pinned (Q40 a); otherwise the order is refused `terms_changed`. |
| C7 | An order is `sending` from its signature until the service answers; the worker sends it again, and the service answers an exact resend with the same registration. |
| C8 | A community name registers for `communityYears`. |
| C9 | The address row shows an order in progress; Welcome shows the last order that ended. |
| C10 | A name the service reports registered is the order's only when the SMP router's lookup names the order's account as its owner and a pinned resolver; until then the order stays registering and is read again. |
| C11 | A refused order keeps its registration as the order reference for support. |
| C12 | A refusal that a resend cannot change is final; rate limits, unavailable reads, an expired session or nonce, internal errors and refusals the core does not know leave the order sending. |
| C13 | A resend refused `bad_request` whose duration differs from the current one is signed again with the current duration. |
| C14 | A terms link is a `.md` file of the SimpleX repository at a commit, on git.simplex.chat or raw.githubusercontent.com, or on 127.0.0.1 for the local chain 31337. |
| C15 | A second signature asked under another name policy leaves the order placed and is read again; only changed terms refuse it. |

## 3. Types

Moved into the library as part 3 section 1.1 lists, with FromJSON beside ToJSON. A service answer the core cannot decode leaves the order at its last stage. Alternatives of a newer service:

| Type | Read as |
|---|---|
| `PhaseView`, `Signing`, `ToSign`, `PaidWith`, `NameRefusal` | `PVUnknown`, `SUnknown`, `TSUnknown`, `PWUnknown`, `NRUnknown`, keeping the tag and the object |
| `CodeState`, `LateWait` | `CSUnknown`, `LWUnknown`, keeping the text |

| Module | Types |
|---|---|
| `Simplex.Chat.Names.Abi` | `AbiValue` and the encoder, `Hex32`, `TxHash` |
| `Simplex.Chat.Names.Registration` | `Registration`, `RegisterIntent`, `DisputeDays`, `TermsAcceptance`, `LinkKind`, `makeCommitment`, `registerIntentDigest`, `acceptanceDigest`, the domains |
| `Simplex.Chat.Names.Service` | `RegistrationId`, `AgreedTerms`, `NameCommandTag`, `RequestKeyBinding`, `SentFields`, `RevealRequest`, `RevealLinks`, `NameRequest`, `NameCommand`, `RegistrationView`, `PhaseView`, `Signing`, `ToSign`, `PaidWith`, `BalanceView`, `NameRefusal`, `FailReason`, `InvoiceClose`, `LateWait`, `Community`, `TermsLink`, `AcceptanceAsked`, `CodeState`, `NamesDeployment` |

The service imports `Abi` and `Registration` from the library; its modules from which other types moved re-export them (Q50 a).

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
    simplexDomain :: StrJSON "SimplexDomain" SimplexDomain,
    opens :: NameOpens,
    account :: WalletAddress,
    kind :: NameOrderKind,
    stage :: NameOrderStage,
    termEnds :: UTCTime,
    terms :: NameTermsText,
    createdAt :: UTCTime
  }

data NameOpens = NOAddress | NONothing

data NameOrderKind = NOKCode {codeShown :: Text, years :: Int}

data NameOrderStage
  = NOSDraft
  | NOSSending
  | NOSPlaced {registrationId :: RegistrationId, registration :: RegistrationStage}
  | NOSRefused {reference :: Maybe RegistrationId, refusal :: Text}

data RegistrationStage
  = RGOrdering
  | RGWaiting {registerAfter :: UTCTime}
  | RGRegistering
  | RGRegistered {expiresAt :: UTCTime}
  | RGTaken
  | RGNotRegistered {reason :: NotRegisteredReason}

data NotRegisteredReason
  = RNFailed {failReason :: FailReason}
  | RNEnded
  | RNClosed {closedBy :: InvoiceClose}

data NameSearch = NameSearch {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain, availability :: NameAvailability}

data NameAvailability
  = NAAvailable
  | NARegistered
  | NAReserved
  | NATooShort {minLength :: Int}

data NameTermsText = NameTermsText {community :: Bool, link :: Text, termsHash :: Hex32, text :: Text}

data NameCodeCheck = NameCodeCheck {codeShown :: Text, minLength :: Int, years :: Int, state :: CodeState}

data NameOrderError
  = NOEServiceNotConfigured
  | NOEHiddenProfile
  | NOENameNotOrderable
  | NOENoAddressLink
  | NOEInvalidCode
  | NOECodeNotUsable {state :: CodeState}
  | NOECodeNotCovering {minLength :: Int}
  | NOETermsNotCurrent
  | NOEDeploymentNotPinned
  | NOEOrderNotDraft
  | NOEServiceRefused {refusal :: Text, retryAfter :: Maybe Int}
  | NOEInvalidResponse {message :: Text}
```

## 4. Order of an app's name

```mermaid
stateDiagram-v2
  [*] --> draft: APICreateNameOrder, a new wallet account
  draft --> draft: APICreateNameOrder for the same name, the same account
  draft --> sending: APIRegisterNameWithCode, signed
  sending --> sending: no answer, sent again by the worker
  sending --> placed: STPNameOrdered
  sending --> refused: a refusal of the code or the name, or terms_changed
  placed --> refused: terms_changed at a reveal
  state placed {
    [*] --> ordering
    ordering --> waiting: committed, before revealAfter
    waiting --> registering: revealAfter
    registering --> registered: registered on chain to the order's account, the claim set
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
| failed, the chain unread | registering; the worker sends `NCReveal` (C6) |
| registered, the claim not set | registering; the worker checks the owner by the lookup (C10) and sets the claim while the profile is active |
| registered, the claim set | registered |
| taken | taken |
| failed, ended, closed | not registered, with the reason |
| an unknown phase | registering |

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
  A->>C: APICreateWallet on the first Register (1·4), APIExportWalletMnemonic on Show (1·4a)
  A->>C: APICreateNameOrder (2·3)
  C->>S: STCCheckNameCode, STCGetNamesConfig, STCGetNameTerms
  A->>C: APIRegisterNameWithCode, the terms' hash
  C->>S: STCGetNamesConfig, STCGetNameToSign
  C->>C: order, reveal and acceptance signed by the account key; the order sending; a request key bound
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
| `APISearchName {userId, simplexName}` → `CRNameSearch` | `/_name search <userId> <name>` |
| `APICreateNameOrder {userId, simplexName, opens, code}` → `CRNameOrder` | `/_name order <userId> <name> <address\|nothing> <code>` |
| `APIRegisterNameWithCode {userId, nameOrderId, termsHash}` → `CRNameOrder` | `/_name register <userId> <nameOrderId> <termsHash>` |
| `APIGetNameOrders {userId}` → `CRNameOrders {nameOrders, wordsShown}` | `/_name orders <userId>` |

The CLI forms of the active profile: `/name code <code>`, `/name search <name>`, `/name register <name> <code> [nothing] [terms=<hash>]`, `/name orders`. Without `terms=`, `/name register` shows the draft with its terms and their hash.

- Event `CEvtNameOrderChanged {user, nameOrder}`; error `CENameOrderError {nameOrderError}`.
- The code is parsed and kept in its canonical form; a text that is not a name code is refused before any request.
- A hidden profile is refused at the order and at its registration, and a profile whose address has no short link with data; the app offers the code flow only to a profile that is not hidden, on this device.
- An unsent draft is reused only for the same name; a draft of another name is deleted, and the new one has a new account, as a register that failed after its signing read has named the account with its name to the service.
- The term end is written again with the signed duration when the order is sent.
- A tag or a state of the service that the core does not know is kept to 32 letters, digits and underscores, and reads as `unknown` when it filters to a known one.
- The core parses the code and returns its shown form with the check; the app sends the check once the text holds 23 letters or digits.
- A profile update writes the active user only when it is the profile updated, so that a claim in the background leaves another active profile as it is.
- A read of a placed order refused `bad_request` clears the clock offset and the order's request key.
- An order becomes sending only from a draft, in one write; a refusal is written only to the stage it answers.
- The wallet is not deleted while a sending or placed order holds its keys.
- A registration id from the service is 1 to 64 letters, digits, `_` and `-`.
- The CLI shows the draft's terms text, without control characters; the app shows the recovery words again only after the device's own check.
- The term ends `years` × 365 days after the later of the service's `termStart` and its time now; the order's duration runs to it.
- A new order without a wallet on the device creates the wallet; each order has its own account of it.
- From a paired device, every names command is refused.
- `APIExportWalletMnemonic` records `words_shown_at`; `WalletInfo` gains `wordsShown`.
- Signing, `Simplex.Chat.Names.Sign`: the account key from the wallet; the account's seed HMAC-SHA256 of the BIP-39 seed and `SimpleX names account <index>` (Q39 b); the commitment secret and `sealed` as the page derives them from a seed; the request key bound for 3600 s by the service's clock, held in memory per order.
- The worker, one per profile, started at chat start, by `APIGetNameOrders`, by an order sent and by the profile's activation, reads each order when it is due: a new order at once, a waiting one at `revealAfter`, one that changed after 10 s, and one unchanged after twice its last delay, at most 60 s. An order registered while its profile is inactive waits for the activation. The worker waits while the agent is suspended or offline, and schedules no read for a deleted profile.
- Chat stop cancels the workers and forgets the request keys.

Table `name_orders`:

```sql
CREATE TABLE name_orders (
  name_order_id INTEGER PRIMARY KEY AUTOINCREMENT,
  user_id INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  wallet_account_id INTEGER NOT NULL REFERENCES wallet_accounts(wallet_account_id) ON DELETE CASCADE,
  address BLOB NOT NULL,
  simplex_domain TEXT NOT NULL,
  opens TEXT NOT NULL,
  contact_link TEXT,
  code TEXT NOT NULL,
  years INTEGER NOT NULL,
  term_ends TEXT NOT NULL,
  terms TEXT NOT NULL,
  sent_order TEXT,
  stage TEXT NOT NULL,
  registration_id TEXT,
  refusal TEXT,
  last_view TEXT,
  shown INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;
CREATE UNIQUE INDEX idx_name_orders_wallet_account_id ON name_orders(wallet_account_id);
CREATE UNIQUE INDEX idx_name_orders_registration_id ON name_orders(registration_id);
CREATE INDEX idx_name_orders_user_id ON name_orders(user_id);
ALTER TABLE wallet_seeds ADD COLUMN words_shown_at TEXT;
```

## 6. Android and desktop

| Screen | View |
|---|---|
| 1·1 the address row: Get SimpleX name, or the name and its stage | `UserAddressView`, `NameOrderRow` |
| Welcome: I have a code, I already have a name (the screen that sets a name by hand) | `NamesWelcomeView` |
| 2·1 Enter your code | `NameCodeView` |
| 2·2 the search with the code | `NameSearchView` |
| 1·4, 1·4a the recovery key | `RecoveryKeyView` |
| 2·3 Check your order, 1·5a the conditions | `NameOrderView`, `NameConditionsView` |
| 1·7, 1·8, 2·4 | `NameRegistrationView` |

The views are in `views/names/NamesViews.kt`, the model in `model/Names.kt`.

## 7. Tests

| Test | Checks |
|---|---|
| store service and core over SMP, `GroupIntegrationTests.hs` | the code check, the draft with the terms and the address, a stale terms hash refused, the signed order placed holding the code, the worker's read over SMP of the order taken and its event; the recordings `tests/fixtures/api/names/code-prepaid.json`, `order-draft.json`, `order-ordering.json` and `order-taken-code.json`, as part 3, 7.3 of the names-in-app plan names them |
| the same, with a names resolver behind the SMP server (SQLite) | the search; the order waiting, registering once the wait ends, and registered once the lookup names the order's account and the pinned resolver, with the name set on the address; the recordings `search-available.json`, `order-waiting.json`, `order-registering.json` and `order-registered.json` |
| store service, `NamesOrdersTests.hs` | the webapp wallet's account 0 derived; the app's signed code order and request key binding accepted by the service's own checks; the terms text checked against the link and its hash; the stage of each phase; the unknown alternatives |
| Kotlin, `NamesTest.kt` | the code check, the search, the draft and the placed order on the recordings, the order and registration views, waiting shown as registering once the wait ends, the registered order, the recorded taken event with the current and ended order, an unknown code state |
| desktop snapshots | each view's previews; `nameOrderScenes`: each screen of the flow drawn from the recordings, in the light and dark themes |
| local run | anvil with the names contracts, simplexmq's resolver behind an SMP server, the store service with issued codes (#8249's `names-chain`), the CLI and the Android app in an emulator: a name registered with a code, a screenshot of each screen |
