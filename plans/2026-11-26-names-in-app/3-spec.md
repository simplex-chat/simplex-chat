# SimpleX names in the apps: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Request signing, which this work follows: [../2026-11-29-names-request-signing/](../2026-11-29-names-request-signing/) (RS below; RS D10: "This work comes before names in the apps"; RS D18: "the app follows").

Draft for the owner's review. Written against `app-names` at a593a5c8a: master with request signing merged (#8379, ffbb3fa66; #8376, fa1ddc0e0) and the wallet of #7684 restored (2c48cea2f, f3c2b06ce, migration `20261207_wallet_seeds`). Open matters are in [the questions](questions.md), Q33 onward; the work below follows each recommendation until it is answered, and nothing that depends on an open principle (Q47, Q35, Q33, Q34, Q36, Q55, Q48, Q49) is merged before its answer. Recovery from the 24 words (D71, Q31) is a later release and is specified only as a marked step.

Every item names its precedent. A citation is a file and line of `app-names` unless another repository is named. The names page is cited at simplex.domains 6524c1a7, the head of its branch `names` and the commit `apps/simplex-domains` pins.

## 1. Types

### 1.1 Types moved into the chat library (PR1)

The core encodes what the store service decodes, and decodes what it answers, so each type is defined once, in the library, as the badge RPC types are (`Simplex.Chat.StoreService`, imported by the service at Service.hs:98 and by the core at Commands.hs:67). The test suite compiles the service sources (simplex-chat.cabal:911-916). Whether each service module re-exports what moved out of it, or the service and its tests import the library modules, is Q50; this part follows its recommendation, re-exports.

| Type | From | To | JSON today | Added |
|---|---|---|---|---|
| `Hex32`, `TxHash`, with their database instances | Names/Chain.hs:114-134 | `Simplex.Chat.Names.Abi`, beside `lowerHexP` and `abiWordSize`, which the `Hex32` parser uses (Chain.hs:76, 121) | both: `StrJSON` (:117); `TxHash` by newtype deriving (:134) | nothing |
| `AbiValue` and the ABI encoder | `StoreService.Names.Abi` | `Simplex.Chat.Names.Abi`, as #8222 moves it (commit ab226a0e4) | | |
| `Registration`, `RegisterIntent`, `DisputeDays`, `TermsAcceptance`, `LinkKind`, `TermsKind`, `Node`, `makeCommitment`, `registerIntentDigest`, `acceptanceDigest`, `sponsorDomain`, `policyDomain`, `termsKind`, `namehash`, `methodDisputeDays`, `codeDisputeDays` | `StoreService.Names.Registration` (Registration.hs:83-350) | `Simplex.Chat.Names.Registration`, as #8222 moves it | `TermsAcceptance` FromJSON (:350); `DisputeDays` ToJSON (:144); `LinkKind` both (:348) | `TermsAcceptance` ToJSON; `DisputeDays` FromJSON through `mkDisputeDays` (:146-151) |
| `RegistrationId` | Names/Phases.hs:17-19 | `Simplex.Chat.Names.Service` | both, by newtype deriving (:19) | nothing |
| `AgreedTerms`, `NameCommandTag`, `RequestKeyBinding`, `personalDigest`, `requestMessage` | Names/Signatures.hs:76, 96-97, 130-205 | `Simplex.Chat.Names.Service` | `AgreedTerms` both (:207); `RequestKeyBinding` FromJSON through `StrJSON` (:177) | `RequestKeyBinding` ToJSON through `StrJSON`; `bindingMessage`, the bytes of RS D37 that `checkBinding` builds inline (:198) |
| `SentFields` | Names/Orders.hs:163-170 | `Simplex.Chat.Names.Service` | FromJSON (:180) | ToJSON |
| `RevealRequest`, `RevealLinks` | Names/Reveal.hs:46-60 | `Simplex.Chat.Names.Service` | FromJSON (:58, :60) | ToJSON |
| `NameRequest`, `NameCommand` | Web/Names.hs:79-98 | `Simplex.Chat.Names.Service` | FromJSON | ToJSON |
| `RegistrationView`, `PhaseView`, `Signing`, `ToSign`, `PaidWith`, `BalanceView`, `NameRefusal` | Names/View.hs:56-148 | `Simplex.Chat.Names.Service` | ToJSON | FromJSON; `PhaseView`, `PaidWith`, `Signing`, `ToSign` and `NameRefusal` with an unknown alternative (the rule below) |
| `NamePhase`, `FailReason`, `InvoiceClose`, with their `TextEncoding` and database instances | Names/Store.hs:204-244, 256-272, 312-330 | `Simplex.Chat.Names.Service` | ToJSON derived with `enumJSON` (Names/Store.hs:1973-1977): `registryRefused`, not the `TextEncoding` `registry_refused` (tests/fixtures/store-service/rest-api/registration-failed.json:19) | FromJSON derived with the same `enumJSON` options |
| `LateWait` | Names/Store.hs:514-528 | `Simplex.Chat.Names.Service` | ToJSON through `TextEncoding` (`textToJSON`, :528) | FromJSON through `TextEncoding`, with an unknown alternative |
| `Community`, `TermsLink`, `AcceptanceAsked`, `communityYears` | Names/Community.hs:36-44, 59-60, 80-91 | `Simplex.Chat.Names.Service` | ToJSON | FromJSON |
| `FoundOrder` | Web/Names/Owner.hs:55-63 | `Simplex.Chat.Names.Service` | ToJSON | FromJSON |
| `CodeState` | Names/Codes.hs:44-74 | `Simplex.Chat.Names.Service` | its `TextEncoding`, in the code check's answer (Web/Names/Codes.hs:46) | FromJSON through `TextEncoding`, with an unknown alternative |

The service is deployed ahead of app releases (StoreService.hs:67), so a value this version does not know reads as an unknown alternative, made only by the core's FromJSON; the service makes none, and its database instances read known values only:
- a sum of objects (`PhaseView`, `PaidWith`, `Signing`, `ToSign`, `NameRefusal`) falls back to an alternative that keeps the object, as `StatementCreditType` falls back to `SCUnknown` (StoreService.hs:214-219);
- an enumeration in a field of a record (`LateWait` in `RegistrationView`, `CodeState` in `STPNameCode`) falls back to an alternative that keeps the text, as `StoreServiceErrorCode` decodes `STEUnknown` (Badges/Types.hs:255, 406), stored and shown bounded by `boundedServiceText` (Commands.hs:5803-5807);
- an enumeration inside a phase (`FailReason` in `PVFailed`, `InvoiceClose` in `PVClosed`) is read through the phase's fallback: a new value reads as an unknown phase.

`NamePhase`, in `FoundOrder`, stays closed: the service's metrics and tests list each of its values (`[minBound .. maxBound]`, Metrics.hs:180; NamesStoreTests.hs:269), which an alternative with a field does not allow, and a new phase is a new state of the order machine of names.md section 4, answered only within the client's version (StoreService.hs:67-69).

The module name: `Simplex.Chat.Names.Service` holds the names part of the store service's API, as `Simplex.Chat.StoreService` holds the badge part. In `Simplex.Chat.StoreService` itself, the badge module would gain chain types; as `Simplex.Chat.Names.Orders`, it would share its last part with `StoreService.Names.Orders`, which re-exports it. `Hex32` and `TxHash` go to `Simplex.Chat.Names.Abi`, so that `Simplex.Chat.Names.Registration` imports neither `Simplex.Chat.Names.Service` nor a module that imports it: `Registration` contains a `Hex32` (Registration.hs:81, 88), and `RegistrationView`, `AgreedTerms` and `RevealRequest` contain `Registration`'s types (View.hs:52; Signatures.hs:57; Reveal.hs:42).

### 1.2 The store service RPC for names (PR5, PR20, PR25)

In `Simplex.Chat.StoreService`, beside the badge commands (StoreService.hs:77-135). The envelope `StoreServiceRequest` is unchanged (RS D14). A signed names command sets `purchaseKey` to the request key, which the service compares with the key the agent verified (Service.hs:660), as a badge request sets it to its purchase key (Commands.hs:5769). A read that names no order is sent unsigned, with no `purchaseKey`: a service request may have no signature (simplexmq da990822, Agent.hs: `sendServiceRequest'` takes `Maybe` a key; `verifyServiceReq _ _ Nothing = Right Nothing`), and the same reads are unsigned over HTTP (Web/Names.hs:55-60; Web/Names/Codes.hs:27, "It names no registration"). Whether these reads may go unsigned over SMP is Q55.

```haskell
data StoreServiceCommand
  = ...
  | STCNameRequest {nameRequest :: NameRequest} -- RS D14, D32: the page's body is the same NameRequest
  | STCCheckNameCode {code :: Text} -- unsigned, as POST /api/code/check (Web/Names.hs:55)
  | STCGetNamesConfig -- unsigned
  | STCGetNameToSign {labelHash :: Hex32, owner :: Address} -- unsigned, as GET /api/name/:hash/sign (Web/Names.hs:60)
  | STCGetNameTerms {labelHash :: Hex32} -- unsigned; Q30's default, when the lookup's answer has no terms
  | STCGetNameMove {labelHash :: Hex32, from :: Address, to :: Address} -- PR20, unsigned: what the move's signatures sign (Q52)
  | STCMoveName {move :: NameMove} -- PR20: the move's chain intents, relayed as POST /api/name/records relays edits (Web/Names/Records.hs; Q52)

data StoreServiceResponse
  = ...
  | STPNameOrdered {registrationId :: RegistrationId} -- codeOrder, storeOrder: the HTTP answer {"registrationId"} (Web/Names/Orders.hs:236-237)
  | STPNameRegistration {registration :: RegistrationView} -- readRegistration, selectName, retry
  | STPNameOrders {orders :: [FoundOrder]} -- find
  | STPNameRevealed -- reveal: the HTTP answer {} (Web/Names/Registration.hs:105)
  | STPNameRefused {refusal :: NameRefusal} -- Q54
  | STPNameCode {minLength :: Int, years :: Int, state :: CodeState} -- the HTTP answer of the code check (Web/Names/Codes.hs:44-46)
  | STPNamesConfig
      { now :: UTCTime, -- the service's clock (Q51)
        deployment :: NamesDeployment, -- the values the service uses; the core signs only for a deployment its build pins (Q47)
        termStart :: UTCTime,
        years :: Int,
        communityYears :: Int,
        disputeDays :: NameDisputeDays,
        codesOnly :: Bool -- what the screens show while it is on: Q49
      }
  | STPNameToSign {toSign :: ToSign}
  | STPNameTerms {community :: Bool, terms :: TermsLink, text :: Text}
  | STPNameMoveToSign {moveToSign :: MoveToSign} -- PR20; its own field name, as STPNameToSign's toSign is a ToSign
  | STPNameMoved {move :: NameMoveView} -- PR20

data NameDisputeDays = NameDisputeDays {card :: DisputeDays, crypto :: DisputeDays, code :: DisputeDays, store :: Maybe DisputeDays} -- store from PR25 (Q44)
```

The sources of each answer, all in the service today:

| Answer | Field | Source |
|---|---|---|
| `STPNamesConfig` | `now` | `currentSecond` (Store/Invoices.hs:184) |
| | `deployment` | `cChainId`, `cSponsor`, `cResolver` of `[chain]` (Names/Chain.hs:80-92); `nTLD` (Config.hs:649); the name policy as `currentAcceptance` reads it (`namePolicy`, Community.hs:87) |
| | `termStart`, `years`, `codesOnly` | `nTermStart`, `nYears`, `nCodesOnly` (Config.hs:650-658); `GET /api/config` answers `codesOnly`, `chainId`, `resolver`, `sponsor`, `tld` and `termStart` only (`siteConfig`, Web/Server.hs:177-185) |
| | `communityYears` | `communityYears` (Community.hs:59-60) |
| | `disputeDays` | `methodDisputeDays`, `codeDisputeDays` (Registration.hs:163-171) |
| `STPNameTerms` | `community`, `terms`, `text` | `nameTerms` and `readableTerms` (Community.hs:71-75), as the search answers the terms of a label hash (`NFAvailable`, Web/Names/Search.hs:55) and `termsHandler` answers the text of a terms hash (:159-170) |
| `STPNameToSign` | `toSign` | `readToSign` (View.hs:179-187), as `signHandler` answers it |
| `STPNameCode` | all | `codeAnswer` (Web/Names/Codes.hs:44-46) |

PR2 makes each of these a value the HTTP route and the SMP command share (section 6).

`NameCommand` gains one constructor and one tag in phase 3 (PR25), in the one command type of both APIs (RS D32):

```haskell
data NameCommand
  = ... -- NCOrder, NCCodeOrder, NCFind, NCReadRegistration, NCReadInvoice, NCSelectName, NCReveal, NCRetry, NCCancel (Web/Names.hs:84-93)
  | NCStoreOrder {order :: SentFields, payment :: ServicePayment, reveal :: RevealRequest} -- STCPurchaseBadge's payment (StoreService.hs:90-94)

data NameCommandTag = ... | NCTStoreOrder -- "storeOrder"; a service without it keeps it as NCTUnknown, which allows nothing (RS R8)
```

The move (PR20), with the functions of the contracts at simplex-network/ens-contracts ebf7698, branch `simplex`: `approveWithSig` (BaseRegistrarImplementation.sol:430), `claimWithSig` (:525), `acceptGeneralTermsForClaimWithSig` and `acceptCommunityTermsForClaimWithSig` (SimplexNamePolicy.sol:322, 361). The approval increments `offers[tokenId]` (`_approve`, BaseRegistrarImplementation.sol:341-346), and the claim and its acceptance name that offer and the nonces of `to`; the app reads them first, as the page reads an order's nonces from `GET /api/name/:hash/sign`. The release is sent with an empty `ephemeralPubKey`, which the contract reads as no announcement (:422-423, :466-467). Whether these requests take RS D14's `NameRequest` is Q52; until its answer, they take the form of the record edits.

```haskell
data MoveToSign = MoveToSign
  { fromNonce :: Word64, -- nonces(from), for approveWithSig
    toNonce :: Word64, -- nonces(to), for claimWithSig
    offer :: Word64, -- offers(tokenId) + 1: the offer approveWithSig makes
    acceptance :: AcceptanceAsked -- the terms of the name's kind, the policy and to's policy nonce (Community.hs:80)
  }

data NameMove = NameMove
  { labelHash :: Hex32,
    from :: Address, -- the name code's address, the name's owner
    to :: Address, -- the new account's address
    offer :: Word64,
    deadline :: SystemSeconds, -- of all three signatures
    release :: ChainIntent, -- approveWithSig, by from's key
    acceptance :: TermsAcceptance, -- accept…TermsForClaimWithSig, by to's key (Registration.hs:187-192)
    claim :: ChainIntent -- claimWithSig, by to's key
  }

data ChainIntent = ChainIntent {nonce :: Word64, signature :: RecoverableSignature} -- the shape of a record edit's nonce and signature (SentEdit, Web/Names/Records.hs:37)

data NameMoveView = NameMoveView {stage :: NameMoveStage, tx :: Maybe TxHash}

data NameMoveStage = NMSReleased | NMSMoving | NMSMoved | NMSRefused {reason :: Text} -- 3·2's stages (images/1-05-flow-site.png)
```

The deployed contracts have these functions: on 2026-12-02, the implementations behind the mainnet registrar and name policy of the hardening plan (plan 2026-11-25-names-hardening on `names-2`, 3.2: `0x4c0589dbC22862Babb25EB72D11bBA49d84AAbE8`, `0x5147b65F547b766DBaf520127e8f59834475021E`), read at their EIP-1967 implementation slots through a public RPC (`0xcebb4e0d289462e848cfef6233e3233b252f66e2`, `0xf0f7f7769ea2bb6b7d41af8c7a2424f45eb87b50`), contain in their dispatch the selectors of `approveWithSig`, `claimWithSig`, `offers`, `nonces`, `acceptGeneralTermsForClaimWithSig` and `acceptCommunityTermsForClaimWithSig`.

### 1.3 Core types of the app's orders (PR3, PR4, PR6, PR8, PR15, PR26)

New module `Simplex.Chat.Names.Types`, as `Simplex.Chat.Badges.Types` holds the badges' app types; `Simplex.Chat.Names` (61 lines, domain claims) is imported by `Simplex.Chat.Store.Shared` (:38), so order types there would import the wallet and the store into it. Chat API types use `sumTypeJSON`, as `NameWarning` (Controller.hs:1924): the iOS replay converts every object with `type` and needs another rule for `taggedObjectJSON` types (docs/contributing/TESTS.md:193-194), so no service object type reaches the apps; the core converts the service's view, as `nameRecordOrWarning` converts the lookup's answer (Commands.hs:5390-5403). Each new name is unique in the core and in simplexmq da990822: simplexmq's `NameRegistration` with `NRRegistered`, `NRAvailable` and `NRReserved` is imported unqualified by Commands.hs:132.

```haskell
data NameOrder = NameOrder
  { nameOrderId :: Int64,
    simplexDomain :: StrJSON "SimplexDomain" SimplexDomain,
    opens :: NameOpens,
    account :: WalletAddress, -- Wallet.hs:27-31: one account, one order (R1, D9)
    kind :: NameOrderKind,
    stage :: NameOrderStage,
    termEnds :: UTCTime, -- the term's end, from the signed duration; the chain's expiry is in RGRegistered
    terms :: NameTermsText, -- the terms 2·3 shows, which the account signs (P4)
    createdAt :: UTCTime
  }

data NameOpens
  = NOAddress
  | NOChannel {groupId :: GroupId}
  | NONothing -- D48: 1·5's ✕
  | NOChannelDeleted -- the channel deleted after the order was made (Q57)

-- a code is no payment (D7, P3): an order is registered with a code, or paid
data NameOrderKind
  = NOKCode {codeShown :: Text, minLength :: Int, years :: Int} -- R2: no price; the code as 2·3 and 2·4 show it, its middle replaced by "…"; the code itself stays in the core; minLength for 2·2 after a take
  | NOKPaid {price :: USDCents, years :: Int} -- the search's price for the term's years
  | NOKMoved {codeShown :: Text} -- PR21: a name bought on simplex.domains and moved in with its name code; nothing paid or ordered here

data NameOrderStage
  = NOSDraft -- the account made at Register (images/3-03, D16); nothing sent
  | NOSSending -- signed and sent, not answered yet: the worker sends the same SentFields again until answered (R6)
  | NOSBrowser {linkExpiresAt :: UTCTime} -- 4·2 waiting: the link is with the page
  | NOSStorePurchase {invoiceId :: Text} -- phase 3: recorded before the store's sheet, as APICreateBadgeInvoice (Commands.hs:3723-3731)
  | NOSReceiptHeld {invoiceId :: Text} -- phase 3: held until answered (R4)
  | NOSMoving {progress :: NameMoveProgress} -- PR21: the move relayed by the service (section 2.4); the worker sends the same NameMove again, which the service answers from its row; NameMoveProgress = NMPReleased | NMPMoving | NMPMoved, as the core converts the service's NameMoveStage
  | NOSPlaced {registrationId :: RegistrationId, registration :: RegistrationStage} -- a moved name: the site order's registration ID, RGRegistered once the lookup names the account
  | NOSRefused {reference :: Maybe RegistrationId, refusal :: Text} -- a refusal that ends the order: a receipt refused (phase 3), a code refused, a refusal a resend can't change; the reference for support when the service named one (R19)

-- D59's stages, derived in the core from the service's PhaseView (section 2)
data RegistrationStage
  = RGOrdering -- unpaid, queued, committing
  | RGWaiting {registerAfter :: UTCTime} -- committed, signed, before revealAfter
  | RGRegistering -- committed after revealAfter, registering, or registered before the two-way check (R13)
  | RGRegistered {expiresAt :: UTCTime, shownOn :: NameShownOn} -- the two-way check passed once (D60)
  | RGSignAgain {terms :: NameTermsText} -- committed and awaiting, or failed unread, under terms other than those signed: the order waits for the person to accept the asked terms (T12, T21, T22; Q40 a)
  | RGTaken -- the payment or code is kept (R7)
  | RGNotRegistered {reason :: NotRegisteredReason} -- failed for another reason: RNFailed {failReason :: FailReason}, or RNClosed {closedBy :: InvoiceClose} for an order with a code
  | RGCancelled -- ended, or closed reversed (R18)

-- what the address or channel names now, read from the profile's claim (5·2, 1·11; Q48)
data NameShownOn
  = NSOThis
  | NSOAnother {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain} -- 5·2 "Replaced by"
  | NSONone -- after Remove name

data NameSearch = NameSearch {simplexDomain :: StrJSON "SimplexDomain" SimplexDomain, availability :: NameAvailability}

data NameAvailability
  = NAAvailable {price :: USDCents, years :: Int, terms :: Maybe NameTermsText} -- the lookup's NRAvailable (simplexmq Names/Record.hs:96-101, NamePricing, NameTerms)
  | NARegistered {expiresAt :: Maybe UTCTime}
  | NAReserved
  | NATooShort {minLength :: Int}

data NameTermsText = NameTermsText {community :: Bool, link :: Text, termsHash :: Hex32, text :: Text} -- the file from termsZstd; termsHash is keccak256 of the link, whose #sha256= is the file's digest (Contracts.hs:299-302)

data NameCodeCheck = NameCodeCheck {codeShown :: Text, minLength :: Int, years :: Int, state :: CodeState} -- STPNameCode; the code as 2·2 shows it, its middle replaced by "…": the core parses codes, and the code itself is not echoed

-- PR21: the answer of APICheckNameCode for a name code from simplex.domains (D25, 3·1), as CRNameMoveCheck: its order found under the code's key (NCFind) and unsealed, the name's owner and records read from the lookup;
-- a response of its own, so a prepaid code's answer and its recordings stay as they are
data NameMoveCheck = NameMoveCheck {codeShown :: Text, simplexDomain :: StrJSON "SimplexDomain" SimplexDomain, termEnds :: UTCTime, opens :: NameCodeOpens, registrationId :: RegistrationId, terms :: NameTermsText}

data NameCodeOpens = NCOAddress | NCOChannel {groupId :: Int64} | NCOAnotherAddress | NCOAnotherChannel | NCONothing -- 3·1's Opens: a contact link of the record as the profile's address, its first channel link as a channel the user owns (Bring in A: the move sets the name there), or another chat or no link (Q63 a, Bring in B: Move into this app off, Edit links opens https://simplex.domains/#/edit/<registrationId>)

-- APICreateNameOrder {userId, simplexName, opens, nameCode :: Maybe Text}: the fields the order is drafted from; a channel's group ID comes with NOChannel (PR11)

data NameOrderError -- as BadgeRedeemError (Controller.hs:1549-1559)
  = NOEServiceNotConfigured
  | NOEHiddenProfile -- D67
  | NOENoShortLink -- the address or channel has no short link with data, which APISetUserDomain requires (Commands.hs:1683-1689)
  | NOENameNotOrderable -- a subdomain, or a TLD other than the deployment's
  | NOEInvalidCode
  | NOECodeNotUsable {state :: CodeState} -- the code check answered a state other than unused
  | NOECodeNotCovering {minLength :: Int} -- the name is shorter than the code allows
  | NOEOrderNotDraft -- the order was sent already
  | NOEOrderNotTaken -- another name selected for an order whose name was not taken
  | NOENameNotShown -- Remove name on a name the address does not show
  | NOEOrderNotPaidInBrowser -- Pay in browser on an order with a code
  | NOEOrderPaid -- Remove order on an order the page paid (Q43 a)
  | NOESignatureNotAsked -- APISignNameOrder on an order that waits for no signature, or under other asked terms
  | NOENameCodeHoldsNoName -- PR21: the name code finds no registered order whose name the lookup gives the code's address
  | NOENameOpensNoOwnChat -- PR21: Move into this app for a name whose record opens neither the address nor a channel of the user (Q63 a, Bring in B)
  | NOENotPublicChannel -- NOChannel for a group that is not a public channel the user owns, or NOChannelDeleted
  | NOETermsNotCurrent -- the accepted terms are not the ones the service reads now (P4)
  | NOEDeploymentNotPinned -- the service's deployment is not one this build pins: the app shows an update request (Q47)
  | NOEServiceRefused {refusal :: Text, retryAfter :: Maybe Int} -- NameRefusal's tag, bounded as boundedServiceText bounds an unknown code (Commands.hs:5803-5807)
  | NOEInvalidResponse {message :: String}
```

`WalletInfo` (Wallet.hs:34-38) gains `wordsShown :: Bool`, set by `APIExportWalletMnemonic`, so the reminder of D66 lasts until Copy or Show; badge alerts are acknowledged in the core the same way (`setBadgeAlertAcked`, Store/Badges.hs:731).

The client's signatures (PR4), new module `Simplex.Chat.Names.Sign`: the page's flow in Haskell (`orderRequest`, `signedReveal`, `signerOf`, webapp/src/flow.ts:34-46, 84-112; `commitmentSecret`, webapp/src/crypto/registration.ts:30-32; `seal`, `unseal`, webapp/src/crypto/seal.ts):

```haskell
-- in Simplex.Chat.Names.Service (PR1), as STPNamesConfig answers it and Names.Sign signs for it
data NamesDeployment = NamesDeployment {chainId :: Word64, tld :: SimplexTLD, sponsor :: Address, resolver :: Address, namePolicy :: Address, registrar :: Address} -- D62; the page holds the first five (hardening plan 3.1); registrar (PR20): the domain of the move's release and claim, baseRegistrar of the hardening plan's 3.2, 0x4c0589dbC22862Babb25EB72D11bBA49d84AAbE8 on mainnet

data SealedOrder = SealedOrder {label :: Text, contact :: Text, channel :: Text} -- the page's SealedOrder (crypto/seal.ts); simplex.domains#33 adds the method (hardening plan 5.2): Q35

deriveAccountKey :: TVar ChaChaDRG -> WalletEntropy -> AccountIndex -> IO (Either String (Secp256k1PrivateKey, Address)) -- Wallet.hs:46-52 without discarding the key

data NameAccount = NameAccount {accountKey :: Secp256k1PrivateKey, account :: WalletAddress, accountSeed :: ScrubbedBytes}

data NameRequestKey = NameRequestKey {privateKey :: C.PrivateKeyEd25519, binding :: RequestKeyBinding}

nameAccount :: TVar ChaChaDRG -> WalletEntropy -> AccountIndex -> IO (Either String NameAccount) -- the key of deriveAccountKey; the seed of Q39's recommendation b: HMAC-SHA256 (the BIP-39 seed, "SimpleX names account " <> the index)
bindRequestKey :: TVar ChaChaDRG -> NameAccount -> SystemSeconds -> IO (Either String NameRequestKey) -- RS D13, D37; scope [], the time the service's (Q51)
nameRegistration :: NamesDeployment -> NameAccount -> Text -> RevealLinks -> Word64 -> Registration -- the commitment secret: HMAC-SHA256 (the account seed, "simplex.domains commitment " <> label), crypto/registration.ts:30-32
orderFields :: TVar ChaChaDRG -> NameAccount -> Registration -> AgreedTerms -> IO (Either String SentFields) -- sealed with sealOrder under the account seed
signReveal :: TVar ChaChaDRG -> NamesDeployment -> NameAccount -> Registration -> DisputeDays -> Word64 -> AcceptanceAsked -> SystemSeconds -> IO (Either String RevealRequest) -- flow.ts:100-112: the intent and the terms acceptance
sealOrder :: TVar ChaChaDRG -> ScrubbedBytes -> SealedOrder -> IO (Either String Text) -- crypto/seal.ts: AES-GCM, key HMAC-SHA256 (seed, "simplex.domains sealed"), 12-byte IV
unsealOrder :: ByteString -> Text -> Maybe SealedOrder -- for a name code's order (PR21)
codeAccount :: NameCodeWallet -> NameAccount -- the name code's key, address and seed (Simplex.Chat.Names.Code), for its binding and its release (PR21)
signMove :: TVar ChaChaDRG -> NamesDeployment -> NameAccount -> NameAccount -> LabelHash -> MoveToSign -> SystemSeconds -> IO (Either String NameMove) -- PR21: the release by the code's key (ApproveName, the registrar's "SimplexNames" 1 domain, no announcement), the acceptance (Accept…TermsForClaim, the policy's domain) and the claim (ClaimName) by the new account's key
```

The seed of the commitment secret and of `sealOrder` follows Q39's recommendation b.

`signReveal` signs for a `NamesDeployment` that equals the service's `STPNamesConfig.deployment` and is one of `ChatConfig`'s `namesDeployments :: [NamesDeployment]` (PR6), pinned in the build as `badgePublicKeys` pins the badge keys the service may switch between (Chat.hs:73; PRIVACY.md:154); otherwise nothing is signed, and the command is refused with `NOEDeploymentNotPinned` (Q47). The acceptance is signed only when `AcceptanceAsked.policy` (Community.hs:80) equals the deployment's `namePolicy`, as the hardened page compares it with `SITE.namePolicy` (hardening plan 4.1).

The link of Pay in browser (PR15), JSON, then base64url as `StrEncoding` encodes bytes (RS D26), in the fragment of the page's URL, which the app builds as `badgePageUrl` (BadgeStore.kt:52-57):

```haskell
data BrowserOrder = BrowserOrder
  { order :: SentFields,
    price :: Word32, -- NCOrder's price (Web/Names.hs:85)
    card :: RevealRequest, -- dispute days of a card
    crypto :: RevealRequest, -- dispute days of Bitcoin and Monero (D63)
    requestKey :: C.PrivateKeyEd25519,
    binding :: RequestKeyBinding -- scope and lifetime: Q38
  }
```

The request keys of the app's own requests are held in memory per order (RS R3), as the page holds them per name code (flow.ts:27-46): `nameRequestKeys :: TMap Int64 NameRequestKey` in `ChatController`, as `badgeWorkers` is held there (Controller.hs:341). Scope `[]` (RS D15, item 18354); bound for 3600 s and bound again with 300 s left, the page's values (flow.ts:27-29; RS D19), by the service's clock (section 2.3).

### 1.4 What request signing changes in part 1's types

| Part 1 (1-people.md:147-200) | Part 3 | Source |
|---|---|---|
| `SentOrder` (owner, timestamp, signature) | `SentFields` in a `NameCommand`; the owner is the binding's | RS D32; Web/Names.hs:84-93 |
| `NameOrderRequest {order, reveal}` | `SentFields` stored, reveals signed when sent | RS D14 |
| `OrderStage` | `NameOrderStage` and `RegistrationStage` | section 2 |
| `BrowserOrder {cardSignature, cryptoSignature}` | `BrowserOrder` with two reveals and a bound request key | RS R7, D11, D16 |
| `STCPurchaseName` | `NCStoreOrder` in `STCNameRequest` | RS D32 |
| `STCOrderNameWithCode` | `NCCodeOrder` | Web/Names.hs:86 |
| `STCCheckNameCode` | unchanged, unsigned (Q55) | Web/Names.hs:55 |
| `STCGetNameOrder {registrationId, signed}` | `NCReadRegistration`, answered at once | section 4.2 |
| `STCSelectName {registrationId, fields, reveal}` | `NCSelectName` | Web/Names.hs:90 |
| `STCFindNameOrders {owner, signed}` | `NCFind` | Web/Names.hs:87 |
| `STCMoveName {release, acceptance, claim}` | `STCGetNameMove`, then `STCMoveName` with three chain intents (Q52) | section 1.2 |
| `STPNameOrder`, `STPNameOrders`, `STPNameCode` | `STPNameOrdered`, `STPNameRegistration`, `STPNameOrders`, `STPNameCode`, `STPNameRefused` | section 1.2 |
| `APIRestoreWallet`, `APIFindWalletNames` | recovery release (D71, Q31) | |

## 2. State machines

### 2.1 The app's order and the service's order, together (D15)

```mermaid
flowchart LR
  subgraph App["Core: name_orders row"]
    D["draft: account made, code or price"]
    B["browser: link with the page"]
    SP["store_purchase: invoice id"]
    RH["receipt_held"]
    P["placed: registration id, last view"]
    RF["refused"]
  end
  subgraph Svc["Store service: name_registrations phase (names.md section 4)"]
    U["unpaid"]
    Q["queued / committing"]
    C["committed: signed / awaiting / lapsed"]
    R["registering"]
    G["registered"]
    T["taken"]
    F["failed"]
    E["ended / closed"]
  end
  D -- "Register with your code: NCCodeOrder" --> Q
  D -- "Pay in browser" --> B
  B -. "the page: NCOrder" .-> U
  B -- "NCFind lists the order" --> P
  D -- "Pay: invoice id" --> SP
  SP -- "receipt" --> RH
  RH -- "NCStoreOrder" --> Q
  RH -- "receipt refused" --> RF
  D -- "code refused" --> RF
  P -- "registered; the lookup names another owner, with its expiry (Q61 a)" --> RF
  U -- "paid (T3)" --> Q
  Q --> C
  C --> R
  R --> G
  C -- "T18" --> T
  R -- "T18" --> T
  U -- "paid while held (T4)" --> T
  C -- "T19, T20, T21" --> F
  C --> E
  T -- "NCSelectName (T24)" --> Q
  C -- "awaiting: NCReveal (T12)" --> C
  F -- "unread: NCReveal (T22)" --> Q
  P -. "NCReadRegistration" .-> Svc
```

States on one side only: draft, browser, store_purchase and receipt_held are the app's; committing, the commitment window, a commitment sent again and the registrar's transactions are the service's, shown as Ordering, Waiting or Registering. The service's transitions T1 to T30 are those of apps/simplex-store-service/docs/names.md, section 4 (:767-797). The page hardening adds one (hardening plan 9.6; #8344's `intentRefused`): a stored intent refused under the service's current configuration clears the reveal, and the order waits, committed, for a new signature (Q40).

### 2.2 The app's order, from its row

The stage is read from the row's last values: `stage`, `last_view` (the service's `RegistrationView` last read) and `shown`, and, for a shown name, the profile's claim. A row whose `stage` is `placed` is read as:

| `last_view.phase` | Condition | `RegistrationStage` | 1·7 |
|---|---|---|---|
| unpaid, queued, committing | | `RGOrdering` | 1 Ordering |
| committed | signed, now < revealAfter | `RGWaiting {registerAfter = revealAfter}` | 2 Waiting, the countdown |
| committed | signed, now ≥ revealAfter | `RGRegistering` | 3 Registering |
| committed | awaiting, the asked terms and policy those the account signed | `RGRegistering`, the worker signs the reveal again and sends `NCReveal` (T12; Q40 a) | 3 Registering |
| committed | awaiting, the asked terms changed | `RGSignAgain {terms}`: the worker reads the asked terms by the lookup or the service, checks them against the asked hash and stores them in `asked_terms`; `APISignNameOrder` makes them the order's terms and sends the reveal (Q40 a) | 1·5a again |
| committed | awaiting, the asked name policy not the pinned deployment's | `RGRegistering`; read again (Q47) | 3 Registering |
| committed | lapsed | `RGRegistering`, the worker sends `NCRetry` (T13) | 3 Registering |
| registering | | `RGRegistering` | 3 Registering |
| registered | `shown = 0`: the lookup names no record, another owner with another expiry, or a resolver no pinned deployment has | `RGRegistering` | 3 Registering |
| registered | `shown = 1` | `RGRegistered {expiresAt, shownOn}`, `shownOn` from the profile's claim of the address, or the channel's (Q48) | Registered, 1·8; 5·2 "Replaced by" for `NSOAnother` |
| taken | | `RGTaken` | Taken, 1·7 Taken or 2·4 |
| failed | reason unread (T21) | as committed and awaiting: `NCReveal` queues it again (T22; the `OFailed _ FRUnread` arm of `revealHandler`, Web/Names/Registration.hs:92) | as committed and awaiting |
| failed | another reason | `RGNotRegistered` | contact support with the reference (R19) |
| ended; closed reversed | | `RGCancelled` | Cancelled (images/3-03) |
| closed expired, closed cancelled | the order was paid in the browser | `stage` set to `browser`; the next link has new `SentFields` (flow.ts:80-82, `draftAgain`) | 4·2 waiting |
| an unknown phase | | the stage last read stays; the worker reads again | |

The order's transitions, with the actor of each:

| State | Event | Actor | Next | Precedent |
|---|---|---|---|---|
| none | Register on 1·2 (paid: `NOKPaid`, the search's price) or on 2·2 (`NOKCode`, the code checked again) | person | draft, with a new account (`createAccount`, Store/Wallets.hs:77-88); on the device's first Register, after 1·4 Create a new key (`APICreateWallet`) | images/3-03; D16; D51; D68 |
| draft | Register on the same name | person | draft, the same account | |
| draft | Register on another name | person | a new draft with a new account; the earlier draft deleted, as its signing read may have named its account with its label to the service (R1) | |
| draft | Register with your code (2·3) | person | sending, from the signature; placed after `STPNameOrdered`; refused after a refusal that a resend can't change, keeping the registration id as the reference | `redeemBadgeCode` (Commands.hs:5535-5563) |
| sending | due | worker | the same `SentFields` sent again; refused `bad_request` with a duration other than the current one, signed and sent again with the current one; rate limits, unavailable reads, an expired session or nonce, internal errors and refusals the core does not know leave it sending (R6) | |
| draft | Pay in browser | person | browser, `SentFields` stored | D63 |
| draft | Pay (phase 3) | person | store_purchase, invoice id made | `APICreateBadgeInvoice` (Commands.hs:3723-3731) |
| browser | Pay in browser | person | browser; the stored `SentFields` again, so that the service answers the same invoice; new `SentFields` when the service's order of them is closed | UX review P1 |
| browser | `NCFind` lists the order of the stored `SentFields`, paid: neither unpaid nor closed | worker | placed | flow.ts:246-264 `newerOrder`; UX review P2 |
| browser | Remove order | person | deleted (Q43) | |
| store_purchase | the store's sheet dismissed (1·6) | person | store_purchase; 1·5 again, nothing charged | `BadgePurchaseOutcome.Cancelled` (BadgeStore.kt:122, 419) |
| store_purchase | the store reports the purchase pending | store | store_purchase; "Waiting for the store" (images/3-03) | `waitingForApproval` (BadgeStore.kt:172, 184, 418) |
| store_purchase | the receipt handed over | app | receipt_held | `handOverStoreReceipt` (Commands.hs:5565) |
| receipt_held | `STPNameOrdered` | worker | placed; the app consumes or finishes the purchase (D69) | `runStoreReceiptWorker` (Commands.hs:5923); `CEvtStorePurchaseCredited` (Controller.hs:1028) |
| receipt_held | `receipt_invalid`, `receipt_used`, `test_purchase` | worker | refused; the purchase finished | `storeReceiptRefused` (Commands.hs:5658-5666) |
| placed | a read, at once, at `revealAfter`, 10 s after a change, then at twice its last delay, up to 60 s (`nameOrderReadInterval`, `nameOrderIdleInterval` in `ChatConfig`) | worker | placed, `last_view` written | `runBadgeWorker`; `heldFor` (Web/Names/Registration.hs:151) |
| placed, registered, `shown = 0`, the profile active | the lookup names the order's account as the owner and the resolver of a pinned deployment; the claim is set; the link's data names the name | worker | `shown = 1` | `APISetUserDomain` (Commands.hs:1675-1693), `APISetPublicGroupAccess` (:3446-3455), `verifyEntityDomain` (:5405-5429); the profile not active: Q58 |
| placed, registered, `shown = 0` | the lookup names another owner, with the registered expiry (Q61 a) | worker | refused `owned_by_other`: Not registered, contact support with the reference and the name address | R19 |
| placed, registered, `shown = 1` | Remove name on 1·11 | person | the claim unset; `shownOn = NSONone` (Q48) | `APISetUserDomain` with no domain (Commands.hs:1675-1693); `APISetPublicGroupAccess` with no claim (:3446-3455) |
| placed, taken | Choose another name, Register | person | sending, then placed: the same account and payment or code (T24); a code's name within its length, a paid order's name at a price its payment covers, signed with the dispute days of its registration's view | D10, D11 |
| placed, awaiting or failed unread | Q40 | person or worker | placed | T12, T22 |

The worker is per profile and is started by `APIGetNameOrders` and at chat start, as `startBadgeWork` is started by `APIGetBadgeState` (Commands.hs:3732-3735) and at chat start (:286, :636), and by an order sent and the profile's activation; each change is sent as `CEvtNameOrderChanged`, as `CEvtBadgeChanged` (Controller.hs:1026). It waits while the agent is suspended or offline, keeps its schedule in memory, and reads every active order at its start. An update of a profile writes the active user only when it is that profile, so that a claim does not change the active profile (Q58 a). The wallet is not deleted while it holds an order's account.

### 2.3 The app's request key, per order, in memory

| State | Event | Next |
|---|---|---|
| none | the order's first request | a random Ed25519 key, bound for 3600 s, scope `[]` |
| bound | a request with more than 300 s and at most 86400 s of the binding left | bound |
| bound | a request with 300 s or less left, or more than 86400 s after a change of the clock offset | a new key, bound for 3600 s |
| any | the core stops | none |

The page's machine (RS 3-spec section 2), with times by the service's clock, by which the service checks them: a binding expired or more than 86400 s ahead (`checkBinding`, Signatures.hs:194-195), a duration off by more than `term_slack_seconds` (`checkDuration`, Names/Orders.hs:273-277; 3600 by default, Config.hs:652) and a reveal's deadline more than 7 days and 600 s ahead (`checkIntent`, Reveal.hs:89) are refused. The core takes the service's time from `STPNamesConfig.now` and keeps the offset from the device's clock, as the page keeps `clockOffsetMs` from each answer's `Date` header (webapp/src/api.ts:335-341, 402-406); over SMP no answer has that header (Q51).

### 2.4 A move (PR20, PR21)

| State | Event | Next |
|---|---|---|
| none | Move into this app (3·1): `STCGetNameMove` read | to sign |
| to sign | the name code's key signs the release; the key of the wallet's next account signs the acceptance and the claim; that account is created at its index with the order (`createAccountAt`), so a move refused before the row leaves no account | released, sent as one `STCMoveName` |
| released | the service's approve transaction mined | moving |
| moving | the acceptance and the claim mined | moved, after the two-way check (3·3) |
| any | a refusal of the chain or the service | refused, nothing moved |

The service relays the three intents in order, each after the one before it mined, as `Names/Records.hs` relays an edit: table `@name_moves` keeps the signed move and its step, `@name_transactions` names the move (`TxMove MoveStep MoveId`), and an identical `STCMoveName` is answered from its row (its body hash), so the core reads the move's progress by sending it again. The service refuses a move whose signatures do not recover to `from` and `to`, whose `from` does not own the name, or whose deadline is less than `editDeadlineMargin` past the latest block.

The core's row (section 5.1), stage by stage:

| `name_orders.stage` | `NameOrderStage` | 3·2 and 3·3 |
|---|---|---|
| `moving`, `move_progress` `released` | `NOSMoving NMPReleased` | Released running |
| `moving`, `moving` | `NOSMoving NMPMoving` | Released done, Moving running |
| `moving`, `moved` | `NOSMoving NMPMoved` | Moved done, Shown running: the worker waits for the lookup to name the account |
| `placed` | `NOSPlaced {registration = RGRegistered}` | Shown done: the two-way check passed and the claim set on the address (D60, Q63 a) |
| `refused` | `NOSRefused` | the service's or the chain's refusal |

## 3. Flows

### 3.1 A name registered with a code (flow 2; D70 phase 1 from the command line)

```mermaid
sequenceDiagram
  participant A as App
  participant C as Core
  participant R as SMP routers
  participant S as Store service
  participant N as Names contracts
  A->>C: APICheckNameCode (2·1)
  C->>S: STCCheckNameCode, unsigned
  S-->>C: STPNameCode {minLength, years, state}
  A->>C: APISearchName (2·2)
  C->>R: RSLV, the name lookup
  R-->>C: NRAvailable {pricing, nameTerms}
  A->>C: APICreateNameOrder with the code (Register; 1·4 on the first)
  C->>S: STCCheckNameCode again
  C->>C: account made (createAccount)
  A->>C: APIRegisterNameWithCode, the terms shown (2·3)
  C->>S: STCGetNamesConfig, STCGetNameToSign, unsigned
  C->>C: the deployment checked against the build's; the clock offset kept
  C->>C: SentFields and reveal signed by the account key, a request key bound
  C->>S: STCNameRequest {binding, NCCodeOrder}, signed by the request key
  S->>S: checkBinding, then codeOrderHandler
  S-->>C: STPNameOrdered {registrationId}
  C-->>A: CRNameOrder (1·7 Ordering)
  S->>N: commit, terms acceptance, register (names.md 3.2)
  loop worker
    C->>S: NCReadRegistration
    S-->>C: STPNameRegistration
    C-->>A: CEvtNameOrderChanged
  end
  C->>R: RSLV: the name opens the address
  C->>C: the claim set on the address, its link data published
  C->>R: the link data read back: it names the name
  C-->>A: CEvtNameOrderChanged: registered (1·8)
```

### 3.2 Paid in the browser (flow 7)

```mermaid
sequenceDiagram
  participant A as App
  participant C as Core
  participant P as Names page
  participant S as Store service
  A->>C: APIPayNameInBrowser, the terms shown
  C->>S: STCGetNamesConfig, STCGetNameToSign, unsigned
  C->>C: SentFields, a card reveal, a crypto reveal, a link key bound (Q38)
  C-->>A: CRNameBrowserOrder {nameOrder, browserOrder}
  A->>P: the page's URL, BrowserOrder in the fragment
  P->>P: the fragment removed from the address at load
  P->>S: POST /api/session
  P->>S: POST /api/names: NCOrder, the method picked, signed by the link key
  S-->>P: the invoice (4·3)
  P->>S: NCReadInvoice until paid
  P-->>A: Open in SimpleX: simplexchat:/name/order (4·4)
  loop worker
    C->>S: STCNameRequest {binding, NCFind}, the app's own key
    S-->>C: STPNameOrders
  end
  C->>C: placed, with the registration id
  Note over C,S: then as 3.1, from the worker's reads
```

### 3.3 Paid with Google Play (flow 1, phase 3)

```mermaid
sequenceDiagram
  participant A as App
  participant G as Google Play
  participant C as Core
  participant S as Store service
  A->>C: APICreateNameInvoice, the terms shown
  C->>C: SentFields and the reveal signed, an invoice id made
  C-->>A: CRNameOrder: store_purchase {invoiceId}
  A->>G: the purchase, obfuscatedAccountId = invoice id (PlayStore.kt:87-95)
  G-->>A: the purchase token
  A->>C: APIPurchaseName: the token, the invoice id echoed
  C->>C: receipt_held (R4)
  C->>S: STCNameRequest {binding, NCStoreOrder}
  S->>G: purchases.products.get, acknowledge (badges-rpc.md, Google Play)
  S-->>C: STPNameOrdered
  C-->>A: CEvtStorePurchaseCredited: the purchase consumed (D69)
  Note over C,S: then as 3.1
```

### 3.4 Paid with the App Store (flow 1, phase 3)

```mermaid
sequenceDiagram
  participant A as App
  participant K as App Store
  participant C as Core
  participant S as Store service
  A->>C: APICreateNameInvoice, the terms shown
  C-->>A: CRNameOrder: store_purchase {invoiceId}
  A->>K: the purchase, appAccountToken = invoice id
  K-->>A: the signed transaction, kept unfinished (PR28, Q19)
  A->>C: APIPurchaseName: the JWS, the invoice id echoed
  C->>S: STCNameRequest {binding, NCStoreOrder}
  S->>S: the JWS verified offline (StoreReceipts)
  S-->>C: STPNameOrdered
  C-->>A: CEvtStorePurchaseCredited: the transaction finished (D69)
  Note over C,S: then as 3.1
```

## 4. Protocol and API

### 4.1 Core commands

Badge and wallet commands are listed in `undocumentedCommands` and `undocumentedResponses` (bots/src/API/Docs/Commands.hs:361-425, Responses.hs:131-220), and these commands and responses are too. `CENameOrderError` extends `ChatErrorType`, which is documented (bots/src/API/Docs/Types.hs:241), so `NameOrderError` is added to Docs/Types.hs, as `BadgeRedeemError` is (:230), and `CEvtNameOrderChanged` to `undocumentedEvents` (bots/src/API/Docs/Events.hs:177-227, as `CEvtBadgeChanged` at :184); the regenerated bots/api/TYPES.md, packages/simplex-chat-client/types/typescript/src/types.ts and the Python types are committed (docs/contributing/TESTS.md:110, 116). Every new command names its profile and acts on it only while it is the active one (`withUserId`, Library/Internal.hs:3506-3512), as the badge commands on a purchase do (`APIGetBadgeLedger`, `APIAckBadgeAlert`, Commands.hs:3736-3744) and as the wallet RFC requires (docs/rfcs/2026-09-10-wallet-keys.md:76).

| Command | CLI | Response | PR | Precedent |
|---|---|---|---|---|
| `APIGetWallet {userId}` | `/_wallet <userId>` | `CRWallet`, with `wordsShown` | PR6 | Commands.hs:1565-1566 |
| `APIExportWalletMnemonic` | `/_wallet export master` | `CRWalletMnemonic`; records `wordsShown` | PR6 | Commands.hs:1574-1575 |
| `APISearchName {userId, simplexDomain}` | `/_name search <userId> <name>` | `CRNameSearch {user, nameSearch}` | PR3 | `nameRecordOrWarning` (Commands.hs:5390-5403) |
| `APICheckNameCode {userId, code}` | `/_name code <userId> <code>` | `CRNameCodeCheck {user, nameCodeCheck}` | PR6 | `APIRedeemBadgeCode` (Commands.hs:3720) |
| `APICreateNameOrder {userId, simplexName, opens, nameCode}` | `/_name order <userId> <name> <address\|nothing> [<code>]` | `CRNameOrder {user, nameOrder}` | PR6 | `APICreateBadgeInvoice` (Commands.hs:3723-3731) |
| `APIRegisterNameWithCode {userId, nameOrderId, termsHash}` | `/_name register <userId> <nameOrderId> <termsHash>` | `CRNameOrder` | PR6 | `redeemBadgeCode` (Commands.hs:5535-5563) |
| `APIGetNameOrders {userId}` | `/_name orders <userId>` | `CRNameOrders {user, nameOrders, wordsShown}` | PR6 | `APIGetBadgeState` (Commands.hs:3732-3735) |
| `APIGetNameTerms {userId, simplexName}` | `/_name terms <userId> <name>` | `CRNameTerms {user, termsOfName}` | PR8 | the terms 2·3 shows for another name of a taken order, before `APISelectOrderName` |
| `APISelectOrderName {userId, nameOrderId, simplexDomain, opens, termsHash}` | `/_name select <userId> <nameOrderId> json <…>` | `CRNameOrder` | PR8 | T24 |
| `APISignNameOrder {userId, nameOrderId, termsHash}` | `/_name sign <userId> <nameOrderId> <termsHash>` | `CRNameOrder` | PR8 | Q40 |
| `APIRemoveOrderName {userId, nameOrderId}` | `/_name remove <userId> <nameOrderId>` | `CRNameOrder` | PR8 | Q48; `APISetUserDomain` with no domain |
| `APIPayNameInBrowser {userId, nameOrderId, termsHash}` | `/_name browser <userId> <nameOrderId> <termsHash>` | `CRNameBrowserOrder {user, nameOrder, browserOrder :: Text}` | PR15 | `badgePageUrl` (BadgeStore.kt:52-57) |
| `APIDeleteNameOrder {userId, nameOrderId}` | `/_name delete <userId> <nameOrderId>` | `CRCmdOk` | PR15 | Q43 |
| `APIMoveName {userId, code, termsHash}` | `/_name move <userId> <code> <termsHash>` | `CRNameOrder` | PR21 | flow 4: the name keeps what its records open (D72); the claim on the address is set when they open it (Q63 a) |
| `APICreateNameInvoice {userId, nameOrderId, termsHash}` | `/_name invoice <userId> <nameOrderId> <termsHash>` | `CRNameOrder`: store_purchase | PR26 | `APICreateBadgeInvoice` |
| `APIPurchaseName {userId, echoedInvoiceId, payment :: ServicePayment}` | `/_name purchase <userId> [invoice=<id>] <json>` | `CRNameOrder` | PR26 | `APIPurchaseBadge` (Commands.hs:3721) |

The CLI forms of the active profile: `/name code <code>`, `/name search <name>`, `/name register <name> <code> [nothing] [terms=<hash>]` (without `terms=`, the draft with its terms text and their hash), `/name orders` (PR6).

`APICreateNameOrder` takes `NOAddress`, `NOChannel` or `NONothing`, and is refused for a hidden profile (`viewPwdHash`, Types.hs:142; D67) and for a link without a short link with data (Commands.hs:1683-1689); with a code, the code is checked again (`STCCheckNameCode`), so the draft holds the code's years. For `APIRegisterNameWithCode`, `APIPayNameInBrowser` and `APICreateNameInvoice`, the core signs only when `termsHash` is the hash of the terms the service reads for the order (`NOETermsNotCurrent` otherwise; P4) and the service's deployment is pinned (Q47). A terms text is shown only when its link is a `.md` file of the SimpleX repository at a commit, on git.simplex.chat or raw.githubusercontent.com, the terms hash is the keccak256 of the link, and the link's `#sha256=` is the digest of the text; a link on 127.0.0.1 is read for the local chain 31337 only.

Secrets stay out of the terminal view, where the apps add every event (SimpleXAPI.swift:2636): no response or event contains a code or a key. An order's JSON contains `codeShown`, and `NCCPrepaid` no code. `APICheckNameCode`, `APICreateNameOrder` with a code, `APIMoveName` and `APIPayNameInBrowser`, whose response contains the link's request key, are sent with `log: false` and are obfuscated in the command log, as `apiRedeemBadgeCode` (SimpleXAPI.swift:2252-2255; AppAPITypes.swift:680-682).

```json
{"type": "nameOrder", "user": {…}, "nameOrder": {
  "nameOrderId": 1, "simplexDomain": "dynamism.simplex", "opens": {"type": "address"},
  "account": {"accountIndex": 1, "keyPath": "m/44'/60'/1'/0/0", "address": "0x…"},
  "kind": {"type": "code", "codeShown": "SN8-4K2P7…8HJ52", "years": 5},
  "stage": {"type": "placed", "registrationId": "…", "registration": {"type": "waiting", "registerAfter": "…"}},
  "until": "2031-12-31T00:00:00Z", "createdAt": "…"}}
```

Event: `CEvtNameOrderChanged {user, nameOrder}`. Error: `CENameOrderError {nameOrderError :: NameOrderError}`, beside `CEBadgeRedeemError` (Controller.hs:1634).

The search's price is the lookup's per-year price times `minNameYears` (Commands.hs:5395-5399; Badges/Code.hs:151-152) in PR3, and times `STPNamesConfig.years` from PR6, as D62 takes the term from the store service (`nYears`, Config.hs:650).

From a paired device, `APICreateWallet` and `APIExportWalletMnemonic` are refused (`allowRemoteCommand`, Controller.hs:767-768); the names commands are refused the same way until Q41 is answered.

### 4.2 Store service commands over SMP

```json
{"version": 1, "purchaseKey": "<request key>", "request": {"type": "nameRequest", "nameRequest": {
  "binding": "<StrEncoding of RequestKeyBinding>",
  "command": {"type": "codeOrder", "order": {"labelHash": "0x…", "length": 8, "duration": 63072000, "commitment": "0x…", "sealed": "…", "terms": {"communityName": false, "termsHash": "0x…"}}, "code": "SN8-…", "reveal": {…}}}}}

{"version": 1, "request": {"type": "checkNameCode", "code": "SN8-…"}}

{"type": "nameOrdered", "registrationId": "…"}
{"type": "nameRefused", "refusal": {"type": "name_taken"}}
```

The service, for `STCNameRequest`: the agent's verified key equals `purchaseKey` (Service.hs:660) and the binding's key; `checkBinding` for the command's tag (Signatures.hs:192-202); then the handler of the command with `RBound owner`, as `namesHandler` dispatches (Web/Server.hs:350-364). Over SMP:

- `NCCodeOrder`, `NCFind`, `NCReadRegistration`, `NCSelectName`, `NCReveal`, `NCRetry`, and in phase 3 `NCStoreOrder`, are answered;
- a read is answered at once, `seenVersion` ignored: a held read would hold its lane (Service.hs:563-566; Web/Names/Registration.hs:54-56);
- `NCOrder` and `NCReadInvoice` are answered `STPNameRefused bad_request`: the app requests no invoice (D63, D64), and their limits count a client network (Web/Http.hs:266-267); `NCCancel` is answered as Q43's answer sets.

Requests are answered on a names lane of their own, as store calls wait on the purchase lane (Service.hs:550-566). Limits: Q36.

Size: a service request is sent in the confirmation of `sendServiceRequest'` with PQ support on, so the request, the reply queue and the signature are bounded by `e2eEncConnInfoLength PQSupportOn`, 11106 bytes (simplexmq da990822, Agent/Protocol.hs:346-349; Agent.hs, `sendServiceRequest'`). The largest names request is an order with two links of `linkMaxBytes`, 1024 bytes each (Registration.hs:121-122), in `sealed` and in the reveal; a core test sends one (PR6).

Compatibility: the version stays 1 (StoreService.hs:64-65), unchanged since its first value (3ddf17dce, #7438), as #7716 added an optional field of the badge answer within it (9696a71b9: "an optional subscription state that older clients ignore"); a service before PR5 answers a names command `bad_request`, as any command it does not decode (Service.hs:657); apps released before this work send none; the badge commands and answers are unchanged, and the badge RPC tests run unchanged.

### 4.3 The HTTP API

Unchanged. PR2 changes the handlers' return type and nothing they answer: the recorded answers in tests/fixtures/store-service/rest-api, 76 files at a593a5c8a, stay byte for byte (RS D25, D27; R9-R11 of RS); the page hardening adds and changes answers there (#8344), so their number at PR2 depends on Q35. Badge invoices are answered as before (RS R6, D3; D34). PR20's move is served over SMP only.

## 5. Database

### 5.1 Core (PR6), SQLite; PostgreSQL the same in its types

Migration `M<date>_name_orders`, dated after the latest of master and app-names when its PR opens, as #8422 dated the wallet's (f3c2b06ce). Tag columns are TEXT, with no value-set CHECK; every REFERENCES names its column.

```sql
CREATE TABLE name_orders (
  name_order_id INTEGER PRIMARY KEY AUTOINCREMENT,
  user_id INTEGER REFERENCES users(user_id) ON DELETE SET NULL,
  wallet_account_id INTEGER NOT NULL REFERENCES wallet_accounts(wallet_account_id) ON DELETE CASCADE,
  address BLOB NOT NULL,
  simplex_domain TEXT NOT NULL,
  opens TEXT NOT NULL,
  group_id INTEGER REFERENCES groups(group_id) ON DELETE SET NULL,
  contact_link TEXT,
  channel_link TEXT,
  code TEXT,
  price INTEGER,
  years INTEGER NOT NULL,
  term_ends TEXT NOT NULL,
  terms TEXT NOT NULL,
  asked_terms TEXT,
  sent_order TEXT,
  move TEXT,
  move_progress TEXT,
  code_shown TEXT,
  stage TEXT NOT NULL,
  registration_id TEXT,
  invoice_id TEXT,
  link_expires_at TEXT,
  last_view TEXT,
  shown INTEGER NOT NULL DEFAULT 0,
  refusal TEXT,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE UNIQUE INDEX idx_name_orders_wallet_account_id ON name_orders(wallet_account_id);
CREATE UNIQUE INDEX idx_name_orders_registration_id ON name_orders(registration_id);
CREATE UNIQUE INDEX idx_name_orders_invoice_id ON name_orders(invoice_id);
CREATE INDEX idx_name_orders_user_id ON name_orders(user_id);
CREATE INDEX idx_name_orders_group_id ON name_orders(group_id);

ALTER TABLE wallet_seeds ADD COLUMN words_shown_at TEXT;
```

- `wallet_account_id` unique: one account, one order (R1, D9). The wallet's own rows are unchanged (M20261207_wallet_seeds.hs).
- `user_id` `SET NULL`, as `wallet_accounts.user_id` (M20261207_wallet_seeds.hs:22): an account outlives its profile.
- `code` is set for an order registered with a code, `price` for a paid order, `move` for a name moved in (PR21): exactly one of them, read into `NameOrderKind`; a row with none or more is a store error. `years` is the code's years (`STPNameCode`), or the price's; 0 for a moved name, whose `term_ends` is the name's expiry from the lookup.
- `move` (PR21, migration `20261215_name_moves`): the JSON of the signed `NameMove`, sent again unchanged until the service answers it moved or refused; `move_progress`: `released`, `moving` or `moved`, from its last answer; `code_shown`: the name code as 3·1 shows it, its middle replaced by "…". The name code itself is not stored.
- `address`: the account's address, which the signing read, the binding and the ownership check name; `contact_link`: the address's short link, signed into the reveal; `term_ends` and `terms`: the term and the terms text that 2·3 shows and the account signs (P4).
- `opens` is `address`, `channel` or `nothing`; a `channel` row whose `group_id` was set to NULL by the channel's deletion reads `NOChannelDeleted` (Q57). `group_id` and `channel_link` come with migration `20261216_name_order_channels`; `channel_link` is the channel's short link, signed into the reveal as `RevealLinks.channel`; the claim on a channel is its public group access's domain claim (`APISetPublicGroupAccess`), and "shown" compares the order's name with the channel profile's `group_domain`.
- `sent_order`: the JSON of `SentFields`, written once when the order is first sent, so a resend matches its order hash (`existingOrder`, Names/Orders.hs:216-220), as the page stores `request` (flow.ts:117-121) and the badge stash keeps its keys for a retry (Store/Badges.hs:100-101).
- `last_view`: the JSON of the service's last `RegistrationView`, read by `APIGetNameOrders` without a request.
- `shown`: 1 once the two-way check passed (D60); the worker sets the claim only while it is 0, so Remove name is not undone (Q48).
- No key is stored: account keys are derived when they sign (docs/rfcs/2026-09-10-wallet-keys.md, objective 4); request keys are held in memory (RS R3).
- Phase 3 (PR26) adds the held receipt's columns, as `badge_store_receipts` holds them (chat_schema.sql:1007-1024): `provider`, `transaction_ref`, `store_payment`, `retry_delay`, `retry_count`, `credit_error`, with `UNIQUE (provider, transaction_ref)`.
- Checked by the schema dumps, down migrations, the lint and the query plans (docs/contributing/TESTS.md:110-119).

### 5.2 Store service

The move (PR20), migration `20261215_name_moves` in both migration lists of the service:

```sql
CREATE TABLE @name_moves(
  name_move_id INTEGER PRIMARY KEY AUTOINCREMENT,
  label_hash BLOB NOT NULL,
  from_address BLOB NOT NULL,
  to_address BLOB NOT NULL,
  move TEXT NOT NULL,
  body_hash BLOB NOT NULL,
  step TEXT NOT NULL,
  state TEXT NOT NULL,
  revert TEXT,
  mined_tx BLOB,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  UNIQUE(body_hash)
) STRICT;
-- @name_transactions gains name_move_id INTEGER REFERENCES @name_moves(name_move_id),
-- and its CHECK names exactly one of registration_id, name_record_edit_id, name_move_id:
-- SQLite copies the table into a new one, PostgreSQL replaces the constraint
```

- `move`: the JSON of `NameMove`; `step`: `release`, `accept` or `claim`, the intent sent or to send next; `state`: `pending`, `mined` (the claim mined, `mined_tx` its hash) or `reverted` (`revert` the revert's name when known), as `@name_record_edits` keeps an edit's.

Phase 3 (PR25):

In both migration lists of the service (Store/SQLite/Migrations.hs:21-25, the Postgres list), after `20261013_names`, and after the hardening's migration when #8344's rework merges first (Q35):

```sql
ALTER TABLE @name_registrations ADD COLUMN payment_id TEXT REFERENCES @payments(payment_id);
CREATE INDEX @idx_name_registrations_payment_id ON @name_registrations(payment_id);
```

The store payment is a row of the generic `@payments`, whose `(provider, provider_ref)` is unique (Migrations.hs:168), as `@badge_purchases.payment_id` links a badge's (:170); names use no badge table (D32). The live database holds badge rows (D33): the migration adds a nullable column only.

## 6. Changes by module

### Phase 1: core and service

| PR | Module | Change |
|---|---|---|
| PR1 | `src/Simplex/Chat/Names/Abi.hs`, `Registration.hs` | moved, as #8222 moves them; `Hex32` and `TxHash` in `Abi.hs` |
| PR1 | `src/Simplex/Chat/Names/Service.hs` | the types of section 1.1, with both JSON directions and the unknown alternatives; `NamesDeployment` (1.3) |
| PR1 | `apps/simplex-store-service/src/StoreService/Names/*.hs`, `Web/Names*.hs` | definitions replaced by re-exports (Q50) |
| PR1 | `simplex-chat.cabal` | the library modules |
| PR1 | `scripts/ci/packages_release.py`, `scripts/ci/test_packages_release.py` | `src/Simplex/Chat/Names/**` and `src/Simplex/Chat/StoreService.hs` in `BUILD_CHANGES["store-service"]` (:104-115) and `SCOPE_CHANGES["names-e2e"]` (:125), so a change of the moved types runs "Run store tests" (.github/workflows/build.yml:689-692) and the page's e2e; a case beside `test_core_badge_or_payment_change_builds_the_core_and_tests_the_store_service` (test_packages_release.py:595-596), as docs/CONTRIBUTING.md, "Pull requests and CI", item 6 requires |
| PR1 | `tests/Bots/StoreService/` | round trips of the added directions and of each unknown alternative, as #8251's 858bd0c31 and fc92d73fd test its encodings |
| PR2 | `Web/Names/Orders.hs` | `Answer a = Answer {aResponse :: Either NameRefusal a, aAfter :: IO ()}`; `sendAnswer` encodes with status 200 |
| PR2 | `Web/Names/Registration.hs` | `registrationHandler`, `revealHandler`, `retryHandler` return `IO (Answer …)`; the hold of `registrationHandler` stays in the HTTP route |
| PR2 | `Web/Names/Owner.hs`, `Web/Server.hs` | `findHandler`, `selectNameHandler`, `namesHandler`, the legacy handlers, and `cancelInvoiceHandler` when Q43 is answered with cancel: the HTTP layer encodes the typed answers; badge invoices are answered byte for byte as before |
| PR2 | `Web/Names/Codes.hs`, `Web/Names/Search.hs`, `Web/Server.hs` | the answers of the code check, the signing read and the terms as values; the names config of section 1.2 composed from its sources; the HTTP routes encode them as today |
| PR3 | `Controller.hs` | `APISearchName`, `CRNameSearch` |
| PR3 | `Library/Commands.hs` | `searchName`, from `resolveSimplexName` (:5379) and `nameRecordOrWarning`'s price (:5395-5399); `termsZstd` decompressed with `zstd` (simplex-chat.cabal:422) |
| PR3 | `Names/Types.hs` | `NameSearch`, `NameAvailability`, `NameTermsText` |
| PR3 | `View.hs` | the CLI view of a search |
| PR3 | `tests/NameResolver.hs`, `tests/ChatTests/Names.hs` | the resolver answers terms (:60 answers `Nothing` now); recordings `names/search-*.json` |
| PR4 | `Wallet.hs` | `deriveAccountKey` |
| PR4 | `Names/Sign.hs` | section 1.3's signatures and sealing, for a `NamesDeployment` given |
| PR4 | `tests/WalletTests.hs` | vectors-signatures.json, vectors-acceptance.json, vectors-requests.json reproduced; a seal vector recorded for the page |
| PR5 | `src/Simplex/Chat/StoreService.hs` | section 1.2's constructors |
| PR5 | `Service.hs` | `NamesEnv` passed to `processQueuedRequests` (now made in `serviceLanes`, :322); a names lane; `namesServiceResponse`, the dispatch of 4.2 beside `storeServiceResponse` (:655), on PR2's values |
| PR5 | `tests/Bots/StoreService/` | each names command over SMP, in process, as `serviceCmd` calls `storeServiceResponse` (BotTests.hs:621-623), against FakeEthNode with `namesSection` (GroupIntegrationTests.hs:388-396) |
| PR5 | `docs/protocol/badges-rpc.md`, `badges-rpc.schema.json`, `apps/simplex-store-service/docs/names.md` | the names commands over SMP |
| PR6 | `Controller.hs`, `Library/Commands.hs`, `View.hs` | section 4.1's commands of PR6, the worker, `CEvtNameOrderChanged`, `CENameOrderError`, `namesDeployments` in `ChatConfig` |
| PR6 | `Store/Names.hs` | the store of `name_orders`, as `Store/Badges.hs` |
| PR6 | `Store/Wallets.hs` | `words_shown_at` |
| PR6 | `Store/SQLite/Migrations/*`, `Store/Postgres/Migrations/*`, `Migrations.hs` ×2, `chat_schema.sql` ×2, `chat_query_plans.txt`, `simplex-chat.cabal` | section 5.1 |
| PR6 | `Chat.hs` | `namesDeployments` in `defaultChatConfig` |
| PR6 | `bots/src/API/Docs/Commands.hs`, `Responses.hs`, `Events.hs`, `Types.hs`; `bots/api/*.md`; `packages/simplex-chat-client/types/typescript/src/*.ts`; `packages/simplex-chat-python/src/simplex_chat/types/_*.py` | section 4.1: the undocumented lists, `NameOrderError` documented, the generated files; the packages scope runs (scripts/ci/packages_release.py:79-84) |
| PR6 | `tests/ChatTests/Names.hs` | the code registration from the CLI, the service's answers given as Q53 recommends; the largest request (4.2); recordings `names/order-*.json`, `names/wallet-*.json`, `names/code-*.json` |
| PR7 | `Library/Commands.hs` | the two-way check of 2.2 for the active profile (Q58); recordings `names/order-registered*.json` |
| PR8 | `Library/Commands.hs`, `Controller.hs` | `APISelectOrderName`, `APISignNameOrder`, `APIRemoveOrderName`, the worker's retry and its signature again (Q40); recordings `names/order-taken*.json`, `names/order-sign-again.json`, `names/order-removed.json`, `names/order-replaced.json` |

### Phase 2: the apps, payment in the browser

| PR | Module | Change |
|---|---|---|
| PR9 | `scripts/ci/desktop-linux/backend.sh`, `scripts/ci/ios-sim/backend.sh`, `names-resolver.py`, `scripts/ci/*/README.md` | continues #8249: the names chain and the store service in the app test backend |
| PR10 | `src/Simplex/Chat/Controller.hs`, `Library/Commands.hs`, both apps' names views | continues #8223: a test build points at a dev store service (`storeServiceDev`, `/_store service`), names requests included; `namesTestBuild` in both apps offers Register and Pay in browser in every store (D70); the test apps' branch turns both on in a commit that is never merged |
| PR11, PR12 | Kotlin `views/names/*.kt` (new), `model/SimpleXAPI.kt`, `UserAddressView.kt`, `GroupChatInfoView.kt`, `ConnectPlan.kt`, `SettingsView.kt`, `strings.xml`, `SnapshotTest.kt`, `NamesTest.kt` (new); iOS `Views/Names/*.swift` (new), `AppAPITypes.swift`, `SimpleXAPI.swift`, `UserAddressView.swift`, `GroupChatInfoView.swift`, `NewChatView.swift`, `SettingsView.swift`, `project.pbxproj`, `SnapshotTests.swift`, `NamesTests.swift` (new); `docs/guide/register-simplex-name.md` | on iOS the flow is one app sheet (`showAppSheet`, AppSheet.swift:35) holding a stack of screens, as the Kotlin flow stacks its modals, with 2·1 and 1·5a as sheets over it; Welcome, the address and channel rows, 1·2, 1·4, 1·4a, 2·1 to 2·3, 1·7 to 1·9; the alerts' Register and Re-register open 1·2 (D49) with the name in place of simplex.domains/#testing (NewChatView.swift:1380; ConnectPlan.kt:142), for a contact name of the deployment's TLD; a channel name's alert keeps the how-to, as it names no channel of the user to order the name for; the update alert for `NOEDeploymentNotPinned` (Q47) |
| PR13, PR14 | the same files | 5·1 to 5·3, 1·10, 1·11 with Remove name, 5·2's Replaced by (Q48), 2·4, 1·7 Taken, sign again |
| PR15 | `Library/Commands.hs`, `Names/Sign.hs`, `Names/Types.hs` | `BrowserOrder`; `APIPayNameInBrowser`; the worker's `NCFind`; `APIDeleteNameOrder`; recordings `names/order-browser*.json` |
| PR16 | simplex.domains `webapp/` | the page opened with a `BrowserOrder`: the fragment removed from the address at load with `history.replaceState`, as the search replaces its query (views/search.ts:87); 4·3; 4·4's Open in SimpleX as `simplexchat:/name/order`, as the badge page's `simplexchat:/badge/code/` (apps/simplex-store-service/web/src/routing.ts:24); nothing stored (D65) |
| PR17, PR18 | the apps' names views and API files | Pay in browser on 1·5 in US store builds and on 4·2 elsewhere (D58), as `badgeBrowserAllowed` (BadgeStore.kt:61-67; BadgeStore.swift:39-46); 4·2 waiting; `simplexchat:/name/order` opens 1·7, beside `/badge/code/` (ContentView.swift:504-530; ChatListView.kt:817-838), which deployed apps answer with their update alert |
| PR19 | `scripts/ci/*`, the app workflows' scripted tests | one registration with a code per platform (D39) |
| PR20 | `StoreService.hs`, `Service.hs`, `Names/Records.hs` or a module beside it | `STCGetNameMove`, `STCMoveName`, relayed as the record edits (`relayEdit`, Names/Records.hs:166) |
| PR21 | `Library/Commands.hs`, `Names/Sign.hs` | `APIMoveName`; a name code parsed into its wallet, as `WebUIMock.hs:74-102` does in tests; its order found with `NCFind` under the code's key and unsealed (flow.ts:187-199) |
| PR22 | simplex.domains `webapp/` | 3·0: Open in SimpleX with the name code, as `simplexchat:/name/code/<code>` |
| PR23, PR24 | the apps | 3·1 to 3·3; 2·1 answers a name code with "Name code of X." and Continue to 3·1; the first move passes through 1·4 and 1·4a (Q62 a), as the first order; `simplexchat:/name/code/` opens 3·1, as `/badge/code/` opens the badge code (ContentView.swift:504-530; ChatListView.kt:817-838), and 2·2 for a prepaid code |
| PR31 | `apps/simplex-domains` | the pin moved to PR16's merge, as step 8 of the hardening plan 3.6 moves it, so that names-page and names-e2e test the service with that page |
| PR32 | `apps/simplex-domains` | the pin moved to PR22's merge |

### Phase 3: store payments

| PR | Module | Change |
|---|---|---|
| PR25 | `StoreService.hs` (`NCStoreOrder`), `Service.hs`, `Names/Orders.hs`, `Names/Store.hs`, `Names/View.hs` (`PWStore`), `Catalog.hs`, service migrations | the receipt verified by `StoreReceipts` (StoreReceipts.hs), a `@payments` row, a paid registration with `payment_id`; the store call on the purchase lane (Service.hs:553); the name product read by a function of its own beside `storeProduct`, which stays as it is (Catalog.hs:149-162), so the badge paths read no name product (Service.hs:781, 797, 812) and a name receipt sent as a badge purchase is answered `product_unavailable`, as today (:812-813) |
| PR26 | `Library/Commands.hs`, `Store/Names.hs`, migration | `APICreateNameInvoice`, `APIPurchaseName`; the held receipt and its worker, as `holdStoreReceipt` and `runStoreReceiptWorker` |
| PR27 | `android/src/google/…/PlayStore.kt`, `BadgeStore.kt` | the name product (D52); consumed once credited (D69) |
| PR28 | `BadgeStore.swift` | continues #8248: purchases other than badges stay unfinished (BadgeStore.swift:429-430 finishes them now) |
| PR29 | `BadgeStore.swift`, names views | the App Store purchase in builds the App Store serves (D35) |

### Before the release

| PR | Module | Change |
|---|---|---|
| PR30 | `PRIVACY.md` | D43: each payment for a name is linked to its name, beside "Supporter badges" (PRIVACY.md:152-158); the text agreed on an artifact first |
| PR33 to PR36 | the record edits over SMP (S), their core command (C), the screens of Android with desktop (KT) and of iOS (IO) | Q16's default; their screens are drawn in part 1 first (Q48) |

## 7. Tests

### 7.1 Rules of part 1

| Rule | Test | PR |
|---|---|---|
| R1 | Core: two orders make two accounts; a draft's account takes another name until sent; a second order on an account is refused by the unique index | PR6 |
| R2 | Core: `APICheckNameCode` answers on a device without a wallet; a code order's JSON has no price and no code. Apps: 2·2 and 2·3 from `names/code-*.json` show no price | PR6, PR11, PR12 |
| R3 | Core: the search price is the lookup's per-year price for `STPNamesConfig.years`, with the test resolver's per-length prices (D5). Apps: 1·2 from the recording | PR3, PR6 |
| R4 | Service: a receipt verified by FakePlay and FakeAppStore places the order; one refused places none. Apps: the purchase stays unfinished until `credited` | PR25, PR27, PR29 |
| R5 | Apps: no Restore purchases control; the purchase is consumed or finished after `credited` | PR27, PR29 |
| R6 | Core: after `NCCodeOrder`, the client stops; the restarted client reads the order as registered from the service's answers (Q53) | PR6 |
| R7 | Core: the order read as taken; another name selected with the same code and registered (Q53) | PR8 |
| R8 | Core: the search reads the resolver alone; an order of a name on the restricted list is refused `name_taken` (`unavailableName`, Web/Names/Orders.hs:302) | PR3, PR6 |
| R9 | Apps: snapshots of 1·5 in a US store build, 1·5 elsewhere and 4·2; no other link to the site | PR17, PR18 |
| R10 | Core: signatures under a pinned deployment only, and none for a deployment the build does not pin or an acceptance for another name policy (Q47); the signed terms hash is the keccak256 of the link whose `#sha256=` is the digest of the shown text; dispute days from `STPNamesConfig` | PR4, PR6 |
| R11 (as RS changes it) | Service over SMP: a request whose verified key is not the binding's is refused; a request under a binding of another owner is answered `not_found`. Core: every request's binding names the order's account | PR5, PR6 |
| R12 | Core: `wordsShown` false until `APIExportWalletMnemonic`. Apps: the reminder on 1·8 and 5·2 from `names/wallet-*.json`; Reveal only after the device's check | PR6, PR13, PR14 |
| R13 | Core: registered on chain, with link data that does not name it, the order is read as Registering; after the claim, as Registered (Q53) | PR7 |
| R14 | Core: `APIGetNameOrders` lists the profile's orders only; a hidden profile is refused. Apps: 1·2's text for a hidden profile | PR6, PR11, PR12 |
| R15 | Recovery release | later |
| R16 | Service: the release, acceptance and claim relayed on FakeEthNode; core: a new account owns the name | PR20, PR21 |
| R17 | Core: an order opening nothing registers with no records | PR6 |
| R18 | As Q56's answer sets | PR25 |
| R19 | Apps: the support details show the order reference and the address; no command answers an account key | PR13, PR14 |
| R20 | Page: after paying from a link, the address and the history entry have no fragment, and the browser's storage holds no order and no key | PR16 |
| R21 | Page e2e: `NCOrder` with the link's `SentFields`; service: the order's owner is the account | PR16, PR31 |
| R22 | Core: the stored `SentFields` are read back after the service's resolver changes; nothing is rebuilt from the resolver | PR6 |
| R23 | Snapshots of each screen in the pull request, compared with the page's approved texts in review | PR11 to PR24 |

### 7.2 Request signing in the app

| RS rule | Test | PR |
|---|---|---|
| R3 | Core: two orders' bindings name different keys; a key is bound again with 300 s left by the service's clock, the device's clock off by an hour; no key column in the schema dump | PR4, PR6 |
| R4 | Core: the recorded bindings of vectors-requests.json reproduced | PR4 |
| R7, R8 | Core: the browser link's binding has Q38's scope and lifetime; service: a command outside it refused | PR15 |

### 7.3 App tests on the core's recordings

Recorded by core tests with `apiFixture` and `eventsFixture` (tests/ChatTests/Utils.hs:1015-1031, 1067-1071), random values as placeholders (`apiFixture`'s `placeholders`; `stableJSON`, :1088), replayed by `RecordedApiTest` (NameAlertsTest.kt:54) and `RecordedAPITestCase` (NameAlertsTests.swift:7): views against data, and one end-to-end case per platform (D39).

| Recording | Written by | Screens |
|---|---|---|
| `names/search-available.json`, `-registered.json`, `-reserved.json`, `-too-short.json`, `-community.json` | PR3 | 1·2, 2·2 |
| `names/code-prepaid.json`, `-used.json`, `-expired.json` | PR6 | 2·1 |
| `names/wallet-new.json`, `-words-shown.json` | PR6 | 1·4, 1·4a, 5·2, 5·3 |
| `names/order-draft.json`, `-ordering.json`, `-waiting.json`, `-registering.json`, `-not-pinned.json` | PR6 | 1·5, 2·3, 1·7, the update alert |
| `names/order-registered.json`, `-registered-not-shown.json` | PR7 | 1·8, 1·9, 1·11 |
| `names/order-taken-code.json`, `-taken-paid.json`, `-sign-again.json`, `-not-registered.json`, `-removed.json`, `-replaced.json` | PR8 | 2·4, 1·7 Taken, 1·10, 1·11, 5·2 |
| `names/order-browser.json`, `-browser-placed.json` | PR15 | 4·2 |
| `names/move-*.json` | PR21 | 3·1 to 3·3 |
| `names/order-store-*.json` | PR26 | 1·6, 1·7 |

Every new preview is listed in `previewScenes` (SnapshotTest.kt:60; SnapshotTests.swift:659) with its reference committed (screens-in-source). The iOS tests use the accessibility helpers that ModerationTests.swift keeps private (:1210-1258, :1386-1420), moved to a shared test file in PR12.

## 8. Order of work

### 8.1 Pull requests

D70 sets one pull request per phase; Q33 is whether each phase lands as the pull requests below. Under D70 as it stands, each row is a commit of its phase's pull request, tested on its own, and the streams are branches merged into the phase branch in the fork. Android with desktop and iOS are built at once, the command line first (phase 1), in place of Q21's default order of the platforms: Q34. "Into" follows Q35's recommendation: PR1 and PR2 into master, as #8379 went into master before #8376 (RS 3-spec section 8); the others into app-names. "After" lists what a PR needs to compile and test; within a stream, PRs are merged in the order of 8.4.

Built so far, as one pull request, #8439, the first shippable chunk (EP, 16 December; #8558, phase 1, closed into it):

| Part of #8439 | Rows of this table |
|---|---|
| The core, the store service and the command line | PR1 to PR8; PR15's core part (the browser order, its find and its cancel) and PR21's name code and its wallet (`Simplex.Chat.Names.Code`) |
| The apps | PR9 and PR10, taken over from #8249 and #8223; PR11, PR13, PR17 and PR23 for Android and desktop; PR12, PR14, PR18 and PR24 for iOS; PR15's app part; PR20 and PR21; the channel entry point |
| Elsewhere or not made | PR16 and PR22 are simplex.domains#75, on the page's master; PR31 and PR32 follow its merge; PR19 is not made (Q65); PR33 to PR36 give way to attach and detach after the store payment chunk (Q48) |

| PR | Title | Stream | Phase | Into | After | Continues |
|---|---|---|---|---|---|---|
| PR1 | core: names request and answer types shared by the core and the store service | S | 1 | master | | #8222 |
| PR2 | store: names handlers answer with values | S | 1 | master | | |
| PR3 | core: search a SimpleX name with its price and terms | C | 1 | app-names | | |
| PR4 | core: sign name orders with the order's account | K | 1 | app-names | PR1 | |
| PR5 | store: names requests over SMP | S | 1 | app-names | PR1, PR2, master merged into app-names | replaces #8251 |
| PR6 | core: register a SimpleX name with a code from the command line | C | 1 | app-names | PR3, PR4, PR5 | |
| PR7 | core: a registered name shown on its address or channel | C | 1 | app-names | PR6 | |
| PR8 | core: another name for an order whose name was taken, and a name removed from its address | C | 1 | app-names | PR7 | |
| PR9 | ci: SimpleX names on a local chain in the app test backend | T | 2 | app-names | PR5 for its service | #8249 |
| PR10 | core: point a test build at a dev store service | T | 2 | app-names | | #8223 |
| PR11 | android, desktop: register a SimpleX name with a code | KT | 2 | app-names | PR3, PR6, PR7 | |
| PR12 | ios: register a SimpleX name with a code | IO | 2 | app-names | PR3, PR6, PR7 | |
| PR13 | android, desktop: SimpleX names in settings and a name taken first | KT | 2 | app-names | PR8, PR11 | |
| PR14 | ios: SimpleX names in settings and a name taken first | IO | 2 | app-names | PR8, PR12 | |
| PR15 | core: pay for a SimpleX name in the browser | C | 2 | app-names | PR8 | |
| PR16 | webapp: pay for the app's name order from its link | P | 2 | simplex.domains `names` | PR15's format (1.3), simplex.domains#33 reworked (Q35) | |
| PR17 | android, desktop: pay for a SimpleX name in the browser | KT | 2 | app-names | PR13, PR15 | |
| PR18 | ios: pay for a SimpleX name in the browser | IO | 2 | app-names | PR14, PR15 | |
| PR19 | ci: a name registered with a code in each app's scripted test | T | 2 | app-names | PR9, PR10, PR11, PR12 | |
| PR20 | store: a name bought on the site moved into an app account | S | 2 | app-names | PR5 | |
| PR21 | core: move a name bought on the site into this app | C | 2 | app-names | PR15, PR20 | |
| PR22 | webapp: Open in SimpleX after a purchase on the site | P | 2 | simplex.domains `names` | PR21's link, PR16 | |
| PR23 | android, desktop: bring in a name bought on the site | KT | 2 | app-names | PR17, PR21 | |
| PR24 | ios: bring in a name bought on the site | IO | 2 | app-names | PR18, PR21 | |
| PR31 | store: the names page that pays the app's order | S | 2 | app-names | PR16 | |
| PR32 | store: the names page that opens a site name in the app | S | 2 | app-names | PR22 | |
| PR25 | store: a name order paid in a store | S | 3 | app-names | PR5 | |
| PR26 | core: a store purchase held for a name order | C | 3 | app-names | PR8, PR25 | |
| PR27 | android: pay for a SimpleX name with Google Play | KT | 3 | app-names | PR23, PR26 | |
| PR28 | ios: leave App Store purchases other than badges unfinished | IO | 3 | app-names | | #8248 |
| PR29 | ios: pay for a SimpleX name with the App Store | IO | 3 | app-names | PR24, PR26, PR28 | |
| PR30 | docs: the privacy policy states that each payment for a name is linked to the name | S | 3 | app-names | the text agreed | |
| PR33 to PR36 | Q16's record edits: store, core, android with desktop, ios | S, C, KT, IO | 2 | app-names | PR20, PR21; part 1's screens (Q48) | |
| later | the recovery release: flow 6, 1·4's I already have a key, 5·3's Look for my names | C, KT, IO | 4 | app-names | Q31 | |

32 pull requests before the recovery release, and 4 more once part 1 draws the screens of Q16's record edits. Each is tested on its own: the service PRs by the store service suites, the core PRs by core tests that record what the apps read, the app PRs on those recordings, the page PRs by the page's tests, the CI PRs by a dispatch of the app workflows, the pin PRs by names-page and names-e2e. ep closes #8251 when PR5 opens: it adds one `STC` constructor per command (1dbdb1158), the shape RS D32 replaces.

### 8.2 Graph

```mermaid
flowchart LR
  PR1 --> PR4
  PR1 --> PR2
  PR2 --> M["master merged into app-names, as #8421"]
  M --> PR5
  PR3 --> PR6
  PR4 --> PR6
  PR5 --> PR6
  PR6 --> PR7 --> PR8 --> PR15 --> PR21 --> PR26
  PR5 --> PR20 --> PR21
  PR5 --> PR25 --> PR26
  PR5 -.-> PR9
  PR7 --> PR11
  PR7 --> PR12
  PR3 --> PR11
  PR3 --> PR12
  PR8 --> PR13
  PR8 --> PR14
  PR11 --> PR13 --> PR17 --> PR23 --> PR27
  PR12 --> PR14 --> PR18 --> PR24 --> PR29
  PR15 --> PR17
  PR15 --> PR18
  PR15 -. format .-> PR16
  H["simplex.domains#33 reworked (Q35)"] -.-> PR16
  PR16 --> PR31
  PR16 --> PR22 --> PR32
  PR21 --> PR22
  PR21 --> PR23
  PR21 --> PR24
  PR26 --> PR27
  PR26 --> PR29
  PR28 --> PR29
  PR9 --> PR19
  PR10 --> PR19
  PR11 --> PR19
  PR12 --> PR19
```

Starting at once: PR1, PR3 (core), PR9, PR10, PR28, PR4 stacked on PR1's branch in the fork, and the screens' layouts with preview data in forks, as `BadgesCheckOrderLayout` and its preview (BadgesCheckOrderView.swift:25, 208-218).

### 8.3 Critical path

To the first app build that registers a name with a code: PR1 → PR2 → master merged into app-names → PR5 → PR6 → PR7 → PR11 and PR12 → PR19. PR3 runs beside PR1, PR2 and PR5; PR4 beside PR2 and PR5.

To the release of phases 1 to 3 (P7, D42), the core API stream: PR8 → PR15 → PR21 → PR26 → PR27 and PR29; beside it, PR20 before PR21, PR25 before PR26, PR28 before PR29, PR16 after simplex.domains#33's rework, PR30's text agreed, PR33 to PR36 when Q16's default stands, and the remaining page hardening merged into master before app-names is (RS D18). PR28 is released to buyers before the App Store sale (Q19).

### 8.4 Streams and shared files

D73 runs the work as two streams: the Haskell stream (S, K and C below) and the apps stream (KT, IO, P and T), the API of sections 1 and 4 fixed first. The seven groups below keep their order and their files within those two streams; one open PR each at a time; within a stream, PRs are merged in the order below, and the next one is prepared stacked in the fork. The pin PRs, PR31 and PR32, a line each, open when their page PR merges. A stream's file may be changed by another stream only as the second table states.

| Stream | PRs, in order | Files it owns |
|---|---|---|
| S, store service | PR1, PR2, PR5, PR20, PR25, PR30, PR33; PR31, PR32 | `apps/simplex-store-service/**`; `src/Simplex/Chat/StoreService.hs`; `src/Simplex/Chat/Names/Service.hs`, `Registration.hs`, `Abi.hs`; service migration lists and `store_service_schema.sql` ×2; `tests/Bots/StoreService/**`; `tests/fixtures/store-service/**`; `docs/protocol/badges-rpc*`; `PRIVACY.md`; the `apps/simplex-domains` pin |
| K, core signing | PR4 | `src/Simplex/Chat/Wallet.hs`, `Names/Sign.hs`, `tests/WalletTests.hs` |
| C, core API | PR3, PR6, PR7, PR8, PR15, PR21, PR26, PR34 | `Controller.hs`, `Library/Commands.hs`, `View.hs`, `Names/Types.hs`, `Store/Names.hs`, `Store/Wallets.hs`, `Chat.hs`, chat migrations with `chat_schema.sql` ×2 and `chat_query_plans.txt`, `bots/**`, `packages/simplex-chat-client/types/typescript/src/**`, `packages/simplex-chat-python/src/simplex_chat/types/**`, `tests/ChatTests/**`, `tests/NameResolver.hs`, `tests/fixtures/api/**` |
| KT, Android and desktop | PR11, PR13, PR17, PR23, PR27, PR35 | `apps/multiplatform/**` |
| IO, iOS | PR28, PR12, PR14, PR18, PR24, PR29, PR36 | `apps/ios/**` |
| P, names page | PR16, PR22 | simplex.domains `webapp/**` |
| T, CI and the test backend | PR10, PR9, PR19 | `scripts/ci/**`, `.github/workflows/*` |

Files two streams change, and the order of their merges:

| File | Streams | Order |
|---|---|---|
| `simplex-chat.cabal` (module lists) | S (PR1), K (PR4), C (PR6) | PR1 first; the others merge app-names and keep both lines |
| `tests/Test.hs` | S, K, C | as above |
| `src/Simplex/Chat/Names/Sign.hs` | K (PR4), C (PR15, PR21) | PR4 first; C changes it after |
| `scripts/ci/packages_release.py`, `scripts/ci/test_packages_release.py` | S (PR1), T | PR1 first |
| `docs/guide/register-simplex-name.md` | KT, IO | KT's PR of a flow first, IO's adds its screenshots |
| `src/Simplex/Chat/Controller.hs`, `Library/Commands.hs` | C, T (PR10) | PR10 before PR6, or after PR8 |
| the files of #8344, the service part of the page hardening, relative to `names-2` (GitHub, 2026-12-02): `apps/simplex-domains`, `apps/simplex-store-service/README.md`, `docs/names.md`, `Config.hs`, `Names/Abi.hs`, `Names/Orders.hs`, `Names/Signatures.hs`, `Names/View.hs` (`NRDowntime`), `Names/Worker.hs` (`intentRefused`), `Providers.hs`, `Providers/AddressProof.hs` (new), `Providers/BTCPay.hs`, `Providers/Stripe.hs`, `Service.hs`, `Store/Invoices.hs`, both migration lists and both `store_service_schema.sql`, `Web/Names/Orders.hs`, `Web/Names/Owner.hs`, `Web/Names/Registration.hs`, `Web/Server.hs`, `store_service.ini.example` ×2, `test-fixtures/btcpay/*`, `plans/2026-11-25-names-*.md`, `scripts/ci/scope-tests.sh`, `scripts/store-service/**`, `simplex-chat.cabal`, 14 files in `tests/Bots/StoreService/`, `tests/Test.hs`, 18 files in `tests/fixtures/store-service/rest-api` | S, and the hardening's rework | Q35: under its recommendation PR1 and PR2 merge into master first, and the rework is made on them |
| simplex.domains `webapp/src/flow.ts`, `api.ts`, `config.ts`, `main.ts`, `crypto/seal.ts`, `views/*`, `screens/*` | P, and simplex.domains#33 | #33's rework first (Q35); PR16 is made on it |

Recordings belong to C alone: CI runs the kotlin and ios scopes for a change in `tests/fixtures/api/**` (scripts/ci/packages_release.py:77-78), and an app PR opens after the C PR that records what its tests replay. Each new migration has one owner per list: C for the chat's, S for the service's.

### 8.5 What each stream needs first

| Stream | Needs to start | Needs to merge |
|---|---|---|
| S | nothing for PR1 | PR1 merged for PR2; PR1 and PR2 in app-names for PR5 |
| K | PR1's branch, stacked in the fork | PR1 merged |
| C | nothing for PR3; PR4's and PR5's interfaces (sections 1.2, 1.3) for PR6, stacked on their branches | PR4, PR5 merged for PR6 |
| KT, IO | sections 1.3 and 4.1, for layouts with preview data | the recordings of PR3, PR6, PR7 (PR11, PR12); of PR8 (PR13, PR14) |
| P | section 1.3's `BrowserOrder` | simplex.domains#33's rework (Q35) |
| T | nothing for PR9, PR10 | PR11, PR12 for PR19 |

Master is merged into app-names as it moves (D70), by a pull request the owner merges, as #8421; every open stream branch then merges app-names, and a migration of app-names is dated after master's latest, as #8422 dated the wallet's.

## Part 1 to revise

1. 1-people.md:131: the wallet is on app-names (2c48cea2f, f3c2b06ce), its migration `M20261207_wallet_seeds` (f3c2b06ce), not on `ep/names-wallet`.
2. R11 (1-people.md:78): "Every request about an order is signed with its account's key (D29)" becomes "Every request about an order is signed by a random request key that the account's key binds; the account's key signs only the binding and the chain intents" (RS P2, D6, D13, D14).
3. 1-people.md:147: the moved types are those of section 1.1; `SentOrder` is replaced by `SentFields` (RS D32).
4. 1-people.md:151-200, section 7: the types of 1.4's table.
5. 1-people.md:112-113, section 6: "Pay in browser: the signed order in the link" is the order, two reveals and a bound request key (RS R7); the page sends it to `POST /api/names` (Q37).
6. images/3-04-signing.svg: rows 1 and 3 ("The order", "Each read of the order's state") are signed by the request key, the order's fields within the account's binding; its notes cite R9 for the pinned chain and contracts (R10 in part 1) and R15, R16 for the 24 words (R12 in part 1).
7. images/3-03-order-states.svg: "Orders under way: the store service's find, signed by the account" becomes "signed by a request key the account binds"; the restore's "Name lookup, for the wallet" waits for Q31.
8. images/3-02-system.svg: "Restore: the names each account holds" and "the app asks the name lookup over SMP routers what each account holds" wait for Q31 (the lookup answers by name or label hash, simplexmq Protocol.hs NameQuery).
9. images/1-01-surface.svg: "Recovery key, restore ✓" in every build; restore comes in its own release (D71, P7).
10. Section 6's table, "Delivery": "Four phases ... one pull request per phase" follows Q33's answer.
11. R10 (1-people.md:77) and section 6's "What the app pins": the build pins the deployments of Q47's answer.
12. images/1-12-flow-browser.png, 4·4: Open in SimpleX opens `simplexchat:/name/order`.
