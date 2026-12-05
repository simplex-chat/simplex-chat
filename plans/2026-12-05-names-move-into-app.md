# Moving a name bought on simplex.domains into the app

## 1. Problem

A person bought `dynamism.simplex` on simplex.domains. The name's record opens their SimpleX address, set on the site. The name is owned by the address of its name code.

In the app, the person can only type the name on their profile by hand (Your SimpleX address → Get SimpleX name (BETA) → Set SimpleX name). The name then stays with the name code: the device's recovery key does not control it, and the app does not show it as the person's name.

## 2. Story

U3 of [the names-in-app plan](2026-11-26-names-in-app/1-people.md), without record edits:

1. The person enters the name code in the app.
2. The app moves the name to a new account of the device's wallet.
3. The app sets the name on the person's address.

Condition: the name's record opens the person's address.

## 3. Screens

The screens of flow 4 ([images/1-05-flow-site.png](2026-11-26-names-in-app/images/1-05-flow-site.png)), without 3·0.

```mermaid
flowchart LR
  A["Your SimpleX address:<br>Get SimpleX name (BETA)"] --> W["Your SimpleX name:<br>I have a code<br>I already have a name"]
  W -- "I already have a name" --> H["Set SimpleX name<br>(by hand, unchanged)"]
  W -- "I have a code" --> C["2·1 Enter your code"]
  C -- "Continue" --> B["3·1 Bring in a name"]
  B -- "Move into this app,<br>no recovery key yet" --> K["1·4 Set up your recovery key<br>1·4a Your key is created"]
  K --> M["3·2 Moving"]
  B -- "Move into this app" --> M
  M --> D["3·3 The name is in your app"]
  D -- "Close" --> A2["Your SimpleX address:<br>the name"]
```

| Screen | Content |
|---|---|
| Your SimpleX name | One name for your public channel and contact address.<br>Primary: I have a code.<br>Text button: I already have a name. |
| 2·1 Enter your code | The code field with Paste.<br>Below it, green: Name code of dynamism.simplex.<br>Primary: Continue. |
| 3·1 Bring in a name | Rows: Name code (masked, ✓), Name, Until, Opens.<br>Note: Moved into this app, it is controlled by your recovery key, and its name code can no longer be used for it.<br>Checkbox: I accept the SimpleX Names Conditions of Use.<br>Primary: Move into this app. |
| 1·4 Set up your recovery key | Shown on Move into this app when the device has no recovery key ([images/1-02-flow-store.png](2026-11-26-names-in-app/images/1-02-flow-store.png)).<br>Your names are on a public blockchain, and this key on this device controls them. SimpleX does not hold this key.<br>Primary: Create a new key.<br>I already have a key belongs to the recovery release and is not shown. |
| 1·4a Your key is created | A sheet: It's on this device and controls your names. Save it now, or later from your name's screen.<br>The words masked; Show shows them, Hide masks them; the copy icon copies them.<br>Primary: Continue, then the move as from 3·1. |
| 3·2 Moving | Steps: Released, Moving, Shown.<br>Note: The name is moved from its name code to this app on this device, at no charge.<br>Row: Until.<br>Primary: Close. |
| 3·3 The name is in your app | dynamism.simplex is yours, controlled by your recovery key. Its name code can no longer be used for it.<br>Steps: Released, Moved, Shown, all done.<br>Note: The name is shown on Alice's address now.<br>Row: Until.<br>Primary: Close.<br>Text button, until the words were shown once: Save your key, which opens 1·4a. |

3·1 when the record does not open the profile's address:

- Opens: Another address, in red.
- Note: Set your address on the name at simplex.domains first.
- Text button: Edit links on simplex.domains, which opens https://simplex.domains/ in the browser.
- Move into this app: off.

Refusals, as an alert on 2·1:

| Condition | Text |
|---|---|
| Not a name code | This is not a name code. |
| No registered name of the code | This code has no registered name. |
| The service refuses the move | The name was not moved: \<reason\>. |

## 4. Sequence

```mermaid
sequenceDiagram
  participant A as App
  participant C as Core
  participant R as SMP router, names resolver
  participant S as Store service
  participant E as Names contracts
  A->>C: APIGetCodeName code
  C->>C: the code's wallet: entropy, seed, key, address
  C->>S: STCNameRequest NCFind, bound by the code's key
  S-->>C: STPNameOrders
  C->>C: the sealed fields opened with the code's seed: the label
  C->>R: name lookup
  R-->>C: owner, contact link, expiry
  C-->>A: CRCodeName: name, until, opens
  A->>C: APIMoveName code termsHash
  C->>C: a new account of the wallet
  C->>S: STCGetNameMove labelHash, from, to
  S->>E: ownerOf, nonces, offers, the policy's nonces and terms
  S-->>C: STPNameMoveToSign
  C->>C: release signed by the code's key<br>acceptance and claim signed by the account's key
  C->>S: STCMoveName NameMove
  S-->>C: STPNameMoved stage
  C-->>A: CRNameMove: moving
  loop core's worker
    S->>E: approveWithSig, then accept…TermsForClaimWithSig, then claimWithSig
    C->>S: STCMoveName, the same move
    S-->>C: STPNameMoved stage
  end
  C->>R: name lookup: owner is the account, contact link is the address
  C->>C: APISetUserDomain the name
  C-->>A: CEvtNameMoveChanged: shown
```

## 5. Chain intents

Contracts: simplex-network/ens-contracts ebf7698, branch `simplex`.

| Intent | Function | Typed data | Domain | Signer |
|---|---|---|---|---|
| release | `approveWithSig` (BaseRegistrarImplementation.sol:430) | `ApproveName(address from,address to,uint256 tokenId,bytes ephemeralPubKey,bytes1 viewTag,uint256 nonce,uint256 deadline)` | `SimplexNames`, version 1, the registrar | from: the code's address |
| acceptance | `acceptGeneralTermsForClaimWithSig` or `acceptCommunityTermsForClaimWithSig` (SimplexNamePolicy.sol:322, 361) | `AcceptGeneralTermsForClaim(uint256 tokenId,address from,uint256 offer,bytes32 termsHash,uint256 nonce,uint256 deadline)`, community alike | `SimplexNamePolicy`, version 1, the name policy | to: the account's address |
| claim | `claimWithSig` (BaseRegistrarImplementation.sol:525) | `ClaimName(address from,address to,uint256 tokenId,uint256 offer,uint256 nonce,uint256 deadline)` | `SimplexNames`, version 1, the registrar | to: the account's address |

Values:

- `tokenId`: the label hash.
- `ephemeralPubKey`: empty; `viewTag`: 0.
- `offer`: `offers(tokenId) + 1`.
- release nonce: registrar `nonces(from)`; claim nonce: registrar `nonces(to)`; acceptance nonce: policy `nonces(to)`.
- `deadline`: the service's time plus 3600 seconds, for all three.

Order on chain: release, acceptance, claim; each is mined before the next is sent.

The build pins the chain and the two contracts (`namesDeployments` in `ChatConfig`); the core signs for a pinned deployment only.

## 6. Types

`Simplex.Chat.Names.Move`, in the chat library, used by the core and the service:

```haskell
data MoveToSign = MoveToSign
  { fromNonce :: Word64,
    toNonce :: Word64,
    offer :: Word64,
    policyNonce :: Word64,
    terms :: TermsOfName,
    deadline :: SystemSeconds
  }

data TermsOfName = TermsOfName
  { community :: Bool,
    link :: Text,
    termsHash :: Hex32,
    text :: Text
  }

data NameMove = NameMove
  { labelHash :: Hex32,
    from :: Address,
    to :: Address,
    offer :: Word64,
    deadline :: SystemSeconds,
    release :: ChainIntent,
    acceptance :: ChainIntent,
    claim :: ChainIntent
  }

data ChainIntent = ChainIntent
  { nonce :: Word64,
    signature :: RecoverableSignature
  }

data NameMoveStage
  = NMSReleasing
  | NMSAccepting
  | NMSClaiming
  | NMSMoved
  | NMSRefused {reason :: Text}
```

`Simplex.Chat.Names.Code`: the name code (`SN` and 30 Crockford base32 characters: 16 bytes of entropy and a 22-bit checksum), its wallet (BIP-39 seed of the entropy, key at m/44'/60'/0'/0/0), and the sealed fields opened with its seed (AES-GCM, key HMAC-SHA256(seed, "simplex.domains sealed")), as simplex.domains `webapp/src/crypto/code.ts`, `wallet.ts` and `seal.ts`. `tests/Bots/StoreService/WebUIMock.hs` moves its parser and wallet here.

These service types move to the chat library, and their service modules re-export them:

- `NameRequest`, `NameCommand`: `StoreService.Web.Names` (Web/Names.hs:79, 84).
- `RequestKeyBinding`, `NameCommandTag`: `StoreService.Names.Signatures` (Signatures.hs:130, 170).
- `FoundOrder`: `StoreService.Web.Names.Owner` (Owner.hs:55).

## 7. Store service

The move's three intents are sent in the request's body, as the record edits are. The request is unsigned; the contracts check the signer of each intent.

SMP commands:

| Command | Answer | Handler |
|---|---|---|
| `STCNameRequest {nameRequest}` with `NCFind` | `STPNameOrders {orders}` | `findHandler` (Web/Names/Owner.hs:80) |
| `STCNameRequest` with another command | `STPNameRefused bad_request` | |
| `STCGetNameMove {labelHash, from, to}` | `STPNameMoveToSign {toSign}` | new: chain reads |
| `STCMoveName {move}` | `STPNameMoved {stage}` | new: relay |

`STCMoveName` with a move already stored for its label hash, `to` and `offer` answers that move's stage.

The relay, `StoreService.Names.Moves`, as `StoreService.Names.Records` relays the record edits: a row per move, sent by the service's `Sender`, followed to a deep block, and judged.

Table `sx_badge_service_name_moves`:

- `name_move_id`
- `label_hash`
- `from_address`
- `to_address`
- `offer`
- `deadline`
- `release_nonce`
- `release_signature`
- `acceptance_nonce`
- `acceptance_signature`
- `claim_nonce`
- `claim_signature`
- `community`
- `terms_hash`
- `stage`
- `tx_hash`
- `refusal`
- `created_at`
- `updated_at`

```mermaid
stateDiagram-v2
  [*] --> releasing: STCMoveName stored
  releasing --> accepting: approveWithSig mined
  accepting --> claiming: accept…ForClaimWithSig mined
  claiming --> moved: claimWithSig mined
  releasing --> refused: reverted or deadline passed
  accepting --> refused: reverted or deadline passed
  claiming --> refused: reverted or deadline passed
```

## 8. Core

Commands:

| Command | CLI | Response |
|---|---|---|
| `APIGetCodeName {userId, code}` | `/_name owner <userId> <code>` | `CRCodeName {user, codeName}` |
| `APIMoveName {userId, code, termsHash}` | `/_name move <userId> <code> <termsHash>` | `CRNameMove {user, nameMove}` |
| `APIGetNameMoves {userId}` | `/_name moves <userId>` | `CRNameMoves {user, nameMoves}` |

Event: `CEvtNameMoveChanged {user, nameMove}`.

`CodeName`:

- `simplexDomain`
- `expiresAt`
- `opens`: `COThisAddress`, `COAnotherLink`, `CONothing`

The code is sent with `log: false` and is obfuscated in the apps' command log, as `apiRedeemBadgeCode`.

Table `name_moves`:

- `name_move_id`
- `user_id`
- `wallet_account_id`
- `simplex_domain`
- `name_move`: the JSON of `NameMove`
- `stage`: `moving`, `moved`, `shown`, `refused`
- `refusal`
- `created_at`
- `updated_at`

```mermaid
stateDiagram-v2
  [*] --> moving: STPNameMoved releasing, accepting or claiming
  moving --> moved: STPNameMoved moved
  moved --> shown: lookup names the account and the address<br>APISetUserDomain
  moving --> refused: STPNameMoved refused
```

The worker runs per profile while a move is `moving` or `moved`: it sends the stored `STCMoveName` every `nameMoveReadInterval` (10 seconds) and records each change. It starts at chat start and at `APIMoveName`.

## 9. Apps

Android and desktop, in `views/names/`: the screens of section 3 and their API in `model/SimpleXAPI.kt`.

iOS: a later pull request.

## 10. Tests

| Test | Checks | Where |
|---|---|---|
| store service | the three intents sent in order on FakeEthNode, one answer per stored move, a refusal on a revert | tests/Bots/StoreService |
| core | a name code finds its name, the move is recorded, the lookup's new owner sets the name on the address; recordings `names/move-*.json` | tests/Bots/StoreService/GroupIntegrationTests.hs |
| code and seal | the page's vectors: a code's entropy, address and opened fields | tests |
| apps | the screens on the recordings; snapshot scenes of 2·1, 3·1, 3·2, 3·3 | apps/multiplatform desktopTest |
| local run | a name bought with a name code on a local chain, moved in the Android app and shown on the address; screenshots of each screen | the pull request's page |

## 11. Files

| Area | Files |
|---|---|
| types | `src/Simplex/Chat/Names/Move.hs`, `Code.hs` (new), `src/Simplex/Chat/StoreService.hs` |
| service | `apps/simplex-store-service/src/StoreService/Service.hs`, `Names/Moves.hs` (new), `Names/Signatures.hs`, `Names/Contracts.hs`, store migrations |
| core | `src/Simplex/Chat/Controller.hs`, `Library/Commands.hs`, `View.hs`, `Store/Names.hs` (new), chat migrations |
| apps | `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/names/*.kt` (new), `model/SimpleXAPI.kt`, `views/usersettings/UserAddressView.kt`, `strings.xml` |
| docs | `docs/guide/register-simplex-name.md`, `bots/api/*`, the generated types |
