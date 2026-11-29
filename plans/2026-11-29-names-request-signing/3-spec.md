# Requests about names, signed on the transport layer: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md); the work follows each recommendation until it is answered.

Scope: the store service's HTTP API and the names page (simplex-chat/simplex.domains, branch `names`). Badge invoices are unchanged (R6).

## 1. Types

Service, `StoreService.Names.Signatures`:

```haskell
-- SEC1 compressed: 33 bytes, the first 0x02 or 0x03
newtype Secp256k1Key = Secp256k1Key ByteString

data RequestKey = RKSecp256k1 {publicKey :: Secp256k1Key}

data NameCommandTag
  = NCTOrder
  | NCTCodeOrder
  | NCTFind
  | NCTRead
  | NCTSelectName
  | NCTReveal
  | NCTRetry
  | NCTCancel
  | NCTUnknown Text

data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    key :: RequestKey,
    keyScope :: [NameCommandTag],
    expires :: SystemSeconds,
    signature :: RecoverableSignature
  }

data NameRequest c = NameRequest {binding :: RequestKeyBinding, command :: c}

bindingDigest :: Word64 -> Address -> RequestKeyBinding -> ByteString
requestDigest :: Text -> Method -> ByteString -> LB.ByteString -> ByteString
```

Service, the commands, one record per route (Q8):

```haskell
-- StoreService.Names.Orders; SentFields as now
data OrderRequest = OrderRequest {orOwner :: Address, orFields :: OrderFields}
orderFields :: SentFields -> Either OrderRefusal OrderFields

-- StoreService.Web.Names.Orders
data InvoiceOrder = InvoiceOrder {fields :: SentFields, method :: ServicePaymentMethod, price :: Word32, reveal :: RevealRequest}
data CodeOrder = CodeOrder {fields :: SentFields, code :: Text, reveal :: RevealRequest}

-- StoreService.Web.Names.Owner
data Selection = Selection {fields :: SentFields, reveal :: RevealRequest}

-- StoreService.Web.Names.Registration
newtype RegistrationRead = RegistrationRead {seenVersion :: Maybe Int64}

-- StoreService.Web.Server
data InvoiceRead = InvoiceRead {wait :: Maybe Text, seenVersion :: Maybe Int64, seenPaid :: Maybe Text, seenFull :: Maybe Bool}

-- find, retry and cancel: the empty object
data NoFields = NoFields
```

Removed: `SignedFields`, `SentOrder`, `SignedOrderFields`, `orderRequest`, `signedFields`, `checkSigner`, `checkTimestamp`, `FindRequest`, `SelectionRequest`, `orderMessage`, `findMessage`, `selectionMessage`, `personalDigest`.

Service, `StoreService.Names.View`: `NameRefusal` gains `NRSessionExpired`, encoded `session_expired`.

Service, `StoreService.Web.Http`: `HttpEnv` gains `heSessions :: TVar (Map Text UTCTime)`, each live session with its last request.

Page, `api.ts`:

```ts
export interface KeyBinding {
  owner: string
  key: { type: "secp256k1"; publicKey: string }
  keyScope: string[]
  expires: number
  signature: string
}
export interface RequestKey { privateKey: Uint8Array; binding: KeyBinding }
// the request key of one name code, bound again when its binding nears its expiry
export type Signer = () => RequestKey
```

## 2. State machines

A page session, in the service:

| State | Request with it | Next |
|---|---|---|
| absent | `POST /api/session` | live, last request now |
| live | any order request, within 3600 s of the last | live, last request now |
| live | none for 3600 s | absent |
| live | the map holds `maxSessions` and this one is among the least recently used half | absent |

A binding, in the service, judged at each request:

```
if key type unknown or key not 33 bytes 0x02/0x03       -> bad_request
if expires <= now                                       -> bad_request
if expires > now + maxBindingSeconds                    -> bad_request   (Q5)
if recover(signature, bindingDigest) /= owner           -> bad_request
if keyScope nonempty and route's tag notElem keyScope   -> bad_request
else                                                    -> the owner is verified
```

The page's request key, per name code, in memory:

| State | Event | Next |
|---|---|---|
| none | first order request of the code | bound: a random key, its binding expiring in 3600 s |
| bound | a request with more than 300 s left | bound |
| bound | a request with 300 s or less left | bound again: the same key, a new binding expiring in 3600 s |
| bound | page closed | none |

## 3. Flows

A request about an order, on the page:

```mermaid
sequenceDiagram
  participant P as Names page
  participant W as Store service
  P->>W: POST /api/session (first order request of the page)
  W-->>P: {"session"}
  Note over P: per name code: random request key, binding signed by the name key
  P->>W: POST path, body {binding, command}, headers SimpleX-Session, SimpleX-Signature
  W->>W: session live, touched
  W->>W: body parsed, binding checked, signature recovered to the binding's key, scope
  W->>W: id looked up, its order's owner = the binding's owner
  W-->>P: the answer as before
  alt 401 session_expired
    P->>W: POST /api/session, then the request once more
  else 400 bad_request after the clock moved
    P->>W: the request once more, bound and signed at the service's clock
  end
```

The checks of one request, in order:

```mermaid
flowchart TD
  A[route and method] --> B[rate limit]
  B --> C[body within the route's cap]
  C --> D{session live?}
  D -- no --> E[401 session_expired]
  D -- yes --> F{NameRequest of the route's command?}
  F -- no --> G[400 bad_request]
  F -- yes --> H{binding valid, scope allows the route?}
  H -- no --> G
  H -- yes --> I{signature by the binding's key?}
  I -- no --> G
  I -- yes --> J{id known and owned by the binding's owner?}
  J -- no --> K[404 not_found]
  J -- yes --> L[handler, as before]
```

An order link on the page (Q3):

```mermaid
flowchart TD
  A[order link opened] --> B{record of the order in this browser?}
  B -- yes --> R[read, signed by the record's code]
  B -- no --> C[find with each held name code]
  C --> D{a code lists the order?}
  D -- yes --> E[record made from the code] --> R
  D -- no --> F["The name code is not in this browser"]
```

## 4. Protocol and API

### Session

`POST /api/session`, no body, limit `session` 30 a minute per client: `200 {"session": S}`, `S` 32 random bytes in base64url without padding, 43 characters.

### Request signature

Headers of every order request:
- `SimpleX-Session`: `S`.
- `SimpleX-Signature`: the request key's recoverable secp256k1 signature, `0x` and 130 lowercase hex digits, `r ‖ s ‖ v`, `v` 27 or 28, low `s`, as `RecoverableSignature` parses it.

Signed digest: SHA-256 of the UTF-8 text

```
SimpleX names request v1\n<S>\n<method>\n<path>\n<hex SHA-256 of the body bytes>
```

`<path>` is the request's raw path, without the query (`rawPathInfo`); the hex is 64 lowercase digits.

### Binding

EIP-712, domain `SimplexNameRequests`, version `1`, the deployment's chain id, verifying contract `[chain] sponsor` (Q6), type

```
RequestKey(string keyType,bytes publicKey,string[] keyScope,uint256 expires)
```

with `keyType` `secp256k1`, `publicKey` the 33 bytes, `keyScope` the tags, `expires` Unix seconds. JSON:

```json
{"owner": "0x…", "key": {"type": "secp256k1", "publicKey": "0x02…"}, "keyScope": [], "expires": 1795000000, "signature": "0x…"}
```

`owner` in any case, as find takes it. Tags: `order`, `codeOrder`, `find`, `read`, `selectName`, `reveal`, `retry`, `cancel`; any other string is kept and allows nothing. `maxBindingSeconds` is 86400 (Q5); the page binds for 3600.

### Order requests

Every body is `{"binding": B, "command": C}`; `POST /api/invoice` keeps its `"kind": "name"` beside them.

| Request | Path | Tag | `command` | Cap | Limit |
|---|---|---|---|---|---|
| Order by invoice | `POST /api/invoice` | `order` | `fields`, `method`, `price`, `reveal` | 16384 | create, checkout |
| Order by code | `POST /api/name/register` | `codeOrder` | `fields`, `code`, `reveal` | 16384 | code |
| Find | `POST /api/registration/find` | `find` | `{}` | 8192 | find |
| Read a registration | `POST /api/registration/ID`, was `GET` | `read` | `seenVersion`, optional | 8192 | read |
| Select a name | `POST /api/registration/ID/name` | `selectName` | `fields`, `reveal` | 16384 | create |
| Reveal | `POST /api/registration/ID/reveal` | `reveal` | the reveal as now | 8192 | read |
| Retry | `POST /api/registration/ID/retry` | `retry` | `{}` | 8192 | create |
| Read a name invoice | `POST /api/invoice/ID`, was `GET` | `read` | `wait`, `seenVersion`, `seenPaid`, `seenFull`, optional | 8192 | read |
| Cancel a name invoice | `POST /api/invoice/ID/cancel` | `cancel` | `{}` | 8192 | create |

`fields` is the order's fields as now: `labelHash`, `length`, `duration`, `commitment`, `sealed`, `terms`. Orders, selections and find carry no `owner`, `timestamp` or `signature` of their own: the owner is the binding's.

`GET /api/invoice/ID` of a name invoice answers `404 not_found`; of a badge invoice, as now. `POST /api/invoice/ID/cancel` of a badge invoice, as now, its body unread.

### Refusals

| Answer | When |
|---|---|
| `401 session_expired` | `SimpleX-Session` missing, unknown or idle past 3600 s |
| `400 bad_request` | `SimpleX-Signature` missing or malformed; the body not a `NameRequest` of the route's command; the binding refused; the signature not by the binding's key |
| `404 not_found` | the id unknown, or its order's owner not the binding's owner, alike; a name invoice read or cancelled unsigned |

A name invoice's cancel answers `404 not_found` before `not_open` and `funded`, so its state is told only to its owner.

## 5. Database

Unchanged. Sessions are in memory; a restart ends them, and the page asks for a new one.

## 6. Changes by module

### Store service, simplex-chat

| Module | Change |
|---|---|
| `Names/Signatures.hs` | The types of section 1; `bindingDigest` with `hashTypedData`; `requestDigest`; `verifyBinding`, the checks of section 2; the JSON of section 4. The order, find and selection messages and `personalDigest` removed. |
| `Names/Orders.hs` | `OrderRequest` without timestamp and signature; `orderFields`; the signed types and checks of section 1 removed; `signedRequestSeconds` kept for the reveal's deadline. |
| `Names/View.hs` | `NRSessionExpired`. |
| `Web/Http.hs` | `heSessions`; `newSession`; `liveSession`, which checks and touches in one transaction; `maxSessions` 32768, reclaimed as `reclaim` reclaims buckets; `sessionLimit`. |
| `Web/Names/Orders.hs` | `signedRequest :: J.FromJSON c => OrdersEnv -> HttpEnv -> NameCommandTag -> Request -> LB.ByteString -> IO (Either NameRefusal (Address, c))`, the checks of section 3; `sessionHandler`; `nameInvoiceHandler` and `codeOrderHandler` on `signedRequest`; `answerOrder` without `checkSigner`; `orderChecked` without the timestamp; `refusalResponse` with 401. |
| `Web/Names/Registration.hs` | The read, reveal and retry on `signedRequest`, the owner checked against `nrOwner`. |
| `Web/Names/Owner.hs` | Find and the selection on `signedRequest`. |
| `Web/Names.hs` | `POST /api/session`; the registration read `POST`; `HttpEnv` passed to the handlers that sign. |
| `Web/Server.hs` | `POST /api/invoice/ID` reads a name invoice signed; `GET` of a name invoice `404`; the name invoice's cancel signed first; `readNameInvoice` and `samePayment` take the command's values in place of the query. |
| `docs/names.md`, `README.md` | The order requests, the session, the binding and the refusals; scenarios 3.1, 3.3, 3.6 and 3.7. |
| `tests/Bots/StoreService/NamesPageService.hs` | `GET /control/invoice/ID` and `GET /control/registration/ID`, the views unsigned, as the mock answers them. |
| `scripts/store-service/dev/contract-run.sh` | Exclusions updated to the page's cases. |
| `apps/simplex-domains` | Pinned to the page's head, then to its merged commit. |

### Names page, simplex.domains

| File | Change |
|---|---|
| `src/crypto/registration.ts` | `requestKeyDigest`, the binding's EIP-712 digest. |
| `src/crypto/wallet.ts` | `requestDigest` in place of `personalDigest`. |
| `src/api.ts` | `KeyBinding`, `RequestKey`, `Signer`; the page's session, asked once and again after `session_expired`; `signed`, which builds the body, signs it, sends it and sends it once more after `session_expired` or after a clock change; every order request takes a `Signer`; `session_expired` among the refusals; the order's types without owner, timestamp and signature. |
| `src/flow.ts` | `orderSigner(code)`, a request key per code in memory; `orderRequest` and `selectName` without the message signatures; find with the code's signer; `orderOfCodes`, find with each held code; `createdAtOf` removed with its only caller. |
| `src/views/order.ts` | The record, or `orderOfCodes`, before any read; the no-code screen otherwise; reads, polls, cancels, retries and reveals with the record's signer; `adoptSibling`, `nextOrder` and `replaceOlder` removed, as a link without a record is no longer read. |
| `src/screens/order.ts` | The event `no-code` and the screen `status:no-code`, the existing screen "The name code is not in this browser". |
| `src/views/checkout.ts`, `search.ts`, `names.ts` | Each order's reads with its record's signer. |
| `dev/mock.ts`, `dev/mock/service.ts` | The session, the binding and the signature checked as section 4 states; the owner checked; `GET /control/invoice/ID` and `GET /control/registration/ID` for the tests. |
| `README.md` | The API's order requests and the mock's controls. |

## 7. Tests

| Rule | Test |
|---|---|
| R1 | Service: each of the nine order requests unsigned, or by a binding of another owner, answers as section 4 states; an unknown id answers as another owner's. Page: e2e, every order request of a purchase is signed, none refused; an order's link in a browser without its code sends no order request and shows the no-code screen. |
| R2 | Service: a session is refused after 3600 s without a request and kept by a request at 3599 s; an unknown session is `401`; a restart's sessions are gone. Page: unit, a `401 session_expired` gets a new session and sends once more. |
| R3 | Page: unit, one request key per code, never shared, a new binding at 300 s left. |
| R4 | Service: the binding refused when expired, more than 86400 s ahead, signed by another key, of an unknown key type or a malformed key; the request refused when signed by another key, or when its session, method, path or body differs from what was signed. Shared vectors: the service records `vectors-requests.json`, the binding's digest and signature and the request's digest and signature; the page reproduces them. |
| R5 | The reveal's tests, unchanged. |
| R6 | Service: a badge invoice is read and cancelled unsigned, as before. |
| R8 | Service: an empty scope allows all; a scope without the route's tag refuses; an unknown tag allows nothing and is kept, as its digest shows. |

The existing order, owner, reveal and registration tests send their requests signed; their assertions stay.

## 8. Order of work

```mermaid
flowchart LR
  A["simplex.domains PR: page and mock"] --> B["simplex-chat #8376: service, pinned to the page's head"]
  B --> C["page PR merged into names"]
  C --> D["#8376 pinned to the merged commit, merged"]
```

1. The page PR in simplex-chat/simplex.domains, against `names`: its unit tests, e2e and screens run against its mock in its CI.
2. simplex-chat/simplex-chat#8376, against master: the service, its tests and docs, the submodule at the page PR's head, so `names-e2e` runs the page against the service.
3. The page PR merges first; #8376 then pins the merged commit and merges. The page and the service are deployed together, as the image builds the page from the submodule.
