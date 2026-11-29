# Requests about names, signed on the transport layer: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Scope: the store service's HTTP API, simplexmq's secp256k1 module and the names page (simplex-chat/simplex.domains, branch `names`). The app is not changed (D18). Badge invoices are unchanged (R6). Every request the service answers today keeps its answer (R9, R11, D25).

## 1. Types

### simplexmq, `Simplex.Messaging.Crypto.Secp256k1`

```haskell
parsePublicKey :: ByteString -> Either String Secp256k1PublicKey   -- SEC1, compressed or uncompressed
compressedPublicKey :: Secp256k1PublicKey -> ByteString           -- 33 bytes

instance Encoding Secp256k1PublicKey     -- the 33 compressed bytes, as ByteString
instance StrEncoding Secp256k1PublicKey  -- base64url of the 33 bytes

-- r ‖ s, 64 bytes, low s
newtype Secp256k1Signature = Secp256k1Signature ByteString
instance Encoding Secp256k1Signature
instance StrEncoding Secp256k1Signature

verifySignature :: Secp256k1PublicKey -> ByteString -> Secp256k1Signature -> Bool   -- a 32-byte digest
```

`secp256k1_ec_pubkey_parse`, `secp256k1_ec_pubkey_serialize`, `secp256k1_ecdsa_signature_parse_compact` and `secp256k1_ecdsa_verify` of the bundled library, on its static context; they read no randomness, so the functions are pure.

### Service, `StoreService.Names.Signatures`

```haskell
data RequestKey = RKSecp256k1 Secp256k1PublicKey

data NameCommandTag
  = NCTOrder
  | NCTCodeOrder
  | NCTFind
  | NCTRead
  | NCTSelectName
  | NCTReveal
  | NCTRetry
  | NCTCancel
  | NCTUnknown Text   -- letters and digits only

data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    key :: RequestKey,
    keyScope :: [NameCommandTag],
    expires :: SystemSeconds,
    signature :: RecoverableSignature
  }
```

### Service, `StoreService.Web.Names.Requests`, the layer between the router and the handlers

```haskell
data Requester
  = RBound Address
  | RNameKey Address Word64
  | RUnsigned

-- how a route's request is signed in the form of pages loaded before the change
data OldSigning = OSOrder | OSFind | OSSelection RegistrationId | OSUnsigned
```

### Service, the handlers' payloads, without `owner`, `timestamp` and `signature`

| Request | Payload |
|---|---|
| Order by invoice | `fields`, `method`, `price`, `reveal`; `fields` read from `order.fields` |
| Order by code | `fields`, `code`, `reveal`; `fields` read from `order.fields` |
| Selection | `fields`, `reveal` |
| Reveal | `RevealRequest`, as now |
| Find, retry, cancel | none |
| Reads | the query's `seenVersion`, `wait`, `seenPaid`, `seenFull`, as now |

Each payload parses the old and the new form alike: the old form's `owner`, `timestamp` and `signature` and the new form's `binding` are read by the layer.

### Page, `api.ts`

```ts
// one request key per name code, in memory; the binding is its StrEncoding
export interface RequestKey { privateKey: Uint8Array; binding: string; expires: number }
export type Signer = () => RequestKey
```

## 2. State machines

The layer, for one request:

```
if the body or the query has "binding":
  if session missing, unknown or idle 3600 s                           -> 401 session_expired
  if binding malformed, expired, more than 86400 s ahead,
     not signed by its owner, or its scope excludes the route's tag    -> 400 bad_request
  if signature malformed or not by the binding's key                   -> 400 bad_request
  else                                                                 -> RBound owner
else by the route's OldSigning, as the handlers check today:
  OSOrder        the order message signed by order.owner               -> RNameKey owner timestamp
  OSFind         the find message signed by owner, timestamp in window -> RNameKey owner timestamp
  OSSelection    the selection message's signer recovered              -> RNameKey signer timestamp
  OSUnsigned                                                           -> RUnsigned
```

A handler, for a request about an id:

| Requester | The order's owner | Answer |
|---|---|---|
| `RBound o` | `o` | as today |
| `RBound o` | another, or the id unknown | `404 not_found` |
| `RNameKey s _` | `s` | as today |
| `RNameKey s _` | another | `400 bad_request`, as today |
| `RUnsigned` | any | as today |

`orderChecked` checks the timestamp window only for `RNameKey`, as today for new orders and selections, so an exact resend is answered at any age.

A session, in the service:

| State | Event | Next |
|---|---|---|
| absent | `POST /api/session` | live, last request now |
| live | a request of the new form, within 3600 s of the last | live, last request now |
| live | 3600 s without one | absent |
| live | `maxSessions` held, and this one among the least recently used half | absent |

The page's request key, per name code, in memory:

| State | Event | Next |
|---|---|---|
| none | the code's first request | a random key, bound for 3600 s |
| bound | a request with more than 300 s of the binding left | bound |
| bound | a request with 300 s or less left | the same key, bound again for 3600 s |

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Page
  participant R as Router
  participant L as Layer
  participant H as Handler
  P->>R: request on its path, payload with binding, headers SimpleX-Session, SimpleX-Signature
  R->>R: method, rate limit, codes only for a name invoice
  R->>L: request and body
  L->>L: session, binding, signature, scope
  L->>H: Requester and payload
  H->>H: the order's owner against the Requester
  H-->>P: the answer as today
  Note over P,L: a page loaded before the change sends the old form; the layer gives RNameKey or RUnsigned
```

```mermaid
flowchart TD
  A[order link opened] --> B{record of the order in this browser?}
  B -- yes --> C[requests signed with the record's code]
  B -- no --> D["The name code is not in this browser"]
  E[name code added] --> F{find lists its order?}
  F -- yes --> G[order recorded with the code]
  F -- no --> H[code kept without an order]
```

## 4. Protocol and API

### Session

`POST /api/session`, no body, limit `session`, 30 a minute per client: `200 {"session": S}`, `S` the `StrEncoding` of 32 random bytes.

### Binding

`smpEncode` of the binding:

```haskell
smpEncode (owner, key, EncList keyScope, roundedSeconds expires, signature)
-- Address, 20 bytes
-- RequestKey: 'S', then the Secp256k1PublicKey
-- each tag as Text
-- Int64
-- RecoverableSignature, 65 bytes
```

The name key signs `personalDigest (smpEncode (owner, key, EncList keyScope, roundedSeconds expires))`, EIP-191. The binding is sent as its `StrEncoding`: the value of `"binding"` in a JSON body, of `binding` in a read's query.

### Request signature

Headers of a request with a binding:
- `SimpleX-Session`: `S`.
- `SimpleX-Signature`: the `StrEncoding` of the request key's `Secp256k1Signature` over

```haskell
sha256Hash $ smpEncode (session, method, sha256Hash (rawPathInfo <> rawQueryString), sha256Hash body)
-- session: the 32 bytes of S; method: "GET" or "POST"; the body's exact bytes, empty for a GET
```

### Order requests

The paths, methods and payloads of today, each extended with `binding`:

| Request | Form of pages loaded before the change | New form | Tag |
|---|---|---|---|
| `POST /api/invoice`, a name | `kind`, `order` (`owner`, `fields`, `timestamp`, `signature`), `method`, `price`, `reveal` | `kind`, `binding`, `order` (`fields`), `method`, `price`, `reveal` | `order` |
| `POST /api/name/register` | `order` (`owner`, `fields`, `timestamp`, `signature`), `code`, `reveal` | `binding`, `order` (`fields`), `code`, `reveal` | `codeOrder` |
| `POST /api/registration/find` | `owner`, `timestamp`, `signature` | `binding` | `find` |
| `GET /api/registration/ID` | query `seenVersion` | query `binding`, `seenVersion` | `read` |
| `POST /api/registration/ID/name` | `fields`, `timestamp`, `signature`, `reveal` | `binding`, `fields`, `reveal` | `selectName` |
| `POST /api/registration/ID/reveal` | the reveal | the reveal, `binding` | `reveal` |
| `POST /api/registration/ID/retry` | no body | `binding` | `retry` |
| `GET /api/invoice/ID`, a name | query `wait`, `seenVersion`, `seenPaid`, `seenFull` | query `binding` and the same | `read` |
| `POST /api/invoice/ID/cancel`, a name | no body | `binding` | `cancel` |

A badge invoice's read and cancel are unchanged, a `binding` sent with them ignored.

### Refusals of the new form

| Answer | When |
|---|---|
| `401 session_expired` | `SimpleX-Session` missing, unknown or idle past 3600 s |
| `400 bad_request` | the binding or the signature refused, as section 2 states |
| `404 not_found` | the id unknown, or its order owned by another than the binding's owner, alike |

The old form's refusals are unchanged.

## 5. Database

Unchanged. Sessions are in memory; a restart ends them, and the page asks for a new one.

## 6. Changes by module

### Pull request 1, simplex-chat: the layer

| Module | Change |
|---|---|
| `Web/Names/Requests.hs`, new | `Requester` without `RBound`, `OldSigning`, `requester`: the order, find and selection checks of today, moved from the handlers. |
| `Web/Names/Orders.hs` | `InvoiceOrder` and `CodeOrder` read `order.fields`; `nameInvoiceHandler` and `codeOrderHandler` compose the layer and their controllers; `answerOrder` without `checkSigner`; `orderChecked` takes the requester's timestamp. |
| `Web/Names/Owner.hs` | Find and the selection compose the layer; the selection's payload without `timestamp` and `signature`. |
| `Web/Names/Registration.hs`, `Web/Server.hs` | The read, reveal, retry and cancel take `RUnsigned` from the layer. |
| `Names/Orders.hs` | `SentOrder`, `SignedFields`, `orderRequest`, `checkSigner`, `checkTimestamp` kept, used by the layer. |

The exported handlers keep their types, so no test changes.

### Pull request 2, simplexmq

Section 1's functions, instances and type, with tests against libsecp256k1's own vectors.

### Pull request 3, simplex-chat #8376: the new form

| Module | Change |
|---|---|
| `Names/Signatures.hs` | Section 1's types; their `Encoding` and `StrEncoding`; `bindingMessage`, `requestDigest`, `verifyBinding`. |
| `Web/Http.hs` | `heSessions :: TVar (Map ByteString UTCTime)`; `newSession`; `liveSession`, which checks and touches in one transaction; `maxSessions` 32768, reclaimed as `reclaim` reclaims buckets; `sessionLimit`. |
| `Web/Names/Requests.hs` | `RBound`; the new form, section 2. |
| `Web/Names.hs` | `POST /api/session`. |
| `Web/Names/*.hs`, `Web/Server.hs` | The owner checked for `RBound`, section 2. |
| `Names/View.hs`, `Web/Names/Orders.hs` | `NRSessionExpired`, `401`. |
| `docs/names.md`, `README.md` | The session, the binding, the signature, both forms and their refusals. |
| `apps/simplex-domains` | The page's head, then its merged commit. |
| `cabal.project`, `scripts/nix/sha256map.nix` | simplexmq's commit of pull request 2. |

### Pull request 4, simplex.domains: the page

| File | Change |
|---|---|
| `src/crypto/wallet.ts` | The binding's bytes, its `StrEncoding`, the request digest, the 64-byte signature. |
| `src/api.ts` | `RequestKey`, `Signer`; the page's session, asked once a load and again after `session_expired`; every order request in the new form with its signer; `session_expired` among the refusals; one more send after `session_expired` or a clock change. |
| `src/flow.ts` | `orderSigner(code)`; orders, selections and find without the name key's messages. |
| `src/views/order.ts`, `src/screens/order.ts` | A link without a record shows the existing screen "The name code is not in this browser" before any read; `adoptSibling`, `nextOrder` and `replaceOlder` removed, as such a link is no longer read. |
| `src/views/codes.ts`, `src/views/names.ts`, `src/screens/names.ts` | A name code whose find lists no order is kept, in Your names' existing row for a code without an order (Q11). |
| `src/views/checkout.ts`, `search.ts`, `names.ts` | Each order's requests with its record's signer. |
| `dev/mock.ts`, `dev/mock/service.ts` | Both forms, as the service takes them. |
| `README.md` | The order requests' forms. |

## 7. Tests

| Rule | Test |
|---|---|
| R9, R11 | Pull request 1: the existing tests, unchanged. Pull request 3: the existing tests of the old form, unchanged; the page's existing contract cases, which send the old form, unchanged in `names-e2e`. |
| R10 | Page: a browser with records saved by the current page reads, polls and cancels its orders in the new form. |
| R1 | Service: each order request in the new form; one by another owner's binding and one for an unknown id answer the same `404`. Page: e2e, every order request of a purchase in the new form. |
| R2 | Service: a session refused after 3600 s without a request, kept by one at 3599 s; an unknown session `401`. Page: unit, `session_expired` gets a new session and sends once more. |
| R3 | Page: unit, one key per code, never shared, bound again with 300 s left. |
| R4 | Service: a binding refused when expired, more than 86400 s ahead, signed by another key or malformed; a signature refused when by another key, or when the session, method, path, query or body differs. Vectors: the service records `vectors-requests.json`, a binding's bytes, its EIP-191 digest and signature, and a request's digest and signature; the page reproduces them. |
| R8 | Service: an empty scope allows all; a scope without the route's tag refuses; an unknown tag allows nothing. |
| R6 | Service: a badge invoice read and cancelled as before. |

## 8. Order of work

```mermaid
flowchart LR
  A["1 simplex-chat: the layer"] --> C["3 simplex-chat #8376: the new form"]
  B["2 simplexmq: key parsing, verification"] --> C
  D["4 simplex.domains: the page"] --> C
```

1. Pull request 1, against master: merged and deployed alone; nothing changes for anyone.
2. Pull request 2, simplexmq.
3. Pull request 3, #8376, on pull request 1, pinned to pull request 2 and to the page's head; titled `DO NOT MERGE` until pull request 2 merges.
4. Pull request 4, against `names`, merged first; #8376 then pins its merged commit and merges. The image builds the page from the submodule, so the page and the service deploy together, and pages loaded before keep the old form.
