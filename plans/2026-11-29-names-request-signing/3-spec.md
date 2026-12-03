# Requests about names, signed on the transport layer: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

Scope: the store service's HTTP API and the names page (simplex-chat/simplex.domains, branch `names`). The app and simplexmq are not changed (D18, D30). Badge invoices are unchanged (R6). Every request the service answers today keeps its path, payload and answer (R9, R11, D25), except:
- a reveal with a malformed body for an unknown id is answered 400 in place of 404 (D40);
- the badge RPC's `getBadgeInvoice`, which no client sends, takes the payment method as its text form (D42);
- every per-client limit counts one network, with higher values (D43).

## 1. Types

### Pull request 1: the legacy layer (D31)

- `LegacyOrderRequest`: master's `OrderRequest`, renamed in place, fields unchanged: `orOwner`, `orFields`, `orTimestamp`, `orSignature`.
- `OrderFields`: unchanged.
- `legacyNameInvoiceHandler`, `legacyCodeOrderHandler` (`Web/Names/Orders.hs`), `legacyFindHandler`, `legacySelectNameHandler` (`Web/Names/Owner.hs`), each with the old handler's signature, directly before the handler it calls. Each reads its legacy body, checks the format, the name key's signature and the timestamp, answers every refusal, and calls its handler with the verified owner.
- A selection's signature names no owner: the layer gives the signing address, and the handler compares it with the order's owner.
- The handlers take the owner `Address`, `OrderFields` and their request's plain values, and return `Answer`; pull request 2 adds to the handlers that read an order a comparison of its owner with the request's (D41).
- `existingOrder`, `overdueOrdersMet`, `placeOrder`, `placeCodeOrder`, `selectName` take the address and the `OrderFields`.

### Pull request 2: the new form (D32)

`StoreService.Names.Signatures`:

```haskell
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
    key :: C.PublicKeyEd25519,
    keyScope :: [NameCommandTag],
    expires :: SystemSeconds,
    signature :: RecoverableSignature
  }
```

`StoreService.Web.Names`, with `Requester` in `StoreService.Web.Names.Orders`:

```haskell
-- the page's body, and the payload of a names command over SMP
data NameRequest = NameRequest
  { binding :: RequestKeyBinding,
    command :: NameCommand
  }

data NameCommand
  = NCOrder {order :: SentFields, method :: ServicePaymentMethod, price :: Word32, reveal :: RevealRequest}
  | NCCodeOrder {order :: SentFields, code :: Text, reveal :: RevealRequest}
  | NCFind
  | NCReadRegistration {registrationId :: RegistrationId, seenVersion :: Maybe Int64}
  | NCReadInvoice {invoiceId :: InvoiceId, wait :: Maybe Text, seenVersion :: Maybe Int64, seenPaid :: Maybe Text, seenFull :: Maybe Bool}
  | NCSelectName {registrationId :: RegistrationId, order :: SentFields, reveal :: RevealRequest}
  | NCReveal {registrationId :: RegistrationId, reveal :: RevealRequest}
  | NCRetry {registrationId :: RegistrationId}
  | NCCancel {invoiceId :: InvoiceId}

data Requester = RBound Address | RUnsigned
```

`NameRequest` and `NameCommand` derive their JSON, the binding's from its `StrEncoding` and a payment method's from its `TextEncoding` (D42). An order's `SentFields` is checked into `OrderFields` by today's format checks, with today's refusals (`signedFields`).

### Page, `api.ts`

```ts
// one Ed25519 request key per name code and binding, in memory with its expiry; the binding is its StrEncoding
export interface RequestKey { privateKey: Uint8Array; binding: string }
export type Signer = () => RequestKey
```

## 2. State machines

The layer, for a request of the new form:

```
the route's rate limit, before the body is read                      -> 429 rate_limited
if the session is missing, unknown or idle 3600 s                    -> 401 session_expired
if the body is not a NameRequest within 16384 bytes,
   its binding malformed included                                    -> 400 bad_request
the command's rate limit                                             -> 429 rate_limited
if the binding is expired, more than 86400 s ahead,
   not signed by its owner, or its scope excludes the command        -> 400 bad_request
if the signature is malformed or not by the binding's key            -> 400 bad_request
else                                                                 -> the binding's owner, and the command
```

A handler, for a command about an id:

| Requester | The order's owner | Answer |
|---|---|---|
| `RBound o` | `o` | as today |
| `RBound o` | another, or the id unknown | `404 not_found` |
| `RUnsigned` (a legacy read, reveal, retry or cancel) | any | as today |

The selection takes the signer's address and its answer for another owner's order: `400 bad_request` from the legacy layer, as today, and `404 not_found` from the new form.

A session, in the service:

| State | Event | Next |
|---|---|---|
| absent | `POST /api/session` | live, last request now |
| live | a request of the new form within 3600 s of the last | live, last request now |
| live | 3600 s without one | absent |
| live | `maxSessions` held, and this one among the least recently used half | absent |

The page's request key, per name code, in memory:

| State | Event | Next |
|---|---|---|
| none | the code's first request | a random Ed25519 key, bound for 3600 s |
| bound | a request with more than 300 s and at most 86400 s of the binding left, by the service's clock | bound |
| bound | a request with 300 s or less left, or more than 86400 s after a clock change | a new random Ed25519 key, bound for 3600 s |

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Page
  participant R as Router
  participant L as Layer
  participant H as Handler
  P->>R: POST /api/session (once a load)
  R-->>P: {"session"}
  P->>R: POST /api/names, NameRequest, headers SimpleX-Session, SimpleX-Signature
  R->>L: request and body
  L->>L: the route's rate limit, session, parse, the command's rate limit, binding, signature
  L->>H: Requester and the command
  H->>H: the order's owner against the Requester
  H-->>P: the answer as today
  Note over P,H: a page loaded before the change sends today's requests on today's paths; the legacy layer gives the signer's address or RUnsigned
```

```mermaid
flowchart TD
  A[order link opened] --> B{record of the order in this browser?}
  B -- yes --> C[requests signed with the record's code]
  B -- no --> D["The name code is not in this browser"]
  D --> E
  E[name code added] --> F{find lists an order it opens?}
  F -- yes --> G[every order it opens recorded with the code; each older invoice leads to the order after it]
  G --> I{the link's order among them?}
  I -- yes --> C
  I -- no --> J[the order the code restores]
  F -- no --> H["No order was found for this name code"]
```

## 4. Protocol and API

### Session

`POST /api/session`, no body, limit `session` 50 a minute per client network: `200 {"session": S}`, `S` the `StrEncoding` of 32 random bytes.

Every per-client limit counts the requests of one IPv4 /24 or IPv6 /48 network (D43).

### The new form

`POST /api/names`, the body the JSON of `NameRequest`:

```json
{"binding": "<StrEncoding of the binding>", "command": {"type": "order", "order": {…}, "method": "btc", "price": 10000, "reveal": {…}}}
```

`command` is tagged by `type`: `order`, `codeOrder`, `find`, `readRegistration`, `readInvoice`, `selectName`, `reveal`, `retry`, `cancel`. Each command takes today's rate limit of its route: `order` the create and checkout limits, `codeOrder` code, `find` find, the reads and `reveal` read, `selectName`, `retry` and `cancel` create. A read with `seenVersion` holds as today's long poll. A read's `wait` is an invoice status, `open`, `paid` or `expired`, parsed with its `TextEncoding` (D42); another value refuses the request.

Headers:
- `SimpleX-Session`: `S`.
- `SimpleX-Signature`: the `StrEncoding` of the request key's Ed25519 signature of `"SimpleX names request" <> smpEncode (session, "POST", rawPathInfo, Large body)`, the body's exact bytes (D36).

### Binding

```haskell
smpEncode (owner, key, EncList keyScope, roundedSeconds expires, signature)
-- Address, 20 bytes; C.PublicKeyEd25519, its X.509 encoding as ByteString; each tag as Text; Int64; RecoverableSignature, 65 bytes
```

The name key signs, as an EIP-191 message, `"SimpleX names binding" <> smpEncode (owner, key, EncList keyScope, roundedSeconds expires)`, the binding's received bytes before its signature (D37). The binding is sent as its `StrEncoding`. Tags are `order`, `codeOrder`, `find`, `read` (both reads), `selectName`, `reveal`, `retry` and `cancel`; any other letters-and-digits tag is kept and allows nothing. `maxBindingSeconds` is 86400; the page binds for 3600.

### Refusals of the new form

| Answer | When |
|---|---|
| `429 rate_limited` | over the route's 240 requests a minute per client network, before the body is read, or over the command's own limit |
| `401 session_expired` | the session missing, unknown or idle past 3600 s |
| `400 bad_request` | the request, the binding or the signature refused, as section 2 states |
| `404 not_found` | the id unknown, or its order owned by another than the request's owner, alike |

Today's requests keep their paths, payloads and refusals.

## 5. Database

Unchanged. Sessions are in memory; a restart ends them, and the page asks for a new one.

## 6. Changes by module

### Pull request 1, simplex-chat: the legacy layer

As section 1 states. Answers that change, as the layer's checks come first:
- an order, a code order or a selection signed more than 600 s ago is refused, a repeat included;
- a code order signed by another key is refused before its code is read;
- a selection with an unreadable or stale signature is refused before its order is read;
- with `codes_only` on, a malformed name invoice gets `400 bad_request` before `403 codes_only`.

### Pull request 2, simplex-chat #8376: the new form

An answer that changes, as the legacy reveal's body is read before its order: a reveal of an unknown id with a malformed or oversized body is answered `400 bad_request`, not `404 not_found`.

| Module | Change |
|---|---|
| `Names/Signatures.hs` | `NameCommandTag`, `RequestKeyBinding` and their encodings, the binding's JSON from its `StrEncoding`; `checkBinding`, which gives the binding's owner; `requestMessage`. |
| `Names/Orders.hs` | `sentFields`, the format checks of `signedFields` without the timestamp and signature. |
| `Web/Http.hs` | `heSessions :: TVar (Map ByteString UTCTime)`; `newSession`; `liveSession`, which checks and touches in one transaction; `maxSessions` 32768, reclaimed by `reclaim`, now taking the limit, the liveness and the order; `sessionLimit`, `namesLimit`; `requestToken`, the token of a limit for the client's network, which `limitedWith` uses; the limits' values of D43. |
| `Web/Names.hs` | `NameRequest`, `NameCommand` and their derived JSON; `nameRequest`, the layer of section 2; `sessionHandler`. |
| `Web/Server.hs` | `POST /api/session` and `POST /api/names`, beside `/api/invoice`; `namesHandler`, the dispatch of a command to its handler; the invoice read and cancel take a `Requester`. |
| `Web/Names/Registration.hs`, `Web/Names/Owner.hs` | The handlers of the registration read, reveal and retry take a `Requester`; the selection takes the signer's address and its answer for another owner's order; `legacyRegistrationHandler` and `legacyRevealHandler` read the old request before them. |
| `Names/View.hs`, `Web/Names/Orders.hs` | `NRSessionExpired`, `401`; `Requester`, `ownedBy`, `ownedRegistration`. |
| `src/Simplex/Chat/PaymentService/Types.hs`, `docs/protocol/badges-rpc.md`, `docs/protocol/badges-rpc.schema.json` | A payment method's JSON is its text form, the badge RPC's `paymentVia` included (D42). |
| `docs/contributing/CODE.md` | Standard encodings for every instance (D42). |
| `docs/names.md`, `README.md` | The session, the new form, the binding and the refusals, beside today's requests. |
| `apps/simplex-domains` | The page's head, then its merged commit. |

### Pull request 3, simplex.domains: the page

| File | Change |
|---|---|
| `src/crypto/wallet.ts` | The binding's bytes and their `StrEncoding`; the request's signed bytes; the Ed25519 request key, from `@noble/curves/ed25519`. |
| `src/api.ts` | `RequestKey`, `Signer`, `NameCommand`; the page's session, asked once a load and again after `session_expired`, a refused session request taken as the network failing; every order request a `NameRequest` to `/api/names` with its signer; `session_expired` among the refusals; one more send after `session_expired`, or after `bad_request` when the clock changed meanwhile. |
| `src/flow.ts` | `signerOf(code)`, a new key with every binding; orders, selections and find without the name key's messages; `addOrder` records every order the code opens, an older invoice replaced by the next order recorded, and gives the link's order when it is one of them. |
| `src/views/order.ts`, `src/screens/order.ts` | A link without a record shows the existing screen "The name code is not in this browser" before any read, whose button passes the link's reference to Check your code, and opens the order once another tab records it; `adoptSibling`, `nextOrder` and `replaceOlder` removed, as such a link is no longer read. |
| `src/views/checkout.ts`, `search.ts`, `names.ts` | Each order's requests with its record's signer. |
| `dev/mock.ts`, `dev/mock/service.ts` | The new form, checked in the service's order, and today's requests, as the service takes them. |
| `README.md` | The new form. |

## 7. Tests

| Rule | Test |
|---|---|
| R9, R11 | Pull request 1: the tests of today's requests, changed only for its two answers. Pull request 2: the same tests, unchanged but for that reveal's answer and the limits of D43; the page's existing contract cases in `names-e2e`, their assertions unchanged, with today's requests built by test helpers. |
| R10 | Page: e2e, a checkout and an order kept as the page before this change keeps them: the checkout's order is built anew, and the order is read and cancelled in the new form. |
| R1 | Service: each command of the new form; one by another owner's binding and one for an unknown id answer the same `404`, a selection included. Page: e2e, every order request of a purchase in the new form. |
| R2 | Service: a session refused after 3600 s without a request, kept by one at 3599 s; an unknown session `401`. Page: unit, `session_expired` gets a new session and sends once more. |
| R3 | Page: unit, a new key with every binding, none shared between codes, bound again with 300 s left. |
| R4 | Service: a binding refused when expired, more than 86400 s ahead, signed by another key or malformed; a signature refused when by another key, or when the session, path or body differs. Vectors: the service records `vectors-requests.json`, a binding's bytes, its EIP-191 digest and signature, and a request's signed bytes and Ed25519 signature; the page reproduces them. |
| R8 | Service: an empty scope allows all; a scope without the command's tag refuses; an unknown tag allows nothing. |
| R6 | Service: a badge invoice read and cancelled as before; in the new form, any binding's read or cancel of it answers `404`. |
| D43 | Service: addresses of one IPv4 /24 or IPv6 /48 share a limit, an IPv4-mapped address its IPv4 network's; another network's do not. |

## 8. Order of work

```mermaid
flowchart LR
  A["1 simplex-chat #8379: the legacy layer"] --> B["2 simplex-chat #8376: the new form"]
  C["3 simplex.domains: the page"] --> B
```

1. Pull request 1, #8379, against master: merged and deployed alone.
2. Pull request 2, #8376, on pull request 1, its submodule at the page's head.
3. Pull request 3, against `names`, merged first; #8376 then pins its merged commit and merges. The image builds the page from the submodule, so the page and the service deploy together, and pages loaded before keep today's requests.
