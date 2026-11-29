# Requests about names, signed on the transport layer

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

This work is done before names in the apps (D10); the app's requests to the store service follow it.

## 1. Problem

The names page and the SimpleX app make requests about the same name orders: the page over HTTPS, the app over SMP. Each request must come from the holder of the name's key, be bound to the channel it arrives on, be signed by a key that serves requests only, and carry the same data on both channels.

Why a separate key signs requests: the name key controls the name on the chain. The page now signs its order requests with the name key itself, as EIP-191 personal messages. A key that signs requests signs what a request contains, and request authentication bound to a channel means signing values the service chooses: a session value, an order's id. With the name key, every such signature would be a signature by the name's address over a message the service chose, valid wherever a personal message from that address is accepted, outside SimpleX too. So the name key signs only data the client builds and checks: the chain intents it registers with, and the binding of a request key. Requests are signed by the request key, which can do nothing but make requests about its own order. The binding gives the service each request's tie to the name key, without any signature of the name key over what the service chooses.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A person with a name code, on the names page | Reads, pays, retries and reveals their order; an order's id gives nobody else anything |
| U2 | A person in the SimpleX app | Makes the same requests over SMP, with the name's account of the device's key |
| U3 | A person who opens an order in another browser, or on a restored device | Makes requests with the name's key alone, with no step to register the browser or the device |

## 3. Principles and rules

Principles:

| | Principle |
|---|---|
| P1 | A request is signed outside its data, on the transport layer, and the signature is bound to the channel's session (D1). |
| P2 | The name key signs only data the client builds; it never signs a value the service supplies, and never a request (D4, D6, D7, D12). |
| P3 | Holding a name's key is enough to make requests for its order (D5, D6). |
| P4 | The page and the app send the same request data (D9). |

Rules:

| | Rule |
|---|---|
| R1 (P1) | Every request the page makes about a name order is signed: read, poll, cancel, retry, reveal, choosing another name and find; once the unsigned forms are removed, an order's id alone gives nothing (D1, D9, D25). |
| R2 (P1) | The page's session is a value the service issues; it expires 1 hour after its last request, and every request extends it; the app's session is the connection of its service request (D1, D17). |
| R3 (P2, P3) | A request key is random and ephemeral: made when needed and held in memory only, secp256k1 on the page and Ed25519 in the app; it is never shared between names, and the service stores none (D4, D5, D11, D13). |
| R4 (P2, P3) | The name key's binding of the request key, with an expiry, goes inside every request, which the request key signs whole; the service checks that it recovers to the order's owner and has not expired, and keeps no request keys (D7, D8, D13, D14). |
| R7 (P3) | The app lets the page pay its order by handing it a request key in the link it opens, bound by the name key for reading and paying the order, for 2 hours or more (D11, D15, D16). |
| R8 (P2) | A binding names the commands its key may make; an empty list allows all; a scope is written out in full, never computed by filtering; a command tag this service does not know is kept, and allows nothing here (D15). |
| R9 | Pages opened before the new service is deployed keep working with it (D25, D27). |
| R10 | What browsers store now works with the new page (D27). |
| R11 | Orders in flight keep working (D27). |
| R5 | The service verifies the chain signatures, the registration intent and the terms acceptance, before it relays them (D2). |
| R6 | Badge invoices stay as they are (D3). |

## 4. System design

```mermaid
flowchart LR
  subgraph PageSide["Names page"]
    PN["Name key, from the name code"] -- "binds, with an expiry" --> PR["Random request key, secp256k1"]
  end
  subgraph AppSide["SimpleX app"]
    AN["Name key, from the device's key"] -- "binds, with an expiry" --> AR["Random request key, Ed25519"]
  end
  AppSide -- "Pay in browser: a bound request key in the link" --> PageSide
  subgraph Service["Store service"]
    PV["Page check: session, request key, binding"]
    SV["SMP check: connection, request key, binding"]
    H["Names handlers: the owner verified"]
    PV --> H
    SV --> H
  end
  Chain["Names contracts"]
  PR -- "HTTPS: data, and headers signed over the session" --> PV
  AR -- "SMP service request: data, signed with the connection's binding" --> SV
  H -- "chain signatures verified, then relayed" --> Chain
```

| Choice | Taken | Other options and their cost |
|---|---|---|
| Where a request's signature is | On the transport layer, outside the data, bound to the session (D1) | Inside the data with a timestamp: the signature holds on any channel, and each data type carries its own signing fields. |
| Which key signs requests | A random ephemeral key, bound by the name key with an expiry, so a leaked one ends with its binding (D4, D13) | The name key: it would sign values the service chooses. A key derived from the name key: each new binding of it revives a copy that leaked earlier. |
| How the service relates the request key to the name | The name key's binding, in every request (D7, D8) | Computing the request public key from the name's public key: secp256k1 in simplexmq's request signature, and a request key that gives away the name key. The binding sent once: the service keeps keys, and a new browser or device needs a step. |
| The app's request key | Ed25519, the key simplexmq's service requests sign with (D4) | secp256k1: a change to simplexmq's request signature, and a curve that fails four of SafeCurves' criteria. |
| Badge invoices | Unchanged (D3) | Signed: a change to badge-only code. |

## 5. Core types

```haskell
-- a random request key: secp256k1 on the page, Ed25519 in the app
data RequestKey = RKSecp256k1 Secp256k1PublicKey | RKEd25519 C.PublicKeyEd25519

-- the name key's EIP-712 signature of a request key; the same type on both channels
data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    key :: RequestKey,
    keyScope :: [NameCommandTag], -- [] allows every command
    expires :: SystemSeconds, -- seconds since the Unix epoch
    signature :: RecoverableSignature
  }

-- a tag this service does not know is kept, and allows nothing here
data NameCommandTag = NCTOrder | NCTRead | ... | NCTUnknown Text

-- every request about a name, the same on both channels: the page's body, the app's payload
data NameRequest = NameRequest
  { binding :: RequestKeyBinding,
    command :: NameCommand
  }

-- order, read, poll, cancel, retry, reveal, choosing another name, find; no signature, timestamp or owner inside
data NameCommand
  = NCOrder {fields :: SentFields, reveal :: RevealRequest}
  | NCRead {registrationId :: RegistrationId}
  | ...

-- what each channel's check gives the names handlers
data VerifiedRequest = VerifiedRequest {owner :: Address, command :: NameCommand}
```

Where each channel puts the session and the signature; both sign the whole `NameRequest`, the binding and the key inside it included:

| | Session | Request | Signature |
|---|---|---|---|
| Page, HTTPS | Header `SimpleX-Session`: the value `POST /api/session` returns | The body, `NameRequest`; reads and polls become `POST`, each command at its own path | Header `SimpleX-Signature`: the request key's signature over `"SimpleX names request v1" ‖ session ‖ method ‖ path ‖ SHA-256(body)` |
| App, SMP | The connection of the service request | The payload of a names command, `NameRequest` | simplexmq's `RequestSignature` over the connection's binding and the payload, as it is |

The service then checks the same on both channels: the key that signed is the binding's key, the binding recovers to the order's owner, and it has not expired.

The type names are illustrative; part 3 fixes them.
