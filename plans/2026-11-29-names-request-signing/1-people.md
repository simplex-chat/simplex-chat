# Requests about names, signed on the transport layer

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). The specification, part 3, follows once this part is approved.

This work is done before names in the apps (D10); the app's requests to the store service follow it.

## 1. Problem

The names page and the SimpleX app make requests about the same name orders: the page over HTTPS, the app over SMP. Each request must come from the holder of the name's key, be bound to the channel it arrives on, be signed by a key that serves requests only, and carry the same data on both channels.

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
| P2 | The name key signs only data the client builds; it never signs a value the service supplies (D4, D6, D7). |
| P3 | Holding a name's key is enough to make requests for its order (D5, D6). |
| P4 | The page and the app send the same request data (D9). |

Rules:

| | Rule |
|---|---|
| R1 (P1) | Every request about a name order is signed: read, poll, cancel, retry, reveal, choosing another name and find; an order's id alone gives nothing (D1, D9). |
| R2 (P1) | The page's session is a value the service issues, with an expiry; the app's session is the connection of its service request (D1). |
| R3 (P2, P3) | A request key is derived from its name key: secp256k1 on the page, Ed25519 in the app; each name has its own request keys (D4, D5). |
| R4 (P2, P3) | The name key's binding of the request key goes with every request; the service checks that it recovers to the order's owner, and keeps no request keys (D7, D8). |
| R5 | The service verifies the chain signatures, the registration intent and the terms acceptance, before it relays them (D2). |
| R6 | Badge invoices stay as they are (D3). |

## 4. System design

```mermaid
flowchart LR
  subgraph PageSide["Names page"]
    PN["Name key, from the name code"] -- "derives, binds" --> PR["Request key, secp256k1"]
  end
  subgraph AppSide["SimpleX app"]
    AN["Name key, from the device's key"] -- "derives, binds" --> AR["Request key, Ed25519"]
  end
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
| Which key signs requests | A request key derived from the name key (D4, D5) | The name key: it would sign values the service supplies. A key unrelated to the name: holding the name's key would not be enough. |
| How the service relates the request key to the name | The name key's binding, in every request (D7, D8) | Computing the request public key from the name's public key: secp256k1 in simplexmq's request signature, and a request key that gives away the name key. The binding sent once: the service keeps keys, and a new browser or device needs a step. |
| The app's request key | Ed25519, the key simplexmq's service requests sign with (D4) | secp256k1: a change to simplexmq's request signature, and a curve that fails four of SafeCurves' criteria. |
| Badge invoices | Unchanged (D3) | Signed: a change to badge-only code. |

## 5. Core types

```haskell
data KeyScheme = KSSecp256k1 | KSEd25519

-- the name key's EIP-712 signature of the request key, in every request
data RequestKeyBinding = RequestKeyBinding
  { owner :: Address,
    scheme :: KeyScheme,
    key :: ByteString,
    signature :: RecoverableSignature
  }

-- what each channel's check gives the names handlers
data VerifiedRequest = VerifiedRequest {owner :: Address, requestKey :: ByteString}

-- the app's envelope: the binding beside the badges' purchase key
data StoreServiceRequest = StoreServiceRequest
  { version :: VersionStoreService,
    purchaseKey :: Maybe C.PublicKeyEd25519,
    keyBinding :: Maybe RequestKeyBinding,
    request :: StoreServiceCommand
  }
```

The request data of the page and the app, one set of types, with no signature, timestamp or owner inside: the order's fields (`SentFields`), the reveal (`RevealRequest`), choosing another name, and read, poll, cancel, retry and find by the order or the owner the binding names.

The type names are illustrative; part 3 fixes them.
