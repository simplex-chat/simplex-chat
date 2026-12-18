# Names: registrations without old records

Repositories: simplex-chat/simplex-chat, apps/simplex-store-service; simplex-chat/simplex.domains, webapp.
Branches: `ab/names-without-old-records` in both.
Base: `master`; `names` of simplex.domains.
Contracts: simplex-network/ens-contracts 6e035ada, unchanged.

A name bought in the web store starts without old records.

## Data of a registration

| Form | `data` of the registration |
|---|---|
| cleared | `clearRecords(node)`, then `setText` per link |
| plain | `setText` per link |

`data` is hashed in the commitment and signed in `RegisterName`.

| Order | Form |
|---|---|
| made by the page of this plan | cleared |
| made by an earlier page, or from the apps | the form its commitment was made of |

## Form of an order

The form is found by the order's commitment; the requests and the tables are unchanged.

```mermaid
flowchart LR
  reveal["label, secret, links, owner, duration"] --> cleared["cleared form"]
  reveal --> plain["plain form"]
  cleared -->|"makeCommitment = the order's commitment"| used["form of the order"]
  plain -->|"otherwise"| used
  used --> check["reveal check:<br>commitment, RegisterName"]
  used --> register["registerWithCredit"]
```

```mermaid
sequenceDiagram
  participant P as Names page
  participant W as Web API
  participant K as Names worker
  participant S as SimplexSponsor
  P->>P: commitment and RegisterName of the cleared form
  P->>W: order with commitment and reveal
  W->>W: form of the order's commitment, RegisterName signer recovered over it
  W-->>P: view
  K->>K: form of the order's commitment, stored intent checked over it
  K->>S: registerWithCredit(registration, disputeDays, nonce, deadline, sig)
```

A reveal whose label, secret and links make the order's commitment in neither form is refused as before: the plain form is compared, and `bad_request` is answered.

## Types

```
StoreService.Names.Registration
  Registration
    rClearRecords       Bool
  recordCalls           clearRecords(bytes32) first when rClearRecords

StoreService.Names.Reveal
  intentOf              config, owner, duration, commitment, dispute days, reveal
  registrationOf        config, owner, duration, commitment, reveal
                        the cleared form when its commitment is the given one, else the plain form

webapp/src/crypto/registration.ts
  Registration
    clearRecords        boolean
  recordCalls           clearRecords(bytes32) first when clearRecords

webapp/src/flow.ts
  orderRequest          the cleared form
  committedForm         the plain form when its commitment is the order's, else the cleared form
  openOrder, revealFor  committedForm

webapp/dev/mock/service.ts
  registrationTuple     the form of the order's commitment, as the service
```

## Tests

| Test | Module |
|---|---|
| the hash of the `registerWithCredit` calldata of the cleared form, as viem 2.57.5 encodes it | NameRegistrationTests |
| the `RegisterName` digest and commitment of the cleared form, as viem 2.57.5 computes them, recorded as the vector `registerNameCleared` | NamesSignatureTests |
| a reveal of the cleared form stored; one whose intent is signed over the plain form refused, with the acceptance of the order's commitment | NamesRevealTests |
| a registration of the cleared form sent with `clearRecords` first; one of the plain form sent as before | NamesWorkerTests |
| `recordCalls` and the commitment of both forms, against viem | webapp test/crypto.test.ts |
| a new order in the cleared form; an order of the plain form opened and revealed in it | webapp test/flow.test.ts |
| a registration of each form on chain, by the name's record version; an order of the plain form accepted, revealed again and registered | webapp e2e/contract.spec.ts |
| the page's commitment and digest equal the recorded vector | webapp test/contract/vectors.test.ts |

## Deployment

1. The service of this plan.
2. The page of this plan; `apps/simplex-domains` pinned to its merge commit in a later pull request, with the recorded vector `order` and its messages in the cleared form.

The service of this plan serves the earlier page; new orders of the page of this plan are accepted only by the service of this plan. After step 2, an earlier service fails the stored orders of the cleared form at their relay or register, so it is not deployed again before they are completed. An earlier page, also one still open in a tab, does not reopen an order of the cleared form by its code; a registration it signs for such an order is refused with `bad_request`.
