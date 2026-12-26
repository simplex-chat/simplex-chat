# Web domains as SimpleX addresses

Part 1 of the plan, for people.
Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

A business known by its web domain is reached in SimpleX only through a link,
or through a second name such as `acme.simplex`, which may belong to someone else.
Its customers know `acme.com`.

| Party | Today | With web domains |
|---|---|---|
| Business holding `acme.com` | Reached only through a link or a second name | Reached at `@acme.com`, with control proven in DNS |
| Person contacting a business | Finds the address on a website or in a message, and trusts the link | Types the domain they know; the app connects only to the address the domain's holder registered, confirmed by both operators |
| Buyer of a domain | The previous holder's address would stay | The record passes to the buyer on proof of DNS control, after the waiting period |
| Operators, SimpleX Chat and Flux | One operator assigning domains would be trusted alone | Both confirm; each can refuse; confirmations are public on chain |
| SimpleX Chat | A business adopts SimpleX only with a second brand | Businesses come with the names they already publish |

## 2. Announcement

Social post 1:

> Your customers already know your web domain. Now it can be your SimpleX address too:
> publish one DNS record, and people reach you at @yourcompany.com in SimpleX Chat.
> Two independent operators check it daily; the app connects only while both confirm it.
>
> simplex.domains

Social post 2:

> Web domains in SimpleX Chat: type @acme.com and connect to Acme, as with acme.simplex.
>
> • Control is proven by a DNS TXT record in which no account is named.
>
> • SimpleX Chat and Flux each confirm it daily; the name is resolved only while both do.
>
> • A change of address or owner is public for up to 14 days before it is applied.
>
> 50 USD a year, as a .simplex name.
>
> simplex.domains

Blog post fragment:

> **Your domain is your SimpleX address**
>
> SimpleX Chat now resolves web domains.
> A person who types `@acme.com` or `#acme.com` in the app is connected to the address
> that the holder of `acme.com` registered, as with a `.simplex` name.
> A business no longer needs a second name to be found,
> and its customers no longer have to trust a link found on a website: they use the domain they already know.
>
> Control of the domain is the proof.
> The holder publishes a `TXT` record under `_simplex.acme.com`; a token of the registration is published in it,
> and no account is named.
> Two operators, SimpleX Chat and Flux, check it independently and again every day.
> The name is resolved only while both confirm it, and either of them can refuse.
> The app then connects only when the address's own profile claims the same name.
>
> A change of address or owner is public before it is applied:
> after a waiting period chosen by the owner, from 5 minutes to 14 days.
> A first registration is applied after at least 24 hours,
> and a new holder of the domain obtains the record after the waiting period, and no sooner than 24 hours.
>
> A web domain costs what a `.simplex` name costs, 50 USD a year,
> and has subdomains such as `support.acme.com` with the limits of `.simplex` subnames.
> Domains are registered in the store at simplex.domains and in the dApp at app.simplex.domains.

## 3. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A person, in the app | Types `@acme.com` or `#acme.com` and connects, as with a `.simplex` name |
| U2 | A person connecting to `@acme.com` | Reaches the address that the holder of `acme.com` registered |
| U3 | A domain holder, in the store or the dApp | Registers the domain by publishing one `TXT` record and paying the yearly fee |
| U4 | A record's owner | Chooses the waiting period of the record's changes |
| U5 | A person who acquires a registered domain | Obtains its record by proving control of the DNS |
| U6 | A record's owner | Gives separate addresses to parts of the business, as `@support.acme.com` |
| U7 | A record's owner | Transfers the record to another account, without a DNS change |

## 4. Product surface

| App, connect (U1, U2) | App, name not verified (R6) |
|---|---|
| ![Connect to @acme.com](images/1-01-app-connect.svg) | ![acme.com is not verified](images/1-02-not-verified.svg) |

| Store and dApp, register (U3, U4) | Store and dApp, pending changes (U4 to U7) |
|---|---|
| ![Register acme.com](images/1-03-register.svg) | ![Pending changes of acme.com](images/1-04-pending.svg) |

## 5. Flows

| Story | Steps |
|---|---|
| U3 Registration | Domain, SimpleX address and waiting period → the domain holder publishes the `TXT` record → both oracles confirm → payment → the name is resolved after at least 24 hours (Q5) |
| U4, U6 Owner's change | The owner requests a change of links, subdomains or period → the change is pending, shown with its date, cancellable by the owner → it is applied after the waiting period |
| U5 Takeover | As below |
| U7 Transfer | The owner offers the record to an account → the recipient claims it → the change of owner is applied after the waiting period |

Takeover (U5):

```mermaid
sequenceDiagram
  participant H as New domain holder
  participant S as Store or dApp
  participant D as DNS
  participant O as Both oracles
  participant W as WebDomains
  participant C as Current owner
  H->>S: domain, SimpleX address
  S-->>H: TXT record with a new token
  H->>D: publish the new token
  S->>O: confirm the new token
  O-->>S: confirmations
  S->>W: takeover request, payment (Q7)
  S-->>C: pending takeover, shown with its date (Q11)
  Note over W: the current record's resolution until then: Q3
  W->>W: after the current owner's period, and at least 24 hours
  Note over W: the record passes to the new holder
```

Connection (U1, U2):

```mermaid
sequenceDiagram
  participant P as Person
  participant A as App
  participant R as Names router
  P->>A: @acme.com
  A->>R: lookup, through an SMP proxy
  R-->>A: links of acme.com, or not verified
  A-->>P: Acme's profile, which claims acme.com, or "acme.com is not verified"
```

## 6. Principles and rules

| | Principle |
|---|---|
| P1 | Control is proven in DNS: a record is created, or passes to a new owner without the owner's offer, only on proof of control of the domain's DNS. |
| P2 | No operator decides alone: a record is resolved only while both oracles, SimpleX Chat and Flux, confirm it; either can refuse or withdraw its confirmation. |
| P3 | A record without both current confirmations is not resolved. |
| P4 | A change of a record's links, subdomains, period or owner is public before it is applied. |
| P5 | Like a `.simplex` name: looked up, checked and shown as one; the TLD is the only distinction. |
| P6 | No account is named in DNS. |
| P7 | Oracles receive no owner's IP address: the store service relays each confirmation request. |
| Scope | The app and the registration; verification in browsers is a later plan; internationalised domains are outside this plan. |

| | Rule |
|---|---|
| R1 (U1, U2 · P5) | `@acme.com` and `#acme.com` are looked up through the names routers; the app connects only when the address's profile claims the name. |
| R2 (U3 · P1) | Only a registrable domain by the Public Suffix List is accepted: `acme.com`, `acme.co.uk`. |
| R3 (U3, U5, U7 · P1, P6) | Control is proven by a `TXT` record holding the registration's token; a transfer to another account is made without a DNS change. |
| R4 (U2, U5 · P2) | Both oracles check every record daily; a confirmation counts for 3 days. |
| R6 (U2 · P3) | Without both current confirmations, the app shows the name as not verified and does not connect. |
| R7 (U3 to U7 · P4) | A change of links, subdomains, period or owner is applied after the owner's waiting period, 5 minutes to 14 days; a change of the period, after the current one.<br>A first registration is applied after at least 24 hours; a takeover, after the current owner's period and at least 24 hours; both confirmed throughout.<br>A registration or takeover ends without effect when a confirmation is lost; an owner's change, when the owner cancels it.<br>At most one change is pending at a time. |
| R13 (U6 · P4) | The record's owner adds subdomains such as `support.acme.com`, each with its own address and no `TXT` record, with the limits of `.simplex` subnames; they are verified with their domain. |
| R16 (U3 · P7) | The store page and the dApp request confirmations through the store service, which sends each request over SMP to each operator's SMP server and its oracle. |
| R17 (U3 · P5) | A web domain costs the yearly price of a `.simplex` name, from the same price list; the minimum length of `.simplex` labels does not apply. |
| R18 (U7 · P5) | A web domain and a `.simplex` name are independent records: owned, priced and transferred separately; a transfer is an offer and a claim, as for `.simplex` names. |
| R19 (U3 · P5) | A web domain expires, is held in a grace period and is renewed as a `.simplex` name is. |

Numbers left out belong to rules, conflicts, decisions and questions of the draft, merged, removed or answered.

Who can do what:

| Who | Can | Cannot |
|---|---|---|
| A record's owner | change links, subdomains and period; transfer; cancel its own pending change | apply a change before its waiting period |
| A domain holder | register the domain; obtain its record after the waiting period | obtain it sooner than 24 hours |
| Each oracle | refuse or withdraw its confirmation | have a record resolved alone |
| The admin Safe of SimpleX Chat | set each oracle's key and, as for the `.simplex` contracts, upgrade the contract | |
| The store service | relay confirmation requests and signed transactions | change a record without the signature of its owner or, at a takeover, of the new holder |
| Anyone | read each record and its owner account on chain | |

Where principles meet:

| | Principles | Resolution |
|---|---|---|
| C1 | P1 × P4 | A new domain holder waits the current owner's period, up to 14 days; P4 is applied. |
| C2 | P1 × P2 | DNS control is necessary, not sufficient: an oracle can refuse. |
| C5 | P6 × the public registry | Each owner account is public in the registry, as for `.simplex` names; P6 applies to DNS. |
| C8 | P5 × one claim per profile | A profile claims one name, so `acme.simplex` and `acme.com` cannot share an address; profiles with several names are a separate feature. |
| C9 | P1, P2 × the contract's administration | Each oracle's key is set, and the contract can be upgraded, by the admin Safe of SimpleX Chat (D21); P1 and P2 are applied within the contract. |

## 7. System design

```mermaid
flowchart LR
  SP["Store page"] --> S["Store service"]
  DA["dApp"] --> S
  DA --> W["WebDomains contract"]
  S --> W
  S -- "SMP" --> XS["SMP server of SimpleX Chat"] --> XO["SimpleX oracle"]
  S -- "SMP" --> FS["SMP server of Flux"] --> FO["Flux oracle"]
  XO --> D["DNS"]
  FO --> D
  XO --> W
  FO --> W
  A["App"] --> PX["SMP proxy"] --> R["Names routers"] --> W
```

New: the WebDomains contract; an oracle behind each operator's SMP server.
Changed: the store service, the store page and the dApp; each operator's SMP server;
the routers' resolver and the SMP names protocol, with an answer for a name that is not verified; the app.

State of a record (R4, R6, R7, R19):

```mermaid
stateDiagram-v2
  [*] --> Unregistered
  Unregistered --> Verified: registration applied
  Verified --> Unverified: a confirmation withdrawn or older than 3 days
  Unverified --> Verified: both confirm the record's token again (Q9), or a takeover applied
  Verified --> Verified: an owner's change or a takeover applied
  Verified --> Expired: fee unpaid
  Unverified --> Expired: fee unpaid
  Expired --> Verified: renewed in the grace period, with both current confirmations
  Expired --> Unverified: renewed in the grace period, without both
  Expired --> Unregistered: after the grace period
```

## 8. Core types

```haskell
data WebDomain = WebDomain
  { domain :: Text, -- acme.com
    owner :: Account,
    token :: Hash, -- in the TXT record
    links :: Links, -- as the links of a .simplex name
    subdomains :: Map Label Links,
    period :: Seconds, -- 300 .. 1209600
    paidUntil :: Time,
    confirmedAt :: Map Oracle Time, -- the last confirmation of each oracle
    pending :: Maybe Change
  }

data Change = Change
  { kind :: ChangeKind,
    effectiveAt :: Time
  }

data ChangeKind
  = Register
  | Takeover
      { newToken :: Hash,
        newOwner :: Account,
        newLinks :: Links
      }
  | SetLinks Links
  | SetSubdomains (Map Label Links)
  | SetPeriod Seconds
  | Transfer Account

data Confirmation = Confirmation -- signed by one oracle
  { domain :: Text,
    token :: Hash,
    checkedAt :: Time
  }

-- simplexmq, the answer of a names router
data NameRegistration
  = ... -- existing cases
  | NRUnverified -- registered, without both current confirmations
```

## 9. Launch, planned backward

Each stage requires the one after it.

| Stage | In place |
|---|---|
| 0 · Announcement | Blog post and social posts published; the store, the dApp and the help page open. |
| −1 · Live, 3 daily cycles before | App release with web-domain names in all app stores.<br>Names routers of both operators answer web domains.<br>Pilot domain `simplex.chat` verified on mainnet through 3 daily confirmations.<br>Store and dApp: registration, changes, takeover, transfer, renewal.<br>Alerts on each oracle's daily confirmation.<br>Help page for the `TXT` record. |
| −2 · Production | WebDomains on mainnet; both oracle services in production. |
| −3 · Local end to end, then mainnet | All components on a local chain.<br>Runs: registration, refusal, withdrawal, takeover, transfer, expiry. |
| −4 · Build and review | Plan approved.<br>Contract, oracle service, routers, app, store and dApp.<br>Review of the contract and the oracle service outside the team. |
