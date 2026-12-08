# Wallet screening of paid names

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md).

## 1. Problem

Names are paid for in Bitcoin and Monero at the store, by card, and from the buyer's own wallet in the dApp; badges in Bitcoin and Monero, by card, and in the App Store and Google Play. A name or a badge is not registered for, nor paid for by, a wallet whose key or script hash is on the SECO, OFAC or UK sanctions lists, whichever chain the list names for it.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A buyer paying in Bitcoin at the store | The order registers as before when none of the paying hashes is listed |
| U2 | A buyer whose paying hash is listed | The order page stays at "payment received", as while the payment confirms; the name is not registered and nothing is returned |
| U3 | A buyer registering from a wallet in the dApp | The dApp asks the service once the name is chosen, and before the commit and the register; a listed owner sees "We cannot register a name to this address. Please contact support." on the register page, in the commit dialog and in the register dialog |
| U4 | The operators | Are told in their group of each held order, and of each name registered from a listed wallet in the last 14 days, with the list entries |
| U5 | The operators | Are told when a list has not been read for more than 2 days; sales continue |
| U6 | Support | Refunds crypto only to the paying address, after a new match against the lists |
| U7 | A buyer ordering at the store with a listed owner key | The order is refused when it is made, before any payment, with "Please contact support." |
| U8 | A buyer paying for a badge in Bitcoin | The badge code is shown as before when none of the paying hashes is listed; on a match, the page stays at "payment received" and no code is shown |

## 3. Product surface

- The order page and the badge checkout: unchanged; a held payment stays at "payment received".
- The store's order: a refusal, "Please contact support.", when the owner address is listed.
- The dApp: on the register page, under the terms, an unticked box, "I confirm that sanctions don't apply to me.", whose word "sanctions" opens the restrictions with their version in a dialog; Next waits until it is ticked. Once it is ticked, the name check sends the name's owner and the version of the declaration; a listed owner sees "We cannot register a name to this address. Please contact support." in place of Next on the register page, and in the commit and register dialogs, whose button is disabled.
- The operators' group: messages about held orders, names registered from listed wallets, and old lists.
- The server: a timer refreshes the lists' hashes in a file that the service reads.

The dApp's register page, commit dialog and register dialog of a listed owner:

![The register page of a listed owner](images/1-01-dapp-register-page-refused.svg)
![The commit dialog of a listed owner](images/1-02-dapp-commit-refused.svg)
![The register dialog of a listed owner](images/1-03-dapp-register-refused.svg)

## 4. Flows

A Bitcoin payment at the store:

```mermaid
sequenceDiagram
  participant B as Buyer
  participant P as Order page
  participant S as Store service
  participant N as BTCPay
  participant O as Operators
  B->>N: pays the invoice in Bitcoin
  N-->>S: the payment settles
  S->>N: the paying transaction's inputs, from BTCPay's Bitcoin node
  S->>S: input hashes matched against the lists
  alt nothing listed
    S->>S: the order is queued and registered
    P-->>B: the name is registered
  else a hash is listed
    S->>O: held order, with the list entries
    P-->>B: payment received, as before the settlement
  end
```

A registration in the dApp; the daily check comes after the launch (D19):

```mermaid
sequenceDiagram
  participant B as Buyer's wallet
  participant D as dApp
  participant S as Store service
  participant C as Contracts
  participant O as Operators
  B->>D: terms accepted, declaration ticked
  D->>S: check on the register page: label, owner, declaration
  S->>S: the owner matched against the lists; an available name of an unlisted owner recorded with the lists' time
  S-->>D: unavailable, walletRefused
  alt the owner is listed
    D-->>B: We cannot register a name to this address. Please contact support.
  else not listed, name available
    D->>S: check before the commit
    B->>C: commit
    D->>S: check before the register
    B->>C: register
  end
  loop daily, after the launch
    S->>C: registrations from wallets in the last 14 days
    S->>O: a listed wallet, with the list entries
  end
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U8) | A Bitcoin payment is screened before its name is registered or its badge code is shown: every input of the paying transaction, read from the Bitcoin node of the BTCPay that took it. |
| R2 (U2, U4, U8) | The settlement is recorded; screening is a separate stage that releases the product. A match holds the payment: the buyer sees "payment received", as while it confirms; nothing is registered, credited or shown; its money stays; the hold is recorded on the invoice, and the operators are told. The operators act outside the service. |
| R3 (U3) | The dApp's name check includes the name's owner: the wallet that registers and pays, or, with a registrar's allowance, the owner it registers for. A listed owner is refused on the register page, before the commit and before the register, also when the commit is on chain. Searches, renewals and subnames are not screened. |
| R4 (U4) | Once a day, the names registered from wallets in the last 14 days are checked; a listed wallet is told to the operators, who can end the registration within its dispute period. |
| R5 (U5) | The lists are refreshed every 6 hours outside the service; a list that cannot be read keeps its last hashes; the service tells the operators when one is more than 2 days old, and sales continue. |
| R6 (U1–U4, U7) | Each listed address is reduced to the hash it encodes: the 20-byte key hash of EVM and TRON addresses, the key or script hash of Bitcoin-family addresses. A payer or owner matches when its hash equals a listed one, whichever chain the list names. |
| R7 (U6) | A crypto refund goes only to the paying address, after a new match against the lists. |
| R8 (U1–U3, U7) | Each sale records the time of the lists it was screened against. A dApp check of an available name for an owner that is not listed is recorded once per owner, name and declaration version, with that time and the time of its first check. |
| R9 (U7) | A store order's owner address is checked once, when the order is made; a listed one is refused before any invoice. A Monero payer's address cannot be seen, and card and app store purchases have no wallet. |
| R10 | The service keeps no client IP address, only salted hashes in memory. |

## 6. System design

```mermaid
flowchart LR
  L["SECO, OFAC and UK lists"] --> T["Timer on the server: update-sanctioned-addresses"]
  T --> F["sanctioned-addresses.txt"]
  F --> A["Store service: listed hashes"]
  A --> OC["Order made: owner address"]
  A --> SB["Bitcoin payment settled: name or badge"]
  A --> DC["dApp name check"]
  DC --> NC["Name check records"]
  A --> RC["Daily check of wallet registrations, after the launch"]
  SB --> H["Held payment"]
  H --> G["Operators' group"]
  RC --> G
  A --> G
```

A Bitcoin invoice's states as the buyer sees them; a held payment stays in the second:

```mermaid
stateDiagram-v2
  [*] --> WaitingForPayment
  WaitingForPayment --> PaymentReceived: paid, confirming
  PaymentReceived --> PaymentReceived: settled, screening
  PaymentReceived --> Released: screened, nothing listed
  PaymentReceived --> PaymentReceived: screened, a hash listed: held, recorded
```

## 7. Core types

```
sanctioned-addresses.txt
  # <source> <time read, UTC> <count>          one line per source: ofac, seco, uk
  <hash> TAB <listed address> TAB <entries>
    hash     evm:<20 bytes, hex>                EVM and TRON addresses
             btc:<hex>                          Bitcoin-family key or script hash
    entries  ofac:<uid> uk:<UniqueID> seco:<ssid>

POST /api/name/check
  request   {"label": text, "wallet": address, "declaration": version}
    wallet        the name's owner
    declaration   the version of the sanctions restrictions text the buyer accepted, from 1 to 2147483647
  answer    {"unavailable": bool, "walletRefused": bool}

name check                one per owner, label and declaration; an available name, an owner that is not listed
  wallet
  label
  declaration_version
  sanctions_read_at       the oldest read time of the lists of its last check
  checked_at              the time of its first check

invoice
  screening_since     when the settlement started screening
  screened_at         when screening ended
  held_for            the listed addresses and entries; set once, never cleared by the service
  sanctions_read_at   the oldest read time of the lists it was screened against
```
