# The names page holds where signatures and payments go

## 1. Problem

A buyer on simplex.domains signs a registration with the name key and pays by card, Bitcoin or Monero. Where those signatures and payments go must be decided by the page as released from its repository, not by the store service's answers. The card form's script, loaded from Stripe, must run apart from the page that keeps the buyer's name codes. A payment must stay recoverable, and a mistake in a check must not stop real payments.

## 2. User stories

- U1. A buyer's registration, terms acceptance and link edits are signed only for SimpleX's contracts on Ethereum mainnet.
- U2. A buyer's card payment goes only to SimpleX's Stripe account.
- U3. A buyer's name codes are kept apart from the scripts that Stripe serves.
- U5. The operators change one of these values without stopping sales: the pages hold the old and the new value while the service switches from one to the other.
- U6. A buyer who pays in Bitcoin or Monero pays only to an address of SimpleX's wallets.
- U7. A buyer's Bitcoin or Monero payment stays recoverable from the order's reference that the buyer's browser shows, also when it went to an address of SimpleX's keys that SimpleX's wallets do not scan.
- U8. A mistake in an address check stops no real payment: both checks are watched before they are enforced, and enforcement can be switched off.

## 3. Product surface

- The card form: inside a frame served from pay.simplex.domains, its card fields drawn at once and readable in both themes (D23, D24). While a payment is confirmed, the frame covers the window, so 3-D Secure draws over the whole page, as now (D10).
- A card payment whose details the card page refuses: the existing card-not-confirmed page.
- A Bitcoin or Monero invoice whose address the page cannot prove: drawn as now until withholding is switched on (D17); then the payment details and the QR code are withheld, with "Sorry, the payment details of this order could not be checked, so they are not shown. Please contact support with the order reference."
- A Bitcoin or Monero order's reference, wherever the page shows it: the order's address offset appended, `<reference>.<offset>`, the offset in base64url, 43 characters (D15).
- A held value that the service names outside the page's list: read as an answer the page cannot read, with the screens the page shows for one (D16).
- Every other screen: unchanged.

## 4. Flows

```mermaid
sequenceDiagram
  participant B as Buyer
  participant N as Names page, simplex.domains
  participant C as Card page, pay.simplex.domains
  participant S as Store service
  participant T as Stripe
  B->>N: Pay by card
  N->>S: order
  S-->>N: invoice: amount, client secret
  N->>C: frame loaded from the card origin the service names, when the page holds it
  C-->>N: ready
  N->>C: mount: client secret
  C->>T: PaymentIntent read with each held Stripe key, until one reads it
  alt a key reads it: a held account's
    C->>C: card form drawn
    B->>C: card details
    B->>N: Pay
    N->>N: frame covers the window
    N->>C: confirm
    B->>C: 3-D Secure, over the whole window
    C-->>N: paid
    N->>N: frame back to the form's size
  else another account's, which no held key can read
    C-->>N: failed
    N->>B: card-not-confirmed page
  end
```

```mermaid
sequenceDiagram
  participant N as Names page
  participant S as Store service
  participant V as BTCPay, names store
  participant G as Operators' group
  N->>S: order, Bitcoin or Monero, or the queue's turn
  S->>V: invoice created
  V-->>S: address, its derivation index or subaddress indices
  S->>S: address derived from the payee keys of its names BTCPay settings, Monero with its view key
  S->>S: address and proof logged, the result counted
  opt the derived address differs from BTCPay's, or a wallet type the service cannot derive
    S->>G: mismatch told, once while it lasts
  end
  alt they differ, with cancelling on
    S->>V: invoice cancelled
    S-->>N: refused: provider unavailable; a queued order waits for the next pass
  else
    S-->>N: invoice: address, with the proof when they are equal
    N->>N: address derived from a held payee key and the proof; offset kept with the order
    N->>S: result reported: ok or failed
    S->>S: result counted, a failure logged with the invoice
    alt proven, or withholding off
      N->>N: address, amount and QR code drawn
    else
      N->>N: payment details withheld, warning drawn
    end
  end
```

```mermaid
sequenceDiagram
  participant B as Buyer
  participant O as Operators
  participant K as Payee keys script, offline
  participant W as SimpleX's wallet
  B->>O: order reference with the offset
  O->>K: recover: the wallet's secret key and the offset
  K-->>O: Bitcoin: the address's private key; Monero: the keys of a wallet that sees the address
  O->>W: the payment swept into the main wallet
```

```mermaid
sequenceDiagram
  participant O as Operators
  participant S as Store service
  participant C as Card page
  participant N as Names page
  O->>N: names page released with the new value added to its list
  O->>C: card page released with a new Stripe key added to its list
  O->>O: 10 minutes, GitHub Pages' cache time
  opt a contract that signatures name replaced at a new address
    O->>S: wait until no signed order waits to be registered (R7)
  end
  O->>S: the service switched to the new value
  O->>N: later, a release without the old value
  O->>C: later, a release without the old Stripe key
```

## 5. Principles and rules

| Rule | Pull request |
|---|---|
| R1, R5, R6, R12, R13 | 2 |
| R2 | 1 |
| R3 | 1; 2 for the card page's origin that the service names |
| R4 | 2 |
| R7 | 2: the service's docs |
| R8 | 1 for the card page's values, 2 for the others |
| R9, R10 | both: unchanged behaviour |
| R11 | each |

The card page's Stripe keys and its checks are all in PR 1, so the card page is released once.

- R1 (U1, U5, U6). The names page holds the chain id and the TLD, and lists of the addresses of the sponsor, the name policy and the resolver (D16). It signs a registration, a terms acceptance and a link edit only with the value the service names, and only when that value is in its list. It also holds the address of app.simplex.domains that Pay with ETH opens and the payee keys: the receiving public keys of SimpleX's Bitcoin wallets and the primary addresses of its Monero wallets. The registrar and the controller need not be held: the sponsor and the name policy are each bound to one controller by an immutable.
- R2 (U2, U5). The card page holds a list of SimpleX's Stripe publishable keys and the names page's origins. It draws the card form only for a PaymentIntent that one of its keys reads, so only for a PaymentIntent of a held account (D12, D16).
- R3 (U3). The names page loads no script from Stripe and frames only the card page's origin that the service names, when it is in the page's list of card origins (D16). The two pages accept each other's messages only from each other's origins.
- R4 (U6, U8). The service derives each name invoice's Bitcoin or Monero address from the payee keys of its BTCPay settings for names and compares it with BTCPay's: a Bitcoin address from the wallet's public key; a Monero subaddress from the wallet's primary address and its private view key, which the service holds as BTCPay's view-only wallet does (D6). It logs each invoice's address and proof, counts each result in its metrics, answers the invoice with the address's proof when they are equal, and tells the operators of a mismatch once while it lasts. With cancelling on, an invoice whose address differs is cancelled and refused, also when a queued order's invoice is refused and retried at each pass; with cancelling off, it is answered without a proof (D17). Another wallet type stops the service's start with a report. Badge invoices are unchanged.
- R5 (U6, U8). The names page checks each Bitcoin or Monero address against its held payee keys with the proof and reports the result to the service, which counts it and logs a failure with the invoice. With withholding on, it draws the address only when the proof derives it from one of its held payee keys; with withholding off, it draws every address (D17).
- R6 (U6). A payee key stays in the page's list until the last invoice paying to it has closed, so a new key is added by a page release before BTCPay uses it.
- R7 (U5). Before a contract that buyers' signatures name is replaced at a new address, by a new deployment or by an upgrade that changes the sponsor's EIP-712 domain or the `RegisterName` type, the operators wait until no signed order is waiting to be registered (D14). A stored signature that the service's current values refuse fails its order, as now.
- R8 (U5). A listed value changes in steps: a release of the page that holds it adds the new value; 10 minutes later, GitHub Pages' cache time, the service is switched to it; a later release removes the old value. The card page holds the Stripe keys, the names page the others. The old Stripe key is removed once the old account's open card invoices have closed; a new key of the same account needs no wait. The chain id and the TLD change only with a release of the names page and of the service together, while the operators hold new paid orders with `/sale off`.
- R9. Everything else that the page shows is taken from the service as before: availability, prices, terms, the term start, years, codes-only and the amount to pay.
- R10. The dispute days that a registration signs follow the order's method as the service answers it, as now: they decide how long a registration can be ended, not where a signature or a payment goes.
- R11. Each pull request is released in an order that keeps every release working: in PR 1, simplex.domains's own workflow builds the card page from master, publishes it at pay.simplex.domains with a key that only master can use, and deploys the names page that frames it only once the address it frames serves it, and pay.simplex.domains keeps no code (D13, D19, D20); in PR 2, the service answers the proofs and the card origin before the names page that reads them is merged; that page draws every address while withholding is off, so an invoice made before the service's release keeps its payment details. Withholding and cancelling are switched on after a watching period with no failure, whose length the owner decides then (D17).
- R12 (U7). The browser keeps each Bitcoin or Monero order's offset, the Bitcoin key tweak or the Monero spend tweak of its proof, with the order, and the page appends it to the order's reference (D15). The operators recover a payment to that address offline, from the offset and the wallet's secret keys, with the payee keys script.
- R13 (U6). The page's payee keys come from SimpleX's own wallets, never from the server: the owner runs the payee keys script offline on each wallet's public keys and compares its output with the wallet and with the service's start line before they are added to the page. The page is never released with an empty list (D18).

Properties, with the store service's host under another's control and the pages intact:

- Signatures made by the page are valid only for the held contracts and chain.
- Card payments made in the card form go only to the held Stripe accounts.
- Bitcoin and Monero payments to an address that the page draws go only to the held wallets, once withholding is on.
- The card form's script cannot read the name codes.

## 6. System design

```mermaid
flowchart LR
  B[Buyer's browser]
  N["Names page, simplex.domains<br/>GitHub Pages<br/>holds: chain id, TLD, API origin, Pay with ETH address;<br/>lists: sponsors, name policies, resolvers, card origins, payee keys"]
  C["Card page, pay.simplex.domains<br/>GitHub Pages<br/>holds lists: Stripe keys, names page origins"]
  S["Store service, api.simplex.domains<br/>names the current sponsor, resolver, name policy, card origin<br/>names BTCPay settings: payee keys, Monero view key, cancelling<br/>metrics: both address checks"]
  V[BTCPay, names store]
  T[Stripe]
  E[Ethereum contracts]
  G[Operators' group]
  B --> N
  N -->|frame| C
  N -->|API| S
  C -->|Stripe.js, PaymentIntent| T
  S --> V
  S --> T
  S --> E
  S --> G
```

The work is two pull requests in each repository it changes, from the existing commits of simplex-chat #8344 and simplex.domains #33:

1. The card form on pay.simplex.domains: the card page in simplex.domains, with its Stripe keys and its account check, published at pay.simplex.domains by simplex.domains's own workflow.
2. The payment and chain hardening: the held signature values and payee keys in the names page, the address proofs and both checks' reports in the service, the kept offsets, and the payee keys script.

The changes of wording made in the earlier hardening work (simplex.domains #33: 63624a85, its wording part; 6bce459b; c430224e; 7a79bf5c) are left for the language review of the page's texts.
