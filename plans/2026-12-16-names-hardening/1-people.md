# The names page holds where signatures and payments go

## 1. Problem

A buyer on simplex.domains signs a registration with the name key and pays by card, Bitcoin or Monero. Where those signatures and payments go must be decided by the page as released from its repository, not by the store service's answers. The card form's script, loaded from Stripe, must run apart from the page that keeps the buyer's name codes.

## 2. User stories

- U1. A buyer's registration, terms acceptance and link edits are signed only for SimpleX's contracts on Ethereum mainnet.
- U2. A buyer's card payment goes only to SimpleX's Stripe account.
- U3. A buyer's name codes are kept apart from the scripts that Stripe serves.
- U4. A buyer whose order is open when one of these values changes completes the order by signing again; the order does not fail.
- U5. The operators change one of these values with a page release, together with the service's release.
- U6. A buyer who pays in Bitcoin or Monero pays only to an address of SimpleX's wallets.

## 3. Product surface

- The card form: drawn as now, inside a frame served from pay.simplex.domains. While a payment is confirmed, the frame covers the window, so 3-D Secure draws over the whole page, as now (D10).
- A card payment whose details the card page refuses: the existing card-not-confirmed page.
- A Bitcoin or Monero invoice whose address the page cannot prove: the payment details and the QR code withheld, with "Sorry, the payment details of this order could not be checked, so they are not shown. Please contact support with the order reference."
- An order whose signature is cleared after a value changed: the page loads its new release, and the buyer signs the committed order again.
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
  N->>C: frame loaded from the held card origin
  C-->>N: ready
  N->>C: mount: client secret, amount
  C->>T: PaymentIntent read with the held Stripe key
  alt account, amount and currency match
    C->>C: card form drawn
    B->>C: card details
    B->>N: Pay
    N->>N: frame covers the window
    N->>C: confirm
    B->>C: 3-D Secure, over the whole window
    C-->>N: paid
    N->>N: frame back to the form's size
  else they differ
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
  alt derived address = BTCPay's
    S-->>N: invoice: address, proof
    N->>N: address derived from a held payee key and the proof
    alt equal
      N->>N: address, amount and QR code drawn
    else
      N->>N: payment details withheld, warning drawn
    end
  else they differ, or a wallet type the service cannot derive
    S->>V: invoice cancelled
    S->>G: mismatch told, once while it lasts
    S-->>N: refused: provider unavailable; a queued order waits for the next pass
  end
```

```mermaid
sequenceDiagram
  participant O as Operators
  participant S as Store service
  participant C as Card page
  participant N as Names page
  participant B as Buyer's open page
  O->>S: /sale off: new paid orders wait in the queue
  O->>S: service released with the new values
  O->>C: card page released, for a new Stripe key
  O->>N: names page released with the new values
  B->>S: stored signature refused under the new values
  S->>S: signature cleared, order committed
  S-->>B: refused for changed values
  B->>N: bundle loaded again from its own host
  B->>S: signed again with the new values
  O->>S: /sale on
```

## 5. Principles and rules

| Rule | Pull request |
|---|---|
| R1, R5, R6, R7 | 2 |
| R2, R3 | 1 |
| R4 | 2 |
| R8 | 1 for the card page's values, 2 for the others |
| R9, R10 | both: unchanged behaviour |
| R11 | each |

The card page's Stripe key and its checks are all in PR 1, so the card page is released once.

- R1 (U1, U6). The names page holds the chain id, the TLD, the addresses of the sponsor, the name policy and the resolver, the address of app.simplex.domains that Pay with ETH opens, and the payee keys: the receiving public keys of SimpleX's Bitcoin wallets and the primary addresses of its Monero wallets. It signs a registration, a terms acceptance and a link edit with these values only. The registrar and the controller need not be held: the sponsor and the name policy are each bound to one controller by an immutable.
- R2 (U2). The card page holds SimpleX's Stripe publishable key and the names page's origin. It draws the card form only for a PaymentIntent of that account, with the amount and the currency that the names page sends. A new Stripe key is a release of the card page.
- R3 (U3). The names page loads no script from Stripe and frames only the card page's origin. The two pages accept each other's messages only from each other's origins.
- R4 (U6). The service derives each name invoice's Bitcoin or Monero address from the payee keys of its BTCPay settings for names and compares it with BTCPay's: a Bitcoin address from the wallet's public key; a Monero subaddress from the wallet's primary address and its private view key, which the service holds as BTCPay's view-only wallet does (D6). It answers the invoice with the address's proof. An invoice whose address differs is cancelled and refused, and the operators are told once while it lasts, also when a queued order's invoice is refused and retried at each pass. Another wallet type stops the service's start with a report. Badge invoices are unchanged.
- R5 (U6). The names page draws a Bitcoin or Monero address only when the proof derives it from one of its held payee keys.
- R6 (U6). A payee key stays in the page's list until the last invoice paying to it has closed, so a new key is added by a page release before BTCPay uses it.
- R7 (U4). A stored registration signature that the service's current values refuse is cleared, and the order waits, committed, for its page to sign again. A page that the service answers so loads its bundle again from its own host, so an open tab or the service worker does not sign with the old values. An order whose commitment the current values no longer make fails and is told to the operators.
- R8 (U5). A held value changes only with a release of the page that holds it: the card page for the Stripe key, the names page for the others. The operators hold new paid orders with `/sale off` while the service and the pages are released. A switch to another Stripe account waits until the old account's open card invoices have closed; a new key of the same account needs no wait.
- R9. Everything else that the page shows is taken from the service as before: availability, prices, terms, the term start, years, codes-only and the amount to pay.
- R10. The dispute days that a registration signs follow the order's method as the service answers it, as now: they decide how long a registration can be ended, not where a signature or a payment goes.
- R11. Each pull request is released in an order that keeps every release working: in PR 1, pay.simplex.domains serves the card page before the names page that frames it is merged, as simplex.domains deploys on every push to master; in PR 2, the service answers the proofs before the names page that requires them is merged, and that page is merged only once every name invoice made before the service's release has closed, so an open invoice keeps its payment details. Before PR 1 is merged, pay.simplex.domains serves the card page from PR 1's head commit; after the merge, from the merged commit.

Properties, with the store service's host under another's control and the pages intact:

- Signatures made by the page are valid only for the held contracts and chain.
- Card payments made in the card form go only to the held Stripe account.
- Bitcoin and Monero payments to an address that the page draws go only to the held wallets.
- The card form's script cannot read the name codes.

## 6. System design

```mermaid
flowchart LR
  B[Buyer's browser]
  N["Names page, simplex.domains<br/>GitHub Pages<br/>holds: chain id, TLD, sponsor, name policy,<br/>resolver, Pay with ETH address, payee keys, card origin, API origin"]
  C["Card page, pay.simplex.domains<br/>GitHub Pages<br/>holds: Stripe key, names page origin"]
  S["Store service, api.simplex.domains<br/>names BTCPay settings: payee keys, Monero view key"]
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

1. The card form on pay.simplex.domains: the card page in simplex.domains, with its Stripe key and its account, amount and currency checks, deployed by the repository simplex-chat/pay.simplex.domains from a pinned simplex.domains commit.
2. The payment and chain hardening: the held signature values and payee keys in the names page, the address proofs and the cleared signature in the service, and the page's reload on a refused signature.

The changes of wording made in the earlier hardening work (simplex.domains #33: 63624a85, its wording part; 6bce459b; c430224e; 7a79bf5c) are left for the language review of the page's texts.
