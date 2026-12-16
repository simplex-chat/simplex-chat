# The names page holds where signatures and payments go: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

Scope:
- simplex-chat/simplex.domains, `webapp/`: the names page and the card page's source.
- simplex-chat/pay.simplex.domains: the built card page, which simplex.domains's workflow pushes (D13).
- simplex-chat/simplex-chat: the store service, its docs and scripts, the `apps/simplex-domains` pin.

Unchanged: the badge page and its card form (D8), the name address and its app link (D7), the terms, prices, years and term start the page shows (D9, R9), the dispute days (R10), simplexmq, the contracts.

Sources: the commits of simplex.domains #33 and simplex-chat #8344, rebuilt on master, each named in section 8.

## 1. Types

### Pull request 1

`webapp/src/site.ts`, new, the values the build holds, chosen by the build's mode:

```ts
export interface Deployment {
  stripeKey: string        // the card page's Stripe publishable key
  cardOrigin: string       // the card page's origin, which the names page frames
  pageOrigins: string[]    // the names page's origins, whose messages the card page takes
}

export const MAINNET: Deployment   // pk_live_ of the names Stripe account (D11), https://pay.simplex.domains, https://simplex.domains
export const LOCAL: Deployment     // no key, the card page's dev server on 127.0.0.1:5180, the loopback origins
export const SITE: Deployment      // MAINNET in a production build, LOCAL in any other build, the dev server and unit tests
```

`webapp/src/stripe.ts`, the messages between the two pages:

```ts
export type ToCard =
  | { type: "mount"; clientSecret: string; dark: boolean }
  | { type: "theme"; dark: boolean }
  | { type: "confirm"; at: FormPlace }

export interface FormPlace { top: number; left: number; width: number }   // the frame's place in the window

export type FromCard =
  | { type: "mounted" }
  | { type: "height"; px: number }
  | { type: "paid" }
  | { type: "invalid" }
  | { type: "declined"; message: string }
  | { type: "failed" }
```

### Pull request 2

`Deployment` gains the values of R1:

```ts
  chainId: number
  tld: string
  sponsor: string
  namePolicy: string
  resolver: string
  bitcoinHrp: string
  bitcoinReceiveKeys: string[]        // compressed public keys of the receiving branch, 0x-prefixed
  moneroSubaddressPrefix: number
  moneroPrimaryAddresses: string[]
```

`DAPP_URL`, the address that Pay with ETH opens, stays in `views/checkout.ts`, as master holds it. `ChainInfo` and `Checkout.chain` are removed: every chain value is read from `SITE`. The registrar and the controller are not held: the sponsor's `controller` and the name policy's `controller` and `registrar` are immutables (ens-contracts `docs/upgrades.md`).

```ts
// api.ts
export type AddressProof = { type: "btc"; keyTweak: string } | { type: "xmr"; spendTweak: string; viewProof: ViewProof }
// InvoiceView gains addressProof?: AddressProof
```

Service, `StoreService.Providers.AddressProof` (#8344, unchanged):

```haskell
data AddressProof
  = APBitcoin {keyTweak :: ByteString}
  | APMonero {spendTweak :: ByteString, viewProof :: ViewProof}

data ViewProof = ViewProof {challenge :: ByteString, response :: ByteString}

data BitcoinKey   -- the receiving branch of btc_xpub, with btc_hrp
data MoneroKey    -- xmr_address's keys, with xmr_view_key
```

- `BTCPayConfig` gains `bPayees :: Maybe Payees`, `data Payees = Payees {payBitcoin :: BitcoinKey, payMonero :: MoneroKey}`: required in `[names_btcpay]`, unknown keys of `[btcpay]`.
- `ProviderInvoice` gains `piAddressProof :: Maybe AddressProof`; `NewNameInvoice` and `InvoiceRow` gain the proof.

## 2. State machines

The card frame, in the names page:

| State | Event | Next |
|---|---|---|
| framed | `mounted` from the card page's origin and frame | mounted |
| framed | `failed`, or no answer in 25 s | failed: the card-not-confirmed page |
| mounted | Pay: the frame covers the window and the page does not scroll; `confirm` sent with the box's place | confirming |
| confirming | `height` | confirming: the form's height kept for the outcome |
| confirming | `paid` | submitted |
| confirming | `invalid` or `declined` | mounted: the frame the form's size again, with the note |
| confirming | a load of the frame, as a redirect away | failed: the card-not-confirmed page, the window uncovered |
| mounted | a load of the frame | lost: Pay leads to the card-not-confirmed page, without covering |

The card page draws nothing until a `mount` from one of `SITE.pageOrigins`, from its parent; then it takes messages only from that origin. It answers `failed` to a `confirm` it cannot carry out, before a mount or without a form, so every cover ends. At `confirm` it places its form where the frame was, its background transparent, so the form stays in place and Stripe's 3-D Secure overlay covers the window (D10); at the outcome the form is in the flow again.

A mismatched payee, per coin, in the names BTCPay provider:

| State | Event | Next |
|---|---|---|
| matching | an invoice's address differs from the derived one | mismatched: invoice cancelled, operators told |
| mismatched | another one differs | mismatched: invoice cancelled |
| mismatched | an invoice of the coin proven | matching |

A stored reveal under changed values:

```
worker: stored RegisterName refused under the current chain id or sponsor
  if the order's commitment is the one the current values make    -> reveal cleared; committed, awaiting
  else                                                            -> failed, signatureRefused; operators told
page: a reveal refused (400 bad_request)
  if the page has not loaded again for this reveal key, and a reload loses nothing  -> loaded again from its own host
  else                                                                               -> refusal counted, as master counts it
```

## 3. Flows

```mermaid
sequenceDiagram
  participant N as Names page
  participant C as Card page
  participant T as Stripe
  N->>C: iframe from SITE.cardOrigin
  N->>C: mount at the frame's load: clientSecret, dark
  C->>T: retrievePaymentIntent with SITE.stripeKey
  alt read: the held account's (D12)
    C->>C: Payment Element mounted
    C-->>N: mounted, height
    N->>N: frame covers the window
    N->>C: confirm, the frame's former place
    C->>C: form placed there
    C->>T: confirmPayment, 3-D Secure over the whole window
    C-->>N: paid, invalid or declined
    N->>N: frame the form's size again
  else unread by the key: another account's
    C-->>N: failed
  end
```

```mermaid
sequenceDiagram
  participant P as Names page
  participant S as Service
  participant V as BTCPay
  participant G as Operators' group
  S->>V: POST invoices, BTC-CHAIN or XMR-CHAIN
  S->>V: GET invoices/ID/payment-methods
  V-->>S: destination; keyPath 0/i, or accountIndex and addressIndex
  S->>S: address and proof derived from [names_btcpay]'s keys
  alt equal to destination
    S-->>P: invoice, address, addressProof
    P->>P: address derived from SITE's keys and the proof
  else differs
    S->>V: invoice cancelled
    S->>G: told, once while it lasts
    S-->>P: 503 provider_unavailable; a queued order kept for the next pass
  end
```

## 4. Protocol and API

### Card messages

Section 1 types them. Each is sent with `postMessage(message, origin)`, the origin set; each page takes a message only from the other's origin and, in the names page, only from the frame it made.

### The name invoice's view

For a Bitcoin or Monero name invoice, beside `address`:

```json
"addressProof": {"type": "btc", "keyTweak": "<64 hex digits>"}
```

```json
"addressProof": {"type": "xmr", "spendTweak": "<64 hex digits>", "viewProof": {"challenge": "<64 hex digits>", "response": "<64 hex digits>"}}
```

Badge invoices are answered as before.

### `[names_btcpay]`

```
btc_xpub = xpub…        ; the store's Bitcoin wallet, single signature, native SegWit: tpub for tb and bcrt
btc_hrp = bc            ; bc, tb or bcrt
xmr_address = 4…        ; the store's Monero wallet's primary address
xmr_view_key = …        ; its private view key, 64 hex digits, as BTCPay's view-only wallet has it
```

- All four are required with `[names_btcpay]`. In `[btcpay]` they are unknown keys, which the start warns of and ignores. A value that does not parse stops the start: an xpub of another wallet type, a view key of another address.
- At start: `btcpay: the names page holds: bitcoin receive key <hex>; monero primary address <address>`, the values the operators put in `MAINNET`.

### Derivations

As #8344's `AddressProof.hs`:
- Bitcoin: `t` and child `i` of the receiving branch `W` (BIP-32 CKDpub), the address P2WPKH of `W + t·G` (BIP-84, BIP-173); the proof is `t`.
- Monero: `m = Hs("SubAddr\0" ‖ a ‖ u32le(i) ‖ u32le(j))`, the subaddress `D = B + m·G`, `C = a·D`; `Hs` is Keccak-256 reduced modulo L.
- The view proof of `log_G A = log_D C`: `k = Hs("simplex.domains view proof nonce" ‖ a ‖ D)`, `c = Hs("simplex.domains view proof" ‖ A ‖ D ‖ C ‖ k·G ‖ k·D)`, `s = k − c·a mod L`; the proof is `m`, `c` and `s`.

The page checks `c = Hs("simplex.domains view proof" ‖ A ‖ D ‖ C ‖ s·G + c·A ‖ s·D + c·C)` and `D = B + m·G` for one held primary address, with `@noble/curves`, `@noble/hashes` and `@scure/base` (`src/crypto/payees.ts`).

## 5. Database

Migration `20261216_invoice_address_proof`, SQLite and Postgres, beside `payment_address`:

```
@invoices.payment_address_proof TEXT NULL
```

Written for a Bitcoin or Monero name invoice at its creation; null for every other invoice. The schema dumps are regenerated by the tests.

## 6. Changes by module

### Pull request 1, simplex.domains

| File | Change |
|---|---|
| `webapp/src/site.ts` | new: `Deployment`, `MAINNET`, `LOCAL`, `SITE` |
| `webapp/src/config.ts` | the service's Stripe key no longer read |
| `webapp/src/stripe.ts` | the PaymentIntent read with the key before the form is mounted; the message types; the key no longer kept here |
| `webapp/src/card-frame.ts` | new: the frame from `SITE.cardOrigin`, the messages, `MountedCard` for the order's page; the frame covering the window while a payment is confirmed (D10) |
| `webapp/card/` | new: `index.html`, `main.ts`, `card.css`, `vite.config.ts`; the card page and the dev server's stand-in form |
| `webapp/src/views/order.ts` | the frame in place of Stripe's form; the stand-in removed |
| `webapp/src/styles.css` | the frame's box, and the frame over the window while it covers it; the stand-in's styles moved to `card/card.css` |
| `webapp/vite.config.ts` | `__MAINNET__`; the CSP without Stripe's hosts, `frame-src` `SITE.cardOrigin` |
| `webapp/index.html` | the preload's comment without the Stripe key |
| `webapp/package.json`, `tsconfig.json`, `.gitignore`, `compose.yaml`, `playwright.config.ts` | `dev:card`, `build:card` into `dist-card/`; the card page's dev server for the tests and compose |
| `.github/workflows/webapp.yml` | the built page's tests on `vite build --mode devchain`, with the card tests; the job `card`, on a push to master, with read-only contents: `npm run build:card`, then simplex-chat/pay.simplex.domains checked out with the deploy key in the secret `PAY_DEPLOY_KEY`, and `dist-card/` pushed to its master branch, its `CNAME` and `README.md` kept; `pages` waits for `card` (D13), so a missing, revoked or wrong key fails `card` and skips `pages`, and no change of the names page deploys until the key is fixed |
| `webapp/README.md` | the card page, its messages and checks; the `card` job; Hosting |

pay.simplex.domains keeps no code: its master holds `CNAME`, `README.md` and the built card page, which GitHub Pages serves from that branch (legacy Pages) with HTTPS enforced. Made by the owner before PR 1 is merged:
- an SSH key pair;
- its public key as a deploy key with write access in simplex-chat/pay.simplex.domains;
- its private key as the Actions secret `PAY_DEPLOY_KEY` in simplex-chat/simplex.domains.

### Pull request 1, simplex-chat

| File | Change |
|---|---|
| `apps/simplex-store-service/README.md`, `docs/names.md` | the names page reads no Stripe key from `/api/config`; Stripe.js runs only in the card page on pay.simplex.domains |

### Pull request 2, simplex.domains

| File | Change |
|---|---|
| `webapp/src/site.ts` | the R1 values in `MAINNET` and `LOCAL` |
| `webapp/src/config.ts` | `/api/config` read for the mode, the term start and the methods |
| `webapp/src/api.ts` | `ChainInfo` removed; `AddressProof` parsed in an invoice |
| `webapp/src/crypto/payees.ts` | new: `bitcoinProven`, `moneroProven` |
| `webapp/src/flow.ts` | the registration, the acceptance and the link edits signed over `SITE`'s chain id, sponsor, name policy, resolver and TLD |
| `webapp/src/session.ts`, `index.html` | `Checkout.chain` removed, and its test in the first-frame script |
| `webapp/src/views/*.ts` | `SITE` in place of the service's chain values |
| `webapp/src/screens/order.ts`, `views/order.ts` | the address and QR code drawn only when proven, else the warning of part 1 |
| `webapp/src/views/served-mode.ts` | one reload for a refused reveal, kept in the tab's session storage |
| `webapp/dev/mock/*`, `dev/deploy.ts` | addresses and proofs derived from the dev keys, `otherWallet` of `/control/search` for another wallet's address; the deploy compared with `LOCAL` |
| `webapp/package.json` | `@scure/base` |
| `webapp/README.md` | the held values, the proofs, the reload |

### Pull request 2, simplex-chat

| File | Change |
|---|---|
| `Providers/AddressProof.hs` | new, from #8344 |
| `Config.hs` | the four keys of `[names_btcpay]` |
| `Providers.hs`, `Providers/Stripe.hs` | `piAddressProof` |
| `Providers/BTCPay.hs` | the payment method's indices read; each name invoice proven or cancelled; told once while it lasts; the start line |
| `Web/Names/Orders.hs`, `Store/Invoices.hs`, migrations | the proof stored and answered |
| `Names/Worker.hs` | `intentRefused`: reveal cleared, or the order failed and told |
| `Service.hs` | the report function to the names BTCPay provider |
| `README.md`, `docs/names.md`, both `store_service.ini.example` | the keys, the proof, the cleared reveal, how a held value changes |
| `scripts/store-service/dev/contract-run.sh` | the page built with `--mode devchain`; the page's cases that only the mock's controls reach left out |
| `scripts/store-service/Dockerfile` | the image's names page built with `--mode devchain`, so the dev deployment (`dev/chain.sh`, `serve_webapp = on`) holds `LOCAL` |
| `tests/Bots/StoreService/NamesPageService.hs` | the fake BTCPay paying to the dev keys of `[names_btcpay]` |
| `apps/simplex-domains` | the page's pull request head, then its merged commit |

The card page of `LOCAL`, `http://127.0.0.1:5180`, is the card page's dev server. contract-run.sh gets it from the page's Playwright config, which starts that server for every run. The dev deployment does not serve it, so its card form does not load there.

## 7. Tests

| Rule | Test |
|---|---|
| R2 | `test/stripe.test.ts`: a PaymentIntent the key cannot read, as another account's, leaves the form unmounted; a Stripe outage, unloaded. `e2e/card.spec.ts`: a PaymentIntent the key cannot read leads to the card-not-confirmed page. |
| R3 | `test/build.test.ts`: the names page's production build includes no Stripe host, and its CSP frames `MAINNET.cardOrigin` alone; the card page's build loads Stripe.js. `e2e/card.spec.ts`: a mount from another origin draws nothing; `paid` or `height` from another origin or from the names page is ignored; the built page's CSP admits no Stripe host. |
| D10 | `e2e/card.spec.ts`: while a payment is confirmed, the frame covers the window with the form over its box and the page does not scroll, and at the outcome it is the form's size again; a load of the frame during a confirmation leads to the card-not-confirmed page with no cover left. |
| R11, PR 1 | `test/build.test.ts`: the card page builds with the held key; the `card` job pushes it on master before `pages` deploys. |
| R1 | `test/config.test.ts`: another chain, sponsor, resolver or TLD in `/api/config` changes nothing signed; `test/flow.test.ts`: the digests over `SITE`; `test/build.test.ts`: a production build includes `MAINNET`'s addresses alone. |
| R4 | Service: BIP-32 vector 1, BIP-84 and BIP-173 vectors, monero-python's stagenet subaddresses; the view proof verified by an implementation in the tests; another address cancelled and answered 503, told once at checkout and in the queue; another wallet type refused at start; a badge crypto invoice unchanged; fixtures `invoice-btc-open.json`, `invoice-xmr-open.json`, `vectors-address-proofs.json`, `deployment.json`. |
| R5, R6 | Page: `test/payees.test.ts` on the service's vectors, a second key in the list included; `test/contract/store.test.ts`: the recorded invoices proven with `deployment.json`; e2e: an address of another wallet withheld, with the warning; the screen recorded. |
| R7 | Service: a stored reveal over another sponsor cleared and the order committed; a new reveal accepted; a commitment the values no longer make failed and told. Page: e2e, a refused reveal loads the page again once, then the reveal is signed again. |

Every screen a change alters is recorded in `webapp/e2e/screens/`.

## 8. Order of work

```mermaid
flowchart LR
  K["the owner: deploy key and PAY_DEPLOY_KEY"] --> C["1a and 1d merged"]
  A["1a simplex.domains: card page, card job"] --> C
  A2["1d simplex-chat: docs of the card page"] --> C
  C --> D["card job: card page pushed to pay.simplex.domains, then the names page deployed"]
  E["2a simplex-chat: proofs, cleared reveal, page pinned to 2b's head"] --> F["2a merged, service released"]
  F --> W["every name invoice made before the release closed: expiry_minutes after the last"]
  W --> G["2b simplex.domains: held values merged"]
  G --> H["2c simplex-chat: page pinned to 2b's merge"]
  D --> E
```

### Pull request 1

From simplex.domains #33: 633842ec, 6ac65f50, 443e3ea2; the card parts of 631c5a45 (`CONFIRM_FAILED` shared), 5dc2b25b (production origins matched exactly) and 109cdb98 (a Stripe outage read as an unloaded form). Changed for master:
- `SITE` has the card's three values alone;
- a PaymentIntent the key cannot read leads to the card-not-confirmed page, as a form that does not load, so no new screen;
- `paid` includes no id, which no code reads;
- the PaymentIntent's amount, currency, `livemode` and payment method types are not compared, as the account alone is checked (D12).

### Pull request 2

From simplex-chat #8344: 187c7cfd1e, e8de730995, 607babf7cd, df7938a4cd, fd3da4b843, 3b8c90ef10, 83b6fbff20, 8e9d3bd676, 001700ccb0, 9401bf1d15, 9ef42e408c, d0626dfbbd, the proof parts of c3b67b3d3d, cc2cda4cc2, 6e36de7f70 (R4); e468a71842, b470786acb, add91b8fc2, f7ad14e16f, 5d51544d4e (R7); the payee keys of c2f3ce7686, and the page builds and case exclusions of add683eefa, b2c8e345ce, 90957fab6c. Changed for master:
- the keys are read from `[names_btcpay]` (#8464), whose provider serves name invoices alone, so `InvoiceKind` is not passed to the providers;
- the keys are required there, so 7ea770a995 and 7c0b047cee, the refusal of a coin without keys, are not taken;
- a mismatch is told to the operators' group, once while it lasts, by the provider, which both the checkout and the queue call.

From simplex.domains #33: fa7e15ab, 3669bc53, 748713c2, b8804e3c, 243ea8a8 for the R1 values alone; a348524b and ea646bcb without the order record's payee, d17d254c, the proof's parse of da99289e and the proof part of 53afe5d7 (R5, R6). Changed for master and D9:
- `SITE` holds R1's values; the terms, prices, years, term start and codes-only are read from the service as before;
- `paymentChecked` is the address proof alone;
- the order's record keeps no payee, which no code reads;
- the proof stays out of the order reference given for support, so 8d956625, 3d76411b and the support copy of da99289e are not taken;
- a refused reveal loads the page again once, in place of the downtime's reload, as `/sale off` replaces the downtime (R8).

Not taken: the downtime, the signed order requests, the GitHub Pages hosting and the API's CORS (master has them), the dispute days of the order's own method (R10), the name address and app link (D7), the wording (the language review), the comparison of `MAINNET` with the chain (24cb8c11).

### Release

1. The owner makes the deploy key and the secret `PAY_DEPLOY_KEY`; 1a and 1d, PR 1's simplex-chat docs, are merged; on that push to master the `card` job publishes the card page at pay.simplex.domains, and then `pages` deploys the names page that frames it.
2. 2a merged and the service released with `[names_btcpay]`'s keys; the start line's values entered in `MAINNET` in 2b; 2b merged once every name invoice made before that release has closed, `expiry_minutes` after the last one, so an open invoice keeps its payment details (R11). 2c pins the merge.
