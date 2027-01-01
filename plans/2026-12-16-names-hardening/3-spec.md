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
  stripeKeys: string[]     // the card page's Stripe publishable keys, tried in order (D16)
  cardOrigin: string       // the card page's origin, which the names page frames
  pageOrigins: string[]    // the names page's origins, whose messages the card page takes
}

export const MAINNET: Deployment   // [pk_live_ of the names Stripe account] (D11), https://pay.simplex.domains, https://simplex.domains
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
  | { type: "mounted"; standIn?: true }   // standIn from the dev stand-in alone (D21)
  | { type: "height"; px: number }
  | { type: "paid" }
  | { type: "invalid" }
  | { type: "declined"; message: string }
  | { type: "failed" }
```

### Pull request 2

`Deployment` gains the values of R1, and `cardOrigin` becomes a list (D16):

```ts
  chainId: number
  tld: string
  sponsors: string[]
  namePolicies: string[]
  resolvers: string[]
  cardOrigins: string[]               // in place of cardOrigin
  bitcoinHrp: string
  bitcoinReceiveKeys: string[]        // compressed public keys of the receiving branch, 0x-prefixed
  moneroSubaddressPrefix: number
  moneroPrimaryAddresses: string[]
  withholdUnproven: boolean           // false in MAINNET until enforcement (D17); true in LOCAL
```

`DAPP_URL`, the address that Pay with ETH opens, stays in `views/checkout.ts`, as master holds it. `ChainInfo` and `Checkout.chain` are removed: the chain id and the TLD are read from `SITE`; the sponsor, the resolver and the card origin from `/api/config`, and the name policy from the acceptance the service asks for, each only when its `SITE` list holds it, compared as lowercase hex or as the exact origin. An answer naming another value is read as one the page cannot read (`configOf`, `checked` in `api.ts`). The registrar and the controller are not held: the sponsor's `controller` and the name policy's `controller` and `registrar` are immutables (ens-contracts `docs/upgrades.md`).

```ts
// config.ts: NamesSite gains the values the service names
  sponsor: string
  resolver: string
  cardOrigin: string

// api.ts
export type AddressProof = { type: "btc"; keyTweak: string } | { type: "xmr"; spendTweak: string; viewProof: ViewProof }
// InvoiceView gains addressProof?: AddressProof

// store.ts: OrderRecord gains the offset of its address's proof, keyTweak or spendTweak, as 64 hex digits (D15)
  offset?: string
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

- `BTCPayConfig` gains `bPayees :: Maybe Payees`, `data Payees = Payees {payBitcoin :: BitcoinKey, payMonero :: MoneroKey, cancelUnproven :: Bool}`: required in `[names_btcpay]`, unknown keys of `[btcpay]`.
- `StripeConfig` gains `sCardOrigin :: Maybe Text`: required in `[names_stripe]`, an unknown key of `[stripe]`.
- `ProviderInvoice` gains `piAddressProof :: Maybe AddressProof`; `NewNameInvoice` and `InvoiceRow` gain the proof.
- `NameCommand` gains `NCAddressChecked {invoiceId :: InvoiceId, result :: AddressCheck}`, `data AddressCheck = ACOk | ACFailed`, the page's report. `commandScope` gives it `NCTRead` with `readLimit`, as `NCReadInvoice`, so `NameCommandTag` and the page's binding are unchanged.

## 2. State machines

The card frame, in the names page:

| State | Event | Next |
|---|---|---|
| framed | `mounted` from the card page's origin and frame | mounted; with `standIn`, the box marked `stand-in`, without the room for Stripe's form (D21) |
| framed | `failed`, or no answer in 25 s | failed: the card-not-confirmed page |
| mounted | Pay: the frame covers the window and the page does not scroll; `confirm` sent with the box's place | confirming |
| confirming | `height` | confirming: the form's height kept for the outcome |
| confirming | `paid` | submitted |
| confirming | `invalid` or `declined` | mounted: the frame the form's size again, with the note |
| confirming | a load of the frame, as a redirect away | failed: the card-not-confirmed page, the window uncovered |
| mounted | a load of the frame | lost: Pay leads to the card-not-confirmed page, without covering |

The card page draws nothing until a `mount` from one of `SITE.pageOrigins`, from its parent; then it takes messages only from that origin. It answers `failed` to a `confirm` it cannot carry out, before a mount or without a form, so every cover ends. At `confirm` it places its form where the frame was, its background transparent, so the form stays in place and Stripe's 3-D Secure overlay covers the window (D10); at the outcome the form is in the flow again. A confirmation has no time limit: the cover ends at Stripe's answer or at a load of the frame (D22).

The box is marked `wide` while it is 599 px wide or more: before the first paint after the card frame is appended, and at each later change of its width. The card page never scrolls (D23). While the frame covers the window, the page's scrollbar is hidden and the page is padded by its width, so nothing under the frame moves.

A mismatched payee, per coin, in the names BTCPay provider:

| State | Event | Next |
|---|---|---|
| matching | an invoice's address differs from the derived one | mismatched: operators told; invoice cancelled when `cancel_unproven` is on |
| mismatched | another one differs | mismatched: invoice cancelled when `cancel_unproven` is on |
| mismatched | an invoice of the coin proven | matching |

Every comparison is logged with the invoice's id, coin, address and proof, and counted (section 4, Metrics), in either state.

The two switches (D17), each read at its start, the setting at the service's start and the value at the page's load:

| Switch | Off, the first release | On, enforcement | Turned off by |
|---|---|---|---|
| `[names_btcpay] cancel_unproven` | a mismatched invoice is answered without a proof | it is cancelled and refused | the setting, and a restart |
| `SITE.withholdUnproven` | every address is drawn | an unproven address is withheld, with the warning | a page release |

## 3. Flows

```mermaid
sequenceDiagram
  participant N as Names page
  participant C as Card page
  participant T as Stripe
  N->>C: iframe from the card origin, SITE's in PR 1, the one the service names in PR 2
  N->>C: mount at the frame's load: clientSecret, dark
  loop each of SITE.stripeKeys, until one reads it
    C->>T: retrievePaymentIntent with the key
  end
  alt read: a held account's (D12)
    C->>C: Payment Element mounted with that key
    C-->>N: mounted, height
    N->>N: frame covers the window
    N->>C: confirm, the frame's former place
    C->>C: form placed there
    C->>T: confirmPayment, 3-D Secure over the whole window
    C-->>N: paid, invalid or declined
    N->>N: frame the form's size again
  else unread by every key: another account's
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
  S->>S: logged with the invoice; simplex_store_names_address_derivations_total counted
  opt differs
    S->>G: told, once while it lasts
  end
  alt differs, cancel_unproven on
    S->>V: invoice cancelled
    S-->>P: 503 provider_unavailable; a queued order kept for the next pass
  else
    S-->>P: invoice, address, addressProof when equal
    P->>P: address derived from SITE's keys and the proof; the offset kept in the order's record
    P->>S: addressChecked: invoiceId, result, once per invoice and load
    S->>S: simplex_store_names_address_reports_total counted; a failure logged with the invoice
    P->>P: drawn, or withheld when unproven and SITE.withholdUnproven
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

Badge invoices are answered as before. A mismatched invoice with `cancel_unproven` off is answered without `addressProof`.

### The page's report

A signed names command, as `cancelWaiting`, sent once per invoice and page load when the page has checked the invoice's address, under the `read` tag and its limit, 120 a minute:

```json
{"type": "addressChecked", "invoiceId": "<id>", "result": "ok"}
```

- `result` is `ok` or `failed`; the coin is the invoice's.
- Answered `{"invoiceId": "<id>"}`. An invoice of no order, or of another owner's order, is answered `404 not_found`, as `ownedRegistration` answers a read; the signer's own invoice that is not Bitcoin or Monero, `400 bad_request`.
- A `failed` result is logged: `names: the page could not prove the address of invoice <id>, <coin>`.

### `/api/config`

`names` gains `cardOrigin`, from `[names_stripe] card_origin`. Its `sponsor` and `resolver`, answered as now, are read again by the page (D16).

### `[names_btcpay]` and `[names_stripe]`

```
[names_btcpay]
btc_xpub = xpub…        ; the store's Bitcoin wallet, single signature, native SegWit: tpub for tb and bcrt
btc_hrp = bc            ; bc, tb or bcrt
xmr_address = 4…        ; the store's Monero wallet's primary address
xmr_view_key = …        ; its private view key, 64 hex digits, as BTCPay's view-only wallet has it
cancel_unproven = off   ; on: an invoice whose address is not derived from the keys is cancelled and refused

[names_stripe]
card_origin = https://pay.simplex.domains   ; the card page's origin that the names page frames
```

- `btc_xpub`, `btc_hrp`, `xmr_address` and `xmr_view_key` are required with `[names_btcpay]`, and `card_origin` with `[names_stripe]`. In `[btcpay]` and `[stripe]` they are unknown keys, which the start warns of and ignores. A value that does not parse stops the start: an xpub of another wallet type, a view key of another address, an origin with a path.
- `cancel_unproven` is `off` when absent.
- At start: `btcpay: the names page holds: bitcoin receive key <hex>; monero primary address <address>`, the values the operators compare with the payee keys script's output (R13).
- Each name invoice: `btcpay: name invoice <id>, <coin>, <address>, proof <proof>` or `…, not derived from the keys`.

### Metrics

Counted in memory from the service's start, beside `simplex_names_refresh_failures_total`, so a restart sets them to 0; the log lines above are the durable record:

| Metric | Value |
|---|---|
| `simplex_store_names_address_derivations_total{coin, result}` | the service's comparisons of name invoices' addresses, `btc` or `xmr`, `matched` or `mismatched` |
| `simplex_store_names_address_reports_total{coin, result}` | the page's reports, `ok` or `failed` |

### The order's reference

For an order whose record keeps an offset, every reference the page shows or copies is `<reference>.<offset>`: the 32 bytes of the offset in base64url without padding, 43 characters. The operators' commands take the part before the dot.

### Recovery

The payee keys script, `npm run payee-keys` in `webapp/`, offline, on the page's own derivations (`src/crypto/payees.ts`):

| Command | Prints |
|---|---|
| `-- --btc <xpub or zpub>` | the `bitcoinReceiveKeys` entry, the receiving branch's public key, and the first receiving address, `0/0` |
| `-- --xmr <primary address> <private view key>` | whether the view key is the address's, as the service checks it, and the `moneroPrimaryAddresses` entry |
| `-- recover --btc <xprv or zprv> <offset>` | the private key `k + t mod n` of the receiving branch's key `k`, as mainnet WIF, compressed, and its P2WPKH address |
| `-- recover --xmr <private spend key> <private view key> <offset>` | the spend key `b + m mod L`, the view key `a`, and the primary-form address of `(D, A)` |

The offset is as the reference shows it. The operators sweep the WIF into the main wallet (Sparrow: Tools, Sweep Private Key, native SegWit; Electrum: `p2wpkh:<WIF>`; Bitcoin Core: descriptor `wpkh(<WIF>)`), and for Monero generate a wallet with `monero-wallet-cli --generate-from-keys` from the three values, refresh it from a height before the payment and `sweep_all` to the main wallet.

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
| `webapp/src/stripe.ts` | the PaymentIntent read with each held key, in order, before the form is mounted with the key that reads it; the form created with `layout: "tabs"`, which for a card alone draws its fields at once and no container (D23, D24); the message types; the key no longer kept here |
| `webapp/src/card-frame.ts` | new: the frame from `SITE.cardOrigin`, the messages, `MountedCard` for the order's page; the frame covering the window while a payment is confirmed (D10), the page padded by its scrollbar's width meanwhile; the box marked `wide` while it is 599 px wide or more, by a ResizeObserver, disconnected when the frame is removed (D23) |
| `webapp/card/` | new: `index.html`, `main.ts`, `card.css`, `vite.config.ts`; the card page and the dev server's stand-in form; the card page with `overflow: hidden`, so it never scrolls (D23); `public/.nojekyll`, empty, so GitHub Pages serves the built files without Jekyll |
| `webapp/src/views/order.ts` | the frame in place of Stripe's form; the stand-in removed |
| `webapp/src/styles.css` | the frame's box, its room for Stripe's form alone, 261 px, and 172 px in a box marked `wide`, the greater of the heights the tabs form draws at in Manrope in Chromium and Firefox (D23), and the frame over the window while it covers it; the stand-in's styles moved to `card/card.css` |
| `webapp/vite.config.ts` | `__MAINNET__`; the CSP without Stripe's hosts, `frame-src` `SITE.cardOrigin` |
| `webapp/index.html` | the preload's comment without the Stripe key |
| `webapp/package.json`, `tsconfig.json`, `.gitignore`, `compose.yaml`, `playwright.config.ts` | `dev:card`, `build:card` into `dist-card/`; the card page's dev server for the tests and compose |
| `.github/workflows/webapp.yml` | the built page's tests on `vite build --mode devchain`, with the card tests; the job `card`, on a push to master, with read-only contents, in the environment "pay.simplex.domain release" (D20): `npm run build:card`, then simplex-chat/pay.simplex.domains checked out with the deploy key in that environment's secret `PAY_DEPLOY_KEY`, and `dist-card/` pushed to its master branch, its `CNAME` and `README.md` kept; then the step "Wait for pay.simplex.domains to serve this card page", which reads https://pay.simplex.domains/, the address `card-frame.ts` frames, every 10 seconds until it is the pushed `index.html` byte for byte, and fails after 15 minutes, within the job's 20 (D19); `pages` waits for `card` (D13), so a missing, revoked or wrong key, or a card page not served in time, fails `card` and skips `pages`, and no change of the names page deploys until it is fixed |
| `webapp/README.md` | the card page, its messages and checks; the `card` job; Hosting |

pay.simplex.domains keeps no code: its master holds `CNAME`, `README.md` and the built card page, which GitHub Pages serves from that branch (legacy Pages) with HTTPS enforced. Made by the owner before PR 1 is merged:
- an SSH key pair;
- its public key as a deploy key with write access in simplex-chat/pay.simplex.domains;
- its private key as the secret `PAY_DEPLOY_KEY` of the environment "pay.simplex.domain release" in simplex-chat/simplex.domains, whose deployment branch rule admits `master` alone;
- no repository secret named `PAY_DEPLOY_KEY` in simplex-chat/simplex.domains: one made earlier is deleted.

### Pull request 1, simplex-chat

| File | Change |
|---|---|
| `apps/simplex-store-service/README.md`, `docs/names.md` | the names page reads no Stripe key from `/api/config`; Stripe.js runs only in the card page on pay.simplex.domains |

### Pull request 2, simplex.domains

| File | Change |
|---|---|
| `webapp/src/site.ts` | the R1 values and `withholdUnproven` in `MAINNET` and `LOCAL`; `cardOrigins` in place of `cardOrigin` |
| `webapp/src/config.ts` | `/api/config` read for the mode, the term start and the methods, and for the sponsor, the resolver and the card origin, each only when `SITE` lists it |
| `webapp/src/api.ts` | `ChainInfo` removed; `AddressProof` parsed in an invoice; the acceptance's policy only when `SITE` lists it; `addressChecked` |
| `webapp/src/crypto/payees.ts` | new: `bitcoinProven`, `moneroProven` |
| `webapp/src/flow.ts` | the registration, the acceptance and the link edits signed over `SITE`'s chain id and TLD and the listed sponsor, name policy and resolver the service names |
| `webapp/src/card-frame.ts`, `vite.config.ts` | the frame from the card origin the service names; the CSP's `frame-src` lists `SITE.cardOrigins` |
| `webapp/src/session.ts`, `index.html` | `Checkout.chain` removed, and its test in the first-frame script |
| `webapp/src/views/*.ts` | `SITE` and the listed values in place of the service's chain values |
| `webapp/src/screens/order.ts`, `views/order.ts` | the address checked and reported once per invoice and load; drawn when proven or while `withholdUnproven` is false, else the warning of part 1 |
| `webapp/src/store.ts`, `views/order.ts`, `views/names.ts`, `views/shell.ts` | the offset kept in the order's record; appended to the order's reference where the page shows or copies it |
| `webapp/scripts/payee-keys.ts`, `package.json` | new: `npm run payee-keys`, section 4 |
| `webapp/dev/mock/*`, `dev/deploy.ts` | addresses and proofs derived from the dev keys, `otherWallet` of `/control/search` for another wallet's address; `addressChecked` counted for the tests; `cardOrigin` answered; the deploy compared with `LOCAL` |
| `webapp/package.json` | `@scure/base` |
| `webapp/README.md` | the held values and lists, the proofs, the report, the offset, the switch |

### Pull request 2, simplex-chat

| File | Change |
|---|---|
| `Providers/AddressProof.hs` | new, from #8344 |
| `Config.hs` | the keys of `[names_btcpay]`, `card_origin` of `[names_stripe]` |
| `Providers.hs`, `Providers/Stripe.hs` | `piAddressProof` |
| `Providers/BTCPay.hs` | the payment method's indices read; each name invoice proven, logged and counted, and cancelled when mismatched with `cancel_unproven` on; told once while it lasts; the start line |
| `Web/Names/Orders.hs`, `Store/Invoices.hs`, migrations | the proof stored and answered; `addressChecked` counted and a failure logged |
| `Web/Server.hs` | `cardOrigin` in `/api/config` |
| `Web/Names.hs` | `NCAddressChecked` in `NameCommand` and `commandScope` |
| `Metrics.hs` | the two counters |
| `Service.hs` | the report function to the names BTCPay provider |
| `README.md`, `docs/names.md`, both `store_service.ini.example` | the keys, the proof, the switch, the metrics, how a listed value changes, the wait before a contract is replaced (R7); the sections "Setting the names wallet keys", with the owner's steps of R13, and "Recovering a payment" (D15) |
| `scripts/store-service/dev/contract-run.sh` | the page built with `--mode devchain`; the page's cases that only the mock's controls reach left out |
| `scripts/store-service/Dockerfile` | the image's names page built with `--mode devchain`, so the dev deployment (`dev/chain.sh`, `serve_webapp = on`) holds `LOCAL` |
| `tests/Bots/StoreService/NamesPageService.hs` | the fake BTCPay paying to the dev keys of `[names_btcpay]` |
| `apps/simplex-domains` | the page's pull request head, then its merged commit |

The card page of `LOCAL`, `http://127.0.0.1:5180`, is the card page's dev server. contract-run.sh gets it from the page's Playwright config, which starts that server for every run. The dev deployment does not serve it, so its card form does not load there.

## 7. Tests

| Rule | Test |
|---|---|
| R2 | `test/stripe.test.ts`: a PaymentIntent no held key can read, as another account's, leaves the form unmounted; one that the second key reads is mounted with that key; a Stripe outage, unloaded. `e2e/card.spec.ts`: a PaymentIntent the key cannot read leads to the card-not-confirmed page. |
| R3 | `test/build.test.ts`: the names page's production build includes no Stripe host, and its CSP frames `MAINNET.cardOrigin` alone; the card page's build loads Stripe.js. `e2e/card.spec.ts`: a mount from another origin draws nothing; `paid` or `height` from another origin or from the names page is ignored; the built page's CSP admits no Stripe host. |
| D10 | `e2e/card.spec.ts`: while a payment is confirmed, the frame covers the window with the form over its box and the page does not scroll, and at the outcome it is the form's size again; a load of the frame during a confirmation leads to the card-not-confirmed page with no cover left. |
| D21 | `e2e/card.spec.ts`: the card box mounted at 598 px holds 261 px and at 599 px holds 172 px for Stripe's form, in a page 17 px narrower than its window, and no room for the dev stand-in; the phone screens of `order-pay-card-*` recorded. |
| D23, D24 | `test/stripe.test.ts`: the form is created with `layout: "tabs"` and no wallet. `e2e/track.spec.ts`: the stubbed form at the tabs layout's heights fits its room at each window, the room taken from the box's width. A check against a Stripe sandbox, not in CI: the real form draws its fields at once, in Chromium and Firefox, desktop and phone, light and dark, mounted dark and switched after the mount. Its heights, with the faces passed as data: URLs so that the form is in Manrope: 167 px in Chromium and 172 px in Firefox with the number, expiry and CVC in one row, from a 599 px box in Chromium and a 592 px box in Firefox; 253 and 261 px in the narrower boxes measured, from 328 px. So in Firefox a box of 592-598 px holds 89 px more than its form. WebKit, in the fallback font only: 169 and 255 px, one row from a 599 px box. With a postal code field, as for the United States: 338 px in Chromium and 350 px in Firefox on phones, 341 px in WebKit in the fallback font; the box grows. With classic scrollbars, 15 px in Chromium and 17 px in Firefox, the card page draws none; paid, declined and both 3-D Secure outcomes, desktop and phone, with the challenge inside the window; the form's left edge and the box's width the same before Pay and during the challenge, at 1280 px and at every window of 632-648 px. The room follows a resize of the box from 358 to 600 px and back. |
| R11, PR 1 | `test/build.test.ts`: the card page builds with the held keys, at least one; the `card` job pushes it on master, waits until pay.simplex.domains serves it, and `pages` deploys after it. |
| R1, R3 | `test/config.test.ts`: a sponsor, resolver or card origin in `/api/config` that `SITE` lists is used, the second of a list included; one it does not list, or another chain id or TLD, makes the answer unreadable and changes nothing signed; `test/flow.test.ts`: the digests over the listed values; an acceptance under an unlisted policy is unreadable; `test/build.test.ts`: a production build includes `MAINNET`'s addresses alone, and its CSP frames `MAINNET.cardOrigins` alone. |
| R4 | Service: BIP-32 vector 1, BIP-84 and BIP-173 vectors, monero-python's stagenet subaddresses; addresses made by the wallets themselves, Bitcoin Core's `deriveaddresses` at the receiving indices 0 to 4 and 2147483647, the last unhardened one, and `monero-wallet-cli` stagenet subaddresses 0 to 4 of accounts 0 and 1, fixtures recorded with their commands; the view proof verified by an implementation in the tests; another address with `cancel_unproven` on cancelled and answered 503, with it off answered without a proof, told once at checkout and in the queue in both; every comparison logged and counted; another wallet type refused at start; a badge crypto invoice unchanged; fixtures `invoice-btc-open.json`, `invoice-xmr-open.json`, `vectors-address-proofs.json`, `deployment.json`. |
| R5, R6 | Page: `test/payees.test.ts` on the service's vectors and the wallets' fixtures, a second key in the list included; `test/contract/store.test.ts`: the recorded invoices proven with `deployment.json`; `test/screens-order.test.ts`: an unproven address drawn while withholding is off; e2e: an address of another wallet withheld, with the warning, as `LOCAL` withholds; each check reported once, `ok` or `failed`; the screen recorded. Service: `addressChecked` counted per coin and result, a failure logged, another owner's invoice answered `404 not_found`, the signer's card invoice `400 bad_request`. |
| R12 | Page: the offset kept from the proof; e2e: a Bitcoin and a Monero order's reference with the offset, on the screens and in the copied text, the screens recorded. Script: `recover` on the service's vectors: the WIF's key gives the P2WPKH address; `(b + m)·G = D`, and the printed address encodes `(D, A)`. |
| R13 | Script: `--btc` with an xpub and with the same zpub prints the same entry, and the first receiving address equal to Bitcoin Core's fixture; `--xmr` refuses a view key of another address. |

Every screen a change alters is recorded in `webapp/e2e/screens/`.

## 8. Order of work

```mermaid
flowchart LR
  K["the owner: deploy key, PAY_DEPLOY_KEY in the environment pay.simplex.domain release"] --> C["1a and 1d merged"]
  A["1a simplex.domains: card page with its keys, card job"] --> C
  A2["1d simplex-chat: docs of the card page"] --> C
  C --> D["card job: card page pushed to pay.simplex.domains and served, then the names page deployed"]
  D --> E["2a simplex-chat: proofs, reports, metrics, card origin, page pinned to 2b's head"]
  E --> F["2a merged, service released: cancel_unproven off, card_origin set"]
  F --> P["the owner: payee keys script on the wallets' keys, compared with the start line"]
  P --> G["2b simplex.domains: lists filled, withholding off, merged"]
  G --> H["2c simplex-chat: page pinned to 2b's merge"]
  H --> W["watching: no mismatch and no failed report for the period the owner sets"]
  W --> X["cancel_unproven on and a restart; a page release with withholdUnproven"]
```

### Pull request 1

From simplex.domains #33: 633842ec, 6ac65f50, 443e3ea2; the card parts of 631c5a45 (`CONFIRM_FAILED` shared), 5dc2b25b (production origins matched exactly) and 109cdb98 (a Stripe outage read as an unloaded form). Changed for master:
- `SITE` has the card's three values alone, the Stripe keys as a list (D16);
- a PaymentIntent the key cannot read leads to the card-not-confirmed page, as a form that does not load, so no new screen;
- `paid` includes no id, which no code reads;
- the PaymentIntent's amount, currency, `livemode` and payment method types are not compared, as the account alone is checked (D12).

### Pull request 2

From simplex-chat #8344: 187c7cfd1e, e8de730995, 607babf7cd, df7938a4cd, fd3da4b843, 3b8c90ef10, 83b6fbff20, 8e9d3bd676, 001700ccb0, 9401bf1d15, 9ef42e408c, d0626dfbbd, the proof parts of c3b67b3d3d, cc2cda4cc2, 6e36de7f70 (R4); the payee keys of c2f3ce7686, and the page builds and case exclusions of add683eefa, b2c8e345ce, 90957fab6c. Changed for master:
- the keys are read from `[names_btcpay]` (#8464), whose provider serves name invoices alone, so `InvoiceKind` is not passed to the providers;
- the keys are required there, so 7ea770a995 and 7c0b047cee, the refusal of a coin without keys, are not taken;
- a mismatch is told to the operators' group, once while it lasts, by the provider, which both the checkout and the queue call;
- a mismatched invoice is cancelled only with `cancel_unproven` on, and every comparison is logged and counted (D17).

From simplex.domains #33: fa7e15ab, 3669bc53, 748713c2, b8804e3c, 243ea8a8 for the R1 values alone; a348524b and ea646bcb with the order record's offset alone, d17d254c, the proof's parse of da99289e and the proof part of 53afe5d7 (R5, R6, R12); the place of 8d956625's reference, with the offset in place of the proof (R12). Changed for master and D9:
- `SITE` holds R1's values, the sponsor, name policy, resolver and card origin as lists (D16); the terms, prices, years, term start and codes-only are read from the service as before;
- `paymentChecked` is the address proof alone, drawn unproven while `withholdUnproven` is false (D17);
- the order's record keeps the offset, which the reference includes (D15), not the whole payee;
- 3d76411b and the support copy of da99289e are not taken.

Not taken: the cleared reveal and the page's reload for a refused signature, #8344's e468a71842, b470786acb, add91b8fc2, f7ad14e16f and 5d51544d4e (D14), the downtime, the signed order requests, the GitHub Pages hosting and the API's CORS (master has them), the dispute days of the order's own method (R10), the name address and app link (D7), the wording (the language review), the comparison of `MAINNET` with the chain (24cb8c11).

### Release

1. The owner makes the deploy key and the secret `PAY_DEPLOY_KEY` of the environment "pay.simplex.domain release", and keeps no repository secret of that name; 1a and 1d, PR 1's simplex-chat docs, are merged; on that push to master the `card` job publishes the card page at pay.simplex.domains and waits until it is served, and then `pages` deploys the names page that frames it.
2. 2a merged and the service released with `[names_btcpay]`'s keys, `cancel_unproven` off, and `[names_stripe] card_origin`.
3. The owner runs the payee keys script offline on each wallet's own public keys, never the server's, and compares its output with the wallet's first receiving address, with BTCPay's, and with the service's start line (R13). The entries go into `MAINNET`'s lists in 2b, which is merged with `withholdUnproven` false and never with an empty list; it draws every address, so an invoice made before the service's release keeps its payment details. 2c pins the merge.
4. Watching: `simplex_store_names_address_derivations_total{result="mismatched"}` and `simplex_store_names_address_reports_total{result="failed"}` stay unchanged for the period the owner sets (D17).
5. Enforcement: the operators set `cancel_unproven = on` and restart the service; a page release sets `withholdUnproven`. Each is turned off the same way.
