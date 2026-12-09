# Unavailable payment methods: specification

Part 3 of the plan. Part 1: [1-people.md](1-people.md).

## 1. Types

Store service, `StoreService.Providers`:

```haskell
data ProviderError = ProviderError Text | ProviderTimeout Text | ProviderDenied Text

data Provider = Provider
  { ...
    pMethodsNow :: IO (Either ProviderError [ServicePaymentMethod])
  }

data Methods = Methods
  { msAvailable :: TVar [ServicePaymentMethod],
    msFailed :: TVar [ServicePaymentMethod],
    msDenied :: TVar [PaymentProvider]
  }

providerMethods :: PaymentProvider -> [ServicePaymentMethod]
newMethods :: [Provider] -> IO Methods
checkMethods :: (Text -> IO ()) -> [Provider] -> Methods -> IO ()
runMethodChecks :: (Text -> IO ()) -> [Provider] -> Methods -> IO ()
methodFailed :: Methods -> ServicePaymentMethod -> IO ()
```

- `providerCall` answers `ProviderDenied` for HTTP 401 and 403.
- `msAvailable`: the methods by which a payment can be made now.
- `msFailed`: the methods of failed invoice calls since the current check started.
- `msDenied`: the providers that refused the last check, alerted once.
- `NamesEnv.neMethods`, `OrdersEnv.oeMethods`: `Methods`.
- `Web.Server.NamesSite.methods :: [ServicePaymentMethod]`, read from `msAvailable`.
- `Web.Http.providerFor`: the provider whose `providerMethods` include the method.

Page, `src/screens/checkout.ts`:

```ts
interface CheckoutState { ...; open: Method[] }
type CheckoutEvent = ... | { type: "methods-read"; open: Method[] }
openMethods(names: NamesSite | null): Method[]
usableMethods(open: Method[], c: Checkout): Method[]
methodToPay(c: Checkout, usable: Method[]): Method
payingMethod(s: CheckoutState): Method
```

Page, `src/config.ts` and `src/dom.ts`:

```ts
watchMethods(signal: AbortSignal, wanted: () => boolean, read: () => void): void
withTip<T extends HTMLElement>(node: T, id: string, text: string): T
```

## 2. State machines

A method in the service:

| State | Entered by |
|---|---|
| listed | start, when its provider is configured |
| unlisted | a check whose call failed, other than 401 or 403, or whose answer omits it |
| unlisted | a failed name invoice call of the method |
| unlisted | a check that started before such a failure and ended after it |
| listed | a check that started after the last failure and includes it |
| listed | a check that its provider refused with 401 or 403 |

The method paid with on Check your order:

| Event | `checkout.method` | `checkout.unavailable` | Paid with |
|---|---|---|---|
| page opens | stored choice | stored | `methodToPay` |
| `method-chosen` of a usable method | that method | unchanged | that method |
| `methods-read` | unchanged | cleared when the list includes it | `methodToPay` |
| `order-refused` `method` | unchanged | the method paid with | `methodToPay` |

- Usable: listed by the service, without `checkout.unavailable`.
- `methodToPay`: `checkout.method` when usable, else the first usable of `FALLBACK_METHOD[method]`, card, Bitcoin, Monero, else `checkout.method`.
- `watchMethods` reads only while `refusal` is null and no order is sending.

## 3. Flows

```mermaid
sequenceDiagram
  participant L as Method check lane
  participant B as BTCPay
  participant S as Stripe
  participant V as Methods
  participant O as Invoice calls
  loop 15 s after each check
    L->>V: msFailed cleared
    par BTCPay
      L->>B: GET stores/{id}/payment-methods?onlyEnabled=true
      L->>B: GET /api/v1/server/info
    and Stripe
      L->>S: GET /v1/payment_intents?limit=1
    end
    O-->>V: methodFailed: out of msAvailable, into msFailed
    L->>V: msDenied, alert for a provider new to it
    L->>V: msAvailable = reported methods and those of denied providers, minus msFailed
  end
```

- BTCPay reports a method when the store lists it with `enabled` true and its `syncStatus` entry has neither `available` false nor `summary.synced` false.
- An entry that lacks `paymentMethodId` or `available` is skipped.

```mermaid
sequenceDiagram
  participant T as Tab
  participant W as watchMethods
  participant S as Store service
  T->>W: page opens, Check your order or an order screen
  loop every 30 s, and on visibilitychange
    W->>W: skip when hidden, not wanted or read within 15 s
    W->>S: GET /api/config
    S-->>W: names.methods
    W->>T: methods-read
  end
```

Tooltip: a `span.tip` with `role=tooltip` inside the disabled element, named by its `aria-describedby`, shown by `.tipped:hover > .tip`, as the `.bonus > .tip` of the free days on the order card. The e2e tests hover it in Chromium, Firefox and WebKit.

Tap, Q7's option A, in its own page commit: a `pointerdown` of a pointer other than a mouse on a `.tipped` element adds `tapped`, shown as `:hover`; one elsewhere removes it. A tap on a disabled button gives `pointerdown` and no `click` in Chromium and Firefox.

## 4. Protocol and API

`GET /api/config`, `names.methods`: a list of `"card"`, `"btc"`, `"xmr"`, always present from this version. A page reading no `methods` offers every method; a page before this version ignores the field.

## 5. Changes by module

Service:
- `Providers.hs`: `ProviderDenied`, `Methods`, `newMethods`, `pMethodsNow`, `providerMethods`, `checkMethods`, `runMethodChecks`, `methodFailed`.
- `Providers/BTCPay.hs`: `methodsNow`, `enabledMethods` shared with `logStoreMethods`, `greenfieldAt` for paths outside the store.
- `Providers/Stripe.hs`: `pMethodsNow` as one list of intents.
- `Names/Env.hs`, `Names/Orders.hs`: `neMethods`, `oeMethods`.
- `Web/Http.hs`: `providerFor` by `providerMethods`.
- `Web/Names/Orders.hs`: `providerInvoice` calls `methodFailed` on a failed create.
- `Web/Server.hs`: `NamesSite.methods`.
- `Service.hs`: `runMethodChecks` among the names lanes, with `neReport`.

Page:
- `src/config.ts`: `methods` in `NamesSite`, `watchMethods`.
- `src/dom.ts`: `withTip`.
- `src/screens/checkout.ts`: `open`, `methods-read`, `openMethods`, `usableMethods`, `methodToPay`, `payingMethod`.
- `src/screens/order.ts`: `methods-read` redraws.
- `src/views/checkout.ts`: `watchMethods` on Check your order, Pay disabled with its tooltip when none is usable.
- `src/views/order.ts`: `methodRadios` disables the unavailable methods with tooltips; one watcher per order route for the queued order, the closed invoice and the card order whose form did not load.
- `src/styles.css`: `.tipped` and `.tip`.
- `dev/mock/service.ts`: `names.methods` with every method.

## 6. Tests

| Rule | Test |
|---|---|
| R1 | `testMethodChecks` (NamesOrdersTests): the start list from `newMethods` |
| R2 | `testMethodChecks`; `testFakeMethodsNow`, `testFakeMethodWalletDown`, `testFakeMethodsFail`, `testFakeWrongApiKey` (BTCPayTests); `testFakeMethodsNow`, `testFakeWrongSecretKey` (StripeTests) |
| R3 | `testConfigMethods`, `testKeptOrderPassed`, `testMethodChecks` (a failure during a check) |
| R4 | `watchMethods` in config.test.ts; e2e: Check your order follows the methods while it is open; a closed invoice's Get a new invoice turns on again |
| R5 | e2e: each method not listed disabled, its tooltip on hover; screens `checkout-review-method-off`, `presale-queue-method-off`, `order-card-form-failed-method-off` |
| R6 | `methodToPay`, `payingMethod` and `methods-read` in screens-checkout.test.ts |
| R7 | e2e: with none Pay is disabled, its tooltip on hover; screen `checkout-review-methods-none` |
| R8 | `order-refused` and `methods-read` in screens-checkout.test.ts; screen `checkout-review-method-unavailable` |
| R9 | `openMethods` in config.test.ts; the config fixtures, recorded by `testConfigMethods`, in the page's contract test |
| R10 | log lines of `checkMethods` and `methodFailed` |

## 7. Order of work

1. simplex.domains: the page, which works with the service as deployed, merged after #55.
2. simplex-chat: the service, merged after #8498, with the `apps/simplex-domains` pin to the page's merge.
