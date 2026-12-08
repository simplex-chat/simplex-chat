# Unavailable payment methods

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

On simplex.domains, a buyer learns that card, Bitcoin or Monero cannot take a payment only after pressing Pay. The page then greys the method out and asks for another way to pay.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A buyer opening Check your order while one method cannot take a payment | Sees that method disabled and pays with another |
| U2 | A buyer whose order waits in the queue, its method no longer able to take a payment | Sees it and chooses another method before the invoice is made |
| U3 | A buyer opening Check your order while no paid method can take a payment | Sees that paying is unavailable now; can come back, use a code or pay with ETH |
| U4 | A buyer on Check your order when a method can take payments again | Sees it enabled within a minute, without reloading |
| U5 | A buyer pressing Pay in the seconds between a check and the order | Is told as today that the method is unavailable, and pays with another |
| U6 | A buyer whose card form did not load | Sees only the coins that can take a payment as ways to order again |
| U7 | A buyer with a page opened before this change | Sees the page as before |
| U8 | The operators | Find in the log when a method stops and starts taking payments |

## 3. Product surface

Check your order, Bitcoin unavailable when the page opens:

![Check your order with Bitcoin unavailable](images/1-01-one-unavailable.svg)

Check your order, no paid method available:

![Check your order with no method available](images/1-02-none-available.svg)

An order in the queue whose method became unavailable:

![A queued order whose method is unavailable](images/1-03-queued-order.svg)

Pay refused in the seconds after a check, as today, with the method's new look:

![Check your order after Pay was refused](images/1-04-refused-at-pay.svg)

## 4. Flows

```mermaid
sequenceDiagram
  participant B as Buyer
  participant P as simplex.domains
  participant S as Store service
  participant X as BTCPay, Stripe
  loop every 15 seconds
    S->>X: check
    X-->>S: methods that can take a payment, or an error
  end
  B->>P: opens Check your order
  P->>S: GET /api/config
  S-->>P: names.methods
  P-->>B: methods outside the list disabled
  loop every 30 seconds while the page is open
    P->>S: GET /api/config
  end
  B->>P: Pay
  P->>S: order
  alt the provider takes it
    S-->>P: invoice
  else the provider fails
    S->>S: the method unavailable until the next check
    S-->>P: 503 provider_unavailable
    P-->>B: "Bitcoin is unavailable right now. Please choose another way to pay."
  end
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U3) | A method whose provider is not configured is never offered. |
| R2 (U1, U3, U4) | The service checks each configured names provider every 15 seconds. A failed check makes its methods unavailable; a successful one makes available the methods it reports. |
| R3 (U5) | A failed invoice call makes its method unavailable until the next successful check. |
| R4 (U1, U2, U4) | Check your order and a queued order read the available methods when they open, and every 30 seconds while they stay open. |
| R5 (U1, U2, U6) | An unavailable method is shown disabled, with "Unavailable" under its name, and cannot be chosen. |
| R6 (U1) | When the chosen method is unavailable, Check your order chooses another available method. |
| R7 (U3) | With no method available, Pay is off and one line says that payments are unavailable; codes and ETH stay open. |
| R8 (U5) | A refusal at Pay is shown as today. |
| R9 (U7) | A page opened before this change ignores the new field; a page that reads no list offers every method. |
| R10 (U8) | The service logs each change of a method's availability. |

## 6. System design

```mermaid
flowchart LR
  BT["BTCPay<br/>store methods, server sync status"]
  ST["Stripe<br/>payment intents"]
  C["Store service<br/>method check, every 15 s"]
  A[("available methods<br/>in memory")]
  O["Store service<br/>name orders, invoice queue"]
  CFG["GET /api/config<br/>names.methods"]
  P["simplex.domains<br/>Check your order, queued order"]
  BT --> C
  ST --> C
  C --> A
  O -->|"failed invoice call"| A
  A --> CFG
  CFG --> P
```

A method's availability in the service:

```mermaid
stateDiagram-v2
  [*] --> Available: provider configured, at start
  Available --> Unavailable: check failed, or invoice call failed
  Unavailable --> Available: check succeeded
```

## 7. Core types

```
GET /api/config
  names.methods   list of "card", "btc", "xmr": the methods that can take a payment now; absent from an older service

Provider
  pMethodsNow     the methods the provider can take a payment by now, or why it cannot be asked
```
