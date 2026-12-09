# Unavailable payment methods

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

## 1. Problem

On simplex.domains, a buyer learns only after pressing Pay that a payment by card, Bitcoin or Monero cannot be made now. The page then greys the method out and asks for another way to pay.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A buyer opening Check your order while one method is unavailable | Sees that method disabled, reads why on hover, and pays with another |
| U2 | A buyer whose order waits in the queue, its method now unavailable | Sees it disabled and chooses another method before the invoice is made |
| U3 | A buyer opening Check your order while every paid method is unavailable | Sees Pay disabled and reads why on hover; can come back, use a code or pay with ETH |
| U4 | A buyer on Check your order when a method is available again | Sees it enabled within 65 seconds, without reloading |
| U5 | A buyer pressing Pay in the seconds between a check and the order | Is told as today that the method is unavailable, and pays with another |
| U6 | A buyer whose card form did not load | Sees the coins that are unavailable disabled among the ways to order again |
| U7 | A buyer with a page opened before this change | Sees the page as before |
| U8 | The operators | Find in the log when a method becomes unavailable and available again; are told in the group when a provider refuses the check for its API key |

## 3. Product surface

Check your order, Bitcoin unavailable when the page opens, with its tooltip on hover:

![Check your order with Bitcoin unavailable](images/1-01-one-unavailable.svg)

Check your order, no paid method available, with Pay's tooltip on hover:

![Check your order with no method available](images/1-02-none-available.svg)

An order in the queue whose method became unavailable, with the tooltip on hover:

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
  loop 15 seconds after each check
    S->>X: check
    X-->>S: the available methods, or an error
  end
  B->>P: opens Check your order
  P->>S: GET /api/config
  S-->>P: names.methods
  P-->>B: methods outside the list disabled, a tooltip on hover
  loop every 30 seconds while the tab is in view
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
| R2 (U1, U3, U4) | The service checks the configured names providers, 15 seconds after each check ends. The methods of a failed check are unavailable; the methods a check reports are available. A provider that refuses the check for its API key keeps its methods available, and the group is told once. |
| R3 (U5) | After a failed invoice call, its method is unavailable until the end of the first check that starts after the failure. |
| R4 (U1, U2, U4) | Check your order and a queued order read the available methods when they open, every 30 seconds while the tab is in view, and once when it comes back into view. |
| R5 (U1, U2, U6) | An unavailable method is disabled, with no text added; on hover a tooltip says that it is unavailable right now. A phone has no hover, so there it is only disabled. |
| R6 (U1) | The checkout keeps the buyer's method and pays with it while it is available, else with another available method. |
| R7 (U3) | With no method available, Pay is disabled, with no text added; on hover its tooltip says that payments are unavailable. Codes and ETH stay open. |
| R8 (U5) | A refusal at Pay is shown as today, until a later read lists the method again. |
| R9 (U7) | A page opened before this change ignores the new field; a page that reads no list offers every method. |
| R10 (U8) | The service logs each change of a method's availability. |

## 6. System design

```mermaid
flowchart LR
  BT["BTCPay<br/>store methods, server sync status"]
  ST["Stripe<br/>payment intents"]
  C["Store service<br/>method check, 15 s after each"]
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
  Unavailable --> Available: a check that started after the failure succeeded, or was refused for the key
```

## 7. Core types

```
GET /api/config
  names.methods   list of "card", "btc", "xmr": the methods by which a payment can be made now; absent from an older service

Provider
  pMethodsNow     the methods by which the provider can take a payment now, or why it cannot be asked
```
