# Checkout declaration

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification: [3-spec.md](3-spec.md).

## 1. Problem

Before a name is bought or registered, the buyer confirms with a tick that the sanctions restrictions do not apply. The version of the confirmed text is stored with the sale.

The apps' Conditions of Use (PRIVACY.md, "Changes to the conditions") state "You will comply with all applicable export control and trade sanctions laws." The Names Conditions (docs/NAMES-CONDITIONS.md) have no sanctions or export control clause. The declaration is a box and a text of its own, and neither document changes.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A buyer on Check your order, paying by card, Bitcoin or Monero | Ticks "I confirm that sanctions don't apply to me."; Pay stays off until it is ticked |
| U2 | A person registering a name with a code | The same box on Check your order; Register with your code stays off until it is ticked |
| U3 | An owner selecting a name for an order whose name was taken | The same box on Check your order |
| U4 | A buyer registering from a wallet in the dApp | The same box on the Pricing step; Next stays off until it is ticked |
| U5 | A buyer who presses the box's word "sanctions" | Reads the restrictions and their version in a dialog |
| U6 | The operators | Find the version each sale confirmed |
| U7 | A buyer on a page opened before the change | The order is not placed; a reload shows the box |

## 3. Product surface

Check your order on simplex.domains: the box under the terms box; for a community name, whose terms are accepted on their own step, the box alone.

| Desktop | Phone |
|---|---|
| ![Check your order with the box](images/1-01-check-your-order-desktop.png) | ![Check your order with the box, phone](images/1-01-check-your-order-phone.png) |

The text, in a dialog on Check your order, which the box's word "sanctions" opens:

| Desktop | Phone |
|---|---|
| ![The restrictions dialog](images/1-02-restrictions-desktop.png) | ![The restrictions dialog, phone](images/1-02-restrictions-phone.png) |

The text, version 1, until the owner's amended text takes its place as version 1:

> **Sanctions restrictions**
>
> Version 1
>
> You confirm that these restrictions do not apply to you by ticking the box when you buy or register a name.
>
> SimpleX names cannot be bought or registered by:
>
> - anyone located in North Korea, Crimea (including Sevastopol), or the Donetsk or Luhansk regions of Ukraine;
> - Russian and Belarusian nationals and residents, unless they are also Swiss, EEA or UK nationals or hold a Swiss, EEA or UK residence permit;
> - anyone buying or registering a name for the government of Iran, Cuba, North Korea, Russia or Belarus, or for the Cuban Communist Party;
> - Cuban government and Communist Party officials;
> - anyone on a sanctions list, or buying or registering a name for someone who is.

app.simplex.domains, Pricing: the same box under the terms box, opening the same dialog.

## 4. Flows

An order on simplex.domains:

```mermaid
sequenceDiagram
  participant B as Buyer
  participant P as simplex.domains
  participant S as Store service
  B->>P: ticks the terms box and the restrictions box
  P->>S: order, code order or selection of a name, with the version
  alt version sent
    S->>S: the order's checks as before, the version stored with the order
    S-->>P: the order's answer as before
  else no version
    S-->>P: 400 bad_request, nothing written
    P-->>B: The order could not be placed
  end
```

A new invoice, or another payment method, chosen on an order's page sends the version stored with that order, which its view answers; the order's page shows no box.

A registration in the dApp:

```mermaid
sequenceDiagram
  participant B as Buyer's wallet
  participant D as dApp
  participant S as Store service
  B->>D: ticks the terms box and the restrictions box on Pricing
  D->>S: name check with the wallet and the version
  S->>S: the version stored with the wallet and the name
  S-->>D: the check's answer
  B->>D: commit and register
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U3, U4) | An order, a code order, a selection of a name and a dApp registration are sent only with the box ticked; the box is unticked when the checkout opens. |
| R2 (U5) | The box's word "sanctions" opens the text, and the text states its version. |
| R3 (U6) | The service stores the version sent with each order, code order, change of method of a waiting order, selection of a name and dApp name check. |
| R4 (U7) | An order, a code order or a selection of a name without a version is refused, and nothing is written; every other request is answered as before. |
| R5 (U1) | An order placed again from an order's page sends the version stored with that order. |

## 6. System design

```mermaid
flowchart LR
  T["Restrictions text, version N<br/>a dialog on Check your order and on Pricing"]
  P["simplex.domains<br/>Check your order"]
  O["simplex.domains<br/>an order's page"]
  D["app.simplex.domains<br/>Pricing"]
  S["Store service"]
  DB[("order: declaration_version<br/>dApp check: version")]
  T --- P
  T --- D
  P -->|"order, code order, selection: version N"| S
  O -->|"new invoice, other method: the order's version"| S
  D -->|"name check: version N"| S
  S --> DB
  S -->|"the order's view: its version"| O
```

## 7. Core types

```
POST /api/names, commands order, codeOrder and selectName
  declaration     the version of the restrictions text, an integer from 1

POST /api/invoice (name), POST /api/name/register, POST /api/registration/ID/name
  declaration     as above

registration view
  declaration     the version stored with the order; null for an order placed before this change

name_registrations
  declaration_version   the version the order, or the latest selection of its name, confirmed; NULL before this change
```
