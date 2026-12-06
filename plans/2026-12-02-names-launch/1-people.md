# SimpleX names: one page, the presale queue and the hardening

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Specification of the second pull request: [3-spec.md](3-spec.md).

## 1. Problem

The countdown and the store were two sites on two servers; everything links simplex.domains. The sale opens on 12 December 2026 at 18:00 UTC, and a rush at that moment could fail the service. Testers cannot pay before the sale.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A visitor before the sale | Sees when the sale opens; can invest, read the trademark note |
| U2 | An investor with a code, now | Registers a name with the code at simplex.domains |
| U3 | A person who registered at register.simplex.domains | Sees those names at simplex.domains after entering each saved name code once |
| U4 | A buyer in the 24 hours before the sale | Finds a name, saves its name code, presses Pay, and sees the order's place in the queue |
| U5 | A buyer when the sale opens | Pays on the open page when the order's turn comes, without a reload |
| U6 | A tester from the team, before the sale | Pays real money with a link holding a testing token, through the same queue |
| U7 | The owner | Opens payments on time without a page release, closes them with one command, and sees how many orders wait |
| U8 | A buyer at the sale | Pays only to destinations the page itself holds and checks |

## 3. Principles and rules

| | Principle or rule |
|---|---|
| P1 | GitHub serves the page; the store's server serves only the API. |
| P2 | Pages already open, names stored in browsers and orders in progress keep working through every change. |
| P3 | Payments open at the set time without a new page release, and one command closes them. |
| P4 | When the sale opens, the service makes invoices only as fast as it can handle them, and everyone else waits their turn in a queue. |
| P5 | No name is held for anyone who has not paid. |
| P6 | Every hardening step is done before the presale. |
| R1 (U1–U5) | The page talks only to api.simplex.domains and to Stripe. |
| R2 (U1) | Links already published, in the apps, on the website and on the countdown, keep working. |
| R3 (U3) | register.simplex.domains keeps working, with the names stored there, until it redirects. |
| R4 (U2) | Orders with a code never wait in the queue and register in every sale state. |
| R5 (U4, P5) | Before the sale, no invoice is made, except for test orders from the opening time their link names. |
| R6 (U5, P4) | Invoices are made in the order people pressed Pay, at a pace set in the service's settings. |
| R7 (U5, P5) | The first payment for a name gets it; whoever pays for it later is told it is taken and keeps the payment for another name. |
| R8 (U6) | Test orders are paid before the sale with a link holding the testing token from the service's settings, and its own opening time; they wait in the same queue. |
| R9 (U4) | Until a person presses Pay, the service sees only a hash of the name and its length. |
| R10 (U7) | Invoices already made stay payable, and their orders register, whatever the owner switches. |
| R11 (U8, P6) | Before the presale, the page itself holds where payments go, the payment addresses are proven, and the card form runs on its own address. |

## 4. System design

```mermaid
flowchart LR
  B["Browser"] -- "page" --> GH["GitHub Pages: simplex.domains"]
  B -- "/api, CORS" --> API["Caddy: api.simplex.domains"]
  B -- "page and /api, until redirected" --> OLD["Caddy: register.simplex.domains"]
  API --> S["Store service"]
  OLD --> S
  S --> P["BTCPay, Stripe"]
  S --> C["Names contracts"]
  B -- "card form" --> PAY["GitHub Pages: pay.simplex.domains"]
  O["Owners, in the service's group"] -- "/sale" --> S
```

| Choice | Taken | Other options and their cost |
|---|---|---|
| Where CORS is set | Caddy, as the channel pages' generated Caddy config sets it | In the service: a release before the move |
| Opening payments | At the sale time, by the rule of two switches | A page release: pages opened earlier stay closed until reloaded |
| A rush | One queue in front of invoice creation | Refusals by the shared ceilings: people retry at random |
| Testers | A token in the address's fragment, checked by the service | A list of tester addresses typed into the settings; a query parameter that reaches GitHub's logs |
| Closing sales | Back to "not started": invoices already made stay payable | Hiding invoices and holding registrations: a second state machine in a deployed service |
| The card form | Its own address, from a small second repository | A sandboxed frame on simplex.domains, untested with Stripe; Stripe.js on the page's own address |

## 5. Pull requests

1. One page at simplex.domains (simplex.domains#43, #44, simplex-chat#8429): done, except register.simplex.domains' copy.
2. The presale, the queue and test orders: [3-spec.md](3-spec.md).
3. Hardening: held destinations and answer checks in the page, address proofs in the service, the card form on pay.simplex.domains.
