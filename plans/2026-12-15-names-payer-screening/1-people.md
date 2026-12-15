# Screening the payers and holders of .simplex names, and the payers of SimpleX badges

## 1. Problem

The operators must know of every payment for a .simplex name or a SimpleX badge made from an address on the sanctions lists, including payments made before screening existed, and of every name held by such an address. A name paid in ether is paid on chain, to the registry's controller, and its payer is known from the chain alone; a name can also change hands on chain. A name or a badge paid in Bitcoin is paid through BTCPay, and its payers are read from the Bitcoin node.

## 2. User stories

- U1. The operators know of every ether payment for a .simplex name made by an address on the sanctions lists, also of payments made before this check existed.
- U2. The operators know of it while the registration can still be ended: within 14 days of an ether registration.
- U3. A person whose wallet is on the sanctions lists cannot pay for a name, or for its renewal, on app.simplex.domains.
- U4. The operators know of every Bitcoin payment for a badge or a name made by an address on the sanctions lists, including payments made before screening existed, Bitcoin paid into a closed invoice and Bitcoin paid into an invoice already paid.
- U5. The operators know of every .simplex name or subname held, or whose records are controlled, by an address on the sanctions lists, however the name was registered or reached that address, at least daily.

## 3. The parts, in plain words

| Part | What it does | For whom |
|---|---|---|
| A one-time check of ether payments | Every ether payment to the first and to the current controller is checked against the sanctions lists once. | The operators: whether a listed address has paid in ether so far. |
| An ongoing check of ether payments | Each new ether payment is checked when it appears on chain, and every payment again with each new version of the lists. | The operators: a listed payer is known within minutes of the payment, or of the address's listing. |
| A check of every holder | Every name's and subname's holder, and the address that controls its records, are read from the registry and checked with each new version of the lists, every 6 hours. | The operators: a listed holder is known within 6 hours of holding the name, or of the address's listing. |
| The wallet check on app.simplex.domains | Before a registration or a renewal on app.simplex.domains, the wallet is checked against the sanctions lists through the store service; with a listed wallet, the person cannot continue. | Buyers and the operators: a listed wallet cannot pay there. |
| A one-time check of earlier Bitcoin payments | The payers of every Bitcoin payment made before screening existed are checked once, for badges and names, whether its invoice was paid or closed. | The operators: whether a listed address has paid in Bitcoin so far. |
| Bitcoin paid later | A late or part payment into a closed invoice, kept as balance or refunded, and money paid into an invoice already paid, are checked when they are received. | The operators: such a listed payer is known as one of a settled payment is. |
| Bitcoin that settles an invoice | Its payers are checked before the name or the badge is given. | Buyers and the operators. |

Monero payments are outside the checks: a Monero payment does not show its payer's address.

## 4. Product surface

- The operators' group: one message for each payment with a listed payer, listing every listed payer, and one more whenever their list entries change.
- The operators' group: one message for each name with a listed holder or records controller, and one more whenever their list entries change.
- The operators' group: each payment whose payers could not be read, and each failed read of the chain, with the reason, once while it lasts.
- app.simplex.domains: before each transaction of a renewal, the refusal that a listed wallet gets before a registration now.

## 5. Principles and rules

- R1 (U1). An ether payment is a registration or a renewal paid in ether to the first or to the current controller: a registration whose base cost and premium are above 0, or a renewal whose cost is above 0. The store service's own registrations, paid by card, Bitcoin, Monero or code, cost 0 on chain and are not ether payments. Its payers are the transaction's sender and the address that the contracts record for it: a registration's owner, from the registration's event; a renewal's holder, from the terms acceptance event of the same transaction and name, where the controller's name policy records one.
- R2 (U1). The first check covers every ether payment: to the first controller, from its creation in block 26,332,359, on 3 November 2026, until its retirement; to the current one, from its creation in block 26,456,860. Later, each new payment is checked when it is read, and every payment again with each new version of the lists.
- R3 (U1, U2, U4). A payment with listed payers is told to the operators' group once, with every listed payer and its list entries, and again only when those entries change. The message gives the name or the badge, the transaction, the amount, the payment's date and, for a registration with a dispute period, the last day on which it can be ended, or that this day has passed.
- R4 (U2, U5). The operators decide what to do; nothing is changed on chain by the checks.
- R5 (U3). On app.simplex.domains, the paying wallet is checked before every paid transaction: the registration, and each transaction of a renewal.
- R6 (U4). The one-time Bitcoin check covers every invoice that received Bitcoin whose payers were never checked, whatever the invoice's status. Its payers are read as those of a new payment. The invoice, its badge code and its name order are not changed.
- R7 (U4). Bitcoin paid into a closed invoice, and Bitcoin paid into an invoice already paid, are checked when the payment is received; a listed payer is told as R3 states.
- R8 (U1, U4). The operators are told of each payment whose payers could not be read, and of each failed read of the chain, with the reason, once while it lasts.
- R9 (U2). The Bitcoin checks never delay the ether checks.
- R10 (U5). A name's holders are the address that holds its token in the current registry, whether the name was registered through app.simplex.domains or through the store service or transferred since, and the address that controls its records in the registry. A subname's holder is the address the subname registrar names, which also controls its records. A name and its subnames count while the name's registration lasts.
- R11 (U5). Every holder is read and checked with each new version of the lists, every 6 hours, and at least once a day.
- R12 (U5). A name with listed holders is told to the operators' group once, with every listed holder, its role and its list entries, and again only when those entries change. The message gives the name, the date since which the listed holder holds the name's token, and the name's expiry.
- R13 (U1, U4, U5). An address that leaves the lists and is listed again is told again.
- R14 (U5). In a name's grace period, after its registration ends, its holder can act only by renewing it, and a renewal is checked as a payment and by the wallet check on app.simplex.domains. An address listed while a name is in its grace period is told only if a renewal follows; in that period, the address that controls the name's records can still change them, and an operator it approves can take that control.

## 6. System design

```mermaid
flowchart LR
  T[Lists timer on the server, every 6 hours] --> F[(Sanctions file)]
  F --> S[Store service]
  C1[First controller and its name policy] --> S
  C2[Current controller and its name policy] --> S
  R[Current registry: names, subnames, holders, records controllers] --> S
  B[BTCPay and its Bitcoin node] --> S
  S --> G[Operators' group]
  D[app.simplex.domains] -- wallet check: label, wallet --> S
```

The store service already reads the sanctions file, the chain, BTCPay and the Bitcoin node, and writes to the operators' group. The checks of this plan are added to it.
