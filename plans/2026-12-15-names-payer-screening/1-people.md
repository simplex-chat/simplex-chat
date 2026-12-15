# Screening the payers and holders of .simplex names, and the payers of SimpleX badges

## 1. Problem

The operators must know of every payment for a .simplex name or a SimpleX badge made from an address on the sanctions lists, including payments made before screening existed, and of every name held by such an address. A name paid in ether is paid on chain, to the registry's controller, and its payer is known from the chain alone; a name can also change hands on chain. A name or a badge paid in Bitcoin is paid through BTCPay, and its payers are read from the Bitcoin node.

## 2. User stories

- U1. The operators know of every ether payment for a .simplex name made by an address on the sanctions lists, also of payments made before this check existed.
- U2. The operators know of it while the registration can still be ended: within 14 days of an ether registration.
- U3. A person whose wallet is on the sanctions lists cannot pay for a name, or for its renewal, on app.simplex.domains.
- U4. The operators know of every Bitcoin payment for a badge or a name made by an address on the sanctions lists, including payments made before screening existed and Bitcoin paid into a closed invoice.
- U5. The operators know of every .simplex name held by an address on the sanctions lists, however the name was registered or reached that address, at least daily.

## 3. The parts, in plain words

| Part | What it does | For whom |
|---|---|---|
| A one-time check of ether payments | Every ether payment to the first and to the current controller is checked against the sanctions lists once. | The operators: whether a listed address has paid in ether so far. |
| An ongoing check of ether payments | Each new ether payment is checked when it appears on chain, and every payment again with each new version of the lists. | The operators: a listed payer is known within minutes of the payment, or of the address's listing. |
| A check of every holder | Every name's holder is read from the registry and checked with each new version of the lists, every 6 hours. | The operators: a listed holder is known within 6 hours of holding the name, or of the address's listing. |
| The wallet check on app.simplex.domains | Before a registration or a renewal on app.simplex.domains, the wallet is checked against the sanctions lists through the store service; with a listed wallet, the person cannot continue. | Buyers and the operators: a listed wallet cannot pay there. |
| A one-time check of earlier Bitcoin payments | The payers of every Bitcoin payment made before screening existed are checked once, for badges and names, whether its invoice was paid or closed. | The operators: whether a listed address has paid in Bitcoin so far. |
| Bitcoin paid into a closed invoice | A late or part payment, kept as balance or refunded, is checked when it is received. | The operators: its listed payer is known as one of a settled payment is. |
| Bitcoin that settles an invoice | Its payers are checked before the name or the badge is given. | Buyers and the operators. |

Monero payments are outside the checks: a Monero payment does not show its payer's address.

## 4. Product surface

- The operators' group: one message for each listed payer of each payment, and one more whenever that address's list entries change.
- The operators' group: one message for each name held by a listed address, and one more whenever that address's list entries change.
- The operators' group: each payment whose payers could not be read, with the reason.
- app.simplex.domains: before each transaction of a renewal, the refusal that a listed wallet gets before a registration now.

## 5. Principles and rules

- R1 (U1). An ether payment is a registration or a renewal paid in ether to the first or to the current controller. Its payers are the transaction's sender and the address that the contracts record for it: a registration's owner, from the registration's event; a renewal's holder, from the terms acceptance event of the same transaction, where the controller's name policy records one.
- R2 (U1). The first check covers every ether payment: to the first controller, from its creation in block 26,332,359, on 3 November 2026, until its retirement; to the current one, from its creation in block 26,456,860. Later, each new payment is checked when it is read, and every payment again with each new version of the lists.
- R3 (U1, U2, U4). A listed payer is told to the operators' group once per payment and listed address, and again only when that address's list entries change. The message gives the list entries, the name or the badge, the transaction, the amount, the payment's date and, for a registration with a dispute period, the last day on which it can be ended.
- R4 (U2, U5). The operators decide what to do; nothing is changed on chain by the checks.
- R5 (U3). On app.simplex.domains, the paying wallet is checked before every paid transaction: the registration, and each transaction of a renewal.
- R6 (U4). The one-time Bitcoin check covers every invoice that received Bitcoin whose payers were never checked, whatever the invoice's status. Its payers are read as those of a new payment. The invoice, its badge code and its name order are not changed.
- R7 (U4). Bitcoin paid into a closed invoice is checked when the payment is received; a listed payer is told as R3 states.
- R8 (U1, U4). The operators are told of each payment whose payers could not be read, with the reason.
- R9 (U2). The Bitcoin checks never delay the ether checks.
- R10 (U5). A name's holder is the address that holds the name in the current registry: its owner from its registration, through app.simplex.domains or through the store service, or the address it was transferred to since. A name counts while its registration lasts.
- R11 (U5). Every holder is read and checked with each new version of the lists, every 6 hours, and at least once a day.
- R12 (U5). A listed holder is told to the operators' group once per name and listed address, and again only when that address's list entries change. The message gives the list entries, the name, the holder's address, the date since which it holds the name, and the name's expiry.

## 6. System design

```mermaid
flowchart LR
  T[Lists timer on the server, every 6 hours] --> F[(Sanctions file)]
  F --> S[Store service]
  C1[First controller and its name policy] --> S
  C2[Current controller and its name policy] --> S
  R[Current registry's names and their holders] --> S
  B[BTCPay and its Bitcoin node] --> S
  S --> G[Operators' group]
  D[app.simplex.domains] -- wallet check: label, wallet --> S
```

The store service already reads the sanctions file, the chain, BTCPay and the Bitcoin node, and writes to the operators' group. The checks of this plan are added to it.
