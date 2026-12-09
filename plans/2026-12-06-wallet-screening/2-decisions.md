# Wallet screening: decisions

The owner's decisions of 2026-12-06, of 2026-12-08 for D19 and D20, and of 2026-12-09 for D21.

## The lists

### D1. The addresses file
- Decision: a script on the server, standard library only, refreshes the lists' hashes in one file; the service reads the file, named in its ini.
- Shapes: R5

### D2. Parsing
- Decision: the free text of the lists is parsed by the script, tested against the lists; extractions are not reviewed by hand.
- Shapes: R5

### D3. An old list
- Decision: when the lists are missing or older than 2 days, sales continue and the operators are alerted.
- Shapes: R5

### D4. A list that fails
- Decision: a source that fails keeps its last good hashes, and the operators are alerted.
- Shapes: R5

### D5. Records
- Decision: each sale records the time of the lists it was screened against.
- Shapes: R8

### D6. The official lists only
- Decision: addresses are matched against the official lists only.

### D13 (Q1). Matching by hash
- Decision: each listed address is reduced to the hash it encodes and matched whichever chain the list names for it.
- Shapes: R6

### D21 (Q10). The dApp's checks
- Decision: the dApp's name checks are not recorded.
- Shapes: R8

## What is screened

### D7. Which wallets
- Decision: the wallet that registers in the dApp, the wallet that pays a store invoice in crypto, and the name's owner address.
- Shapes: R1, R3, R4, R9

### D18. Badges
- Decision: wallet screening applies to badges too.
- Shapes: R1, R2

### D8. The dApp
- Decision: the dApp screens before a registration; registrations are also screened afterwards, within the dispute period.
- Shapes: R3, R4

### D19. The daily check at the launch
- Decision: the daily check of wallet registrations is left out of the launch.
- Shapes: R4

### D9. The dApp check waits for screening
- Decision: the name check for the dApp (#8405) is merged together with the wallet in the check.
- Shapes: R3

### D20. The dApp check and the dApp's change
- Decision: the dApp check with the wallet is implemented together with amending the dApp's change (simplex-domains-app-v3#46).
- Shapes: R3

### D14 (Q2). The dApp's refusal
- Decision: a refused wallet gets a message of its own, "We cannot register a name to this address. Please contact support.", from the name check made after a name is chosen; searches are not screened.
- Shapes: R3

### D17 (Q5). The store's owner address
- Decision: a store order's owner address is checked once, when the order is made, before any payment.
- Shapes: R9

### D16 (Q4). The inputs of a Bitcoin payment
- Decision: the input hashes of a paying transaction are read from BTCPay's Bitcoin node.
- Shapes: R1

## Held orders and refunds

### D10. What the buyer sees
- Decision: a held payment's page stays as before the settlement, at "payment received"; the service records the hold on the invoice.
- Shapes: R2, U2, U8

### D15 (Q3). What ends a held order
- Decision: a held order stays held in the service; the operators act outside it.
- Shapes: R2

### D11. Refunds
- Decision: crypto refunds stay a support procedure: only to the paying address, after a new match against the lists.
- Shapes: R7

## Client addresses

### D12. No client IP address kept
- Decision: the service keeps client addresses and networks only as salted hashes (#8474).
- Shapes: R10
