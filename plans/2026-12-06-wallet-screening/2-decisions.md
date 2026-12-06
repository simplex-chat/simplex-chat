# Wallet screening: decisions

The owner's decisions, each with the words it follows. All were made on 2026-12-06, in the SimpleX channel or as answers on the plan's review page.

## The lists

### D1. The addresses file
- Decision: a Python script in rundocs, standard library only, refreshes the lists' hashes in one file; the service reads the file, named in its ini.
- Words: "yes, this is good, and I'd put it into rundocs, no need to advertise it. Service would use the file - probably ref'd in INI? or how."
- Shapes: R5

### D2. Parsing
- Decision: the free text of the lists is parsed by the script, tested against the lists; no hand review of extractions.
- Words: "no, we just need robust parsing, no need for manual review. You have the list, test the parser against it, review resutls."
- Shapes: R5

### D3. An old list
- Decision: when the lists are missing or older than 2 days, sales continue and the operators are alerted.
- Words: "no reason to stop sales if the list update failes - alerting is enough"
- Shapes: R5

### D4. A list that fails
- Decision: a source that fails keeps its last good hashes, and the operators are alerted.
- Words: on "keep its last good addresses and alert": "this"
- Shapes: R5

### D5. Records
- Decision: each sale records the time of the lists it was screened against.
- Words: "yes"
- Shapes: R8

### D6. The official lists only
- Decision: addresses are matched against the official lists only, without a third-party screening service.
- Words: "why do we need didit?"; "Didit not really required"

### D13 (Q1). Matching by hash
- Decision: each listed address is reduced to the hash it encodes and matched whichever chain the list names for it.
- Words: the compliance guidance the owner sent as "updated guidance", which answered the question.
- Shapes: R6

## What is screened

### D7. Which wallets
- Decision: the wallet that registers in the dApp, the wallet that pays a store invoice in crypto, and the name's owner address.
- Words: "but generally all three should be screened."
- Shapes: R1, R3, R4, R9

### D8. The dApp
- Decision: the dApp screens before a registration; registrations are also screened afterwards, within the dispute period.
- Words: "so what? 1) we will screen retrospectively, and we have dispute period 2) we only need to do it in d-app"
- Shapes: R3, R4

### D9. The dApp check waits for screening
- Decision: the name check for the dApp (#8405) is merged together with the wallet in the check.
- Words: "which means we'll just hold 8405 until this part is done."
- Shapes: R3

### D14 (Q2). The dApp's refusal
- Decision: a refused wallet gets a message of its own, "We cannot register a name to this address. Please contact support.", from the name check made after a name is chosen; searches are not screened.
- Words: the message of its own chosen on the page; "\"We cannot register a name to this address. Please contact support.\""; "We are not going to screen all wallets making searches."
- Shapes: R3

### D17 (Q5). The store's owner address
- Decision: a store order's owner address is checked once, when the order is made, before any payment.
- Words: the option "Checked once, when the order is made, before any payment" chosen on the page.
- Shapes: R9

### D16 (Q4). The inputs of a Bitcoin payment
- Decision: the input hashes of a paying transaction are read from BTCPay's Bitcoin node.
- Words: the option "The Bitcoin node of BTCPay" chosen on the page.
- Shapes: R1

## Held orders and refunds

### D10. What the buyer sees
- Decision: a held order's page says "We are reviewing this order. Please contact support."
- Words: "the buyer should see - we're are reviewing this order, please contact support."; on the text: "ok"
- Shapes: R2

### D15 (Q3). What ends a held order
- Decision: a held order stays held in the service; the operators act outside it.
- Words: the option "Nothing in the service: the order stays held, and the operators act outside it." chosen on the page.
- Shapes: R2

### D11. Refunds
- Decision: crypto refunds stay a support procedure: only to the paying address, after a new match against the lists.
- Words: "yes"
- Shapes: R7

## Client addresses

### D12. No client IP address kept
- Decision: the service keeps client addresses and networks only as salted hashes (#8474).
- Words: "we can do it by salted address and network hash instead - we should change it then."; "we have no reason to actually store addresses"
- Shapes: R10
