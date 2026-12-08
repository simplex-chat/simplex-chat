# Wallet screening: open questions

Principles first, then details. Answered questions are entered in [2-decisions.md](2-decisions.md) under their ids.

## Q7. The address the dApp sends with a registrar's allowance

- Open: which address the check screens when a registrar spends its allowance to register a name for another owner.
- Around it: the dApp's check includes the wallet (D7, D9); without an allowance, the wallet that registers and pays is the owner. Only the guardian sets a registrar's allowance (`SimplexSponsor.setRegistrarAllowance`).
- Options:
  - ★ the owner: the name goes to the owner, and the guardian chose the registrar;
  - both, in two checks: a second request for each registration with an allowance;
  - the registrar: the owner of the name is not screened.

## Q8. The register step

- Open: whether a listed owner is refused at the register when the commit is already on chain.
- Around it: the dApp asks before each transaction (U3); a name that became unavailable after its commit still completes.
- Options:
  - ★ refused at the register too, which waits without an answer of the service: a listed owner with a commit on chain loses the commit's network fee;
  - asked before the commit only: a commit made before the owner was listed completes.

## Q9. Refused checks

- Open: what the service keeps of a check whose owner is listed.
- Around it: an order with a listed owner is told to the group (R9); the check is not signed by the owner's key.
- Options:
  - ★ neither logged, recorded nor told to the group: the group is told only of orders the owner signed;
  - told to the group once per owner.

## Q10. The record of a dApp sale

- Open: what the service records of a registration in the dApp.
- Around it: each sale records the time of the lists (R8); the service sees a dApp registration only as its checks; the daily check comes after the launch (D19).
- Options:
  - ★ each check of an owner that is not listed, once per owner, label and declaration version, with the lists' time of its last check: the record exists before the registration, also for names never registered;
  - no record until the daily check.

## Q11. A contract address listed for another chain

- Open: the answer when the owner's hash equals an address listed for another chain, and the owner is a contract, such as a Safe wallet.
- Around it: a payer or owner matches whichever chain the list names (R6, D13).
- Options:
  - ★ refused, as an order is: the text sends the buyer to support, who reviews;
  - answered as not refused, and the operators told.

## Q12. Renewals and subnames

- Open: whether the dApp checks the wallet of a renewal or of a subname.
- Around it: the check covers registrations (R3).
- Options:
  - ★ after the launch;
  - checked at the launch: a further change of the dApp's renewal and subname flows.
