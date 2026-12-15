# Decisions

## Scope

- D1. Ether payments for names are checked against the sanctions lists, including those made before the check exists. 2026-12-13, conversation.
- D2. The payers of Bitcoin payments for badges and names are checked, including payments made before screening existed and Bitcoin paid into a closed invoice, kept as balance or refunded: in the one-time check and in ongoing screening. 2026-12-15, conversation, from the request to screen all paid addresses, also retrospectively.
- D3. Ether payments to the first controller, from its deployment on 3 November 2026 until its retirement, are in scope. 2026-12-15, conversation, from the same request.
- D4. Monero payments are outside the checks, as a Monero payment does not show its payer's address; the plan states it. 2026-12-15, conversation, from the same request.
- D6 (Q2). Every current holder of every name is checked too, daily, including names registered through the store service, beside the payers of ether payments. 2026-12-15, on the plan's page.
- D10. The address that controls a name's records in the registry is checked beside the holder of its token. 2026-12-15, the review of part 3.
- D11. Subnames are not checked apart: the subname registrar names the address that controls a name's records as the holder of each of its subnames, and that address is checked as the name's. 2026-12-15, conversation; it replaces the earlier decision to check the holders of subnames.
- D12. Bitcoin paid into an invoice already paid is checked. 2026-12-15, the review of part 3.
- D13. A name in its grace period is not checked as held: its holder can act only by renewing it, and a renewal is checked as a payment and by the wallet check. 2026-12-15, the review of part 3.

## Reports

- D7 (Q1). A listed payer is told to the operators in their group, who decide. 2026-12-15, on the plan's page.

## Design

- D8 (Q3). The checks run in the store service. 2026-12-15, on the plan's page.
- D9 (Q4). On app.simplex.domains, the same wallet check runs before each transaction of a renewal, made by the agents. 2026-12-15, on the plan's page.
