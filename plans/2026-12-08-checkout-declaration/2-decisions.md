# Checkout declaration: decisions

The owner's decisions of 2026-12-08.

## The declaration

### D1. A box with the linked list
- Decision: before a name is bought or registered, the buyer ticks an unticked box, "I confirm that the sanctions restrictions do not apply to me.", whose words link the list of who cannot buy names; the list states its version, and the version is stored with each sale.
- Shapes: R1, R2, R3
- Context: orders and code registrations made before this change keep no version, `declaration_version` NULL, and are not sales under this decision.

### D3. A box of one line on a phone
- Decision: the box reads "I confirm that sanctions don't apply to me.", so that it fits one line on a phone; its word "sanctions" opens the list; it replaces the words of D1, in the page and in the dApp.
- Shapes: R2

### D5. The list in a dialog
- Decision: the word "sanctions" opens the list in a dialog on Check your order, with its heading, version and a close control, in place of a page of its own; the owner's amended text is version 1, as nothing was released with the earlier one; the dApp shows the same dialog.
- Shapes: R2

## The request to keep the page open

### D2. Asked on the payment screens
- Decision: Pay with Bitcoin, Pay with Monero and Pay by card ask, under the order, to keep the page open until the name is registered; Check your order no longer asks it, and keeps the link to pay with ETH under the methods; the registration screen keeps its own request.

### D4. Under the payment's action
- Decision: the payment screens ask "Keep the page open until the name is registered." under their action, in the place and style of the card page's note under Pay: on Pay by card under Stripe's note, on Pay with Bitcoin and Pay with Monero under the payment's details; their lead keeps the order alone, as before; it replaces the place of D2.
