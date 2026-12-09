# Checkout declaration: open questions

Principles first, then details. Answered questions are entered in [2-decisions.md](2-decisions.md) under their ids. The work follows each recommendation until it is answered.

## Q1. Where the text is published

Answered by D5: the text opens in a dialog on Check your order, and the dApp shows the same dialog.

The box's words link the text (D1).

| Option | Consequence for buyers |
|---|---|
| A. A page of simplex.domains, simplex.domains/#/restrictions, as the Trademark owners page | The text opens on the names site, in a new tab, as the Names Conditions link does; the dApp links the same page; the text and its version change in one commit of the page |
| B. docs/NAMES-RESTRICTIONS.md in simplex-chat, linked at a commit | The text opens on GitHub; the page's change is merged only after the commit of the merged text |
| C. A section of the Names Conditions | A new terms hash on chain, so every buyer accepts the terms again, and the declaration becomes a condition of use |

Recommendation: A.

## Q2. "Bought or registered"

A name registered with a code is not bought.

| Option | Consequence |
|---|---|
| A. "cannot be bought or registered by", and "buying or registering a name for" | The text applies as written to a registration with a code |
| B. "cannot buy names", and "buying for" | Shorter; a registration with a code is covered only by the box |

Recommendation: A.

## Q3. A page opened before the change

Its order is sent without a version.

| Option | Consequence for buyers |
|---|---|
| A. Refused with 400 | The page shows its existing screen "The order could not be placed"; a reload shows the box |
| B. Accepted without a version until a date | The order is placed, with no declaration stored for it |

Recommendation: A.

## Q4. The record of a sale made in the dApp

A wallet registers a name in the dApp on chain, so no order of the store service holds it. The dApp asks the service's name check before the registration, unsigned, within 60 checks a minute per network.

| Option | Consequence |
|---|---|
| A. The box on the dApp's Pricing step, and its version in the name check; the service requires the version and records the wallet, the name, the version and the time of the sanctions lists | Each sale made in the dApp has a record of the version its buyer confirmed. The check is unsigned, so anyone can add records of wallets and names within 60 a minute per network |
| B. The box on the dApp's Pricing step alone | Nothing is recorded for a sale made in the dApp |

Recommendation: A.

## Q5. A name selected after a take

The order's first name was taken, and the owner selects another for the same payment or code.

| Option | Consequence for buyers |
|---|---|
| A. The box on Check your order again, its version stored | One more tick for a new name |
| B. The order's stored version kept | No box; an order placed before this change has none |

Recommendation: A.

## Q6. Orders placed before this change

Only test orders: paid orders are taken from the presale, which opens after the service is deployed. A new invoice or another method chosen on such an order's page is sent without a version.

| Option | Consequence for testers |
|---|---|
| A. Refused as "could not be placed" | The tester orders the name again from the search |
| B. The order's page shows the box | One more screen state of the order's page |

Recommendation: A.

## Q7. Check your order when the second box does not fit

In common states both boxes fit the step's frame, and nothing moves. They do not fit with the notice of changed terms, or with a long name, a refused code and an unavailable method.

| Option | Consequence for buyers |
|---|---|
| A. The step grows below its frame only then, as the name code step does with its QR code | Pay moves down by up to 32 px on a laptop and 16 px on a phone, and the page scrolls by up to 31 px, in those states only |
| B. The note "After paying, keep this page open until the name is registered. Pay with ETH" hidden while a notice or refusal line shows | Pay stays in place; the link to pay with ETH is hidden when a method is unavailable |

Recommendation: A.

## Q8. Code registrations made before this change

They keep `declaration_version` NULL, as orders made before this change do. Option B already exists in part: a name selected for such an order after a take asks for the box on Check your order and writes the selection's version (`selectRegistration`).

| Option | Consequence for their owners |
|---|---|
| A. A note in the records that they are not sales under the declaration | Nothing changes for them |
| B. A later action of theirs asks for the box | They tick the box at their next order or selection; one more state of those screens |

Recommendation: A.
