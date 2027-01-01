# Web domains as SimpleX addresses: open questions

Principles first (Q2, Q3, Q4, Q11), then details. Q1 is answered: D20 (Q1).

## Q2. Web domains and the objective "Non-custodial"

Open: whether web domains are described apart from the objective of `.simplex` names.
The names overview (docs/protocol/names-overview.md, "Design objectives") states that only the holder
of the name's key can change or transfer the record, without a registrar, operator or intermediary
with override authority; owned domains are planned there in the SNS contract.
Decided around it: a record passes to a new DNS holder (P1, D10); either oracle can withdraw its confirmation (D4);
a web domain is shown like a `.simplex` name (D12); records are kept in a separate contract (D16).

| Option | Consequence for users |
|---|---|
| The overview states the properties of web domains apart | The objective is kept for `.simplex` names; web domains are shown as D12 decides |
| The app marks web domains as such | The difference is shown at each name; D12 is changed |

Recommendation: the overview states the properties of web domains apart.

## Q3. Resolution during a takeover

Open: what the app shows for `@acme.com` between a new holder's change of the `TXT` record and the takeover.
Decided around it: a confirmation counts for 3 days (D5); a takeover is applied after the current owner's period,
and at least 24 hours (D10); a record without both confirmations is not resolved (D2, D11).
A new holder who keeps the current token in DNS beside the new one keeps the current record confirmed.

| Option | Consequence for users |
|---|---|
| Shown as not verified until the takeover is applied | The app connects to neither party for up to 14 days; P3 is kept |
| The current record stays resolved until the takeover is applied | The app connects to the previous owner without current confirmations; P2 and P3 are changed |

Recommendation: shown as not verified.

## Q4. A takeover against a pending owner's change

Open: what happens when a takeover is requested while an owner's change is pending.
Decided around it: every change is applied after the owner's period (D8); a takeover, after the current owner's
period and at least 24 hours (D10). Part 1 proposes one pending change at a time (R7).

| Option | Consequence for users |
|---|---|
| The takeover replaces the owner's change | The new holder is not delayed by the current owner |
| The takeover is requested after the owner's change is applied | The current owner can delay the takeover by one period |

Recommendation: the takeover replaces the owner's change.

## Q11. How an owner learns of a pending change

Open: how a record's owner learns of a pending takeover or change, which the waiting period exists for.
Decided around it: every change is applied after the owner's period (D8); a takeover, after that period (D10).

| Option | Consequence for owners |
|---|---|
| The store and the dApp show it | An owner who does not open them does not learn of it |
| The store service also sends a message to the record's SimpleX address | The owner learns of it in the app, within the period |

Recommendation: the store service also sends a message.

## Q5. The wait of a first registration

Open: whether a first registration is applied after 24 hours or after the chosen period, if longer.
Decided around it: a first registration is applied after at least 24 hours (D9);
the owner chooses a waiting period of 5 minutes to 14 days (D8).

| Option | Consequence for domain holders |
|---|---|
| 24 hours | Every new name is resolved the next day |
| The chosen period, if longer than 24 hours | A holder who chooses 14 days waits 14 days for the first registration |

Recommendation: 24 hours.

## Q6. The price of short labels

Open: which `.simplex` price applies to a web domain.
Decided around it: a web domain costs the yearly price of a `.simplex` name (D15), without the minimum length of
`.simplex` labels (D20). The `.simplex` price list sets a base price and can set a price for each label length
(`registrationPrices` of `NamePricing`). Only the base price is set in the deployment guide
(simplex-chat/simplex-namespace-contract, docs/deployment.md), as names shorter than six characters
are not registered.

| Option | Consequence for domain holders |
|---|---|
| The base price for every web domain | One price; `ab.com` costs what `acme.co.uk` costs |
| The price of the length of the domain's first label | Short domains are priced at the base price until a price for their length is set; a later setting changes their renewal price |

Recommendation: the base price for every web domain.

## Q7. Payment at a takeover

Open: what a new holder pays at a takeover.
Decided around it: a web domain costs the yearly price of a `.simplex` name (D15); a record passes to a new DNS holder
(D10).

| Option | Consequence for users |
|---|---|
| The new holder pays one year, as at a registration; the previous owner's remaining term ends | Every new holder pays the same; the previous owner's remaining term is not refunded |
| The new holder continues the previous owner's paid term | The new holder pays nothing until the next renewal |

Recommendation: the new holder pays one year.

## Q8. A registration or takeover that ends without effect

Open: whether its payment is returned.
Decided around it: a registration or takeover is applied after its wait (D9, D10);
part 1 proposes that it ends without effect when a confirmation is lost (R7).

| Option | Consequence for users |
|---|---|
| Refunded | Nobody pays for a record never received |
| Kept | A holder whose DNS fails during the wait pays again |

Recommendation: refunded.

## Q9. Verified again after a lost confirmation

Open: when a record is resolved again once both oracles confirm its own token again.
Decided around it: every change of a record is applied after the owner's period (D8);
changes are public before they are applied (D2); a confirmation counts for 3 days (D5).
Neither the owner nor the links are changed.

| Option | Consequence for users |
|---|---|
| At once | The app connects again from the next confirmation after a DNS failure |
| After the owner's waiting period | After each DNS failure, the app does not connect for at least that period |

Recommendation: at once.

## Q10. Subdomains at a takeover

Open: whether the previous owner's subdomains are kept.
Decided around it: subdomains are set by the record's owner without a DNS proof of their own (D14);
a record passes to a new DNS holder (D10).

| Option | Consequence for users |
|---|---|
| Removed | The new holder starts without the previous owner's subdomains |
| Kept | The app connects `@support.acme.com` to the previous owner's address until the new holder changes it |

Recommendation: removed.
