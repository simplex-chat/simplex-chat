# Web domains as SimpleX addresses: decisions

The user's decisions, made in conversation with the agent and on the draft page of part 1,
from 2026-12-14 to 2026-12-21.

## Scope

### D1. The app first
- Decision: web domains are first used as SimpleX addresses in the app; verification in browsers is a later plan.
- Date and place: 2026-12-14, conversation.
- Shapes: scope.

### D2. Principles
- Decision: control is proven in DNS; no operator decides alone; a record without both confirmations is not resolved;
  changes are public before they are applied; a web domain is shown like a `.simplex` name;
  no account is named in DNS.
- Date and place: 2026-12-17, draft page.
- Shapes: P1 to P6.

## Proof of control

### D3. A TXT record confirmed by two oracles
- Decision: control of a domain is proven by a DNS `TXT` record, checked by two oracles, SimpleX Chat and Flux;
  a record is verified only while both confirm it.
- Date and place: 2026-12-14, conversation.
- Shapes: P2, R3, R4.

### D4. Refusal by either oracle
- Decision: each oracle can refuse its confirmation, and withdraw it at a re-check.
- Date and place: 2026-12-15, conversation.
- Shapes: P2, C2.

### D5. Daily re-check
- Decision: the oracles check every record daily; a confirmation older than 3 days no longer counts.
- Date and place: 2026-12-16, draft page.
- Shapes: R4.

### D6. Registrable domains only
- Decision: only a registrable domain is accepted, read by the Public Suffix List, as `acme.co.uk`.
- Date and place: 2026-12-15, conversation.
- Shapes: R2.

### D7. A token in DNS, no account
- Decision: the `TXT` record holds a token of the registration; no account is named in it.
- Date and place: 2026-12-15, conversation.
- Shapes: P6, R3.

## Changes

### D8. Waiting period chosen by the owner
- Decision: every change of a record is applied after a waiting period chosen by its owner, from 5 minutes to 14 days.
- Date and place: 2026-12-15, conversation.
- Shapes: P4, R7.

### D9. First registration
- Decision: a first registration is applied after at least 24 hours.
- Date and place: 2026-12-15, conversation.
- Shapes: R7.

### D10. Takeover
- Decision: a takeover is applied after the current owner's period, and at least 24 hours.
- Date and place: 2026-12-16, draft page.
- Shapes: R7, C1.

## The app

### D11. Unverified names
- Decision: the app does not connect through a name that is not verified.
- Date and place: 2026-12-15, conversation.
- Shapes: P3, R6.

### D12. The TLD as distinction
- Decision: a web domain is shown as typed; its TLD is the only distinction from a `.simplex` name.
- Date and place: 2026-12-15, conversation.
- Shapes: P5.

### D13. Links of its own
- Decision: a web domain has links of its own and may point to any address;
  profiles that claim several names are a separate feature.
- Date and place: 2026-12-17, draft page.
- Shapes: C8.

## Records and prices

### D14. Subdomains
- Decision: a verified domain can have subdomains, set by its record's owner without a DNS proof of their own.
- Date and place: 2026-12-16, conversation.
- Shapes: U6, R13.

### D15. Independent of `.simplex` names
- Decision: a web domain costs the yearly price of a `.simplex` name,
  and is owned and transferred independently of any `.simplex` name.
- Date and place: 2026-12-21, conversation.
- Shapes: R17, R18.

### D20 (Q1). No minimum length
- Decision: the minimum length of `.simplex` labels does not apply to web domains.
- Date and place: 2026-12-21, conversation.
- Shapes: R17.

## System

### D16. A separate contract
- Decision: web-domain records are kept in a separate WebDomains contract.
- Date and place: 2026-12-16, draft page.
- Shapes: system design.

### D21. Administration as for the `.simplex` contracts
- Decision: the agreement of both oracles is accepted together with the authority of the contract's owner:
  the admin Safe sets each oracle's key and, as for the `.simplex` contracts, can upgrade the contract.
- Date and place: 2026-12-15, conversation.
- Shapes: P1, P2, C9, who can do what.

### D17. Confirmation requests through the store service
- Decision: the store page and the dApp request confirmations through the store service,
  which sends them to the oracles over SMP.
- Date and place: 2026-12-18, conversation.
- Shapes: P7, R16.

## Delivery

### D18. Tests before mainnet
- Decision: everything is tested end to end locally, then deployed on mainnet, without a testnet.
- Date and place: 2026-12-18, conversation.
- Shapes: launch stage −3.
