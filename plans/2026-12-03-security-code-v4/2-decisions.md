# Security code of version-4 connections: decisions

The project lead's decisions for this plan, for the agents who implement and review it. Each entry: the decision, its date, its place, and the principles and rules of part 1 shaped by it. "Item" is the message number in the project lead's SimpleX conversation with the agents. A program question is a question of the post-quantum program, of which this change and four others are part; the questions of this plan are in [questions.md](questions.md).

## Scope

### D1. The program is a list of self-contained changes of value to users
- Decision: the program is a list of changes, fewer than the issues, by which the issues are removed; each change is logically self-contained and of value to users.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, items 29208 and 29221
- Shapes: part 1, sections 1 and 2

### D2. Only the audit findings left open in the published response belong to the program
- Decision: only the audit findings left open in the published response belong to the program.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, item 29265
- Shapes: the scope of the program, of which this plan is a part

### D3. The verified handshake first, then addresses, then groups; possibly split in two after analysis
- Decision: the verified handshake is done first, then contact addresses, then groups; it may be split in two after analysis.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, item 29272
- Shapes: the split of the verified handshake into the library plan and this change; the order of work

## Security codes

### D4. A staged rollout, with two security codes for some time
- Decision: the verified handshake is rolled out in stages, and the apps support two security codes for some time.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, item 29268
- Shapes: P1, R1, R2

### D5. Older and newer apps verify each other; badges bound to the code are still accepted
- Decision: people with older and newer apps can still verify each other, and badges and similar data bound to the security code are still accepted.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, item 29272
- Shapes: P1, P3, R2, R3, R9, R11

### D6 (program question Q5). Version 3 kept for existing connections until the user renegotiates; verified contacts kept verified
- Decision: version 3 and the current code are kept for existing connections until the user renegotiates the connection; contacts verified with the current code are kept verified. The other option, automatic renegotiation of every connection after the refusal of version 3 for new connections is turned on, was not chosen.
- Date: 2026-12-02
- Place: SimpleX conversation with the agents, item 29540, the answers to the program questions
- Shapes: P2, R5, R6, R7, R8

### D10. Two security codes are kept so that existing connections can be upgraded to the new code
- Decision: two security codes are kept for some time so that existing connections can be upgraded to the transcript code.
- Date: 2026-12-22
- Place: SimpleX conversation with the agents, item 86220
- Shapes: R8; question Q1

## Threat model and publication

### D7 (library plan Q8). The threat model of the library plan
- Decision: option a of the library plan's Q8, as summarized on that page: the properties of version 4 hold against an attacker on the channel where a link is shared, or that reads its short link data; an attacker with the per-queue keys of a connection; the other party of the connection; an adversary that records traffic now to decrypt it later with a quantum computer; and servers. A compromised device is out of scope.
- Date: 2026-12-22
- Place: the project lead's page of the verified handshake, 2026-12-22: the answer to its decision 3
- Shapes: section 5 of part 1; R4

### D8. One scope: the whole change is built and tested together, and parts of it are turned on in later releases
- Decision: the whole change, the library and the apps parts, is built and tested as one scope, the offer and choice of version 4 and the refusal of version 3 for new connections included. The first release includes all of it, with parts of the UI or of the logic hidden; turning a part on in a later release is a change of one line or block of code. People get an option in Developer tools to unhide hidden parts.
- Date: 2026-12-22
- Place: SimpleX conversation with the agents, item 85284
- Shapes: P1, U8, R11, R12, R13, R16; sections 3, 4 and 6 of part 1; question Q5; Q3, the release of this change, is moot, as this change is in the first release

### D9. Plans and pull requests describe behaviour
- Decision: pull requests are public as a rule; plans, pull requests and commits describe the behaviour of a change, and the premises of a fix beyond its behaviour are kept on the project lead's pages, outside the repositories. Each case is aligned with the project lead.
- Date: 2026-12-22
- Place: the project lead's page of the verified handshake, 2026-12-22: the answer to its decision 2
- Shapes: every part of this plan
