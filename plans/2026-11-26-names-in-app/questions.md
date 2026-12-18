# SimpleX names in the apps: open questions

Every question is answered or deferred, as of 2026-12-18: Q31 to the recovery release; Q19, Q44 and Q56 to store payments (phase 3). brenzi accepted the recommendations of the details on 2026-12-18, and his answers to EP's last five questions stand as approved. Each entry records its answer under its heading and ends with its sources, for the agents.

## Open

### Q31. How does a restored key find its names?

- Deferred on 2026-12-18 by brenzi to the restore release.
- Recommended on 2026-12-18 by brenzi: d, to close the gap; EP to confirm, as it replaces D45.
- Proposed on 2026-12-18 by brenzi, d. Recovery by search, in place of D45's scan: the person searches a name of theirs; the lookup's answer names its owner (`nrOwner` of `NameRecord`), the device derives its accounts (`m/44'/60'/n'/0/0`, `deriveAccountKey`) and compares them with it, with no request of its own; a match offers to attach the name to the active profile, which updates the name's record, signed by that account. Gains: no address and no extended key leave the device, beyond the lookup the search makes anyway; no gap rule. Costs: a name the person does not remember stays unfound until searched; the new device's account counter must skip the accounts found, and an account it would reuse may hold a forgotten name; attaching needs record edits, which come after store payments (Q16, Q48).

- Problem: a restore asks which names each account of the key holds. The chain answers it: the registrar lists an owner's names (`ERC721Enumerable`: `balanceOf`, `tokenOfOwnerByIndex`; `contracts/ethregistrar/BaseRegistrarImplementation.sol` on the contracts' `simplex` branch). The store service reads the chain for it and assumes no orders; its orders serve only free changes of links. The SMP name lookup answers by name or label hash only (`NameQuery`: `NQDomain`, `NQHash`).
- Options:
  - a. One request for each account's address: the service links the accounts only by the time the requests arrive.
  - b. The key's extended public key with the chain: the service derives every address itself, and links the device's names, those registered later included.
  - c. A privacy setting that chooses between a and b, beside other choices it may govern.
- Recommendation: a. A restore is rare, so the timing it reveals is brief; b hands the service every future name of the device; c adds a setting for a rare act.
- Sources: D45, D71; #7951 section 6.10; items 17954, 18086.

## Details

### Q30. Does the deployed resolver fill the terms in its answer?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Problem: the name lookup's answer for an available name has an optional `nameTerms` field (simplexmq #2003, routers from v24). The SMP router passes on what its resolver returns (`resolveName`, `Server/Names.hs`); the resolver's code is not in the repositories this plan was checked against, and the simplexmq tests send the field empty.
- Default: the app uses `nameTerms` from the answer; where an answer lacks it, the app uses the store service's terms for the name, as #7951 planned before routers filled it.
- Sources: D62; #7951 section 6.3, "A name's kind before paying".

### Q16. Which changes to a name can people make in this version?

- Closed on 2026-12-18 by brenzi: answered by EP's decision of 2026-12-16, no record edits in this chunk; attach and detach from the chat come after store payments (Q48).

- Problem: a name opens an address or channel and lasts 2 years. A name bought in the app can be changed only from the app: what it opens, which profile shows it, its renewal and its transfer.
- Default: people can change what a name opens and which profile shows it in this version; renewal and transfer to another person are added before the first names expire, at the end of 2028.
- Other option: all changes in a later version; what a name opens stays as set at purchase until then.
- Sources: D42; #7951 `names-life.svg` and its stage 3; the lookup sketch, 4c.

### Q18. Where do texts for new purchase and recovery screens come from?

- Closed on 2026-12-18 by brenzi: carried by R23 on EP's brief, with the screens.

- Problem: some screens, such as waiting for a parent's approval or the recovery words, have no text on the website to copy.
- Default: #7951's texts, with the names page's approved text for the same situation; a text where an address or a key acts is reworded so that only people act.
- Sources: D19, D21, D56.

### Q19. May the badge purchase code change so name purchases work?

- Deferred on 2026-12-18 to store payments (phase 3).

- Problem: on an iPhone, the app finishes every App Store purchase it does not recognise, so a name bought on another device of the same account must be left open. With two prepared changes to the badge code, the app leaves it open, and test versions can use a test server.
- Default: keep both, check each for badge buyers, and release them before names go on sale.
- Other option: undo both; another way is then needed to keep name purchases open on iPhones.
- Sources: D34; #8248, #8223.

### Q21. In what order are the apps built?

- Closed on 2026-12-18 by brenzi: all three apps are built in #8439.

- Problem: names are added to the command-line client, to Android and desktop, and to iPhone. Earlier plans recorded an order without the owner's confirmation.
- Default: the command-line client first, then Android and desktop, then iPhone; names reach people in all of them in one release.
- Sources: D42; #8026; #7951's D8.

### Q22. What do we take from brenzi's app screens for names?

- Problem: brenzi drew app screens for names with other rules: 1 to 10 years, one key for all of a profile's names, and ownership wording. Those rules differ from the ones already chosen.
- Default: their layouts are a reference; the chosen rules stay.
- Sources: D5, D12, D20, D21, D41, D51; `ab/names-gui`, #7382.

## Closed

For the agents: each closed question and the decision that records its answer.

| Question | Answer | Picture or file |
|---|---|---|
| Q1 The key | D41 | the owner's words, items 16289 to 16318 |
| Q2 What the app pins | D62 | items 17765, 17782, 17797 |
| Q3 Paying without Apple or Google | D63 | items 17815 to 17826 |
| Q4 What SimpleX and the stores learn | D43 | #7951 section 11, Q6; section 2, non-goals |
| Q5 One release | D42 | `owner-decisions.md`, Process |
| Q6 A paid order that cannot be placed | D47 | #7951 1·7 Taken, 1·10; `names-life.svg` |
| Q7 A store refund | D54 | item 17582 |
| Q8 Search for a name another order holds | D47 | the lookup sketch, 2c; #7951 1·5's re-check |
| Q9 A hidden profile | D67 | #7951 1·2 |
| Q10 A name that opens nothing | D48 | #7951 "1·5 · Opens nothing"; 5·2 |
| Q11 An explorer link | D53 | items 17591, 17597 |
| Q12 The way back from simplex.domains | D44 | #7951 3·0 "Open in SimpleX"; the badge sketch, A5 |
| Q13 Today's name links | D49 | the lookup sketch's footnote; 4c, 4d; #7951 1·1 |
| Q14 Purchase terms | D31 | D31 |
| Q15 Restore purchases | D69 | item 17954 |
| Q17 Tests | D39 | D39 |
| Q23 A name bought on simplex.domains | D44 | #7951 3·1 to 3·3 |
| Q24 Saving the 24 words | D66 | #7951 1·4a and its D12 |
| Q25 How a restore finds the names | D45 | #7951 6·2a, 6·3; section 6.10 |
| Q26 What this plan builds beyond #7684 | D42 | #7951 6·1 to 6·3; `names-life.svg` |
| Q27 Where names are listed | D46 | #7951 5·1, 5·2 |
| Q28 The 24 words shown again | D46 | #7951 5·3; section 6.6, 1·4a |
| Q29 Which profile restored names join | D45 | #7951 6·2, 6·3; `restore.svg` |
| Q32 The phases of the work | D70 | item 18086 |
| Q34 Streams of the work | D73 | Claude Code session, 2026-12-02 |
| Q59 How the built work lands | D70: one pull request per phase | brenzi, 2026-12-14 |

## From part 3

The entries part 3 adds, numbered after Q32. Principles first, as a decision tree; then the contradictions with request signing (RS below); then details. Part 3 follows each recommendation until it is answered, and nothing that depends on a principle below is merged before its answer. Q31 stays parked with the recovery release (D71). Q46 is closed: the check it asked for was run, and the deployed contracts have the functions of the move (part 3, section 1.2).

Open questions above that part 3 depends on: Q16 (changes to a name in this version: Q48), Q19 (PR28), Q21 (the order of the platforms), Q30 (`STCGetNameTerms`, PR5).

```mermaid
flowchart TD
  subgraph P["Principles: trust, what people see, priorities"]
    Q47["Q47: what the app pins, across a change of a pinned value"]
    Q35["Q35: the order of the page hardening and the app"]
    Q33{"Q33: each phase as several pull requests?"}
    Q36["Q36: limits of names requests over SMP"]
    Q55["Q55: reads that name no order, unsigned over SMP"]
    Q48["Q48: Remove name, Replaced by, and Q16's record edits"]
    Q49["Q49: the screens while codes only or in a downtime"]
    Q33 -- "no: one per phase (D70)" --> X["the same PRs as commits of four phase PRs"]
    Q55 --> Q36
  end
  subgraph R["Contradictions with request signing"]
    Q37["Q37: the page pays the app's order with NCOrder"]
    Q38["Q38: the link's key: scope, lifetime, after it ends"]
    Q52["Q52: the move and the record edits under RS D14"]
  end
  subgraph D["Details"]
    Q39["Q39: sealed and the commitment secret"]
    Q40["Q40: signed again by the app"]
    Q41["Q41: a desktop connected to a mobile"]
    Q42["Q42: a name set by hand"]
    Q43["Q43: Remove order on 4·2"]
    Q44["Q44: dispute days of a store payment"]
    Q45["Q45: builds for testers"]
    Q50["Q50: how PR1 moves the types"]
    Q51["Q51: the service's clock over SMP"]
    Q53["Q53: the tests across the core and the service"]
    Q54["Q54: a names refusal over SMP"]
    Q56["Q56: a store refund of a name"]
    Q57["Q57: an address or channel deleted"]
    Q58["Q58: the claim of a profile not active"]
  end
```

## Principles

### Q47. What does the app pin, and what do deployed apps do across a change of a pinned value?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: D62 pins "the contracts and the chain" in the app build; P4: "the app signs only terms it shows, for contracts its build fixes"; images/3-04-signing.svg: "The core signs only for the chain and contracts fixed in its build". The service builds each commitment with its configured resolver (`registrationOf`, Names/Reveal.hs:119-121), checks each intent under its configured sponsor (:87-91) and reads the name policy from the chain (`currentAcceptance`, Community.hs:83-89), so an order is accepted only when it is signed for the values the service uses. D40: "the resolver address of a deployment can change". The page hardening changes such a value in a downtime, with a page release in the same window (plan 2026-11-25-names-hardening on `names-2`, 3.6, steps 1 to 8; 3.7). D62's words: "we cannot do coordinated releases as we can do with the page" (item 17765).
- Decisions around it: D62 (the build pins the contracts and the chain), D40 (the resolver can change), D28 (the page holds the deployment's values and changes them with a page release), P4, R10, R22 (an order stays findable after the resolver changes).
- Options, with what people see:
  - a. One deployment pinned: chain id, TLD, sponsor, resolver and name policy. A change needs an app release before it; from the change until a person updates, the app shows an update request when the person orders.
  - b. A list of deployments pinned, the current one and the next, as the build pins the badge keys the service may switch between (`badgePublicKeys`, Chat.hs:73; PRIVACY.md:154). The service names the values it uses (`STPNamesConfig.deployment`), and the core signs only for a pinned set. A change pinned one app release ahead reaches people with no update; another asks for an update.
  - c. The values taken from the service: the app signs for contracts its build does not fix, which changes P4 and D62.
- Orders open across a change wait for a new signature (hardening plan 3.7), which the app gives under the new deployment when its build pins it (Q40).
- Recommendation: b. Part 3 follows it (`namesDeployments` in `ChatConfig`, `NOEDeploymentNotPinned`, sections 1.3 and 4.1).

### Q35. In what order do the remaining page hardening and the app's service changes merge?

- Open: RS D18: "we will merge page changes first, then the remaining page hardening, then the app". RS D10: simplex.domains#33 and #8344 "do not merge as they are" and are reworked to request signing. On 2026-12-02 (GitHub): #8344 is open on `names-2`, last updated 2026-11-27, +2,966 −442 in 67 files; simplex.domains#33 is open on `names`, last updated 2026-11-27, +3,530 −1,523 in 293 files; the page's request signing is merged (simplex.domains#39 and #42; #8379, #8376). The head of `names-2`, e7b5fa834, is not in app-names.
- What the rework meets:
  - #8344's order requests signed by the name key (`OrderAction`, `orderRequestMessage` in Names/Signatures.hs; hardening plan 9.7) are replaced by #8376's form (RS D9, D10).
  - #8344 adds `NRDowntime` to `NameRefusal`, which PR1 moves into the library; it adds downtime checks to `nameInvoiceHandler` and `codeOrderHandler` (Web/Names/Orders.hs), whose answers PR2 makes values; it changes `intentRefused` (Names/Worker.hs), `Config.hs`, `Service.hs`, `Names/Abi.hs`, `Names/Signatures.hs`, both migration lists and 18 recorded answers (part 3, 8.4).
  - #33 adds the order's method to the sealed order (hardening plan 5.2), which the app unseals for a name moved in (PR21), and changes webapp/src/flow.ts, api.ts, config.ts, main.ts and the views, which PR16 changes.
- Decisions around it: RS D10, RS D18, RS D29 (a refactor of deployed code in its own pull request, before the feature), D28, D63, D70.
- Options; app users see the same app in each, and the dates differ:
  - a. As D18's words: #8344 and #33 reworked onto master and merged, with the page's move to GitHub Pages (hardening plan 8), before PR1 and PR2 open. The service stream waits for the rework; the other streams go on (PR3; PR4 on PR1's branch in the fork; the screens' layouts). Nothing conflicts later.
  - b. PR1 and PR2, which change no answer, into master first, as #8379 went before #8376 (RS 3-spec 8); then #8344 and #33 reworked on them and merged; then the app's changes into app-names. The hardening waits for two reviews (#8379, +164, merged 22.5 hours after it opened); D18's order holds for every change of behaviour; nothing conflicts later.
  - c. PR1, PR2 and PR5 into app-names at once, the hardening reworked onto master meanwhile. The merge of master into app-names after the hardening resolves the conflicts in the files of 8.4: `NRDowntime` into the library's `NameRefusal`, the downtime checks into PR2's handlers. One merge with conflicts, made by the author of its pull request.
- In every option PR16 is made on #33's rework, and app-names merges into master after the hardening.
- Recommendation: b.
- Closed on 2026-12-16 by EP: the page hardening is separate work, in progress in his own session; names in the app go on without it. PR16 and PR22 are simplex.domains#75, on the page's master.

### Q33. May each phase reach app-names as several pull requests?

- Closed on 2026-12-18 by brenzi: one pull request, as EP asked on 2026-12-16; #8558 was closed into #8439.

- Open: D70 sets one pull request per phase. Part 3, section 8, lists 32 pull requests in its four phases, and 4 more for Q16's record edits, each tested on its own.
- Decisions around it: D70 (four phases into a feature branch, one pull request per phase, each tested on its own); D42 and P7 (one release for buying and registering); D71 (recovery in its own release); RS D29 (a move of deployed code in a pull request of its own, before the feature).
- Options:
  - a. The pull requests of section 8, each reviewed alone, the largest a few hundred lines, apart from PR1, which moves types. The phases, their order and the one release stay. Reviews take less time each: #8379 (+164) merged 22 hours after it opened, #8376 (+1,446) after 2 days 8 hours (GitHub).
  - b. One pull request per phase, as D70 says: the same pull requests become commits of four, each reviewed whole, a phase of several thousand lines.
- Recommendation: a.

### Q36. What limits names requests that reach the store service over SMP?

- Decided on 2026-12-18 by brenzi: a.

- Open: the HTTP limits count the requests of one IPv4 /24 or IPv6 /48 network (RS D43; `requestToken`, Web/Http.hs:266-267). A request over SMP reaches the service with the agent's verified key and no network address. Badge commands are limited per store subscription and in the service's reads of Google Play (`PurchaseChecks`, Service.hs:1313; `playReadWait`, :1350-1351), not per client. Requests are answered on serial lanes (Service.hs:563-566).
- Decisions around it: RS D39 and D43 (per-client limits at the route, per network); D3 (names are sold as badges are sold).
- Options, with what people see:
  - a. Per binding owner, at D43's values a minute for each command, and one ceiling per command for all SMP requests; the unsigned reads of Q55 count toward the ceiling only. A person over a limit waits the seconds of `rate_limited`; others are answered.
  - b. One ceiling per command for all SMP requests. When it is reached, every app user waits.
  - c. None beyond the names lane, as for badge commands. Every request is answered in turn.
- Recommendation: a.

### Q55. May the reads that name no order go unsigned over SMP?

- Decided on 2026-12-18 by brenzi: a.

- Open: RS R1: every request the page makes about a name order is signed. The code check, the names configuration, the signing read, the terms and the move's read name no order; over HTTP they are unsigned (Web/Names.hs:55-60; Web/Names/Codes.hs:27, "It names no registration"). The code is entered before a name (D68), and the key is made at the first Register (D51), so the code check comes before any account. The badge RPC's `purchaseKey` is "optional for STCGetBadgeCatalog" (StoreService.hs:73), and the service answers that command `unsupported_version` (Service.hs:686-687). A service request may have no signature (simplexmq da990822, Agent.hs: `sendServiceRequest'` takes `Maybe` a key; `verifyServiceReq _ _ Nothing = Right Nothing`).
- Decisions around it: RS R1, RS P2; D51; D68.
- Options:
  - a. Unsigned over SMP, as over HTTP, within Q36's limits.
  - b. Signed by a request key an account binds: the code check then needs an account before a name is chosen, which moves 1·4 before 2·1 (D51), or a key made for the check alone.
- Recommendation: a.

### Q48. What do Remove name and Replaced by mean, and does Q16's default add record edits?

- Closed on 2026-12-18 by brenzi: Remove name stays and detaches a name; attach and detach come after store payments.

- Open: flow 5 (images/1-09-flow-names.png) draws Remove name on 1·11, and in 5·2 "Replaced by dynamism.simplex" and "Opens nothing". Q16's default applies unless the owner objects (questions.md:24-30): "people can change what a name opens and which profile shows it in this version". Part 1 draws no screen that changes what a name opens. The worker sets a registered name's claim on its address or channel (part 3, 2.2).
- Decisions around it: Q16; D48 (a name may open nothing); D60 (the two-way check); D72 (a site name's links are edited on the site).
- Options, with what people see:
  - a. Remove name unsets the profile's claim, as `APISetUserDomain` with no domain does (Commands.hs:1675-1693), and the name's records stay; the worker sets a claim once, so a removal stays. Replaced by is a registered name whose address or channel now names another name. Record edits, which change what a name opens, come once part 1 draws their screens, in four pull requests (PR33 to PR36). People remove a name from their address now, and change what it opens later in this version.
  - b. As a, with no record edits in this version: what a name opens stays as set at purchase until a later version.
  - c. Remove name clears the name's records on chain, a record edit: the name then opens nothing for everyone, and 5·2 shows Opens nothing.
- Recommendation: a. Part 3 follows it: `APIRemoveOrderName` in PR8, the screens in PR13 and PR14, `NameShownOn`.
- Answered in part on 2026-12-16 by EP: no Edit links in the app, which works with chats, contact addresses and channels, not with links; a name opens only chats of the app. Then: "I'd limit to attach/detach operation, then there is no need to move". Then: "you always start from entity", and Get SimpleX name, on the address and on a channel, allows: (1) entering a name pointed to the chat from outside (a dApp, simplex.domains): built, I already have a name; (2) entering a name registered in this app, which is attached both ways, the chat's link written into its record and the claim set: to build; (3) registering a new name: built; (4) attaching one of the app's detached names from a list: later; (5) Remove name, which detaches a name of this app, after an alert: to build. "The point is to minimize UX interactions." SimpleX names lists the profile's names with the chats they are attached to: built. Then: work goes in shippable chunks, first a purchase in the app through the store service, paid on the page or with a code; then a purchase paid in the store; attach and detach after that. Then, on whether the first chunk keeps Remove name: "right", with a list of unattached names, attached by typing at a minimum, or listed on Get SimpleX name (Q67).

### Q49. What do the screens show while the service registers only with codes, or in a downtime?

- Open: while `codes_only` is on, an order that would be paid is refused `codes_only` (`nameInvoiceHandler`, Web/Names/Orders.hs:157); the page hardening keeps it on until paid sales open (hardening plan 3.2, `codesOnly`), and adds a downtime in which orders, code orders and selections are refused (9.6; #8344, `NRDowntime`). The page has a codes mode (webapp/src/config.ts:44; mode.ts:11) and shows "New orders open again soon." in a downtime (hardening plan 3.5). Part 1 draws neither state for 1·2, 1·5, 2·3 and 4·2.
- Decisions around it: D21 (the page's approved texts), D22, D68, R23.
- Options, with what people see:
  - a. As the page: while codes only, 1·2's Register and 1·5's Pay and Pay in browser give way to the page's approved text for that state, and I have a code stays; in a downtime, Register and Register with your code are off, with "New orders open again soon.". `STPNamesConfig` has `codesOnly`, and gains the downtime with the hardening's rework.
  - b. Neither state shown: people see the refusal after they tap Pay or Register.
- Recommendation: a, its screens drawn in part 1 from the page's approved texts.
- Reframed on 2026-12-18 after EP: "you can't have the same design as in the page, as the app should not poll as page does. The app is supposed to use RPC api and use long polling only when waiting for registration." The config answer that the search fetches over SMP for an available name carries `codesOnly` (`namesConfigResponse`, StoreService/Service.hs), and the core drops it (`namesConfig`, Commands.hs). Options now: a. while codes only, an available name shows no price and no Register, and a code in the field still registers; b. nothing shown, and the page refuses after the person accepted the conditions and opened the browser. Recommendation: a. The downtime goes with the hardening (Q35).
- Closed on 2026-12-18 by EP: "there is simply no such state any more, it's dead code, no need to write any code for that". The app shows no codes-only state.

## Contradictions with request signing

### Q37. Does the page pay the app's order with the new form?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: D63's words: "the page requests the invoice with the existing `POST /api/invoice`". Under request signing, the page's requests are one command type at `POST /api/names` (RS D32, D35), the old forms stay only for pages loaded before the change and are removed later (RS D25, D33), and the name key signs no request (RS P2, D6). An order of the old form is signed by the name key over an EIP-191 message (`orderMessage`, Names/Signatures.hs:99-100).
- Options:
  - a. `NCOrder` at `POST /api/names`, signed by a request key the account binds, handed to the page in the link (RS R7). The service changes nothing for it.
  - b. `POST /api/invoice` with the old order: the account key signs a request, which RS P2 excludes, and the form is removed by RS D33.
- Recommendation: a.

### Q38. The link's request key: its scope, its lifetime, and the page after it ends

- Decided on 2026-12-18 by brenzi: the recommendation, `[order, read, cancel]` for 24 hours.

- Open: RS R7 binds the link's key "for reading and paying the order, for 2 hours or more" (RS D16), at most 24 hours ahead (RS D19). The page holds no account key (D65), so it cannot bind a new one.
- Facts: a second `NCOrder` of the same owner and name, by another method, is refused `order_exists` while the first invoice is open and not overdue (`overdueOrdersMet`, `placeOrder`, Names/Orders.hs:224-247), so a change of method on 4·3 needs `NCCancel` first. Before the term start, an order's duration is checked against the time it is placed, within `term_slack_seconds`, 3600 by default (`checkDuration`, Names/Orders.hs:273-277; Config.hs:652), so a link used later than that before the term start is refused.
- Options:
  - Scope: `[order, read]`; or `[order, read, cancel]`, so the person can change the method on 4·3.
  - Lifetime: 2 hours; or 24 hours, the bound.
  - After it ends, the page shows a text that sends the person back to the app, where 4·2's Pay in browser makes a new link; the text is the owner's (D21, D22).
- Recommendation: `[order, read, cancel]`, 24 hours; the page's text to be drafted with the page's approved texts.

### Q52. Do the move and the record edits take RS D14's form?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: RS D14: "every request about a name is a NameRequest of the binding and the command". RS P2: the name key signs no request. A move contains chain intents of two keys: the release by the name code's key, the acceptance and the claim by the new account's key (part 3, 1.2); a binding names one owner (RS 1-people.md, section 5). The record edits relay chain intents in an unsigned envelope (`POST /api/name/records`, Web/Names/Records.hs:37-60), as before request signing; Q48's option a adds them to the app.
- Decisions around it: RS D14, RS P2, RS R1 (requests about a name order), D44 (a site name moved in), D72.
- Options:
  - a. As the record edits: the chain intents in the body, the envelope unsigned; the signer of each intent is checked by the contracts (BaseRegistrarImplementation.sol:430, 525; SimplexNamePolicy.sol:322, 361).
  - b. One `NameRequest`, bound by the new account, with the release signed by the name code's key inside it: the service checks two signers.
  - c. Two `NameRequest`s: the release under a binding of the name code's address, the acceptance and the claim under the account's.
- Recommendation: a: every signature that moves a name is checked by the contracts, and a move or an edit is no request about an order.

## Details

### Q39. What does an app order put in `sealed`, and from which key is its commitment secret derived?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: the service keeps `sealed` as text of at most 11095 characters (Names/Orders.hs:153-154, 196-197) and returns it in find and in views (Web/Names/Owner.hs:55-62; Names/View.hs:92). The page seals the name and links under a key from the name code's seed and derives the commitment secret from that seed (crypto/registration.ts:30-32; crypto/seal.ts; flow.ts:91), the seed the name key is derived from (`walletOf`, flow.ts:22-25), so the code alone reopens its orders. A commitment's secret becomes public with its registration. RS D12 requires the plan to state key hygiene, and RS D6 sets its rule: the name key signs no requests. In the wallet, nothing signs with the master, and every key is an account under it (docs/rfcs/2026-09-10-wallet-keys.md:24; objectives 1 to 4, :13-16).
- Decisions around it: D9 (one key, one name); the wallet RFC's objectives; D71 and Q31 (recovery later); RS D6, D12.
- Options:
  - a. The page's functions with each account's private key in place of the code's seed: the account key is an ECDSA key and an HMAC key; an order reopens with its account key alone; two accounts never share a secret.
  - b. The page's functions with a seed for each account derived from the master, HMAC-SHA256 of the master seed and a label with the account index: no signing key is an HMAC key; an order reopens from the 24 words; two accounts never share a secret.
  - c. With the device's master seed: one key opens every order of the device; two of the device's accounts that register one label get one secret.
  - d. A random secret and an empty `sealed`: nothing to reopen from the service; the recovery release cannot rebuild an order.
- Recommendation: b.

### Q40. When the service clears an order's signature, or the order fails unread, does the app sign again by itself?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: an order whose signature was cleared waits, committed, for a new one (names.md section 4, T12; hardening plan 9.6). An order committed without a signature and unread for 3 days fails unread (T21; D14), and the owner's signature queues it again (T22; the `OFailed _ FRUnread` arm of `revealHandler`, Web/Names/Registration.hs:92). images/3-03 draws "Conditions changed: the person accepts them again; the account signs the registration again". No flow of part 1 draws the screen.
- Decisions around it: D12 (a further signature only in rare cases); D14; P4 (people see what they sign); D56 (#7951's screens).
- Options:
  - a. The core signs again by itself when the terms are those the person accepted and the deployment is pinned (Q47), and the app shows 1·5a again when the terms changed.
  - b. The app always asks.
- Recommendation: a.

### Q41. Are names screens offered on a desktop connected to a mobile?

- Decided on 2026-12-18 by brenzi: a, and "tell the user to use their mobile for this for security reasons". Built: SimpleX names, a channel's name row, the address's name row and a name alert's Register show the alert Use your phone for SimpleX names on a connected desktop.

- Open: from a paired device, creating the 24 words and showing them are refused (`allowRemoteCommand`, Controller.hs:767-768); the badge store work is skipped for a remote host (BadgeStore.kt:358, 427).
- Options: a. not offered while connected; b. offered, without the recovery key screens.
- Recommendation: a.

### Q42. What does the row of a name set by hand before this release open?

- Accepted on 2026-12-18 by brenzi: the recommendation. Found not built by the UX review of 18 December.
- Built on 2026-12-18: the address and channel rows of a name set by hand open Your SimpleX name, without the key row, with Move into this app (the search for its name key) and Change or remove by hand (the typed field).

- Open: today the address and channel rows open a screen where a name is typed by hand ("Get SimpleX name (BETA)", UserAddressView.swift:199-219, 820). Part 1: 1·1 opens Welcome; 1·9 with a name opens 1·11; D72 removes Show on your profile. A name set by hand is controlled by its name code, not by the device's key.
- Options: a. 1·11 without the key row, with Move into this app (flow 4); b. the typed-name screen stays for such names.
- Recommendation: a.

### Q43. Remove order on 4·2, after the page has placed the order

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: Remove order leads to 1·1 (images/1-12). The page may already have placed the order with an open invoice; a paid order completes without the app (R6). `NCCancel` is served by `cancelInvoiceHandler`, which serves badge invoices too (Web/Server.hs:322-348); badge invoices stay as they are (RS R6, D3), and names work leaves badge-only code unchanged (D34).
- Options:
  - a. The core finds the order (`NCFind`) and cancels an open unpaid invoice (`NCCancel`) before it deletes its record; a paid order is not removed and stays in the list. PR2 makes `cancelInvoiceHandler`'s answers values; a badge invoice's answers stay byte for byte, checked by the badge invoice tests unchanged.
  - b. The record is deleted; an open invoice ends at its expiry, an hour after it was made (RS D16); a payment made after the removal registers a name the list does not show.
- Recommendation: a.

### Q44. The dispute days of a store payment (phase 3)

- Deferred on 2026-12-18 to store payments (phase 3).

- Open: the contract bounds the days to 14 to 120 (`minDisputeDays`, `maxDisputeDays`, Names/Registration.hs:159-161); a card has 120, Bitcoin, Monero and a code 14 (:168-171). D62: the dispute days come from the store service. D54: a store refund is followed by people.
- Options: 120, as a card; 14, as crypto.
- Recommendation: 120: a store refund, as a card dispute, comes after the payment.

### Q45. Are app-names builds given to testers before app-names merges into master?

- Accepted on 2026-12-18 by brenzi: the recommendation.

- Open: a database opens only when its applied migrations are a prefix of the app's, in order (`migrationsToRun`, simplexmq da990822 Agent/Store/Migrations.hs, `MTREDifferent`); #8422 dated the wallet's migration again after a master merge.
- Options: a. only the builds the CI app workflows upload, until app-names merges; b. builds against a dev store service (PR10), with app-names migrations dated for good from the first one.
- Recommendation: a until PR11 and PR12 merge, then b.

### Q50. Does PR1 keep the service's imports with re-exports, or change them?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: PR1 moves the names types from the store service into the library (part 3, 1.1). The test suite compiles the service's sources (simplex-chat.cabal:911-916), and its tests import the service modules. RS D29, for #8379: "a mechanical change that would not change any tests at all". #8222 moved two modules and changed the imports of 17 test files and 17 service modules (commit ab226a0e4).
- Options:
  - a. Each service module exports the names it now imports from the library, so no import of the service or its tests changes; a module that exports names it imports: Options/DB.hs:6-22 (`FromField`, `ToField`), PaymentService.hs:15 (`module Simplex.Chat.PaymentService.Types`).
  - b. The imports change, as #8222 did: at least 17 test files and the service's modules; the moved names have one module each.
- Recommendation: a.

### Q51. How does the core read the service's clock over SMP?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: by the service's clock, a binding expired or more than 86400 s ahead (Signatures.hs:194-195), a duration more than `term_slack_seconds`, 3600 by default, from the paid years and the free days until the term start (Names/Orders.hs:273-277; Config.hs:652), and a reveal's deadline more than 7 days and 600 s ahead (Reveal.hs:89) are refused. The page reads the service's clock from each answer's `Date` header (webapp/src/api.ts:335-341, 402-406), and RS 3-spec section 2 binds "by the service's clock". Over SMP, no answer has the time. The core reads the device's clock (`getSystemSeconds` in `resolveConnectableName`, Commands.hs:5387; `badgeNow`, :5809-5811); no core code keeps a service's clock.
- Options:
  - a. `STPNamesConfig.now`, read before each signing; the core keeps the offset, and reads it again once after a `bad_request`, as the page signs once more after `bad_request` when its clock changed (RS 3-spec 6, api.ts).
  - b. The service's time in every names answer, the offset kept from the latest.
  - c. The device's clock: orders from a device whose clock is more than 600 s ahead, or an hour off before the term start, are refused.
- Recommendation: a.

### Q53. How are the core and the service tested together?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: R6, R7 and R13 are checked against a registration on a chain. `withStoreService` runs the service with names off (`serviceConfigFile = Nothing`, tests/Bots/StoreService/BotTests.hs:353, 390-392). The names harness (`startGroupService` with `namesSection`, GroupIntegrationTests.hs:388-396) runs the service against FakeEthNode with no chat client over SMP. The core's name lookup is answered by tests/NameResolver.hs, a registry apart from FakeEthNode. A harness of another kind is added only with the owner's agreement.
- Options:
  - a. Two halves that meet at recorded answers: the service's tests run each names command over SMP in process (`serviceCmd`, BotTests.hs:621-623) against FakeEthNode with `namesSection`; the core's tests answer the core's service requests from a test client with the service's answers, as `testServiceRequestResponse` answers a service request (tests/ChatTests/Direct.hs:2224-2246), and register the name in tests/NameResolver.hs. No new harness.
  - b. One harness: the service with names, FakeEthNode, a resolver that reads FakeEthNode, and a chat client: one test of the whole path; a new harness.
- Recommendation: a.

### Q54. Which answer is a names command's refusal over SMP?

- Accepted on 2026-12-18 by brenzi: the recommendation, as built.

- Open: a refusal of the badge RPC is `STPError {code, message, retryAfter}` (StoreService.hs:131-135); a request that does not decode, an unsupported version and a `purchaseKey` other than the verified key are answered `STPError`, names requests included (Service.hs:657-660). A refusal of the names HTTP API is a `NameRefusal` body (`refusalResponse`, Web/Names/Orders.hs:109).
- Options:
  - a. `STPNameRefused {refusal :: NameRefusal}` for a names command's refusal, `STPError` for the envelope's: the core decodes both, as the service answers both kinds over HTTP today.
  - b. `STPError` with an optional `nameRefusal`, as #7716 added an optional field older clients ignore (9696a71b9): one answer type, with a `code` chosen for each names refusal.
- Recommendation: a.

### Q56. How does SimpleX follow a store refund of a name?

- Deferred on 2026-12-18 to store payments (phase 3).

- Open: D54: "SimpleX tracks a disputed store payment and ends the name's registration; nothing ends it automatically" (item 17582). R18: a disputed or refunded payment is ended by people. A card dispute reaches the service by Stripe's webhook, which alerts the operators (names.md 3.12). A store purchase is checked before it is credited: a Google Play one-time purchase once (StoreReceipts/Google.hs:102), an App Store transaction at its verification ("refunded or revoked", StoreReceipts/Apple.hs:169); no store reports a refund to the service after the credit. Badges follow no store refund after the credit.
- Decisions around it: D54, R18, D3, D44.
- Options:
  - a. Support follows the stores' refund reports by hand and ends the registration as after a card dispute; no service change; R18 is a support procedure in the service README.
  - b. The service reads the stores' refund notifications and alerts the operators, as Stripe's webhook does (names.md 3.12): an integration with each store, in PR25.
  - c. Store refunds not followed in this release.
- Recommendation: a.

### Q57. What does an order show when its address or channel is deleted?

- Decided on 2026-12-18 by brenzi: a.

- Open: an order opens the profile's address or one of its channels (part 3, 5.1). Either can be deleted while the order is under way or after; the name's record on chain still names the link, so the two-way check (D60) cannot pass. Part 1 draws no screen for it.
- Options, with what people see:
  - a. The order goes on: a channel's row reads `NOChannelDeleted` (its `group_id` is set to NULL by the deletion), an address's deletion is read at the claim step; the order reads Registered once the name resolves, shown on nothing (`NSONone`), and 1·11 shows what it opens as deleted, with the texts drawn in part 1.
  - b. Before an address or a channel with a name order under way is deleted, the app shows an alert whose text the owner sets; after the deletion, as a.
- Recommendation: a.

### Q58. When does the worker set the claim of a profile that is not active?

- Built as the recommendation, a (`claimWaitsActivation`).

- Open: the badge worker runs for every profile (`presentUserBadgeToContacts`, Commands.hs:5515-5521). Setting the address's claim, as `APISetUserDomain` does, runs `updateProfile_`, which makes the updated profile the active one (Commands.hs:4204); `APISetPublicGroupAccess` acts on the active profile (`withUser`, :3446). Both run definitions local to `processChatCommand` (`updateProfile_`, :4186; `runUpdateGroupProfile`, :4289). docs/contributing/CODE.md: "Never move existing code or sections around".
- Options, with what people see:
  - a. The worker sets the claim only while the order's profile is active; another profile's name reads Registering until the person opens that profile. No code moves.
  - b. The two definitions become callable for any profile, updating the active profile only when it is the same one, as `presentUserBadgeToContacts` does (:5517-5521); they move out of `processChatCommand`.
- Recommendation: a.

## From the implementation

The entries the implementation adds, numbered after Q58; Q59 is closed. The work follows each recommendation until it is answered.

```mermaid
flowchart TD
  Q60["Q60: a way to set a name by hand"]
  Q61["Q61: the lookup names another owner"]
  Q62["Q62: the recovery key at the first move"]
  Q63["Q63: a name that opens another address"]
  Q64["Q64: a site name that opens a channel"]
  Q65["Q65: how a CI build becomes a test build"]
  Q65 --> PR19["PR19: a registration per app's scripted test"]
  Q66["Q66: an account path per profile"]
```

### Q60. Does Welcome keep a way to set a name by hand?

- Closed on 2026-12-18 by brenzi: replaced by the one search, where Use this name sets a name that already points to the chat (Q67).

- Open: on app-names, Your SimpleX address → Get SimpleX name (BETA) opens Set SimpleX name, where a person types a name bought on simplex.domains. Part 1's Welcome has Register a name and I have a code (flows 1 and 2); flow 4 brings a site name in by moving it (D44, D72); Q42 asks what the row of a name set by hand opens. The built Welcome adds I already have a name, which opens Set SimpleX name.
- Decisions around it: D56, D68, D72; Q42.
- Options, with what people see:
  - a. I already have a name stays until flow 4 is built (PR21, PR23), then gives way to I have a code, which takes a name code to 3·1. A person with a site name adds it in the app meanwhile.
  - b. Welcome as part 1 draws it now: until flow 4 is built, a person with a site name can't add it in the app.
  - c. I already have a name stays after flow 4.
- Recommendation: a.

### Q61. What does an order show when the lookup names another owner for its name?

- Decided on 2026-12-18 by brenzi: a, as built.

- Open: R13 and D60: a name shows as registered once it resolves to the address or channel and that address or channel names it. The worker sets the claim only when the lookup names the order's account as the owner and the resolver of a pinned deployment (part 3, 2.2). An order the service reports registered, whose name the lookup gives another owner, reads Registering and is read again; part 1 draws no screen for it.
- Decisions around it: R13, D60, D22; R19.
- Options, with what people see:
  - a. The order reads Not registered, with 1·7's text for a refused order: contact support with the order reference and the name address.
  - b. The order reads Registering until the person removes it.
- Recommendation: a.
- Built as a, when the lookup's expiry equals the registered expiry the service reports; another expiry, a record of an earlier holder in a lagging lookup, keeps the order Registering. A record with the account as owner and a resolver outside the pinned deployments also keeps it Registering.

### Q62. Where does a device without a recovery key create it for a move?

- Open: D51: the 24 words are made and shown at the first Register on the device. A move (flow 4, images/1-05-flow-site.png) also takes a new account of the device's wallet (R16), and flow 4 draws no key screen.
- Decisions around it: D51, D66, R12, R16.
- Options, with what people see:
  - a. At the first Move into this app on the device: 1·4 Set up your recovery key and 1·4a Your key is created, as at the first Register, then 3·2; 3·3 offers Save your key until the words were shown once. brenzi chose this on 2026-12-05.
  - b. The move is refused on a device without a key, with a text sending the person to register a name first.
- Recommendation: a.

### Q63. What does 3·1 do when the name's record opens another address?

- Open: flow 4's 3·1 shows what the name opens. After a move the app sets the name on the person's address only when the name opens that address (R13, D60), and the name's links are edited on the site (R16, D72). Flow 4 draws no state for a name that opens another address.
- Decisions around it: R13, R16, D60, D72.
- Options, with what people see:
  - a. 3·1 shows Opens: Another address in red, the note "Set your address on the name at simplex.domains first", the text button Edit links on simplex.domains, and Move into this app off. brenzi chose this on 2026-12-05.
  - b. The move goes ahead; the name stays off the address until its links are edited on the site.
- Recommendation: a.

### Q64. What does a move do with a site name whose record opens a channel?

- Closed on 2026-12-18 by brenzi: carried by Bring in A and B on EP's brief, with every case drawn.

- Open: flow 4 draws a name that opens the address; Q63 decides a name that opens another address. A name bought on simplex.domains may open a channel. The move reads only the record's contact links (`codeNameOpens`), so such a name is moved as one that opens nothing, and the app sets it on no channel; the channel's info then offers Get SimpleX name, with I already have a name to set it by hand.
- Decisions around it: D44, D60, D72; Q63; R13.
- Options, with what people see:
  - a. As built: the name moves and opens nothing in the app; its channel's claim is set by hand.
  - b. 3·1 shows Opens: #channel when the record opens a channel the person owns, and the move sets the name on that channel, as for the address; another channel keeps Move into this app off, as Q63 a.
- Recommendation: a, until channel names bought on the site are wanted in the app.
- Recommendation changed on 2026-12-18 to b: for a name that points only to a channel, 3·1 says Opens: Nothing (`codeNameOpens` reads only the contact links, Commands.hs; NamesViews.kt BringInNameLayout), which is wrong, and a leaves the person to find four steps on the channel.
- Widened on 2026-12-18 after EP: "moving to the app happens in the context of address or channel ... it will have to account for situation when name points to another channel or address, and UX needs to be designed for these cases". Premise: after the move the name key no longer controls the name, so its links can't be changed on the site until attach and detach exist. Drawn at https://app.simplex.chat/artifacts/p/alain/names-bring-in, opened from a channel: (1) it points to this chat: moves and shows here; (2) to another of the person's chats: A·a move and show it there (recommended), A·b move only from that chat; (3) to a chat not the person's, or to nothing: B·a Move off with a note (recommended), B·b move anyway, shown nowhere; C, B·a's button to the site (as built) or the note only; (4) from the site with no chat: as (1) for any of the person's chats, else (3). Today the move checks only the address, and a name that points to nothing or to a channel moves and ends shown nowhere.

### Q65. How does the build of an app workflow become a test build for PR19?

- Open: PR19 registers a name with a code in each app's scripted test, on PR9's local chain (chain 31337). The app's core then needs `storeServiceDev`, to take the run's store service from `/_store service`, and a pinned deployment of chain 31337, as it signs only under pinned deployments (R10); `namesTestBuild` offers Register in every store. Shipped configs pin chain 1 only, and #8223 turns `storeServiceDev` on only in a commit of the test apps' branch that is never merged, so a build of a pull request has neither.
- Decisions around it: D39, D70, R10; #8223's design.
- Options, with what ships:
  - a. A cabal flag, off by default, sets `storeServiceDev` and pins the deployment of PR9's backend on chain 31337; the app workflows build the core with it when the backend is asked for, under another artifact name. Shipped builds compile without the switch.
  - b. PR19's cases run only on the test apps' branch, with its never-merged commit; a pull request's run skips them.
- Recommendation: a, so that every run with the backend checks a registration end to end.
- Closed on 2026-12-16 by EP: "we don't - we test via mocks". No build of an app workflow becomes a test build; PR19 is not made, and the apps' registration is tested on the core's recordings (D39).

### Q66. Does each profile derive its names' accounts on a path of its own?

- Open: D41 took the wallet of #7684 as it is: one 24-word phrase per device, one account per name at m/44'/60'/n'/0/0, n from one counter of the device (`next_account_index`, Store/Wallets.hs); the profile is stored beside the account (`wallet_accounts.user_id`), not in the path. A restore (D45) scans n and adds every name found to the active profile.
- Decisions around it: D41, D45, D51; Q22, Q31.
- Options, with what people see:
  - a. As built: one counter for the device; a restore puts every name into the profile in use.
  - b. A path per profile, m/44'/60'/p'/0/n: a restore can keep the names of each profile apart, when the profiles take the same numbers on the new device; every account index moves, which the code's wallet and orders follow.
- Asked by EP on 2026-12-16: "it's one seed per device, but within this one seed there can still be multiple derivation paths". Proposed: m/44'/60'/p'/0/n, p taken by the profile at its first name (0, 1, 2… in order), n counting that profile's names from 0; a restore scans each p and n within it. EP: "I am not leaning to anything"; the question is how far a leaked key reaches. As built, a leak reaches one name: each name's account is hardened (bip44Path, simplexmq Crypto/BIP44.hs), simplexmq derives private keys only (Crypto/BIP32.hs), each name's sealing and commitment seed is HMAC-SHA256 of the master seed and the account index (nameAccount, Names/Sign.hs), and each order's requests are signed by a random key bound for an hour (Q38). A path per profile adds no isolation; it changes only what a restore can tell apart.
- Closed on 2026-12-16 by EP ("ok"): a, the paths stay as built.

### Q67. Does Get SimpleX name become one search screen?

- Built on 2026-12-18, brenzi's answers standing as approved: the API, the connection plan of a typed name, `@name` or `#name`, answers the person's own address or channel by the name's link, while a bare name keeps preferring the chat that shows the name, and the search screen asks it for a registered name, in place of the search's `opens` parameter, now removed; R23, "name key" in the apps for the site's key; Bring in A, a name that opens a channel of the person moves to that channel; Bring in B, Move into this app off for a name that opens another address or channel, or nothing; #75, Open in SimpleX as the registered page's main button, under the key's QR (simplex.domains#75).
- brenzi's recommendations to EP, 2026-12-18: the API, try the connect plan as EP suggested; R23, the drafts and "name key" in the app; Bring in A, move and show the name where it points; Bring in B, Move off with the note and the button Edit links on simplex.domains; #75, Open in SimpleX as the main button.

- Asked by EP on 2026-12-16: "maybe one search UX is enough - as you type, all owned names will show at once, and if you tap search it would both find the new names and if external name points to this address it would allow attaching". Drawn: https://app.simplex.chat/artifacts/p/alain/names-one-search
- As built: Welcome offers Register a name (1·2, a lookup 0.5 s after the last key), I have a code (2·1) and I already have a name (a typed dialog, `APISetUserDomain`, saved when the name's record opens the address); a removed name returns only through that dialog.
- Proposed, A to E: one screen in place of Welcome, from the address and from a channel; the profile's names listed at once, a free one with Use, one on another chat grey; the list filtered on the device as the person types; Search looks the name up once: Available with Register, Registered and opening this chat with Use this name, or Registered; I have a code under the button; Remove name detaches, and the name returns to the list.
- Choices, each recommended a: one screen (os1); all the profile's names (os2); a lookup on Search only (os3); Use this name in place of the dialog (os4); I have a code as now (os5).
- The name lookup returns the record (`NRRegistered {nameRecord}`, simplexmq Protocol.hs), so one Search tells whether a name opens this chat.
- Answered in part on 2026-12-16 by EP, on the page: os2 a, os3 a, os4 a. os1: "and the key creation will happen after that?"; answered: the recovery key is created at the device's first Register, after the search, as now; Use and Use this name need no key; a choice asked again. os5: "sketch option b"; drawn as F to H: a pasted code recognised by its form, Use this code, the code shown above the name field; a site name code to 3·1; I have a code removed. Then EP on os5: "we didn't do paid codes, and don't plan to, for now. The only group of people who have codes are investors - they are minority who can be instructed. No need to make UX worse for everybody. I'd put Wefunder promo there instead, in FOSS and in US Store versions."
- brenzi's comments of 2026-12-17: os1, "I have a name" and "I have a code" can mean the same thing to users; os2 and os4, A has to list the names that already point at this chat, as one set up in the dApp, and Use approves them; os5, a code can be an investor code, a name key or a paid code, and a code in the search field is unambiguous but may not be found by people.
- Asked of EP on 2026-12-17, on the page: os6, whether names already pointing at this chat are found when typed (Search answers that the record opens this chat, a core change) or listed without typing (a lookup by link, a new name query in simplexmq and the resolver, as the name query is a name or its hash, simplexmq Protocol.hs `NameQuery`); os7, the Wefunder promo's text.
- Decided on 2026-12-17 by EP: "unified search idea is fine, with these amendments: 1) welcome intermission screen is still needed, to be shown until name is purchased - it would show what are names, similar to how we do it with badges. Some preference would control that it won't be appearing once name is purchased. 2) users' owned name should be in submenu, and found when tapping search on exact match 3) search footer would say Enter name, code or key". Drawn as W, A, C, D, D2, F to H, Y and E; os6 follows as a (names are found when typed). Asked on the page: os7, the promo's text; os8, Welcome's text; os9, whether Welcome stops once a name is bought on the device (one app preference) or per profile; os10, whether Your names opens from a row on A as well as from Settings.
- Answered on 2026-12-17 by EP, on the page: os7 b, an investor offer as badges have, "Invest $… and get a free name." with Learn more on Wefunder (amount asked); os8 a, with "I will supply picture to simplex-chat-art repo"; os9 a, one app preference set once a name is bought on the device; os10 a. On the amount, brenzi on 2026-12-17: "the terms MAY NOT be mentioned in the app. they have to be read on wefunder for legal reasons"; the promo shows the app's banner title, "Invest in SimpleX Chat!", and Learn more on Wefunder, with no amount, length or term. On the API, EP on 2026-12-18: no duplicated work, no additional network calls, no unnecessary DB reads; "most likely it's plan API with a flag to not require a back reference", then "maybe amending search API is better, hard to say". Compared from the code: the connect plan returns availability, reservation and expiry as errors (`nameRecordOrWarning`), runs its local lookups by name on those errors (`connectPlanNoName`), reports a too short name as not registered, and prices for `minNameYears`; the amended search adds no network call and one indexed read for a registered name. Recommended: the amended search, as built. EP on the brief: the connect plan, "hard to say which API better, I don't see why additional API is needed for own chats, I think plan API is more likely, but needs to be tried. Or maybe search will be simpler." Asked: the core API for D and D2: `/_name search <userId> <name> <address | channel <groupId>>` and a new answer `NAOpensChat {expiresAt}` when the record opens that chat's link.

### Q68. What does a store build that cannot pay yet show for an available name?

- Decided on 2026-12-18 by brenzi: the price, with a line that buying comes in a later version of the app.
- Open: Google Play and App Store builds outside the US pay only in the store, from phase 3 (D58, D70). Their search shows an available name with its price and Register greyed, without a reason (UX review of 18 December, F14).
- Built on 2026-12-18: under the price, "Buying a name comes in a later version of the app. A code or a name key works now."

### Q69. What does Copy of the 24 words do?

- Decided on 2026-12-18 by brenzi: Copy stays, marked private: sensitive on Android, local to the device with a 60-second expiry on iOS.
- Built on 2026-12-18: on Android, the copied words are marked sensitive (`EXTRA_IS_SENSITIVE`); on iOS, they stay on the device and expire after 60 seconds; on desktop, the clipboard has no such mark.
- Open: Copy puts the words on the general clipboard. Android 13 and later show them in the clipboard preview, keyboards keep them in their history, and iOS Universal Clipboard sends them to the person's other devices (UX review of 18 December, F17; D66).
