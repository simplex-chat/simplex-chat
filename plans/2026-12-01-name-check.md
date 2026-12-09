# Names: check of a name against the unavailable list

Repository: simplex-chat/simplex-chat, apps/simplex-store-service.
Branch: `ab/name-check`, from `master`.
Used by: simplex-chat/simplex-domains-app-v3, branch `ab/unavailable-names`.

## Result

The list of `[names] unavailable_file` (#8349) is applied to names at app.simplex.domains: its pages ask the
service, by the comparison of an order, before a registration is sent from the wallet. A name paid for at the
store and not yet registered is refused there too.

The pages offer a registration only for a name that their own chain reads give available, so a name registered
on chain is refused without the service.

## Request

```
POST /api/name/check
content-type text/plain

{"label": "alicebakery", "wallet": "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed", "declaration": 1}
```

`wallet` is the name's owner; `declaration` is the version of the sanctions restrictions text the buyer
accepted. The owner is screened as in plans/2026-12-06-wallet-screening (U3, R3, R8).

| Answer | When |
|---|---|
| `200 {"unavailable": true, ...}` | the label matches an entry of the list<br>a paid order of the store holds the label<br>the label is longer than 63 characters |
| `200 {"unavailable": false, ...}` | any other label |
| `200 {..., "walletRefused": true}` | the owner's 20-byte hash is in `[sanctions] addresses_file`; the check is not recorded |
| `200 {..., "walletRefused": false}` | any other owner; the check of an available, valid label is recorded once per owner, label and declaration, with the lists' read time and the time of its first check |
| `403 {"type": "forbidden"}` | the request has an `Origin` other than `https://app.simplex.domains`; answered before the method and the limit |
| `400 {"type": "bad_request"}` | the body is over 8192 bytes, is not a JSON object, its `label` is not a string, its `wallet` not an address, or its `declaration` not an integer from 1 to 2147483647 |
| `405 {"type": "method_not_allowed"}` | another method |
| `429 {"type": "rate_limited", "retryAfter": <seconds>}` | over the limit `check`, 60 a minute per client network |
| `404 {"type": "not_found"}` | a service without `[names]` |

- A paid order holds its label as for an order's check and the search's `taken` (`labelHolder`): from its payment,
  by invoice or prepaid code, until it is registered, taken, ended or cancelled on a reversal of its
  payment, or its month ends.
  The label's hash is keccak-256 of the lowercased label (`labelHash` of simplexmq).
- A request without `Origin`, as from a client other than a browser, is answered as one from the pages.
- The paid orders are read only for a label that the list does not refuse.
- Each answer above except 404 has the header `Access-Control-Allow-Origin: https://app.simplex.domains`, and
  only this one. Another origin of the pages is a change of this code.
- The service with this route is deployed before the pages that ask it, and an earlier build is not deployed
  while they are in use: without an answer, the pages begin no registration.
- A `text/plain` request with `POST` is sent by browsers without a preflight.
- The label, the owner and the body are not logged.

```mermaid
sequenceDiagram
  participant D as app.simplex.domains
  participant W as Web API
  participant L as Unavailable list
  participant S as Store database
  D->>W: POST /api/name/check, the label, the owner, the declaration
  W->>W: Origin, method, limit, body
  W->>L: the label against the entries, as for an order
  W->>S: the label's hash against the paid orders, when the list does not refuse it
  W->>W: the owner against the sanctions list
  W->>S: the check of an unlisted owner recorded
  W-->>D: unavailable, true when either holds it; walletRefused
```

## Threat model

| Who | Can | Limited by |
|---|---|---|
| a client | ask about many labels | 60 checks a minute per client network |
| a client | send large or malformed bodies | 8192 bytes; labels over 63 characters answered without a comparison and not recorded |
| a client | add records of checks with owners and labels of its choice | only a valid label that is available, of an unlisted owner, one row per owner, label and declaration; 60 checks a minute per client network; the rows counted by the metric `simplex_store_names_checks`, and the group told once when more than `[names] name_checks_per_day` (5000 by default) are first recorded within 24 hours, counted every 5 minutes |
| a third-party page | ask through its visitors' browsers, using up the checks of their networks | a request with another `Origin`, which browsers set and pages cannot change, refused before the limit; the answer given only to app.simplex.domains |
| an admin or owner of the managed group | refuse names in the pages by an entry of the list, as for orders | the group's admins and owners are operators; each change of the list is logged |

## Code

```
StoreService.Web.Http
  nameCheckLimit Limit, "check", 60 a minute

StoreService.Web.Names
  NameCheck      ncLabel Text, ncWallet Address, ncDeclaration DeclarationVersion, the request, JSON by defaultJSON
  NameCheckAnswer
                 ncaUnavailable Bool, ncaWalletRefused Bool, the answer, JSON by defaultJSON
  nameCheckApp   HttpEnv -> OrdersEnv -> Application, with unavailableName, labelHolder, screenOwner, validLabel and recordNameCheck

StoreService.Names.Store
  recordNameCheck
                 the owner, label and declaration with the lists' read time, one row per owner, label and declaration;
                 the first check's time kept
  nameChecksSince
                 the rows first checked since a time
  namesCounts    also the rows of name_checks, the metric simplex_store_names_checks

StoreService.Names.Worker
  alertNameChecks
                 every 5 minutes, a names lane: the group told once when the rows first checked in 24 hours go over
                 [names] name_checks_per_day, 5000 by default, and again after they fall to it

Migration 20261209_name_checks
  name_checks    wallet, label, declaration_version, sanctions_read_at, checked_at; primary key (wallet, label, declaration_version);
                 index on checked_at, for the count of the last 24 hours

StoreService.Web.Server
  siteApp        ["api", "name", "check"], above the names routes, with weOrders
```

## Tests

| Test | Module |
|---|---|
| labels that contain an entry of 5 letters or more, that equal a shorter one, and others; 63 and 64 characters; the empty label | GroupIntegrationTests |
| the answer after `//available` and after `//unavailable`, without a restart | GroupIntegrationTests |
| a malformed body, with its text absent from the log | GroupIntegrationTests |
| the header, exactly once, on 200, 400, 405 and 429, and absent from another route's answer | GroupIntegrationTests |
| 60 requests with another `Origin` refused 403, the network's next check answered; the pages' `Origin` answered | GroupIntegrationTests |
| a listed label free while `unavailable_file` is unset; 404 without `[names]`; the route in the table of limits | GroupIntegrationTests |
| the label of an unpaid order free, of a paid order unavailable, also in capitals, and free again once its month ends | GroupIntegrationTests |
| a listed owner refused, with a free and an unavailable label, in checksum and lower case, and listed for another chain under the same hash; an unlisted owner's checks of an available, valid label recorded once per label and declaration with the lists' read time, keeping the first check's time; an unavailable or invalid label and a listed owner's checks not recorded; a body without an owner or a declaration, a malformed owner, a wrong checksum, declaration 0 and 2^31 refused 400; the owner absent from the log; a listed owner not refused without `[sanctions]` | GroupIntegrationTests |
| the metric of the rows of `name_checks`, a repeated check counted once | MetricsTests |
| the group told once when the checks first recorded in 24 hours go over `name_checks_per_day`, and again after they fall to it and go over again | NamesWorkerTests |
| the names lane tells the group at the start when the checks of the last 24 hours are over `name_checks_per_day` | GroupIntegrationTests |
| `name_checks_per_day` read, 5000 when absent, refused below 1 | ConfigTests |
