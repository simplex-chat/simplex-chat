# Names: check of a name against the unavailable list

Repository: simplex-chat/simplex-chat, apps/simplex-store-service.
Branch: `ab/name-check`, from `master`.
Used by: simplex-chat/simplex-domains-app-v3, branch `ab/unavailable-names`.

## Problem

Orders of names on the list of `[names] unavailable_file` are refused by the store (#8349). The same names
are registered at app.simplex.domains, whose registrations are sent from the wallet to the contracts and are
not seen by the store.

## Request

```
POST /api/name/check
content-type text/plain

{"label": "alicebakery"}
```

| Answer | When |
|---|---|
| `200 {"unavailable": true}` | the label matches an entry of the list, or is longer than 63 characters |
| `200 {"unavailable": false}` | any other label; every label of up to 63 characters while the list is empty or unset |
| `400 {"type": "bad_request"}` | the body is over 8192 bytes, is not a JSON object, or its `label` is not a string |
| `405 {"type": "method_not_allowed"}` | another method |
| `429 {"type": "rate_limited", "retryAfter": <seconds>}` | over the limit `check`, 10 a minute per client |
| `404 {"type": "not_found"}` | a service without `[names]` |

- Every answer of the route has the header `Access-Control-Allow-Origin: https://app.simplex.domains`.
- A `text/plain` request with `POST` is sent by browsers without a preflight.
- The label and the body are not logged.
- The minimum length of a name is not checked.

```mermaid
sequenceDiagram
  participant D as app.simplex.domains
  participant W as Web API
  participant L as Unavailable list
  D->>W: POST /api/name/check, the label
  W->>W: method, limit, body
  W->>L: the label against the entries, as for an order
  W-->>D: unavailable, true or false
```

## Code

```
StoreService.Web.Http
  checkLimit     Limit, "check", 10 a minute

StoreService.Web.Names
  nameCheckApp   HttpEnv -> Unavailable -> Application

StoreService.Web.Server
  siteApp        ["api", "name", "check"], above the names routes, with weOrders' list
```

## Tests

| Test | Module |
|---|---|
| labels that contain an entry of 5 letters or more, that equal a shorter one, and others; 63 and 64 characters; the empty label | GroupIntegrationTests |
| the answer after `//available` and after `//unavailable`, without a restart | GroupIntegrationTests |
| a malformed body, with its text absent from the log | GroupIntegrationTests |
| the header on 200, 400, 405 and 429, and absent from another route's answer | GroupIntegrationTests |
| every label free while `unavailable_file` is unset; the route in the table of limits | GroupIntegrationTests |
