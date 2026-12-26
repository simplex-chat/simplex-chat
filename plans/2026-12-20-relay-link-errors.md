# Link errors in chat relays

## Problem

A chat relay reads the link of each channel it serves every 15 minutes (`runRelayGroupLinkChecks`, Commands.hs).
An error of the read is shown and ignored,
so the relay keeps delivering messages of a channel whose link is deleted or blocked by the server operator.

## Change

- Option `--own-server-domains`: comma-separated domains, subdomains included, matched as `isOwnServer` of simplexmq.
  It is copied to `ownServerDomains` of `ChatConfig`.
  Without it, the CLI of a relay prints a warning at start, and the relay processes link errors as before.
- Relay statuses `link_blocked` and `link_auth`,
  set when the server of a channel link in these domains answers BLOCKED or AUTH to the read:
  - the relay does not deliver the channel's messages (`relayServesGroup`) and keeps reading the link;
  - after a read that lists the relay, the status is set to `active`;
  - after a read that does not list the relay, the status is set to `inactive`, as from `active`;
  - `relay_inactive_at` is set with `link_auth` and cleared with any other status,
    so the relay deletes its connections of the channel one day after the first AUTH (`relayInactiveTTL`);
  - `link_blocked` has no time limit.
- Errors of links on other servers, and other errors, are shown as before.
- The apps decode both statuses.

```mermaid
stateDiagram-v2
  served: accepted, acknowledged_roster, active
  served --> link_auth: AUTH from own server
  served --> link_blocked: BLOCKED from own server
  link_auth --> link_blocked: BLOCKED from own server
  link_blocked --> link_auth: AUTH from own server
  link_auth --> active: the link lists the relay
  link_blocked --> active: the link lists the relay
  link_auth --> inactive: the link does not list the relay
  link_blocked --> inactive: the link does not list the relay
  link_auth --> connections_deleted: one day
```

## Tests

- A channel link deleted on an own server: `link_auth` with `relay_inactive_at`, no delivery;
  with `relay_inactive_at` moved back past a day, the relay deletes its connections.
- A channel link deleted without own-server domains: the error is shown, the relay stays `active` and delivers.
- A channel link on an own server blocked and unblocked with the control port of a second test server:
  `link_blocked` without delivery, then `active` with delivery;
  blocked again and unblocked without the relay in the link: `inactive`.
