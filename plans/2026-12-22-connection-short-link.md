# Short link of a connection in the API

## Problem

The short link that a connection was made with is stored in `connections.via_short_link_contact`,
and `Connection` of the API is loaded without it.
A bot that shows the link a group was joined with reads the column from the database itself.

## Change

- `Connection` (Types.hs): field `viaShortLink :: Maybe ShortLinkContact`, after `groupLinkId`.
- `ConnectionRow` and `MaybeConnectionRow` (Store/Shared.hs): the column after `group_link_id`,
  decoded by `toConnection` and `toMaybeConnection`.
- The column is selected after `group_link_id` in each query of connection rows:
  - `groupMemberQuery` (Store/Shared.hs), for group members;
  - `getConnectionEntityKeys` (Store/Connections.hs), for received messages and events;
  - `getConnReqContactXContactId` (Store/Direct.hs);
  - `getContactByConnReqHash` (Store/Direct.hs);
  - `getContact_` (Store/Direct.hs);
  - `getContactConnections` (Store/Direct.hs);
  - `getConnectionById` (Store/Direct.hs);
  - `getGroupLinkConnection` (Store/Groups.hs);
  - `getUserAddressConnection` (Store/Profiles.hs);
  - `createOrUpdateContactRequest` (Store/ContactRequest.hs).
- `Connection` values made in code:
  - `createConnReqConnection`: the stored short link;
  - `createConnection_`, `createDirectConnection'` and `createMemberContact`: empty;
    their rows are inserted without the column.
- JSON: `viaShortLink` is omitted when it is empty.
- Generated files:
  - bot API types: bots/api/TYPES.md, TypeScript and Python types;
  - query plans: the entries of the changed queries;
  - app fixtures: `viaShortLink` is replaced by its key,
    in `stableJSON` and in the list of docs/contributing/TESTS.md.
- The apps are unchanged:
  the Android and desktop apps decode with `ignoreUnknownKeys = true`,
  the iOS app decodes the keys of `Connection.CodingKeys`.

```mermaid
flowchart LR
  W1["createConnReqConnection"] --> C["connections.via_short_link_contact"]
  W2["createRelayMemberConnectionAsync"] --> C
  C --> Q["queries of connection rows"]
  Q --> T["toConnection, toMaybeConnection"]
  T --> V["Connection.viaShortLink"]
  V --> J["API JSON: contacts, group members, events"]
```

## Values

| Connection made via | `viaShortLink` |
|---|---|
| a short contact address or group link, in the `https:` or `simplex:` form | the link as given, with the `https:` scheme |
| a SimpleX name of a contact | the link of the name, with the `https:` scheme |
| a full link | empty |
| the address in a contact's profile | the link of the profile |
| a channel subscription, on the connection of each relay member | the link of the relay |
| own address, own group link, one-time invitation | empty |

## Tests

- `/SimpleX chat client/profile tests/short links/should connect via contact address/`:
  `viaShortLink` of the connection of contact alice is the short link after a connection via either form of the address,
  and empty after the full link.
- `/SimpleX chat client/profile tests/short links/should join group/`:
  `viaShortLink` of the connection of host member alice is the group's short link after a join via either form,
  and empty after the full link.
- The whole suite, for the changed queries and the generated files.

## Results

- Run 51018683895 of evgeny-simplex/simplex-chat, the two tests with the field and without its loading (83a67d9e4):
  both failed on SQLite and PostgreSQL.
  - `expected: Just "https://localhost/a#…" but got: Nothing`, in the contact address test.
  - `expected: Just "https://localhost/g#…" but got: Nothing`, in the group link test.
- Run 51014228946, the whole suite with the change (84e3e1b40):
  - PostgreSQL: passed;
  - SQLite: 2990 examples, one failure: the changed generated files, committed from the run's artifact;
  - the query plans file was unchanged by the run.
