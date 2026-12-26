# Channel web preview files written when changed

## Problem

A chat relay with `--relay-web-dir` writes the JSON file of each public channel at every pass of its refresh timer,
with `updatedAt` of the time of the pass (`seedRoutinePending` and `renderGroupPreview`, Web.hs).
So the dates of the files and their `updatedAt` show the last pass, not the last change of each channel,
and a relay with 10,000 channels writes 10,000 files at every pass.

The file's `members` contain the current owners and the authors of posts and quotes, without their roles,
so the owners of a channel cannot be told apart in the file.

The files follow the relay's own status only at a start:
- at a start, the relay deletes the files of the channels whose own status is `acknowledged_roster`,
  as `getRelayPublishableGroups` (Store/Groups.hs) selects only `accepted` and `active`,
  and renders them again only after a profile update;
- while it runs, the relay keeps the files of the channels it stops serving.

A render writes the file of any public channel in the relay's list:
- a channel the owner deleted is written again after a restart,
  as its own status is kept and only the relay's membership becomes `deleted` (`xGrpDel`, Subscriber.hs);
- a profile update of the owner adds a channel the relay no longer serves (`XGrpInfo`, Subscriber.hs).

An owner who deletes a channel soon after subscribers join can get `agent command error: command not found`:
the reply to an update of the channel link is processed while the deletion removes the link's connection,
and its command records with it.
When the link is deleted after the reply's command is found,
the owner gets `no group link, to create: /create link #...`.

## Change

- `webPreviewWorker` keeps, per file name, the `updatedAt` and the SHA-256 hash of the file
  that it wrote or read since its start.
- At each render of a channel, at a pass of the timer, after a change or after the start:
  - a file without an entry is read once; its `updatedAt` and the hash of its bytes form the entry;
  - the new preview is encoded with the entry's `updatedAt`, and with the same hash the file is kept;
  - otherwise, and when the file is absent or cannot be decoded,
    the file is written with `updatedAt` of the current time;
  - the entry is replaced.
- The entry is removed with the file, when the channel is deleted or stops being public.
- A channel is rendered when it is public, its own status is served (`relayServesGroup`, Types.hs)
  and the relay's membership is not removed (`memberRemoved`, Types.hs);
  otherwise the channel, its file and its entry are removed, and the CORS file is written again.
- `getRelayPublishableGroups`: own statuses `accepted`, `acknowledged_roster` and `active`.
- Transitions of the relay's own status, and the call of Web.hs at each:

  | Transition | Where | Web preview |
  |---|---|---|
  | to `active`, at the link check | `runRelayGroupLinkChecks` (Commands.hs) | `channelProfileUpdated` with the profile read with the status update: the channel added and rendered |
  | `active`, `link_blocked` or `link_auth` to `inactive`, at the link check | `runRelayGroupLinkChecks` | `channelRemoved`, when the status is changed |
  | to `link_auth` or `link_blocked`, at the link check of an own server | `runRelayGroupLinkChecks` | `channelRemoved` |
  | to `inactive`, the owner removes the relay | `xGrpMemDel` (Subscriber.hs) | `channelRemoved` |
  | to `rejected`, the operator leaves the channel | `APILeaveGroup` (Commands.hs) | `channelRemoved` |
- `WebMemberProfile`: field `memberRole`, the member's current role,
  in the JSON form of the chat protocol, such as `"owner"`.
  In the website's script, `members` are indexed only by `memberId`.
- `withCompletedCommand` (Subscriber.hs): when the command of an agent reply is not found,
  the reply's connection is read again; a deleted connection is reported as any event of a deleted connection
  (`SEConnectionNotFound`, shown at the warning log level), and otherwise `command not found` is reported as before.
- `LINK` handler (Subscriber.hs): when the group link is absent, the reply is ignored,
  without the update of relay statuses and the event of updated link data.

```mermaid
flowchart TD
  R["render of a channel"] --> E{"entry in memory"}
  E -->|"found"| C{"hash of the new preview with the entry's updatedAt"}
  E -->|"absent"| F["file read: updatedAt, hash of its bytes"]
  F -->|"decoded"| C
  F -->|"absent or not decoded"| W["file written with updatedAt of now"]
  C -->|"equal"| K["file kept"]
  C -->|"different"| W
  K --> M["entry replaced"]
  W --> M
  D["channel deleted, no longer public or served, or relay membership removed"] --> X["file and entry removed"]
```

```mermaid
stateDiagram-v2
  served: accepted, acknowledged_roster, active - file rendered
  stopped: inactive, link_auth, link_blocked, rejected - file deleted
  served --> served: to active at the link check - channelProfileUpdated
  stopped --> served: link_auth or link_blocked to active at the link check - channelProfileUpdated
  served --> stopped: link check, removal by the owner, leave - channelRemoved
```

## Tests

`/SimpleX chat client/chat relay tests/web preview/unchanged preview is not rewritten/`,
with the refresh timer at 1 second:

- after a post and two seconds of passes, the file has the same modification time and `updatedAt`;
- after a restart of the relay, when the start pass has written the file of a later channel,
  deleted while the relay was stopped, the same;
- after a new post, the file has a later `updatedAt`.

`/SimpleX chat client/chat relay tests/web preview/render messages and members/`:
the members of the file are the channel's owner, with role `owner`.

`/SimpleX chat client/chat relay tests/web preview/relay removal removes preview file/`:
after the owner removes the relay from the channel, the channel's file is deleted.

`/SimpleX chat client/chat relay tests/web preview/relay leaving removes preview file/`:
after the relay leaves the channel, the channel's file is deleted.

`/SimpleX chat client/chat relay tests/web preview/deleted channel is not published after restart/`:
after the owner deletes a channel and the relay restarts,
the start pass writes the file of a later channel, and the deleted channel's file stays absent.

`relay should stop serving while channel link on own server is blocked` (group tests, channel operations),
with a web directory: the file is deleted at `link_blocked`, written again at `active`,
deleted at `link_blocked` and stays absent at `inactive`, also after a profile update of the owner.

`relay should remove channel web page when its link is absent from channel link data` (group tests, channel operations):
the file is deleted when the relay's own status changes from `active` to `inactive` at the link check.
