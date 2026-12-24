# Channel web preview files written when changed

## Problem

A chat relay with `--relay-web-dir` writes the JSON file of each public channel at every pass of its refresh timer,
with `updatedAt` of the time of the pass (`seedRoutinePending` and `renderGroupPreview`, Web.hs).
So the dates of the files and their `updatedAt` show the last pass, not the last change of each channel,
and a relay with 10,000 channels writes 10,000 files at every pass.

The file's `members` contain the current owners and the authors of posts and quotes, without their roles,
so the owners of a channel cannot be told apart in the file.

While it runs, the relay keeps the files of the channels it stops serving,
and does not add a channel when its own status becomes `active`.

An owner who deletes a channel soon after subscribers join can get `agent command error: command not found`:
the reply to an update of the channel link is processed while the deletion removes the link's connection,
and its command records with it.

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
- Transitions of the relay's own status, and the call of Web.hs at each:

  | Transition | Where | Web preview |
  |---|---|---|
  | to `active`, at the link check | `runRelayGroupLinkChecks` (Commands.hs) | `channelProfileUpdated`: the channel added and rendered |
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
  D["channel deleted or no longer public"] --> X["file and entry removed"]
```

```mermaid
stateDiagram-v2
  published: channel published - file rendered
  removed: channel removed - file deleted
  published --> published: to active at the link check - channelProfileUpdated
  removed --> published: link_auth or link_blocked to active at the link check - channelProfileUpdated
  published --> removed: to inactive, link_auth, link_blocked or rejected - channelRemoved
```

## Tests

`/SimpleX chat client/chat relay tests/web preview/unchanged preview is not rewritten/`,
with the refresh timer and the link check at 1 second, so that both channels are active before the restart:

- after a post and two seconds of passes, the file has the same modification time and `updatedAt`;
- after a restart of the relay, when the start pass has written the file of a later channel,
  deleted while the relay was stopped, the same;
- after a new post, the file has a later `updatedAt`.

`/SimpleX chat client/chat relay tests/web preview/render messages and members/`:
the members of the file are the channel's owner, with role `owner`.

`/SimpleX chat client/chat relay tests/web preview/relay removal removes preview file/`:
after the owner removes the relay from the channel, the channel's file is deleted.
