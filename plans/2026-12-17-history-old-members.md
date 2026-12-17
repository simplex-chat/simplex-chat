# Members of older versions receive forwarded messages and group history

## Problem

Apps v6.0.0 to v6.4.x (chat versions 9 to 16) can still join groups, as the supported range starts at 9,
and they do not parse binary batches (`=`).
In groups without relays, admins and owners send them binary batches whatever their chat version:

| Path | Code at 0777fb0d0 | Since |
|---|---|---|
| history and the welcome message to a new member | `sendHistory`, Library/Internal.hs:1421-1435 | v7.0.0-beta.4 |
| messages of members not yet connected to the recipient, and group deletion | delivery jobs, Library/Subscriber.hs:4566-4572; bodies of `batchDeliveryTasks1`, Messages/Batch.hs:84-106 | v6.5.0-beta.7 |
| the removal to the removed member | `sendFwdMemberMessage`, Library/Internal.hs:2965; called at Library/Subscriber.hs:3870 | v6.5.0-beta.7 |

These members receive no history and no welcome message,
no messages of members they have not connected to yet, and no notice of their removal.

## Fix

Each path chooses the format by `batchMode` (Library/Internal.hs:2896), as other group messages do:
- members on chat version 18 or later, and channels: binary batches, as now;
- other members: JSON, as before these versions.

```mermaid
flowchart LR
  A["admin or owner"] --> M{"batchMode of the recipient"}
  M -->|"BMBinary: v18+, channels"| B["binary batch, as now"]
  M -->|"BMJson: v9 to v17"| J["x.grp.msg.forward in JSON"]
```

| Path | BMJson |
|---|---|
| `sendHistory` | each history item as `x.grp.msg.forward` and the welcome message as `x.msg.new`, with `sendGroupMemberMessages` |
| delivery jobs of groups without relays | the elements of the job body as `x.grp.msg.forward`, with `sendGroupSignedMessages_`, to these members only |
| `sendFwdMemberMessage` | `x.grp.msg.forward`, with `sendGroupMemberMessage` |

`sendHistory` takes the group's keys for `sendGroupMemberMessages`; its five callers pass them.
`sendFwdMemberMessage` takes the group; its two callers pass it.

## Tests

Groups.hs:
- "history is sent to a member of chat version 17 or earlier":
  a member with chat versions 9 to 17 joins through a group link, receives both history messages,
  and the host has sent them as `x.grp.msg.forward`.
- "forward messages and removal to a member of chat version 17 or earlier":
  the host forwards a message to a member with chat versions 9 to 17 and the removal of this member,
  and has sent both as `x.grp.msg.forward`; the message of this member reaches the other member.

```ci-tests
/SimpleX chat client/group tests/
```
