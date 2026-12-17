# Members of older versions receive group history

## Problem

In groups without relays, the host sends a new member the group's history and the welcome message.
`sendHistory` sends them as binary batches (`=`) whatever the member's chat version (Library/Internal.hs:1421-1435).
Apps v6.0.0 to v6.4.x (chat versions 9 to 16) can still join, as the supported range starts at 9,
and they do not parse binary batches.
These members receive no history and no welcome message.
This has been so since v7.0.0-beta.4.

## Fix

`sendHistory` chooses the format by `batchMode`, as other group messages do (Library/Internal.hs:2896-2899):
- members on chat version 18 or later, and channels: binary batches, as now;
- other members: each history item as `x.grp.msg.forward` and the welcome message as `x.msg.new`, in JSON,
  sent with `sendGroupMemberMessages`, as before v7.0.0-beta.4.

`sendHistory` takes the group's keys for `sendGroupMemberMessages`; its five callers pass them.

## Test

Groups.hs, "history is sent to a member of chat version 17 or earlier":
a member with chat versions 9 to 17 joins through a group link, receives both history messages,
and the host has sent them as `x.grp.msg.forward`.

```ci-tests
/SimpleX chat client/group tests/
```
