# Channel rosters above 220 members reach relays and subscribers

## Problem

A channel's roster blob is sent in chunks of `fileChunkSize`, 15780 bytes (src/Simplex/Chat.hs:115).
Each chunk is sent with `sendGroupMessage'`, whose batching refuses a message longer than `maxEncodedMsgLength`,
15602 bytes (Messages/Batch.hs:66-68; Protocol.hs:999-1000).
A chunk message is 20 bytes longer than its chunk, so a roster blob longer than 15582 bytes is not delivered.
This is about 220 members with roster roles.

- A relay added to such a channel receives no complete roster, so it never acknowledges it and is not published.
- Existing relays keep their last roster that fit.
- New subscribers receive that stale roster: members promoted later have the default role at them.
- The owner sees no error.

This has been so since rosters were added (v7.0.0-beta.1). Relays re-serve rosters to subscribers by the same path
(`serveRoster`).

## Constraint

Receivers accept a non-final roster chunk only when its length equals their own `fileChunkSize`
(Library/Subscriber.hs:1406-1413). So chunks stay 15780 bytes.

## Fix

`sendInlineBlobChunks` sends each chunk to each member with `sendGroupMemberMessage`.
It delivers through `deliverMessagesB`, which compresses a body longer than the limit (`compressToLimit`).
A chunk of roster entries compresses to well under the limit.
Released receivers parse compressed messages.

## Test

Groups.hs, "roster of 231 members reaches the relay and new subscribers", at the default chunk size:
- the owner has 230 members with roster keys and 16-byte member IDs, as apps create them (Store/Groups.hs:687),
  and promotes cath to admin, so the roster blob takes two chunks, 16402 bytes;
- a new subscriber then joins and sees cath as admin, which it learns only from the roster;
- without the fix, the test fails.

```ci-tests
/SimpleX chat client/group tests/channels/
/SimpleX chat client/chat relay tests/
```
