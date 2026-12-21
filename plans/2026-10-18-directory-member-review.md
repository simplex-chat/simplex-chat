# Directory bot: member screening

## Behavior

The bot accepts a member pending approval once: after a correct captcha, or at once when no captcha applies. With `review = all`, the member then moves to pending review. A moderator accepts the member after that.

## Mechanics

- Before handling `DEPendingMember` and `DEPendingMemberMsg` (`apps/simplex-directory-service/src/Directory/Service.hs`), the bot reads the member's status with `getMemberStatus` (`apps/simplex-directory-service/src/Directory/Store.hs`): `member_status`, selected by user, group and member id.
- The bot handles the event when the status is pending approval. In every other case, including a failed read or a missing member, the bot drops the event.

```mermaid
flowchart LR
  E[DEPendingMember or DEPendingMemberMsg] --> S{member status}
  S -- pending approval --> H[captcha or acceptance]
  S -- other status, failed read --> D[event dropped]
```

## Test

`testStaleEventKeepsReview` (`tests/Bots/DirectoryTests.hs`):
- Captcha generation is blocked until a marker file is removed.
- A member without an image joins, adds an image, and sends two messages.
- The member stays pending review.
