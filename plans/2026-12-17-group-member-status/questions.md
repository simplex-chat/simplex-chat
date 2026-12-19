# Member status transitions and admitted members: open questions

## Q1. A refused status change, as users see it

An event or command whose transition does not start from the member's current status is refused (R2).
- (a) The terminal app and bots get an error, `invalidMemberStatusUpdate`;
  the apps add it only to their developer terminal, as other errors of received events
  (SimpleXAPI.kt:3019; SimpleXAPI.swift:2637-2640).
  **Recommended**: the developer sees why an event had no effect.
- (b) The refusal is only logged.
  A command such as `/leave` for a removed group then succeeds without effect.

## Q2. Joining again through a group link after the host rejected the request

Today the core accepts a new invitation from the same host on the prepared group,
and the status goes from rejected to accepted or waiting (`MTLinkInvited`, from Rejected).
- (a) Keep it. **Recommended**: no released flow changes.
- (b) Refuse it; the user deletes the group and connects again.
