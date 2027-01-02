# Group member links: the invitee writes before the host is online

## Problem

A group is joined through a group link, and a group link is a contact address: one multi-use queue that the host reads. The joiner's request creates only the joiner's receive queue; a queue the joiner can send to exists only after the host's client has accepted the request (`acceptGroupJoinRequestAsync` → `startJoinInvitationDR`). On the joiner's side, group sends are refused until the membership is active (`CEGroupMemberNotActive`), and the host drops the message that comes with a group-link request (`profileContactRequest` turns `requestMsg_` into an item only for contact and business addresses).

So when the host's device is offline or asleep, someone who has just joined a group sees an empty chat they cannot write in. For a group created for one invited person (an invitation between two people, or a small group where each invite is personal), the first moment in the new group is a wait of unknown length.

## What the agent already provides

No agent or server change is needed. This was checked with an agent test (`testJoinerSendsBeforeAllow`, below) on simplexmq `fdbcb24` and on the 6.5.x agent.

- Agent v7 (`ratchetOnConfSMPAgentVersion`): the initiating party sets up the double ratchet when it processes the joiner's confirmation, "to support decryption of messages that may be received before allowConnection" (`processConf`).
- Sender-secured queues (agent v6+): on a one-time invitation the joiner secures the inviter's queue (SKEY). After that the server refuses anyone else, so the link is single-use.
- Delivery has no status check: `runSmpQueueMsgDelivery` sends what is pending, so messages queued after the confirmation go out right behind it.
- Invitation short links carry user data (`InvitationLinkData`).

Agent test, joiner sends right after joining a one-time invitation (in order):

- Joiner: `SENT 2`, `SENT 3`, before the inviter does anything.
- Inviter, before `allowConnection`: `CONF`, then `MSG "early 1"`, `MSG "early 2"`, both `MsgOk`, `pqEncryption = False`.
- Inviter, after `allowConnection`: `CON` with PQ on; joiner `INFO`, `CON` with PQ on.

The offline-inviter case is already covered upstream by `testAsyncInitiatingOffline`: the joiner's messages wait on the inviter's server and arrive in order after `CONF` when the inviter comes back.

## Design

A group member link is a one-time invitation link that belongs to a group.

### Host

`/_create member link #<groupId>` (admin or above; not in groups with relays; not with an incognito membership):

- assigns a member id to the invitee in advance (12 random bytes) and stores the invitee as a member with status `GSMemInvited`, no contact, a placeholder profile, tied to the new invitation connection (the same `GCInviteeMember` path as `/a` uses for a contact, without the contact);
- creates the invitation (`createConnection SCMInvitation`, short link, `IKPQOff` as for other member connections) with this link data:

```haskell
data GroupInvLinkData = GroupInvLinkData
  { groupProfile :: GroupProfile,
    hostMemberId :: MemberId,
    hostRole :: GroupMemberRole,
    hostProfile :: Profile,      -- without image
    invitedMemberId :: MemberId,
    invitedRole :: GroupMemberRole -- GRMember
  }
```

- responds `CRMemberLinkCreated {user, groupInfo, member, connLinkInvitation}`.

Invitation short-link user data is padded to 13,784 bytes; it fits one image, so the group profile keeps its image and the host profile goes without.

On `CONF` for this connection, the confirmation carries a new event:

```
event           x.grp.mem.join
params          memberId, profile
connection      the member link's invitation connection
sent            once, as the joiner's conn info
```

If `memberId` is the pre-assigned one and the member is still `GSMemInvited` without a contact, the host updates the member's profile, moves it to `GSMemAccepted`, accepts the connection (`allowAgentConnectionAsync … XOk`) and emits `CEvtJoinedGroupMemberConnecting`. Otherwise `messageError`. The `MSG`s that follow `CONF` are processed as ordinary group items from this member, timed by the server (`brokerTs`).

### Joiner

- `/_connect plan` on the short link answers a new `ILPGroupMemberLink {groupInvLinkData, ownerVerification}`; once prepared, a re-plan answers `GLPConnectingProhibit` (not yet joined) or `GLPKnown`.
- `/_prepare member link <userId> <fullLink> [<shortLink>] <GroupInvLinkData json>` creates the prepared group: membership with the pre-assigned member id, the host member with its profile. `PreparedGroup.connLinkToConnect` becomes an `ACreatedConnLink` (contact address or invitation); its JSON is unchanged.
- `/_connect group #<groupId>` on such a group calls `joinConnection` with `x.grp.mem.join` and moves the membership to a new status `GSMemJoining` (JSON `"joining"`). No incognito, and no message with the connect: the joiner sends ordinary group messages afterwards.
- `GSMemJoining` is `memberActive` but not `memberCurrent`; the send check admits it, and group sends go to the host member's connection although it is not yet ready. Every other group rule stays. On `CON` the membership becomes connected as today.

### History

`getGroupHistoryItems` skipped items already sent to the new member but not items received from it. With a member link the joiner's early messages are received items on the host before history is sent, so they were sent back and rejected by the joiner ("content attributed to own membership"), one error event per message. The query now excludes the member's own items.

### Groups with more members

In a group without relays the host forwards a member's messages only to members it has introduced that member to, and introductions go out at `CON`. Early messages are processed between `CONF` and `CON`, so their delivery tasks ran before anyone was introduced: existing members missed some or all of them, depending on timing.

The host now creates the delivery tasks of a member that is still `GSMemAccepted` on a member-link connection as `held`, and releases them after the introductions at `CON` (or after the moderators' introductions for pending review). Order holds because task ids increase, the forward keeps the original broker timestamp, and the joiner is never its own recipient. `task_status` is text and older clients never select `held`, so no migration.

Other members still read early messages only once the host is online, as for any message relayed by the host. In larger groups the gain is that the joiner can write at once, not faster delivery.

### Ordering

Group chats sort by `item_ts`. The host stores an early message at the server time when it reached the host's queue, not when the host came online; the joiner gets the host's earlier items as history with the host's `item_ts`. Both sides therefore show the same order.

## Compatibility

- Wire format: one new event (`x.grp.mem.join`) and one new link data shape. No chat protocol version bump in this draft; see open questions.
- A client without this change that opens a member link (from reading the code, not tested): the link data parses as `GroupShortLinkData` on an invitation link, so the old client connects a direct contact; the host rejects its `CONF` (`messageError`) and the link is used up. See open questions.
- Single use is enforced by the server (SKEY): a second joiner fails at the plan with `AUTH`; joining after the host deleted the group fails at connect with `AUTH`.
- No database migration.

## Security and privacy

- The double ratchet runs from the first early message; PQ (KEM) starts at `CON`, as for today's joins once the handshake completes. Member connections already run with PQ off.
- The host cannot vet a joiner before content arrives. A member link is created for one invited person; declining is removing the member or deleting the group. Admission review applies to group links, not to member links.
- Early messages count against the host's queue quota (server defaults: 128 messages, 21 days).

## Alternatives considered

- Keep the group-link join message (P0): one message only, inside the conn-info size limit (14,694 bytes); everything after it still waits.
- Follow-up messages on the address (P2): a new agent envelope encrypted with the request's send ratchet, held by the host's agent until it accepts. Works for multi-use links, but every joiner shares the address queue's quota, the host keeps ratchet state per pending request, and integrity and purge-on-reject need defining. Much more agent work.
- Groups with relays: the host need not be online, but joiners are observers and a relay sits in the path.

## Open questions

- Should `GSMemJoining` be added to `group_member_status_predicates` with a migration? This draft avoids a migration so that it stays a small change; it is not a constraint.
- Should a member link be gated by a chat protocol version, or should old clients be made to reject the link data instead of connecting a direct contact?
- Should the invited role be a command parameter (fixed `GRMember` in the draft)?
- Should the UI apps expose member links, or only the API?
