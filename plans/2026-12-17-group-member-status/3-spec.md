# Member status transitions and admitted members: specification

Part 3 of the plan. Rules: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Base: group core PR 1 (#8593, c0c40311a). Line numbers are at c0c40311a.

## 1. Types

Simplex.Chat.Types, after `GroupMemberStatus` and its encodings:

```haskell
data MemberTransition
  = MTInvitationAccepted
  | MTJoinFailed
  | MTLinkInvited GroupAcceptance
  | MTLinkRejected
  | MTRejoined GroupAcceptance
  | MTConnected
  | MTApproved
  | MTReviewed
  | MTReviewedAnnounced
  | MTReviewRequested
  | MTAccepted
  | MTAcceptedAnnounced
  | MTAdmitted
  | MTAdmittedForReview
  | MTAnnounced
  | MTAnnouncedForReview
  | MTIntroducedByRelay
  | MTIntroInvited
  | MTRelayRejected
  | MTLeft
  | MTRemoved
  | MTGroupDeleted
  deriving (Eq, Show)

data MemberTransitionRule = MemberTransitionRule
  { transitionFrom :: NonEmpty GroupMemberStatus,
    transitionTo :: GroupMemberStatus
  }
  deriving (Eq, Show)

memberTransitionRule :: MemberTransition -> MemberTransitionRule
memberTransitionAllowed :: MemberTransition -> GroupMemberStatus -> Bool

acceptanceStatus :: GroupAcceptance -> GroupMemberStatus
admissionAcceptance :: Maybe GroupMemberAdmission -> GroupAcceptance -> GroupAcceptance
```

`acceptanceToStatus` (:1472-1477) becomes `acceptanceStatus . admissionAcceptance`, with the same results.
`memberTransitionRule` has one equation per constructor and no default case (section 2).
`memberTransitionAllowed t s` is `s` in `transitionFrom (memberTransitionRule t)`.
`GroupMemberStatus` derives `Enum` and `Bounded`, for "every status".

Simplex.Chat.Store.Shared, `StoreError`, beside `SEInvalidMemberRelationUpdate`:

```haskell
  | SEInvalidMemberStatusUpdate {groupMemberId :: GroupMemberId, currentStatus :: GroupMemberStatus}
```

Simplex.Chat.Store.Groups, exported in place of `updateGroupMemberStatus` and `updateGroupMemberStatusById`
(:155-156); `updateGroupMemberRemovedAt` and `updateGroupMemberAccepted` call it,
then write `removed_at` or the role:

```haskell
transitionMember :: DB.Connection -> User -> GroupMember -> MemberTransition -> ExceptT StoreError IO GroupMember
updateGroupMemberRemovedAt :: DB.Connection -> User -> GroupMember -> ExceptT StoreError IO ()
updateGroupMemberAccepted :: DB.Connection -> User -> GroupMember -> MemberTransition -> GroupMemberRole -> ExceptT StoreError IO GroupMember

newtype AdmittedMember = AdmittedMember GroupMember -- the constructor is not exported
admittedMember :: GroupMember -> Maybe AdmittedMember -- Just for a member whose status is current
fromAdmittedMember :: AdmittedMember -> GroupMember
```

`currentStatus` names the field, as `memberStatus` of `GroupMember` is used as a selector in the modules
that import `StoreError`.

`transitionMember`, in one transaction of its caller:
1. reads `member_status` of the member;
2. refuses with `SEInvalidMemberStatusUpdate` when `memberTransitionAllowed` is false for it;
3. writes `toStatus` with `WHERE group_member_id = ? AND member_status = ?` (the status read) `RETURNING`,
   and refuses with the same error when no row is returned;
4. returns the member with `toStatus` and the new `updated_at`.

"Admitted" means a current status (`memberCurrent'`, Types.hs:1512-1528):
Introduced, IntroInvited, Accepted, Announced, Connected, Complete, Creator; never a waiting one.

Simplex.Chat.Library.Internal: `sendHistory :: User -> GroupInfo -> AdmittedMember -> CM ()`.

## 2. State machine

"Every status" lists all 15 values of `GroupMemberStatus`.

| Transition | From | To | Sites |
|---|---|---|---|
| `MTInvitationAccepted` | Invited, Accepted | Accepted | C:3000, C:3001, S:810, S:1305, S:2840, S:2841 |
| `MTJoinFailed` | Accepted | Invited | C:3007, C:3008 |
| `MTLinkInvited a` | Unknown, Accepted, PendingApproval, PendingReview, Rejected | `acceptanceStatus a` | S:849 (G:857) |
| `MTLinkRejected` | Unknown, Rejected | Rejected | S:857 (G:857) |
| `MTRejoined a` | Unknown, Accepted, Connected | `acceptanceStatus a` | I:1070 |
| `MTConnected` | Accepted, IntroInvited, Announced, Connected | Connected | S:906, S:910, S:944, S:964, S:1000 |
| `MTApproved` | PendingApproval | Connected | C:3037 |
| `MTReviewed` | PendingReview | Connected | C:3061 |
| `MTReviewedAnnounced` | PendingReview | Announced | C:3061 |
| `MTReviewRequested` | PendingApproval | PendingReview | C:3028 |
| `MTAccepted` | every status | Connected | S:2971 |
| `MTAcceptedAnnounced` | every status | Announced | S:2971 |
| `MTAdmitted` | every status | Connected | S:2989 |
| `MTAdmittedForReview` | every status | PendingReview | S:3003 |
| `MTAnnounced` | Unknown | Announced | S:3347 (G:3700), S:3358 (G:3672) |
| `MTAnnouncedForReview` | Unknown | PendingReview | S:3347 (G:3700), S:3358 (G:3672) |
| `MTIntroducedByRelay` | Unknown, Introduced, Announced | Introduced | S:3419 (G:3650) |
| `MTIntroInvited` | Introduced, Announced, Unknown | IntroInvited | S:3452, S:3480 |
| `MTRelayRejected` | Invited | Left | S:834 |
| `MTLeft` | Unknown, PendingApproval, PendingReview, Introduced, IntroInvited, Accepted, Announced, Connected, Complete, Creator | Left | S:3924 (I:2284), C:3363 |
| `MTRemoved` | every status except Deleted | Removed | S:3849, S:3876 (I:2284), I:2261, I:2263, I:2276 |
| `MTGroupDeleted` | PendingApproval, PendingReview, Connected, Complete, Creator | Deleted | S:3936, C:1477 |

Paths: S = Library/Subscriber.hs, C = Library/Commands.hs, I = Library/Internal.hs, G = Store/Groups.hs.

`MTLinkInvited` at G:814 takes `maybe GAAccepted (admissionAcceptance (memberAdmission groupProfile)) accepted`,
the same status as today.
Transitions with their own result among their from-states, as repeated events and second relays need (R5):
`MTInvitationAccepted`, `MTLinkInvited`, `MTLinkRejected`, `MTRejoined GAAccepted`, `MTConnected`, `MTAccepted`,
`MTAcceptedAnnounced`, `MTAdmitted`, `MTAdmittedForReview`, `MTIntroducedByRelay`, `MTRemoved`.
Relays join members with `GAAccepted` (S:1760), and channels refuse admission review (C:4300, :4461),
so `MTRejoined` sets Accepted.
Complete is never written (no write at this head or at v5.4.0);
members in it, from older versions, can still leave, be removed or have their group deleted.
The creations of members, with their initial statuses, are not transitions and are unchanged:
G:432, :510, :519-529, :690, :717, :909, :926, :1468, :1483, :1792, :1831, :1983, :2018, :2195, :2258, :2275,
:2499, :2712, :3599, :3623.

## 3. Flows

```mermaid
sequenceDiagram
  participant H as handler or command
  participant S as transitionMember
  participant D as database
  H->>S: member, transition
  S->>D: SELECT member_status
  alt status in fromStatuses
    S->>D: UPDATE ... WHERE member_status = (read) RETURNING
    S-->>H: member with toStatus
  else otherwise
    S-->>H: SEInvalidMemberStatusUpdate
  end
```

A refusal is returned at the write.
A store call commits the writes made before its error (`withStorePriority`, Controller.hs:1855-1858),
so each site calls `transitionMember` before the other writes of its store call.
The effects that the handler or command caused before the store call stay (a message sent, a connection deleted).
`/leave` checks `memberTransitionAllowed MTLeft` before it sends x.grp.leave and saves its item (C:3351-3356).

```mermaid
sequenceDiagram
  participant C as APIAcceptMember (host)
  participant S as transitionMember
  participant H as sendHistory
  C->>C: x.grp.link.acpt sent, introductions
  C->>S: MTApproved, MTReviewed or MTReviewedAnnounced
  S-->>C: member, Connected or Announced
  C->>H: admittedMember of the result
```

## 4. Protocol and API

No protocol message, encoding or version changes.

| Item | Change |
|---|---|
| `StoreError` | the case `invalidMemberStatusUpdate`, with `groupMemberId` and `currentStatus`; Bot API types regenerated |
| Kotlin `StoreError` (SimpleXAPI.kt:8266) and Swift `StoreError` | unchanged: they list a part of the store errors (not `invalidMemberRelationUpdate`), and the apps send no command that the new error refuses |
| APILeaveGroup | refused with the new error, before any message is sent, when the membership is removed, left, deleted, rejected or invited; the apps offer leaving only to current and waiting members (GroupChatInfoView.kt:929, ChatListNavLinkView.kt:327, :348; GroupChatInfoView.swift:248; ChatListNavLink.swift:239, :263) |
| APIAcceptMember | runs under the group lock (`withGroupLock`), as joining, removal and leaving do (C:2980, :3232, :3349) |

What receivers do differently, for events of released senders of every version:

| Event | Before | After |
|---|---|---|
| an introduction forwarded again for a member that is connected | the member set back to introduction invited, and a second connection | refused |
| a link rejection after a relay accepted the user | applied | refused; released relays send no rejection |
| a relay's introduction of a member that left or was removed (channels) | the member made current again | refused |
| a join at a relay with the member ID of a member that left or was removed (channels) | the member made current again | refused |
| the connection of a member that the host approved, reviewed or another moderator accepted before it completed | the member introduced and sent history at admission and again at connection | at admission only |

Released senders are unaffected: no message they send changes.

## 5. Database

No migration. `member_status` keeps its values (R6).

## 6. Changes by module

| Module | Site | Change |
|---|---|---|
| Types.hs | after `GroupMemberStatus` | section 1; `acceptanceToStatus` from its two parts |
| Store/Shared.hs | `StoreError` | `SEInvalidMemberStatusUpdate` |
| Store/Groups.hs | :2390-2428 | `updateGroupMemberStatus` and `updateGroupMemberStatusById` replaced by `transitionMember`; `updateGroupMemberRemovedAt` and `updateGroupMemberAccepted` call it, then write `removed_at` or the role |
| Store/Groups.hs | `updatePreparedUserAndHostMembers'` :849-861 | the status written by `transitionMember` (`MTLinkInvited` or `MTLinkRejected`); the skip for Connected (:839) stays |
| Store/Groups.hs | `updatePreparedChannelMember` :3645-3656 | `MTIntroducedByRelay`; the versions written beside it |
| Store/Groups.hs | `updateUnknownMemberAnnounced` :3665-3682, `updateRosterMemberAnnounced` :3694-3707 | `MTAnnounced` or `MTAnnouncedForReview` from the caller's scope; the other columns beside it |
| Store/Groups.hs | export list | `transitionMember`, `AdmittedMember`, `admittedMember`, `fromAdmittedMember`; not the replaced functions |
| Library/Internal.hs | I:1070 `acceptGroupJoinRequestAsync` | `MTRejoined` |
| Library/Subscriber.hs | S:1758-1760 `memberJoinRequestViaRelay` | a join request that the relay fails to accept is dropped, as its refusals are (S:1746, :1750) |
| Library/Internal.hs | I:2254-2286 `deleteOrUpdateMemberRecordIO`, `fullyDeleteMemberRecordIO`, `updateMemberRecordDeleted` | `MTRemoved`, or `MTLeft` for the caller's status; `updateMemberRecordDeleted` takes the transition in place of a status |
| Library/Internal.hs | `sendHistory` :1421 | takes `AdmittedMember` |
| Library/Subscriber.hs | S:810, :834, :906, :910, :944, :964, :1000, :1305 | the transitions of section 2 |
| Library/Subscriber.hs | S:964-993 | when the invitee, as loaded for the event (S:962), was Connected or Announced, admitted before its connection completed: no introductions and no history, as they were sent at admission |
| Library/Subscriber.hs | S:984, :993, :3012 | `sendHistory` of the member that the transition returned |
| Library/Subscriber.hs | S:2840-2841, :2971, :2989, :3003, :3347, :3358, :3419, :3452, :3480 | the transitions of section 2; S:3480 writes nothing for a waiting member, whose status it keeps today |
| Library/Subscriber.hs | S:3849, :3876, :3924, :3936 | `MTRemoved`, `MTRemoved`, `MTLeft`, `MTGroupDeleted` |
| Library/Commands.hs | C:1477, :3000-3008, :3028, :3363 | the transitions of section 2 |
| Library/Commands.hs | APILeaveGroup :3346-3366 | `memberTransitionAllowed MTLeft` before :3351 |
| Library/Commands.hs | APIAcceptMember :3015-3074 | under the group lock; the transition before `sendHistory` (:3035, :3059), which takes its result |
| bots/src/API/Docs, generated types | `StoreError` | the new case |

## 7. Tests

| Rule | Test | Kind | On the base |
|---|---|---|---|
| R1, R5 | ProtocolTests.hs, "member status transitions": for each transition, its from-states and its status | unit | does not compile |
| R2 | ProtocolTests.hs, the same table: for each transition and each status outside its from-states, `memberTransitionAllowed` is false | unit | does not compile |
| R3 | ProtocolTests.hs: `admittedMember` is Just for each current status and Nothing for each other | unit | does not compile |
| R4 | none: an acceptance before the connection completes needs the member's connection held incomplete, which the test clients do not control; the existing approval and review tests run the other orders | scenario | |
| R2 | Groups.hs, "leaving a group after removal is refused": the error, and no leave message at the other members | scenario | fails |
| R7 | Groups.hs, channels, "relay refuses a join with the member ID of a member that left": a moderator leaves, then sends a signed join with its member ID and key to the relay; the relay shows the error, drops the request and keeps it left | scenario | fails |
| R7 | Groups.hs, channels, "introduction of a member that left is refused": a relay's x.grp.mem.intro of a subscriber that left, sent past the API; the subscriber shows the error and keeps it left | scenario | fails |
| R1-R7 | the group, chat relay and directory tests: unchanged expectations | scenario | passes |

CI selection of the pull request:

```ci-tests
/SimpleX chat client/group tests/
/SimpleX chat client/chat relay tests/
/SimpleX chat protocol/
/SimpleX Directory service bot/
/Bot API docs/
/Save query plans/
```

## 8. Order of work

One pull request, `core: member status changed only by its transitions`,
branch ep/group-member-transitions, stacked on #8593:
1. plan;
2. core: the transition type, its rule and its table test;
3. core: `transitionMember` and every write of section 6, with the scenario tests;
4. core: `AdmittedMember` and `sendHistory`;
5. docs: the protocol and API documents, if they state the replaced behaviour.
