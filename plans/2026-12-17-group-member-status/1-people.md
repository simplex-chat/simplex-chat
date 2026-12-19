# Member status changed only by its transitions; history only to admitted members

Part 1 of the plan, for people.
Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).
Based on group core PR 1 (#8593).

## 1. Problem

A member's status in a group, from invited and waiting for approval to connected, removed or left,
is written at 37 places in the core, and each write sets the new status whatever the current one is.
The order of a member's lifecycle is therefore spread over the event handlers and kept only by review.
History is sent to a member that its caller checks; the function that sends it accepts any member.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A member waiting for approval or review | It receives no history until it is admitted |
| U2 | A host or moderator admitting a member before the member's connection completes | The member is introduced and receives history once |
| U3 | A member joining, through an invitation, a group link or a channel's relays | Joining works as today, with several relays and repeated connection events |
| U4 | A developer adding a group event | The event changes a member's status only through a named transition |
| U5 | A member of a channel, after another member leaves or is removed | The member stays left or removed until it joins again as a new member |

## 3. Product surface

| Where | Who | Before | After |
|---|---|---|---|
| Joining, connecting, approval, review, leaving, removal, group deletion, in the apps | all users | as today | as today |
| An event that would change a member's status from a status its transition does not start from | receivers | applied | refused; the terminal app shows an error, the apps show nothing |
| History to a new member | hosts and relays | sent where the caller checks admission | sent only to an admitted member |
| A member approved or accepted before its connection completes, then connected | hosts | introduced and sent history at admission and again at connection | once |
| `/leave` for a group the user was removed from, or that was deleted | terminal app and bots | the group is marked as left, and a leave message is sent | refused before sending; the apps do not offer it |
| A relay's introduction of, or a join with the member ID of, a member that left or was removed, in a channel | subscribers, relays | the member made current again | refused |

## 4. Flows

```mermaid
sequenceDiagram
  participant H as Host's core
  participant J as Joining member's core
  J->>H: join request
  H->>H: create the member: waiting for approval
  H->>H: approval: waiting -> connected (transition "approved")
  H->>J: history, to the admitted member
  J->>J: own status: waiting -> connected
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U4) | A member's status changes only by a named transition, which states the statuses it starts from and the status it sets. |
| R2 (U4) | A transition applies only when the member's current status in the database is one it starts from; otherwise the event or command that caused it is refused. |
| R3 (U1) | History is sent only to an admitted member: one whose status is current. |
| R4 (U2) | A member admitted before its connection completes is introduced and sent history at admission only. |
| R5 (U3) | A transition that a repeated event or a second relay causes again starts also from its own result. |
| R6 (U4) | The statuses in the database, the API and the apps stay as they are; only how they are written changes. |
| R7 (U5) | In channels, an introduction or a join with the same member ID does not make a member that left or was removed current again. |

```mermaid
stateDiagram-v2
  [*] --> Invited: invitation
  [*] --> Unknown: prepared, forwarded, roster
  [*] --> Waiting: join request, review
  [*] --> Introduced: introduction
  [*] --> Announced: announcement
  Invited --> Accepted: invitation accepted
  Accepted --> Invited: join failed
  Unknown --> Accepted: link invitation
  Unknown --> Waiting: link invitation
  Unknown --> Announced: announced
  Waiting --> Connected: approved, reviewed
  Waiting --> Announced: reviewed
  Accepted --> Connected: connected
  Announced --> Connected: connected
  Introduced --> IntroInvited: introduction invited
  Announced --> IntroInvited: introduction invited
  IntroInvited --> Connected: connected
  Connected --> Left: left
  Connected --> Removed: removed
  Connected --> Deleted: group deleted
```

"Waiting" stands for waiting for approval and waiting for review; part 3 lists every transition with all its statuses.

## 6. System design

```mermaid
flowchart LR
  T["MemberTransition<br>and its rule"] --> W["transitionMember:<br>one write of a member's status"]
  subgraph Callers["commands and event handlers"]
    J["join, approve, leave, delete"]
    E["connection events, announcements, introductions,<br>acceptance, removal, leaving, deletion"]
  end
  J --> W
  E --> W
  W --> D[("group_members.member_status")]
  W --> A["AdmittedMember"]
  A --> H["sendHistory"]
```

The store module exports `transitionMember` and no other write of a member's status.

## 7. Core types

```haskell
data MemberTransition -- one constructor per transition
transitionMember :: DB.Connection -> User -> GroupMember -> MemberTransition -> ExceptT StoreError IO GroupMember
newtype AdmittedMember -- built only from a member whose status is current
sendHistory :: User -> GroupInfo -> AdmittedMember -> CM ()
```
