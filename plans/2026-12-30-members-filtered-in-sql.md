# Former group members left out of the reads for sending

## Problem

Each message sent to a group reads every member the group had, with profiles and connections,
then keeps the current members (`memberCurrent`):
the members who left, were removed or rejected, and invited, pending and unknown members are dropped.
A group keeps the rows of its former members, so in public groups each sent message reads more rows over time.
The same read is made when a joining member is introduced to the others, and when a moderator deletes a message.

Profiled 29 Dec, simplex-chat e34dc95a4b with simplexmq 3c607d362b, profiled CLI builds on Linux x86_64,
a group of 20 members without former members:
`getGroupMembers` took 4.5% of the allocation of a message sent to the 19 others, about 56 KiB per member read.
The change saves these 56 KiB for each member who is not current, about 0.23% of that message per such member;
in a group without such members it saves nothing.

## Change

- `getGroupCurrentMembers`: the query of `getGroupMembers` with the SQL predicate of current members
  that the group summary uses: `is_current_member` on PostgreSQL, `group_member_status_predicates` on SQLite.
- It replaces `getGroupMembers` where the members read were filtered by `memberCurrent`:

  | Caller | Filter of the members read |
  |---|---|
  | `getGroupRecipients`, each message sent to a group | `memberCurrent` |
  | `introduceToAll`, `introduceToRemaining` | `shouldIntroduce`, which requires `memberCurrent` |
  | `APIDeleteMemberChatItem` | `memberCurrent` |

- Callers that use other members keep `getGroupMembers`:
  - `getGroup`, for the member list;
  - the file descriptions sent to members;
  - `getGroupConnMembers`, for the deletion of the group's connections;
  - group deletion and leaving, which delete the connections of all members;
  - chat settings, filtered by `memberActive`;
  - profile updates, filtered by `memberCurrentOrPending`.

```mermaid
flowchart LR
  DB[("group_members")] -->|"before: all members"| F["filter memberCurrent"] --> R["recipients"]
  DB -->|"after: current members by the SQL predicate"| R
```

## Tests

- New: messages and introductions in a group with a removed and a left member;
  the current members read by `getGroupCurrentMembers` equal those of `getGroupMembers` filtered by `memberCurrent`.
- The test helper `currentGroupMembers` replaced by `getGroupCurrentMembers`.
- Existing: the group tests.
- Query plans: the new query in chat_query_plans.txt.
