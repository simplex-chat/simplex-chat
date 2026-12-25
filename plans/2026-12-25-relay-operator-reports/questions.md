# In-band reports to relay operators and notices to owners: open questions

Each question lists the rules of part 1 around it, the facts of the code, the options with their consequences,
and the recommendation. Part 3 marks the points that wait for an answer with the number of the question.

## Q12. Texts of `/notice` and of the command parameters

Rules: commands are `/‹command› ‹link›` and `/notice ‹link› ‹text›` (R11, R18);
the command menu has six commands (R16).

Facts:
- A menu command with parameters puts `/‹keyword› ‹parameters›` in the compose field, and the operator edits it
  before sending (`CommandRow`, apps/multiplatform/…/views/chat/CommandsMenuView.kt:145-160).

Proposed:

| Where | Text |
|---|---|
| reply to `/notice` | `Notice sent: ‹name›` |
| menu label of `/notice` | `Send notice` |
| menu parameter of `/suspend`, `/resume`, `/leave`, `/allow`, `/delete` | `link` |
| menu parameter of `/notice` | `link text` |

Recommendation: as proposed.

## Q13. The capability for subscribers who update after their relay

Rules: the row is shown when a relay of the channel takes reports (R1); the relay tells the subscribers (R7).

Facts:
- A relay records a member's version only from that member's messages
  (`updateMemberChatVRange`, Internal.hs:1909-1919, called in `saveGroupRcvMsg`, Internal.hs:3001),
  and subscribers seldom send messages to their relays.
- An app records a relay's version in the same way, from the relay's own messages.
- Apps read the relay link data when they join (`connectToRelay`, Commands.hs:4114-4117;
  `LDATA` of `CFGetRelayDataJoin`, Subscriber.hs:1269-1276), and the channel link data at each opening
  of a channel by a subscriber (`APIGetUpdatedGroupLinkData`, Commands.hs:2037-2050; ChatView.kt:226-241).
- Versions 18 to 23 process `x.grp.relay.cap` from a relay as non-owners, with a warning event
  (Subscriber.hs:1118), which the apps do not decode.

| | Option | Consequences |
|---|---|---|
| A | `reports` in the relay link data of the channel, read by the app at a join and at an opening of the channel while unknown; on a change, the relay rewrites that link data and sends `x.grp.relay.cap` to every non-owner member, of any version; no send at a new subscriber's connection, as the link data gives it | every subscriber learns it, also after a late update; one link read per relay until known |
| B | `x.grp.relay.cap` to every non-owner member, of any version, and no link data | a subscriber who updates after the send learns nothing until the value changes again |

Recommendation: A.

## Q14. The suspension for owners who update or become owners during it

Rules: the relay tells the owners of each change (R13); the app blocks posting while every relay is suspended (R17).

Facts:
- At `/suspend`, the relay sends the notice to the current owners of version 24 (`sendRelayNotice`, part 3).
- Owners post through relays, so a relay records an owner's version from the owner's next post
  (`updateMemberChatVRange`, Internal.hs:1909-1919, :3001).
- A member becomes an owner by `x.grp.mem.role` (Subscriber.hs:3558-3609) or by a roster
  (`processRosterEntries`, `emitRosterResults`, Subscriber.hs:3722-3761).

| | Option | Consequences |
|---|---|---|
| A | while delivery is suspended, the relay answers an owner's post with the notice `suspended`, in `MSG`, where the suspension filter is (Subscriber.hs:1035-1041); the owner's app adds a notice only when the relay's state changes | an owner who updated or was made an owner learns at the next post, which is not delivered; one place in the code; while only some relays are suspended, each post brings a repeated notice that the app does not show |
| B | the relay sends the notice when it records an owner's version as 24, or a new owner | a member made an owner on version 24 learns at the promotion; three places in the code: the version, the role change and the roster |
| C | no repeated notice | such owners see the relay as delivering until `/resume` |

Recommendation: A.
