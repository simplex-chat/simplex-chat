# Channel reports to chat relay operators: open questions

Each question lists the rules of part 1 around it, the facts of the code, the options with their consequences,
and the recommendation. Part 3 marks the points that wait for an answer with the number of the question.

## Q8. How a subscriber's app identifies a preset relay

Rules: reports are sent only to preset relays of SimpleX Chat with a chat version that supports them (R1, R3).

Required: a proof that the relay member of the channel is a preset relay binds the root key of the relay's link
for the channel and the public group ID to the key of a preset relay address,
in a form that the relay test does not sign.
The result is stored per relay member (`group_members.relay_preset`: NULL before the check, 0 or 1 after it)
and given to the apps as `presetRelay` of `GroupMember` (3-spec, section 1).
Subscribers who joined before the relay supported reports are checked too.

Facts:
- Of a relay member, a subscriber knows its member ID and member key, which are the entity ID and the root key
  of the relay's link for the channel, the relay profile from that link's data, and the link itself
  (`connectToRelay`, Commands.hs:4108-4123).
- A relay creates the link of each channel with a new random key of its membership in that channel
  (`createRelayRequestGroup`, Store/Groups.hs:1973; `createRelayLink`, Subscriber.hs:4743).
- The preset relays in `simplexChatRelays` (Operators/Presets.hs:95-97) are relay addresses;
  their keys are not the keys of the channel links.
- Only the owner's client knows `preset` of a relay, in the `UserChatRelay` of its `GroupRelay` records;
  the channel link data has only the relay links (`relays` of `UserContactData`).
- A relay signs the challenge of `x.grp.relay.test` with the key of its address (Subscriber.hs:1700-1710);
  an owner's test sends a challenge of 32 random bytes (Commands.hs:1810).
- A subscriber reads the relay's link data for the channel, `RelayShortLinkData`, when it joins
  (`connectToRelay`, Commands.hs:4114-4118; `connectToRelayAsync`, `LDATA` in Subscriber.hs:1266-1275),
  and later only for relay links that are new to it (`syncSubscriberRelays`, Commands.hs:4124-4133,
  called by `APIGetUpdatedGroupLinkData` at each opening of a channel, Commands.hs:2037-2048).
- The chat version of a relay member in the subscriber's records follows the messages received from the relay.

| Option | Consequence |
|---|---|
| A. Owners mark preset relays in the channel link data, from `preset` of their `GroupRelay` records | the mark is trusted as far as the owners are; reports are offered after owners update their apps and their link data |
| B. Signature in the relay's link data for the channel: `RelayShortLinkData` gets the public key of the relay's address and the address key's signature of a statement with a fixed tag, the public group ID and the root key of the channel link; the relay test signs only challenges of 32 bytes; the subscriber checks that the key is one of the preset addresses' root keys, kept in the preset list beside each address, and verifies the signature | no new message and no network read for the check; one field of link data, one key per preset entry, one check in the relay test; the relay rewrites the data of its links created before, with the signature, at its start, while its delivery starts at the same time; the subscriber checks a relay when it joins, and a relay member with `relay_preset` NULL and a version that supports reports at the next opening of the channel, with one read of that relay's link data; link data without the signature and a failed read keep NULL, for a check at a later opening; 0 is stored only for a key outside the preset list or a signature that fails verification; every relay of a version that supports reports signs, so NULL lasts until the relay's rewrite |
| C. Interactive proof: the subscriber sends a challenge over its connection with the relay member; the relay signs a statement with a fixed tag, the challenge, the public group ID and the root key of the channel link with its address key; the relay test signs only challenges of 32 bytes | two new messages, one exchange per relay connection; the preset root keys as in B |
| D. The relay profile or the server of the relay link compared with the preset list | the name, image and servers are not unique to a relay |
| E. Chat version only, every relay | reports are sent to every relay of a supporting version from the first release |

Least new code among A to C: B. Recommendation: B.

## Q1. Who may give commands in the operators' group

Rules: each relay of the operator runs the commands of the operators' group (R11);
the first person who joins by the one-time link becomes an owner and adds the team (R16).

Facts:
- The relay that creates the group is its owner; relays that join it by `--operators-group-join` are members.
- The team is added from the app with any role.
- Owners may also delete the group and change the roles of owners.

| Option | Consequence |
|---|---|
| A. Owners | each person who acts on channels holds the rights to delete the group |
| B. Owners and admins | members, the joined relays among them, read the posts and cannot act |
| C. Every member | any person of the team and any relay of the group can stop or delete a channel |

Recommendation: B.

## Q2. Who sees "Report channel to operators"

Rules: the row is shown to subscribers of a channel with one or more report relays (R1).

Facts:
- In a channel, the members other than the owners are subscribers with the observer role
  and the members of the roster, with the roles member, moderator and admin.
- Owners never see the row.

| Option | Consequence |
|---|---|
| A. Every current member except the owners | moderators and admins of the channel can report it |
| B. Members with the observer role | the members of the roster see no row |

Recommendation: A.

## Q3. A stopped channel: its web page, new subscribers and posts received while stopped

Rules: each relay of the operator stops the delivery of the channel on `/stop` (R11),
and owners and subscribers see the stop event (R13).

Facts:
- A relay publishes the web pages of channels in the statuses `accepted` and `active` only
  (`getRelayPublishableGroups`); after a restart, a stopped channel has no page.
- A relay accepts join requests in every status (`memberJoinRequestViaRelay`).
- In a status in which the relay does not serve the channel, the relay does nothing when the subscriber's connection
  is established: it sends neither introductions, history nor the capability (`CON` in `processGroupMessage`).
- Posts are delivered to members with the status `accepted` too (`getGroupMembersByCursor`).
- In a status in which the relay does not serve the channel, it stores the owners' posts and creates no delivery tasks
  for them (Subscriber.hs:1036-1040); subscribers who join later receive them in the history when it is on.

The web page:

| Option | Consequence |
|---|---|
| A. Removed on `/stop`, published again on `/resume` | the page is published only while the relay delivers the channel; two calls in the stop and resume commands |
| B. Kept while stopped | the query of published channels adds the stopped status |

Recommendation: A.

New subscribers:

| Option | Consequence |
|---|---|
| A. The relay completes the join without the history and sends `x.grp.relay.notice` of the type `stopped` to the new subscriber | the subscriber sees the stop event; posts after `/resume` are delivered to it |
| B. As now for the statuses in which the relay does not serve | the subscriber sees the relay connected and no event; it never receives introductions or history from this relay; posts after `/resume` are delivered to it |
| C. The relay drops join requests while stopped | the subscriber's connection to this relay is never established, also after `/resume` |

Recommendation: A.

Posts received while stopped:

| Option | Consequence |
|---|---|
| A. Not delivered by this relay after `/resume`, as now for the statuses in which the relay does not serve | subscribers connected only through this relay miss them, except in the history of a later join |
| B. Delivered after `/resume` | the relay keeps their delivery tasks while stopped and runs them after `/resume` |

Recommendation: A.

## Q4. An event on `/resume`

Rules: owners and subscribers see "‹relay name› stopped delivering this channel." after `/stop` (R13).

Facts:
- Without another event, the stop event is the last event of the relay in the channel after `/resume`.

| Option | Consequence |
|---|---|
| A. No event | owners and subscribers see only the stop; no code |
| B. The notice `CRNResumed`, of the type `resumed`, shown as "‹relay name› resumed delivering this channel." | one more constructor of `ChatRelayNotice`; its string in both apps |

Recommendation: B.

## Q5. Commands that a tap sends

Rules: the last line of the post is `/stop ‹ID›:'‹name›'` (R10);
the last line of the replies to `/stop`, `/leave` and to a command with another name is a command (R11, R12, R14).

Facts:
- In a message of several lines, the markdown of a command is `/` and one word (`commandP` in `Markdown.hs`).
- A message of one line that starts with `/` is a command of the whole line (`parsedMarkdown`).
- In a group with a command menu, the app sends a command at once on a tap (`TextItemView.kt`, `MsgContentView.swift`).
- So, on a tap on the last line of the post, the app sends `/stop` alone, and relays ignore it.
- The directory service sends `/approve …` as a separate message after the text of a registration.
- Required: relays run no command line that a relay sends. A relay runs a whole-line command from a member
  with the right of Q1; the relay that creates the group is an owner, and profiles have no relay mark
  (`ChatPeerType`, Types.hs:756).
- The apps send a tapped command without a quote (`sendCommandMsg`:
  apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt:565-575,
  apps/ios/Shared/Views/Chat/CommandsMenuView.swift:164-171).

| Option | Consequence |
|---|---|
| A. One message, as in part 1 | operators copy the command line to send it; no relay message is a whole command |
| B. The command line as a separate one-line message, sent as a reply that quotes the post or the reply; relays run no command in a message that quotes another message | on a tap, the app sends the whole command at once, without a quote; two messages per post; a command typed as a reply to a message is not run |
| C. Markdown: in a message of several lines, a line that starts with `/` is a command of the whole line | such lines are shown as commands in every chat with commands; no relay message is a whole command |

Recommendation: B.

## Q6. `--operators-group-delete` on the relay that owns the group

Rules: with `--operators-group-delete`, the relay deletes the operators' group;
the relay that creates the group is its owner (R15).

Facts:
- For a relay that owns the group, "the relay deletes the operators' group" of R15 reads as option B;
  option A changes it.
- When an owner deletes a group in full, the owner's client sends `x.grp.del`,
  and the group is deleted for every member (`APIDeleteChat`).
- A relay leaves a group in any role (`APILeaveGroup`).

| Option | Consequence |
|---|---|
| A. Every relay leaves the group and deletes its own copy | the group and its posts stay for the team and the other relays |
| B. An owner relay deletes the group for every member; a member relay leaves and deletes its copy | with the option on one relay, the group is deleted for the whole team |

Recommendation: A.

## Q7. Texts outside part 1

Rules: the texts of part 1, section 2, and the post and the replies of R10 to R14.

Proposed; ‹name› and ‹ID› are filled in:

| Where | Text |
|---|---|
| reply to `/resume` | `Delivery resumed: ‹name›` and, on the next line, `/stop ‹ID›:'‹name›'` |
| reply to `/allow` | `Allowed: ‹name›. Invitations to it will be accepted.` |
| a command for a channel that the relay does not have, or a message that is not a command | no reply |
| the name of the operators' group | `Relay operators` |
| the command menu | `Stop delivery`, `Resume delivery`, `Leave channel`, `Allow invitations`, `Delete channel`, each with the parameter `ID:'Name'` |
| output of `--operators-group-create` | `Operators' group link, for the first owner, valid for 10 minutes:` and the link |
| output of `--operators-group-join` | `Joining the operators' group` |
| output of `--operators-group-delete` | `Operators' group deleted` |
| a relay row of the report view before ✓ | the relay name without a tick |
| the footer of R6 | in place of the legend of the ticks |
| the item of a relay notice of an unknown type (R13) | `‹relay name›: relay notice` |

Recommendation: as proposed.

## Q9. The relay notice in the chat list

Rules: owners and subscribers see "‹relay name› stopped delivering this channel." (R13).

Facts:
- An item with `ciRequiresAttention` True is unread, and the chat moves up in the chat list
  (Messages.hs:1151; Internal.hs:3458-3464).
- The item of a member that left is not unread: `RGEMemberLeft -> False` (CIContent.hs:235).

| Option | Consequence |
|---|---|
| A. Not unread, as a member that left | the notice is shown in the channel; the channel keeps its place in the chat list |
| B. Unread | on each `/stop`, every subscriber has an unread item, and the channel moves up in the chat list |

Recommendation: A.

## Q10. Long fields of the post

Rules: the post holds the channel's name, full name, short description, welcome message and link,
the reason with the text, and the reporter's fields (R10).

Facts:
- A message is at most 15602 bytes encoded (`maxEncodedMsgLength`, Protocol.hs:1024-1025).
- A larger message is not created (`SELargeMsg`, Store/Messages.hs:248): the report is not posted,
  and the reporter gets no blue ✓✓.
- The report text is limited only by the size of the subscriber's message.

| Option | Consequence |
|---|---|
| A. Each name, full name, short description and the welcome message cut to its first 200 characters, then `…`; the report text limited to 1000 characters in the apps and in `APIReportPublicGroup` | every post fits in one message: at most 6 cut fields of 1200 bytes and 6000 bytes of report text, as JSON escapes a character to at most 6 bytes, and two links, below 15602 bytes; operators see the start of long fields |
| B. The report text limited to 1000 characters; the welcome message in full | a channel with a long welcome message gets no post |
| C. No cut and no limit | a long welcome message or report text prevents the post |

Recommendation: A.

## Q11. The reporter's address in the post

Rules: the reporter's address link is in the post when the profile has it (R10).

Facts:
- The profile that a subscriber sends to a channel has no address unless the channel allows the member
  direct messages and SimpleX links (`redactedMemberProfile`, Internal.hs:1368-1375; `userProfileInGroup'`, :1351-1354).
- Direct messages are off in the default group preferences (Types/Preferences.hs:605),
  so in such channels the relay does not have the reporter's address.

| Option | Consequence |
|---|---|
| A. As in R10: the address when the relay has it | in channels with default preferences, posts have no reporter's address |
| B. The report carries the reporter's address, as a field of `x.grp.relay.report` | operators receive the address of each reporter that has one |

Recommendation: A.
