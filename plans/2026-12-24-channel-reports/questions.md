# Channel reports to chat relay operators: open questions

Each question lists the rules of part 1 around it, the facts of the code, the options with their consequences,
and the recommendation. Part 3 marks the points that wait for an answer with the number of the question.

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

Rules: the row is shown to subscribers when one or more relays take reports (R1).

Facts:
- In a channel, the members other than the owners are subscribers with the observer role
  and the members of the roster, with the roles member, moderator and admin.
- Owners never see the row.

| Option | Consequence |
|---|---|
| A. Every current member except the owners | moderators and admins of the channel can report it |
| B. Members with the observer role | the members of the roster see no row |

Recommendation: A.

## Q3. A stopped channel: its web page and new subscribers

Rules: each relay of the operator stops the delivery of the channel on `/stop` (R11),
and owners and subscribers see the stop event (R13).

Facts:
- A relay publishes the web pages of channels in the statuses `accepted` and `active` only
  (`getRelayPublishableGroups`); after a restart, a stopped channel has no page.
- A relay accepts join requests in every status (`memberJoinRequestViaRelay`).
- In a status that does not serve the channel, the relay does nothing when the subscriber's connection is established:
  it sends neither introductions, history nor the capability (`CON` in `processGroupMessage`).
- Posts are delivered to members with the status `accepted` too (`getGroupMembersByCursor`).

The web page:

| Option | Consequence |
|---|---|
| A. Removed on `/stop`, published again on `/resume` | the page is published only while the relay delivers the channel; two calls in the stop and resume commands |
| B. Kept while stopped | the query of published channels adds the stopped status |

Recommendation: A.

New subscribers:

| Option | Consequence |
|---|---|
| A. The relay completes the join without the history and sends `x.grp.relay.stop` to the new subscriber | the subscriber sees the stop event; posts after `/resume` are delivered to it |
| B. As now for statuses that do not serve | the subscriber sees the relay connected and no event; it never receives introductions or history from this relay; posts after `/resume` are delivered to it |
| C. The relay drops join requests while stopped | the subscriber's connection to this relay is never established, also after `/resume` |

Recommendation: A.

## Q4. An event on `/resume`

Rules: owners and subscribers see "‹relay name› stopped delivering this channel." after `/stop` (R13).

Facts:
- Without another event, the stop event is the last event of the relay in the channel after `/resume`.

| Option | Consequence |
|---|---|
| A. No event | owners and subscribers see only the stop; no code |
| B. `x.grp.relay.resume` and the event "‹relay name› resumed delivering this channel." | one more message, one more event item, its string in both apps |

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

| Option | Consequence |
|---|---|
| A. One message, as in part 1 | operators copy the command line to send it |
| B. The command line as a separate message after the post and after each reply that ends with a command | on a tap, the app sends the whole command at once; two messages per post |
| C. Markdown: in a message of several lines, a line that starts with `/` is a command of the whole line | such lines are shown as commands in every chat with commands |

Recommendation: B.

## Q6. `--operators-group-delete` on the relay that owns the group

Rules: with `--operators-group-delete`, the relay deletes the operators' group;
the relay that creates the group is its owner (R15).

Facts:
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
| the welcome message in the post | its first 200 characters, then `…` |
| the text of the report in the post | in full |
| output of `--operators-group-create` | `Operators' group link, for the first owner, valid for 10 minutes:` and the link |
| output of `--operators-group-join` | `Joining the operators' group` |
| output of `--operators-group-delete` | `Operators' group deleted` |

Recommendation: as proposed.
