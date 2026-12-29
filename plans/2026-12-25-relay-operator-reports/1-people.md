# In-band reports to relay operators and notices to owners

Part 1 of the plan, for people.
Specification: [3-spec.md](3-spec.md).

## 1. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A channel subscriber | Reports the channel to the operators of its chat relays, with a reason and an optional text |
| U2 | A subscriber who reported a channel | Sees, for each relay, whether the report was sent and received |
| U3 | A subscriber whose report no relay received in 24 hours | Reports the channel again |
| U4 | A relay operator | Finds each report in the notes chat and the output of each relay, and once per operators' group in the operators' group of their relays |
| U5 | A relay operator | Suspends and resumes the delivery of a channel by all their relays that serve it |
| U6 | A relay operator | Leaves a channel and refuses its invitations, allows them again, or deletes the channel from a relay |
| U7 | A relay operator | Creates the operators' group from a relay, joins more relays to it and invites the team |
| U8 | Channel owners | See that a relay suspended or resumed delivery of the channel, and the notices of its operator |
| U9 | A relay operator | Sends a notice with a text to the owners of a channel |

## 2. Product surface

Subscriber's app:

| Where | Text |
|---|---|
| Channel info, last section, after "Chat relays" | "Report channel to operators", with the flag icon of message reports |
| The same row after a report | "You reported this channel", with a chevron on iOS |
| Report screen, title | "Report channel to operators" |
| Report screen, reasons | "Spam", "Content", "Other" |
| Report screen, text field | "Your report", at most 300 characters and 8 lines |
| Report screen, under the text field, over either limit | "Message too large", in red |
| Report screen, footer | "The report is sent to chat relay operators." |
| Report screen, button | "Send" |
| Report view, title | "You reported this channel" |
| Report view, first row | ‹reason› · ‹date and time› |
| Report view, second row, above the relay rows | ‹text›, when the report has a text |
| Report view, relay rows | ‹relay name›, without a tick before ✓, then ✓ or ✓✓ |
| Report view, footer | "✓ sent · ✓✓ recorded by the relay" |
| Report view, R6 | footer "No relay received the report in 24 hours.", in place of the legend, and the button "Report again" |
| The row opened, the report not loaded | alert "Error loading details" |

Subscriber's app on desktop, light theme.
Channel info:

![Channel info](images/1-01-channel-info.png)

Channel info after a report:

![Channel info after a report](images/1-02-channel-info-reported.png)

Report screen:

![Report screen](images/1-03-report-screen.png)

Report screen, a text of 9 lines:

![Report screen, a text of 9 lines](images/1-04-report-screen-too-large.png)

Report view:

![Report view](images/1-05-report-view.png)

Report view, R6:

![Report view, R6](images/1-06-report-view-report-again.png)

Subscriber's CLI, the response to `/_report public group` and `/_get public group report`:
`relays: ‹status›, …`, with the statuses `new`, `sent`, `received`, `error` and `warning`.

Owner's app, in the channel: a notice is a message of the relay with the header ⚠ "Only owners see it";
it is unread, and the channel is moved up in the chat list.

| Notice | Text |
|---|---|
| suspended | "Delivery suspended" |
| resumed | "Delivery resumed" |
| a notice with a text | "Notice: ‹text›" |
| a notice of a type the app does not know | "Relay notice" |

Owner's app on desktop, light theme, the notices of a relay:

![Notices of a relay](images/1-07-owner-notices.png)

Owner's app, the relay bar above the compose field and the compose field:

| When | Where | Text |
|---|---|---|
| every relay of the channel suspended delivery | relay bar | "All relays suspended", with ⚠ |
| every relay of the channel suspended delivery | relay bar, expanded | "Delivery suspended. Please add other relays." |
| every relay of the channel suspended delivery | compose field | "can't broadcast", as when every relay is removed or failed |
| some relays suspended delivery, the others deliver | relay bar | "‹n› relays not active" |
| a relay suspended delivery | its row in the expanded relay bar and in "Chat relays" | "suspended" |

Owner's app on desktop, light theme.
Every relay suspended:

![Every relay suspended](images/1-08-relay-bar-all-suspended.png)

Every relay suspended, the relay bar expanded:

![Every relay suspended, the relay bar expanded](images/1-09-relay-bar-all-suspended-expanded.png)

Two of three relays suspended, the relay bar expanded:

![Two of three relays suspended, the relay bar expanded](images/1-10-relay-bar-some-suspended-expanded.png)

"Chat relays", two of three relays suspended:

![Chat relays, two of three relays suspended](images/1-11-chat-relays.png)

Relay: the notes chat item and the printed line of R7.

Operators' group: the post of R10, the replies of R11 to R14 and R18, the command menu of R16.

Relay command line: the options of R15.

## 3. Principles and rules

Subscriber's app:

| | Rule |
|---|---|
| R1 (U1) | Every current member of a channel with relays, except its owners, sees the row "Report channel to operators", in default colors. |
| R2 (U1) | The report screen shows the reasons, the optional text and "Send"; "Send" is enabled after a reason is selected. The text has at most 300 characters and 8 lines; over either limit, "Send" is disabled and "Message too large" is shown in red under the field. |
| R3 (U1) | The app sends one message `x.grp.relay.report` to each relay of the channel that has a connection with the subscriber. A relay of an earlier version ignores it and sends no receipt, so it stays at ✓. |
| R4 (U2) | After the report is sent, the app shows the row as "You reported this channel"; a tap on it opens a standard view with the reason, the time, the text and the status of each relay. |
| R5 (U2) | ✓: the subscriber's server accepted the report for the relay. ✓✓: the relay's delivery receipt was received; a relay sends it for every report, after it has recorded the report. Relays send no reply text. |
| R6 (U3) | The app keeps one report per channel. The button "Report again" is shown from 24 hours after the report while no relay has ✓✓. |

Relay:

| | Rule |
|---|---|
| R7 (U4, U7) | Every relay records each report it accepts as an item in its notes chat, with the text of the post (R10), and prints it in its output as one line, below. With an operators' group, the relay also posts the report (R9). A relay starts with or without an operators' group. |
| R8 (U4) | From one member ID in a channel, a relay accepts a report, and the next report no earlier than 12 hours after the accepted one. |
| R9 (U4) | The relays of a channel are ordered by the sorted keys of the relay links in the channel link; a relay records the order at each read of the link data. The relay at place k, counted from 0, waits 10 s × k after it accepts a report, then posts it, unless its operators' group already has a post with the same channel, reporter and reason. |
| R10 (U4) | The post is the template below, with every field in full; a line, or a part of a line, whose field is absent is left out. The reporter's address is in the post when the relay has it in the reporter's profile. |
| R11 (U5) | Commands: `/suspend ‹link›`, `/resume ‹link›`, `/leave ‹link›`, `/allow ‹link›`, `/delete ‹link›`, `/notice ‹link› ‹text›`, where ‹link› is the channel link in either of its forms. Each relay of the operators' group that serves the channel runs the command and replies. Owners and admins of the operators' group give commands, and only owners give `/delete`; a relay runs only a message that is a whole command. |
| R13 (U5, U8) | On `/suspend`, the relay suspends the delivery of the channel: the messages it receives in the channel are stored and not delivered, also after `/resume`, except the owners' deletions, the deletion of the channel and the relay's removal from it; a message of a member's chat with admins received while delivery is suspended is delivered when its sender edits it after `/resume`. The posts received while delivery is suspended stay undelivered, also after `/resume`: the relay delivers no edit or deletion of them, and the history of new subscribers and its web page of the channel leave them out. While delivery is suspended, the relay does not apply edits of posts to its own copies either, so its web page of the channel and the history of new subscribers show the texts that subscribers have. The relay's status and new subscribers' joins, without the history, are unchanged. On `/resume`, the relay delivers the messages received after it. The relay tells the owners of each change, and the owners' apps show the notice. While delivery is suspended, the relay tells it again to an owner whose message it does not deliver; the app shows a notice only when the state changes. |
| R14 (U6) | `/leave`: the relay leaves the channel and refuses its later invitations; `/allow`: the relay lifts the refusal. `/delete`: for a channel the relay has left, and finished leaving, the relay deletes everything of the channel; then the owner can add the relay again while the channel link is valid. Before that, the relay replies as below. |
| R15 (U7) | `--relay-operators-group-create`: a relay without the group creates it, as its owner, with the command menu and a link, and prints the link. `--relay-operators-group-join LINK`: the relay joins the group as a member. Each option is used once: a relay with a group prints that it has one, and switches groups with `--relay-operators-group-delete`, then `--relay-operators-group-join`. A relay removed from its group, or whose group was deleted, creates or joins another one with these options. `--relay-operators-group-delete`: the relay leaves the group and deletes its own copy; the group stays for the team and the other relays. |
| R16 (U7) | The command menu has `/suspend`, `/resume`, `/leave`, `/allow`, `/delete`, `/notice`. The first person to join by the link becomes an owner; later joiners wait for the owners' review; the link stays. The team is invited from the app. |
| R17 (U8) | The owner's app counts a relay that suspended delivery as not delivering, as a removed or failed relay. While every relay of the channel has suspended delivery, the app shows the texts of section 2 and blocks posting; while any relay delivers, the owner posts as before and sees the notices. |
| R18 (U9) | `/notice ‹link› ‹text›`: each relay of the operators' group that serves the channel sends the text to its owners, and their apps show the text as a message of the relay (section 2). |

The post (R10):

```
*‹channel name›* (‹channel full name›)
‹channel short description›
‹channel welcome message›
‹channel link›

‹reason›: ‹text›
*‹reporter name›* (‹reporter full name›) ‹reporter address link›

/'suspend ‹channel link›'edit
```

The last line is the command `/suspend ‹channel link›` with the flag `edit` (part 3, section 8).
In the lines above it, each command is replaced with `<user command removed>`, and line breaks are kept.
When these lines end inside a code block, a line that closes it is added after them.
The lines of the text from the 8th on are joined into the 8th, with spaces.

Replies (R11 to R14, R18); ‹name› is the name of the channel:

| Command | Reply |
|---|---|
| `/suspend` | `Delivery suspended: ‹name›` and, after a blank line, `/'resume ‹link›'edit` |
| `/resume` | `Delivery resumed: ‹name›` and, after a blank line, `/'suspend ‹link›'edit` |
| `/leave` | `Left: ‹name›. Invitations to it will be refused.` and, after a blank line, `/'allow ‹link›'edit` |
| `/allow` | `Allowed: ‹name›. Invitations to it will be accepted.` |
| `/delete`, a channel the relay has not left | `Leave the channel first: /'leave ‹link›'edit` |
| `/delete`, a channel the relay is still leaving | `Still leaving ‹name›, try again later.` |
| `/delete`, a channel the relay has left | `Left and deleted: ‹name›. The owner can add this relay again while the channel link works.` |
| `/delete` from an admin who is not an owner | `Only owners of the operators' group can delete a channel.` |
| `/notice` | `Notice sent: ‹name›` |
| a command for a channel that the relay does not have, or a message that is not a command | none |

In a reply, each command in the text other than its command line is replaced with `<user command removed>`.
When the text ends inside a code block, a line that closes it is added after the text.

The operators' group is named `Relay operators`. Its command menu:

| Command | Label | Parameters |
|---|---|---|
| `/suspend` | `Suspend delivery` | `link` |
| `/resume` | `Resume delivery` | `link` |
| `/leave` | `Leave channel` | `link` |
| `/allow` | `Allow invitations` | `link` |
| `/delete` | `Delete channel` | `link` |
| `/notice` | `Send notice` | `link text` |

A tap on a menu command puts `/‹command› ‹parameters›` in the compose field, where the operator replaces them
before sending (`CommandRow`, CommandsMenuView.kt:145-160; CommandsMenuView.swift:102-123).

Relay command line output:

| Option or event | Text |
|---|---|
| `--relay-operators-group-create` | `Operators' group link, for the first owner: ‹link›` |
| `--relay-operators-group-join` | `Joining the operators' group` |
| `--relay-operators-group-join` with a channel link | the link's plan, `group link: ok to connect via relays`, then `not a group link: the operators' group needs a group link` |
| `--relay-operators-group-delete` | `Operators' group deleted` |
| `--relay-operators-group-create` or `--relay-operators-group-join`, a relay with a group | `the relay has an operators' group` |
| `--relay-operators-group-delete`, a relay without a group | `the relay has no operators' group` |
| a report received, one line | `Report: News Daily (News Daily International) https://… spam: ‹text› from alice (Alice Smith) https://…` |

The line of a report has the fields of the post: the channel's name, full name and link, the reason, the text,
the reporter's name, full name and address; a part whose field is absent is left out, as in the post.
Line breaks in the fields are replaced with spaces.
The text of the report's item in the relay's notes chat is the post (R10).

## 4. System design

```mermaid
flowchart LR
  S["Subscriber's app"] -- "x.grp.relay.report" --> R1["Relay 1, operators' group A"]
  S -- "x.grp.relay.report" --> R2["Relay 2, operators' group A"]
  S -- "x.grp.relay.report" --> R3["Relay 3, without an operators' group"]
  R1 -- "receipt" --> S
  R1 -- "notes chat item, printed line" --> R1
  R3 -- "notes chat item, printed line" --> R3
  R1 -- "post" --> GA["Operators' group A"]
  R2 -. "post when GA lacks it" .-> GA
  GA -- "/suspend, /resume, /leave, /allow, /delete, /notice" --> R1
  GA -- "commands" --> R2
  R1 -- "x.grp.relay.notice" --> O["Channel owners"]
```

Delivery of a channel by a relay; the relay's status is unchanged:

```mermaid
stateDiagram-v2
  delivering --> suspended: /suspend
  suspended --> delivering: /resume
```

The relay's own status:

```mermaid
stateDiagram-v2
  active --> rejected: /leave
  rejected --> inactive: /allow
  rejected --> [*]: /delete, after leaving
  inactive --> [*]: /delete, after leaving
```

## 5. Core types

New types, and the constructors added to `ChatMsgEvent` and `ChatResponse` (part 3, section 1):

```haskell
data ChatRelayNotice
  = CRNSuspended
  | CRNResumed
  | CRNText {text :: Text}
  | CRNUnknown {tag :: Text, json :: J.Object}

XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
XGrpRelayNotice :: ChatRelayNotice -> ChatMsgEvent 'Json

-- the stored report of a public group; Nothing before a report
CRPublicGroupReport {user :: User, groupInfo :: GroupInfo, report :: Maybe PublicGroupReport}
```
