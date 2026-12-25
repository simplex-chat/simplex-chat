# In-band reports to relay operators and notices to owners

Part 1 of the plan, for people.
Specification: [3-spec.md](3-spec.md).

## 1. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A channel subscriber | Reports the channel to the operators of its chat relays, with a reason and an optional text |
| U2 | A subscriber who reported a channel | Sees, for each relay, whether the report was sent, received and passed to its operators |
| U3 | A subscriber whose report no relay received in 24 hours | Reports the channel again |
| U4 | A relay operator | Receives each report once per operator in the operators' group of their relays, and in the reports file of each relay that has one |
| U5 | A relay operator | Suspends and resumes the delivery of a channel by all their relays that serve it |
| U6 | A relay operator | Leaves a channel and refuses its invitations, allows them again, or deletes the channel from a relay |
| U7 | A relay operator | Creates the operators' group from a relay, joins more relays to it and invites the team, or sets a reports file |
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
| Report screen, text field | "Your report", at most 300 characters |
| Report screen, footer | "The report is sent to chat relay operators." |
| Report screen, button | "Send" |
| Report view, title | "You reported this channel" |
| Report view, first row | ‹reason› · ‹date and time› |
| Report view, relay rows | ‹relay name›, without a tick before ✓, then ✓, ✓✓ or blue ✓✓ |
| Report view, footer | "✓ sent · ✓✓ received by the relay · blue ✓✓ sent to its operators" |
| Report view, R6 | footer "No relay received the report in 24 hours.", in place of the legend, and the button "Report again" |

Owner's app, in the channel: a notice is a message of the relay with the header ⚠ "Only owners see it";
it is unread, and the channel is moved up in the chat list.

| Notice | Text |
|---|---|
| suspended | "Delivery of this channel is suspended." |
| resumed | "Delivery of this channel is resumed." |
| a notice with a text | ‹text› |
| a notice of a type the app does not know | "Relay notice" |

Owner's app, the relay bar above the compose field and the compose field:

| When | Where | Text |
|---|---|---|
| every relay of the channel suspended delivery | relay bar | "All relays suspended", with ⚠ |
| every relay of the channel suspended delivery | relay bar, expanded | "Delivery suspended. Please add other relays." |
| every relay of the channel suspended delivery | compose field | "can't broadcast", as when every relay is removed or failed |
| some relays suspended delivery, the others deliver | relay bar | "‹n› relays not active" |
| a relay suspended delivery | its row in the expanded relay bar and in "Chat relays" | "suspended" |

Operators' group: the post of R10, the replies of R11 to R14 and R18, the command menu of R16.

Relay command line: the options of R7 and R15.

Reports file: one JSON object per line (R7).

## 3. Principles and rules

Subscriber's app:

| | Rule |
|---|---|
| R1 (U1) | Every current member of a channel with relays, except its owners, sees the row "Report channel to operators", in default colors. |
| R2 (U1) | The report screen shows the reasons, the optional text and "Send"; "Send" is enabled after a reason is selected. The text has at most 300 characters. |
| R3 (U1) | The app sends one message `x.grp.relay.report` to each relay of the channel that has a connection with the subscriber. A relay of an earlier version ignores it and sends no receipt, so it stays at ✓. |
| R4 (U2) | After the report is sent, the app shows the row as "You reported this channel"; a tap on it opens a standard view with the reason, the time and the status of each relay. |
| R5 (U2) | ✓: the subscriber's server accepted the report for the relay. ✓✓: the relay's delivery receipt was received; a relay sends it for every report. Blue ✓✓: the relay sent `x.grp.relay.report.ok`, once the report is in each place the relay keeps reports: its reports file and its operators' group, or the one of them it has. Relays send no reply text. |
| R6 (U3) | The app keeps one report per channel. The button "Report again" is shown from 24 hours after the report while no relay has ✓✓. |

Relay:

| | Rule |
|---|---|
| R7 (U4, U7) | Every relay collects reports. A relay starts only with an operators' group, created or joined, or with `--reports-file FILE`, or with both; otherwise it prints the error below and exits. A relay removed from its operators' group, or whose group was deleted, has no group. The relay also exits when it cannot open the file for appending. With the file, the relay appends each report it accepts to it, as one JSON object per line: the time, the reason, the text, the channel's profile and the reporter's profile. With a group, the relay posts the report (R9). Relays run with Docker write the file `/out/reports.jsonl` unless `RELAY_REPORTS_FILE` sets another. |
| R8 (U4) | From one member ID in a channel, a relay accepts a report, and the next report no earlier than 12 hours after the accepted one. |
| R9 (U4) | The relays of a channel are ordered by the sorted keys of the relay links in the channel link; a relay records the order at each read of the link data. The relay at place k, counted from 0, waits 10 s × k after it accepts a report, then posts it, unless its operators' group already has a post with the same channel, reporter and reason. |
| R10 (U4) | The post is the template below, with every field in full; a line, or a part of a line, whose field is absent is left out. The reporter's address is in the post when the relay has it in the reporter's profile. |
| R11 (U5) | Commands: `/suspend ‹link›`, `/resume ‹link›`, `/leave ‹link›`, `/allow ‹link›`, `/delete ‹link›`, `/notice ‹link› ‹text›`, where ‹link› is the channel link. Each relay of the operator that serves the channel runs the command and replies. Owners and admins of the operators' group give commands; a relay runs only a message that is a whole command. |
| R13 (U5, U8) | On `/suspend`, the relay suspends the delivery of the channel's posts: posts received while delivery is suspended are stored and not delivered, also after `/resume`; the relay's status, its web page of the channel and new subscribers' joins, without the history, are unchanged. On `/resume`, the relay delivers the posts received after it. The relay tells the owners of each change, and the owners' apps show the notice. While delivery is suspended, the relay tells it again to an owner whose post it does not deliver; the app shows a notice only when the state changes. |
| R14 (U6) | `/leave`: the relay leaves the channel and refuses its later invitations; `/allow`: the relay lifts the refusal. `/delete` is accepted in every state: the relay leaves the channel, deletes its messages and files, and lifts the refusal; it keeps the record of the left channel. Then the owner can add the relay again while the channel link is valid. |
| R15 (U7) | `--operators-group-create`: a relay without the group creates it, as its owner, with the command menu; it prints a one-time link for the first owner and deletes the link 10 minutes after the start. A relay with the group prints a new one-time link; a relay that joined the group as a member gets an error, as only admins and owners create group links. `--operators-group-join LINK`: the relay joins the group as a member. A relay removed from its group, or whose group was deleted, creates or joins another one with these options. `--operators-group-delete`: the relay leaves the group and deletes its own copy; the group stays for the team and the other relays. |
| R16 (U7) | The command menu has `/suspend`, `/resume`, `/leave`, `/allow`, `/delete`, `/notice`. The person who joins first by the one-time link gets the owner role; the team is invited from the app. |
| R17 (U8) | The owner's app counts a relay that suspended delivery as not delivering, as a removed or failed relay. While every relay of the channel has suspended delivery, the app shows the texts of section 2 and blocks posting; while any relay delivers, the owner posts as before and sees the notices. |
| R18 (U9) | `/notice ‹link› ‹text›`: each relay of the operator that serves the channel sends the text to its owners, and their apps show the text as a message of the relay (section 2). |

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

Replies (R11 to R14, R18); ‹name› is the name of the channel:

| Command | Reply |
|---|---|
| `/suspend` | `Delivery suspended: ‹name›` and, on the next line, `/'resume ‹link›'edit` |
| `/resume` | `Delivery resumed: ‹name›` and, on the next line, `/'suspend ‹link›'edit` |
| `/leave` | `Left: ‹name›. Invitations to it will be refused.` and, on the next line, `/'allow ‹link›'edit` |
| `/allow` | `Allowed: ‹name›. Invitations to it will be accepted.` |
| `/delete` | `Left and deleted: ‹name›. The owner can add this relay again while the channel link works.` |
| `/notice` | `Notice sent: ‹name›` |
| a command for a channel that the relay does not have, or a message that is not a command | none |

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

| Option | Text |
|---|---|
| `--operators-group-create` | `Operators' group link, for the first owner, valid for 10 minutes:` and the link |
| `--operators-group-join` | `Joining the operators' group` |
| `--operators-group-delete` | `Operators' group deleted` |
| `--relay` without an operators' group and without `--reports-file` | `A relay needs an operators' group or a reports file: use --operators-group-create, --operators-group-join LINK or --reports-file FILE`, and the relay exits |
| `--reports-file FILE` that the relay cannot open for appending | `Error opening the reports file FILE: ‹error›`, and the relay exits |

## 4. System design

```mermaid
flowchart LR
  S["Subscriber's app"] -- "x.grp.relay.report" --> R1["Relay 1, operator A"]
  S -- "x.grp.relay.report" --> R2["Relay 2, operator A"]
  S -- "x.grp.relay.report" --> R3["Relay 3, operator B"]
  R1 -- "receipt, x.grp.relay.report.ok" --> S
  R1 -- "post" --> GA["Operators' group of A"]
  R2 -. "post when GA lacks it" .-> GA
  R3 -- "post" --> GB["Operators' group of B"]
  R3 -- "one JSON line" --> F3["Reports file of relay 3"]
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
  active --> inactive: /delete
  rejected --> inactive: /delete
  inactive --> inactive: /delete
```

## 5. Core types

New types, and the constructors added to `ChatMsgEvent` and `ChatResponse` (part 3, section 1):

```haskell
data ReportsFileRecord = ReportsFileRecord
  { ts :: UTCTime,
    reason :: ReportReason,
    text :: Text,
    channel :: GroupProfile,
    reporter :: Profile
  }

data ChatRelayNotice
  = CRNSuspended
  | CRNResumed
  | CRNText {text :: Text}
  | CRNUnknown {tag :: Text, json :: J.Object}

XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
XGrpRelayReportOk :: SharedMsgId -> ChatMsgEvent 'Json
XGrpRelayNotice :: ChatRelayNotice -> ChatMsgEvent 'Json

-- the stored report of a public group; Nothing before a report
CRPublicGroupReport {user :: User, groupInfo :: GroupInfo, report :: Maybe PublicGroupReport}
```
