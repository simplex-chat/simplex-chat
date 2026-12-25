# Channel reports to chat relay operators

Part 1 of the plan, for people.
Specification: [3-spec.md](3-spec.md). Open questions: [questions.md](questions.md).

## 1. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A channel subscriber | Reports the channel to the operators of its chat relays, with a reason and an optional text |
| U2 | A subscriber who reported a channel | Sees, for each relay, whether the report was sent, received and passed to its operators |
| U3 | A subscriber whose report no relay received in 24 hours | Reports the channel again |
| U4 | A relay operator | Receives each report once per operator, in the operators' group of their relays |
| U5 | A relay operator | Stops and resumes the delivery of a channel by all their relays that serve it |
| U6 | A relay operator | Leaves a channel and refuses its invitations, allows them again, or deletes the channel from a relay |
| U7 | A relay operator | Creates the operators' group from a relay, joins more relays to it and invites the team |
| U8 | Channel owners and subscribers | See that a relay stopped delivering the channel |

## 2. Product surface

Subscriber's app:

| Where | Text |
|---|---|
| Channel info, last section, after "Chat relays" | "Report channel to operators", with the flag icon of message reports |
| The same row after a report | "You reported this channel", with a chevron on iOS |
| Report screen, title | "Report channel to operators" |
| Report screen, reasons | "Spam", "Content", "Other" |
| Report screen, text field | "Your report" |
| Report screen, footer | "The report is sent to chat relay operators." |
| Report screen, button | "Send" |
| Report view, title | "You reported this channel" |
| Report view, first row | ‹reason› · ‹date and time› |
| Report view, relay rows | ‹relay name›, then ✓, ✓✓ or blue ✓✓ |
| Report view, footer | "✓ sent · ✓✓ received by the relay · blue ✓✓ sent to its operators" |
| Report view, R6 | footer "No relay received the report in 24 hours.", button "Report again" |

Channel, for owners and subscribers: the event "‹relay name› stopped delivering this channel."

Operators' group: the post of R10, the replies of R11 to R14 and the command menu of R16.

Relay command line: the options of R15.

## 3. Principles and rules

Subscriber's app:

| | Rule |
|---|---|
| R1 (U1) | A subscriber sees the row "Report channel to operators", in default colors, when one or more relays of the channel are preset relays of SimpleX Chat with a chat version that supports reports (Q8). |
| R2 (U1) | The report screen shows the reasons, the optional text and "Send"; "Send" is enabled after a reason is selected. |
| R3 (U1) | The app sends one message `x.grp.relay.report` to each relay of the channel that is a preset relay of SimpleX Chat (Q8), has a chat version that supports the message, and has a connection with the subscriber. |
| R4 (U2) | After the report is sent, the app shows the row as "You reported this channel"; a tap on it opens a standard view with the reason, the time and the status of each relay. |
| R5 (U2) | ✓: the subscriber's server accepted the report for the relay. ✓✓: the relay's delivery receipt was received; a relay sends it for every report. Blue ✓✓: the relay sent `x.grp.relay.report.ok`, once its operators' group has the post of the report. Relays send no reply text. |
| R6 (U3) | The app keeps one report per channel. The button "Report again" is shown from 24 hours after the report while no relay has ✓✓. |

Relay:

| | Rule |
|---|---|
| R7 (U4, U7) | A relay that is a member of an operators' group takes reports at every start, with no option; a relay outside such a group sends the receipt of a report and nothing else. |
| R8 (U4) | From one member ID in a channel, a relay accepts a report, and the next report no earlier than 12 hours after the accepted one. |
| R9 (U4) | The relays of a channel are ordered by the sorted keys of the relay links in the channel link; a relay records the order at each read of the link data. The relay at place k, counted from 0, waits 10 s × k after it accepts a report, then posts it, unless its operators' group already has a post with the same channel, reporter and reason. |
| R10 (U4) | The post is the template below. A line, or a part of a line, whose field is absent is left out. |
| R11 (U5) | Commands: `/stop ID:'Name'`, `/resume ID:'Name'`, `/leave ID:'Name'`, `/allow ID:'Name'`, `/delete ID:'Name'`. ID is the first 12 characters of the channel's public ID, 72 bits. Each relay of the operator that serves the channel runs the command and replies; `/resume` restarts the delivery on each of them. |
| R12 (U5) | A relay runs a command when Name is the current name of the channel, or when ` confirm` is at the end of the command. Otherwise it replies with the current name and the command with ` confirm`. |
| R13 (U5, U8) | On `/stop`, the relay sends the notice `x.grp.relay.notice` of the type `stopped` to the owners and subscribers of the channel; their apps show "‹relay name› stopped delivering this channel." Apps show a notice of a type they do not know as an item with the text of Q7. |
| R14 (U6) | `/leave`: the relay leaves the channel and refuses its later invitations; `/allow`: the relay lifts the refusal. `/delete` is accepted in every state: the relay leaves the channel and deletes its messages, its files and its record of the channel; then the owner can add the relay again while the channel link is valid. |
| R15 (U7) | `--operators-group-create`: a relay without the group creates it, as its owner, with the command menu; it prints a one-time link for the first owner and deletes the link 10 minutes after the start. A relay with the group prints a new one-time link; a relay that joined the group as a member gets an error, as only admins and owners create group links. `--operators-group-join LINK`: the relay joins the group as a member. `--operators-group-delete`: the relay deletes the group. |
| R16 (U7) | The command menu has `/stop`, `/resume`, `/leave`, `/allow`, `/delete`. The person who joins first by the one-time link gets the owner role; the team is invited from the app. |

The post (R10):

```
*‹channel name›* (‹channel full name›)
‹channel short description›
‹channel welcome message›
‹channel link›

‹reason›: ‹text›
*‹reporter name›* (‹reporter full name›) ‹reporter address link›

/stop ‹ID›:'‹channel name›'
```

Replies (R11 to R14); ‹name› is the current name of the channel:

| Command | Reply |
|---|---|
| `/stop` | `Delivery stopped: ‹name›` and, on the next line, `/resume ‹ID›:'‹name›'` |
| `/leave` | `Left: ‹name›. Invitations to it will be refused.` and, on the next line, `/allow ‹ID›:'‹name›'` |
| `/delete` | `Left and deleted: ‹name›. The owner can add this relay again while the channel link works.` |
| any, with another name | `The channel is now named '‹name›'.` and, on the next line, `/‹command› ‹ID›:'‹name›' confirm` |
| `/resume`, `/allow` | [questions.md](questions.md), Q7 |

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
  GA -- "/stop, /resume, /leave, /allow, /delete" --> R1
  GA -- "commands" --> R2
  R1 -- "x.grp.relay.notice" --> M["Channel owners and subscribers"]
```

The own status of a relay in a channel; `stopped` is new, and `/resume` restores the status before `/stop`:

```mermaid
stateDiagram-v2
  accepted --> stopped: /stop
  acknowledged_roster --> stopped: /stop
  active --> stopped: /stop
  stopped --> accepted: /resume
  stopped --> acknowledged_roster: /resume
  stopped --> active: /resume
  active --> rejected: /leave
  stopped --> rejected: /leave
  rejected --> inactive: /allow
  active --> [*]: /delete
  stopped --> [*]: /delete
  rejected --> [*]: /delete
  inactive --> [*]: /delete
```

## 5. Core types

```haskell
data RelayCapabilities = RelayCapabilities
  { webDomain :: Maybe Text,
    reports :: BoolDef
  }

data ChatRelayNotice
  = CRNStopped
  | CRNUnknown {tag :: Text, json :: J.Object}

XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
XGrpRelayReportOk :: SharedMsgId -> ChatMsgEvent 'Json
XGrpRelayNotice :: ChatRelayNotice -> ChatMsgEvent 'Json

-- the stored report of a public group; Nothing before a report
CRPublicGroupReport {user :: User, groupInfo :: GroupInfo, report :: Maybe PublicGroupReport}
```
