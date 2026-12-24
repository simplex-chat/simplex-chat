# Channel reports to chat relay operators: decisions

The user's decisions.

## Scope

### D1. A whole channel is reported
- Decision: a subscriber reports a channel as a whole to the operators of its relays.
  Each operator receives the report once, in a group of the operator's relays,
  and acts on the channel by commands there.
  Reports of single messages, and message links in a report, are left for later work.
- Place: conversation, 2026-12-24
- Shapes: R1 to R16

## Subscriber's app

### D2. The report row
- Decision: the subscriber's channel info shows "Report channel to operators" right after "Chat relays",
  in default colors, with the flag icon of message reports,
  when one or more relays of the channel take reports.
- Place: conversation, 2026-12-24
- Shapes: R1

### D3. The report screen
- Decision: a single screen with the reasons "Spam", "Content" and "Other", the field "Your report",
  the footer "The report is sent to chat relay operators." and "Send", active once a reason is selected.
- Place: conversation, 2026-12-24
- Shapes: R2

### D4. The state after a report
- Decision: the app shows the row as "You reported this channel", with a chevron on iOS;
  a tap on it opens a standard view with the reason, the time, each relay with its ticks,
  and the legend of the ticks as its footer.
- Place: conversation, 2026-12-24
- Shapes: R4

### D5. One report per channel
- Decision: the app keeps one report per channel; "Report again" is offered only when no relay shows ✓✓
  24 hours after the report, with the footer "No relay received the report in 24 hours.".
- Place: conversation, 2026-12-24
- Shapes: R6

## Protocol

### D6. A message of its own
- Decision: the report is the new message `x.grp.relay.report` with a reason and a text,
  sent only to relays whose chat version supports it.
- Place: conversation, 2026-12-24
- Shapes: R3

### D7. The ticks
- Decision: ✓ for the acceptance by the subscriber's server; ✓✓ for the relay's delivery receipt,
  which a relay always sends for a report; blue ✓✓ for `x.grp.relay.report.ok`,
  sent by the relay once its operators' group has the report. Relays send no text in reply.
- Place: conversation, 2026-12-24
- Shapes: R5

### D8. The recipients
- Decision: each relay of the channel that the subscriber is connected to and that takes reports
  receives the report; operators act independently of each other.
- Place: conversation, 2026-12-24
- Shapes: R3

### D9. The limit on a relay
- Decision: a relay accepts one report for each pair of channel and reporter's member ID,
  and another one 12 hours after the previous; the app's limit of D5 is 24 hours.
- Place: conversation, 2026-12-24
- Shapes: R8

## Operators

### D10. The operators' group
- Decision: the relay options `--operators-group-create`, `--operators-group-join LINK` and `--operators-group-delete`.
  On creation, the relay becomes the owner and sets the command menu `/stop`, `/resume`, `/leave`, `/allow`, `/delete`;
  the relay prints a one-time link for the first owner and deletes it 10 minutes after the start;
  with an existing group, the option prints a new one-time link.
  Joining makes the relay a member. A relay in the group takes reports at each start, with no option;
  a relay outside a group takes no reports, and no report is offered for its channels.
  The person who joins first by the one-time link gets the owner role and adds the team from the app.
- Place: conversation, 2026-12-24
- Shapes: R7, R15, R16

### D11. One post per operator
- Decision: relays are ordered by the sorted keys of the relay links in the channel link,
  and each relay records the order whenever it reads the link data.
  The relay at place k waits 10 s × k and posts unless the group has a post with the same channel, reporter and reason.
- Place: conversation, 2026-12-24
- Shapes: R9

### D12. The post
- Decision: the channel's name in bold with its full name in parentheses, its short description,
  its welcome message and its link; the reason with the text; the reporter's name in bold with the full name
  in parentheses and the profile's address link; then `/stop` with the channel ID and the quoted name.
  Absent fields are omitted.
- Place: conversation, 2026-12-24
- Shapes: R10

### D13. Stop and resume
- Decision: each relay of the operator that serves the channel runs `/stop` and `/resume` and replies.
  The channel ID in commands is the first 12 characters of the channel's public ID, 72 bits.
- Place: conversation, 2026-12-24
- Shapes: R11

### D14. A changed name
- Decision: when the name in a command differs from the current one, the relay does nothing
  and replies with the command for the current name and `confirm`; with `confirm`, it acts whatever the name.
- Place: conversation, 2026-12-24
- Shapes: R12

### D15. The stop event
- Decision: after `/stop`, the relay informs the owners and the subscribers,
  whose apps show "‹relay name› stopped delivering this channel."
- Place: conversation, 2026-12-24
- Shapes: R13

### D16. Leave, allow, delete
- Decision: on `/leave`, the relay leaves the channel and refuses later invitations; on `/allow`, it lifts the refusal.
  `/delete` is accepted in every state: the relay leaves, removes the channel's messages, files and record,
  after which the owner can invite the relay again while the channel link is valid.
  The replies are the texts of part 1.
- Place: conversation, 2026-12-24
- Shapes: R14
