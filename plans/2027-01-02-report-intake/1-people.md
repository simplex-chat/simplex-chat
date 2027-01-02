# Reports about group and channel links from the apps

## Problem

A person who finds illegal content in a public group or channel reports its links to the server operators from
the app. When an operator's server has no report page, or the report to it fails, the report is lost. For groups on
servers outside the preset operators, the person may also want SimpleX Chat to know. Today such reports reach the
support team only as messages written by hand in the support chat, and nothing shows which of them are still
waiting for the team.

## User stories

- U1. A person whose report to an operator failed, or whose group is on a server without a report page, sends the
  report to SimpleX Chat from the same alert in the app, and sees that it was received.
- U2. A person reporting a group on a server outside the preset operators also sends the report to SimpleX Chat, from
  the same form, and sees that it was received.
- U3. The support team sees each report in the team group of the support bot as one message: the links with the
  state of each, the group's information once, the operator's answer for each server, the reason and the comment,
  and acts on it with the bot's commands by reply.
- U4. Withdrawn with D6: reports are not grouped.
- U5. During a flood of reports, the support team sees the first 50 reports of the day as messages and the rest
  listed in the pending message, and the bot's log holds every report.
- U6. The support team sees which reports are still pending: a report stays pending, listed at the bottom of the
  chat, until a member of the team marks it processed with a checkmark.

## Product surface

The change appears in the team group of the support bot, the bot behind the "Ask SimpleX Team" address, as
messages sent by the bot: one message per report, with the important priority, and one message listing the pending
reports, kept at the bottom of the chat. The bot's cards of customer conversations keep their place in the same
group; their priorities change with D17. The app's side is planned in `plans/2027-01-02-report-to-operator/`.

![A report with four links on two servers, a processed report, and the pending list](images/1-01-report-message.svg)

## Flows

U1 and U2, in the app (the app plan): the report form is filled, one report per server is sent to the operators or
fails, and the report to SimpleX Chat is sent with every link and every server's answer, as a service request to
the support bot's address. The app shows "Report sent to SimpleX Chat." when the bot's answer arrives.

U3, in the bot: the report is received, checked and answered; the bot reads every link from its server and notes
each link's state; for the main link, the first link that answers with a group profile, it keeps the group's name
and the other information the `/info` command shows, without the image; one message is posted to the team group
with the important priority; the pending list is updated as new at the bottom of the chat with the report added.

U6: a member of the team puts a checkmark on the report's message; the bot updates the pending list as new without
it. When the list is empty, the bot deletes the list message.

U5: above 50 reports posted in 24 hours, a report is written to the log and listed in the pending message in place
of a message of its own; a checkmark on the pending message clears those entries.

## Principles and rules

- R1 (U1, U2; D2, D3, D10). A report reaches the bot as a service request over a one-time connection through the
  person's own servers, to the bot's existing address, and is answered on that connection; the connection is
  removed on both sides after the answer.
- R2 (U1, U2; D11). A report about links on any servers is accepted. The message names no server beside a link:
  the link shows it. The block hint is a line of the blockmedia bot, a different bot: after "Joined" a group whose
  link is on one of SimpleX Chat's own servers, it sends the ready command `//notice <id>:<name>`, which a team
  member sends back to block the link with a week's notice; the report message has no such line.
- R3 (U3; D5, D7, D8, D18). A report in the team group is one message: the links as they are, each with its state,
  and with its group's name when it differs from the main link's; the main link's group information once; the
  operator's answer for each server; the reason; the comment. Nothing else.
- R4. Withdrawn with D6.
- R5 (U5; D14). Above 50 reports posted in 24 hours, a report is written to the bot's log and listed in the
  pending message in place of a message of its own. The limit is an option of the bot, 50 by default.
- R6 (U1, U2; D2). A report with an unsupported version, an invalid link, more links than the server form accepts,
  a server answer about a link outside the report, or a comment over the server form's limit is answered with an
  error and is not posted.
- R7 (U3; D2). The support team reviews the reports. The team acts on a report with the bot's commands in the team
  group as today, and with the links themselves.
- R8 (U3; D5). The comment is shown as code, so that a link in it is shown as text.
- R9. Withdrawn with D10: the address keeps serving customers as today.
- R10 (U3; D13). The bot reads every link and shows each link's state. For the main link, the first link that
  answers with a group profile, it shows the group's name, full name, short description and welcome message, as the
  `/info` command shows them, without the image. The bot runs no triage on reports.
- R11 (U6; D9, D16). A posted report is pending until a member of the support team puts a checkmark on its message.
  The bot keeps one message listing the pending reports; whenever the list changes, the message is updated as new,
  so that it is last in the chat and unread; it is deleted when the list is empty.
- R12 (U6; D9). The pending reports are kept across restarts of the bot.
- R13 (U3; D17). A report message is sent with the important priority; the pending list is updated silently.
- R14 (D17). The bot's cards: a new card is sent with the normal priority, a card update is a silent update as new
  in place of a deletion and a new message, and a `/team` escalation updates the card at once with the important
  priority.

## System design

```mermaid
flowchart LR
  App["SimpleX app"]
  UserSrv[("Person's SMP servers")]
  BotSrv[("Bot's SMP server: the team address")]
  Bot["Support bot"]
  LinkSrv[("Servers of the links")]
  Group["Team group"]
  Team["Support team"]
  App -- "report, one-time connection" --> UserSrv --> BotSrv --> Bot
  Bot -- "accepted or error, reply queue" --> UserSrv --> App
  Bot -. "link data" .-> LinkSrv
  Bot -- "report messages, pending list updated as new, cards" --> Group --> Team
  Team -- "checkmark; /join and the links" --> Group --> Bot
```

The state of a report:

```mermaid
stateDiagram-v2
  [*] --> Received
  Received --> Rejected: invalid version, links, answers or comment
  Received --> Accepted: valid
  Accepted --> Posted: under the daily limit, as a message, in the pending list
  Accepted --> Listed: over the daily limit, in the log and the pending list only
  Posted --> Processed: a checkmark on the report's message
  Listed --> Processed: a checkmark on the pending message
  Rejected --> [*]
  Processed --> [*]
```

## Core types

The report, sent by the app as the request of a service call, and the bot's answer. The format is defined by the
app plan (`plans/2027-01-02-report-to-operator/3-spec.md`, section 4), which adds it to
`docs/protocol/link-reports.md`:

```json
{
  "version": 1,
  "request": {
    "type": "reportLinks",
    "links": ["https://smp12.simplex.im/g#...", "https://smp12.simplex.im/g#...", "https://smp.example.org/g#..."],
    "reason": "content",
    "comment": "Posts illegal files daily",
    "operatorReports": [
      {"host": "smp12.simplex.im", "links": ["https://smp12.simplex.im/g#...", "https://smp12.simplex.im/g#..."],
       "result": {"type": "failed", "status": 429, "text": "Too many reports were sent from your network"}},
      {"host": "smp.example.org", "links": ["https://smp.example.org/g#..."],
       "result": {"type": "answered", "answers": [{"link": "https://smp.example.org/g#...", "answer": "accepted"}]}}
    ],
    "appVersion": "6.5.1"
  }
}
```

```json
{"type": "accepted"}
```

`reason` is `spam` or `content`, and is absent for "other". Each server's `result` is one of `sent`; `answered`
with one answer per link, `accepted`, `blocked` with the operator's reason when known, `notHosted` or `busy`;
`failed` with the HTTP status and the page's text; `noResponse`; `noReportPage`; `notSent`. An error answer is
`{"type": "error", "code": "badRequest"}` or `{"type": "error", "code": "unsupportedVersion"}`.
