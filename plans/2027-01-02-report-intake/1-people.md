# Reports about group and channel links from the apps

## Problem

A person reports the links of a public group or channel, or a contact's address, to the server operators from the
app. When an operator's server has no report page, or the report to it fails, the report is lost. For links on
servers outside the preset operators, the person may also want SimpleX Chat to know. Today such reports reach the
support team only as messages written by hand in the support chat, and nothing shows which of them are still
waiting for the team.

## User stories

- U1. A person whose report to an operator failed, or whose group is on a server without a report page, sends the
  report to SimpleX Chat from the same alert in the app, and sees that it was received.
- U2. A person reporting a group on a server outside the preset operators also sends the report to SimpleX Chat, from
  the same form, and sees that it was received.
- U3. The support team sees each report in the team group of the support bot as one message: the link reported
  and the other links with the state of each, the content of the link once with its SimpleX name, the result of
  each report sent to a server, the reason and the comment.
- U5. During a flood of reports, the support team sees the first 50 reports of the day as messages; the bot's log
  holds every report.
- U6. The support team sees which reports are still pending: a report's message comes back to the bottom of the
  chat as new, unchanged, until a member of the team marks it processed with a checkmark.

## Product surface

The change appears in the team group of the support bot, the bot behind the "Ask SimpleX Team" address, as
messages sent by the bot: one message per report, with the important priority. The bot's cards of customer
conversations keep their place in the same group; their priorities change with D17. The app's side is planned in
`plans/2027-01-02-report-to-operator/`.

![A report, a processed report, and a pending report shown again as new](images/1-01-report-message.svg)

## Flows

U1 and U2, in the app (the app plan): the report form is filled, one report per server is sent to the operators or
fails, and the report to SimpleX Chat is sent with the link reported, the content it led to and the result of
each report to a server, as a service request to the support bot's address. The app shows the app plan's alerts
for the bot's answer.

U3, in the bot: the report is received, checked and answered; the bot reads every short link of the report from
its server and takes a full link's state from its own database, and notes each link's state; one message is posted
to the team group with the important priority: the links with their states, the report's content without an
image, and the result of each report sent to a server.

U5: above 50 reports posted in 24 hours, a report is written to the log and nothing is posted.

U6: while a report's message has no checkmark, the bot updates it as new once per period, with its content
unchanged, so that it is last in the chat and unread again. A member of the team puts a checkmark on it, and the
updates stop.

## Principles and rules

- R1 (U1, U2; D2, D3, D10). A report reaches the bot as a service request over a one-time connection through the
  person's own servers, to the bot's existing address, and is answered on that connection; the connection is
  removed on both sides after the answer.
- R2 (U1, U2; D11, D19). A report about links on any servers is accepted. A host is shown as the app sent it, on
  the line of its results.
- R3 (U3; D5, D8, D18, D19, D25). A report in the team group is one message: the link reported and the other
  links of the report as they are, each with its state, and with its group's name when it differs from the
  report's content name; the report's content once, with its SimpleX name and verification when it has one; one
  line per report sent to a server, with the host and each link's number with its result; the reason; the
  comment. Nothing else.
- R5 (U5; D14). Above 50 reports posted in 24 hours, a report is written to the bot's log and nothing is posted.
  The limit is an option of the bot, 50 by default.
- R6 (U1, U2; D2, D19, D24). A report that fails the checks of its link, content and results, one with more than 5
  server entries, one with a post of more links than the server form accepts, or one with a comment over the
  server form's limit is answered with an error and is not posted.
- R7 (U3; D2). The support team reviews the reports; the bot adds no command for them.
- R8 (U3; D5). The comment is shown as code, so that a link in it is shown as text.
- R10 (U3; D13, D19, D25). The bot reads every link of the report and shows each link's state. The information
  shown is the report's content: name, SimpleX name with its verification, full name, short description and
  welcome message, without an image. The bot runs no triage on reports.
- R11 (U6; D9, D16, D21). A posted report is pending until a member of the support team puts a checkmark on its
  message. Once per period, the bot updates every pending report's message as new, with its content unchanged and
  its priority kept, so that it is last in the chat and unread; the period is an option of the bot, 24 hours by
  default.
- R12 (U6; D9). The pending reports are kept across restarts of the bot: their messages and the time of their last
  update.
- R13 (U3; D17). A report message is sent with the important priority.
- R14 (D17). The bot's cards: a new card is sent with the normal priority, a card update is a silent update as new
  in place of a deletion and a new message, and a `/team` escalation updates the card at once with the important
  priority.
- R15 (D23). The bot receives reports only when started with the option `--receive-link-reports`; without it, the
  bot runs as today, and its core drops a report request without a reply, so that the app's request times out.
- R16 (D20). The bot reaches the servers of the links, and every other server, through the network settings of
  the simplex-chat CLI's options given to it: the SOCKS proxy and its mode, the private routing mode and its
  fallback.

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
  Bot -- "report messages, updated as new once per period; cards" --> Group --> Team
  Team -- "checkmark" --> Group --> Bot
```

The state of a report:

```mermaid
stateDiagram-v2
  [*] --> Received
  Received --> Rejected: invalid link, content, results or comment
  Received --> Accepted: valid
  Accepted --> Posted: under the daily limit, as a message
  Accepted --> Logged: over the daily limit, in the log only
  Posted --> Posted: once per period, updated as new
  Posted --> Processed: a checkmark on the message
  Rejected --> [*]
  Logged --> [*]
  Processed --> [*]
```

## Core types

The report, sent by the app as the data of a service request, and the bot's answer. The type is declared once in
the core by the app plan (`plans/2027-01-02-report-to-operator/3-spec.md`, section 1) and reaches the bot through
the generated client types:

```json
{
  "link": "<link the group was joined through>",
  "content": {
    "displayName": "<name>",
    "fullName": "<full name>",
    "shortDescr": "<short description>",
    "description": "<description>",
    "domainClaim": {"domain": "<simplex name>", "proof": "<proof>"},
    "domainVerified": "<failed | verified | moved>"
  },
  "serverReports": [
    {"host": "<host A>", "links": ["<link the group was joined through>", "<link 2>"],
     "result": {"type": "failed", "status": "<HTTP status>"}},
    {"host": "<host B>", "links": ["<link 3>"],
     "result": {"type": "answered", "results": [{"type": "blocked", "reason": "<spam | content>"}]}}
  ],
  "reason": "<spam | content, absent for other>",
  "comment": "<comment>"
}
```

```json
{"type": "accepted"}
```

`link` is the link the group was joined through, or a contact's or business chat's address. `content` is what the
link led to, without an image, with the SimpleX name's claim and the app's verification of it when the link has
one; its short description and description may hold further links. `serverReports` has one entry per post to a
host, at most 5 servers; an entry holds the links of the post and its `result`:
`answered`, with one result per link, `accepted`, `blocked` with the operator's reason, `spam` or `content`,
`notHosted` or `busy`; `noReportPage`; `failed`, with the HTTP status when the server answered; or `notSent`.
`reason` and `comment` are the report form's. An error answer is `{"type": "error", "code": "badRequest"}`.
