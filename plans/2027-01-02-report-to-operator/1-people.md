# Report a group, channel or contact to its server operator

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)
- Specification: [3-spec.md](3-spec.md)

## 1. Problem

A person cannot report a public group, a channel or a contact's address to the operators of its servers from the
app. Each server operator has a report page, but the person has to find it, copy the link and open the page in
a browser.

## 2. User stories

- U1. A member of a group, or a subscriber of a channel, joined through a link: reports the group or channel to
  the operators of the servers that host its links, the link joined through and the links in the group's
  description, from the group's information, without a browser or a support chat.
- U2. The same person, when a server has no report page or does not take the report: reports the links to
  SimpleX Chat privately, through the SimpleX network.
- U3. The same person, when a server belongs to no preset operator: sends the report to SimpleX Chat as well
  as to the operators, unless they turn it off, and SimpleX Chat learns what each server answered.
- U4. The same person, after sending: sees what the server answered, or how many servers took the report.
- U5. A person who routes the app through a SOCKS proxy or Tor: the report reaches the operators through that
  proxy, on every platform.
- U6. SimpleX Chat's team, in its support group: sees one message per report, with the link reported, what the
  link led to, each server's answer to each link, the reason and the comment (the support bot plan shows it).
- U7. A person who reported a group, channel or contact, later: opens "Your report" from the chat's information
  and sees the reason, the time, the comment and what each server and SimpleX Chat answered; the chat cannot be
  reported a second time.
- U8. The same person, when a server or SimpleX Chat did not take the report: sends the report again to those
  alone.
- U9. A person in a chat with a contact connected through an address or whose profile holds one, or in a
  business chat: reports the address to the operator of its server, as for a group.

## 3. Product surface

### 3.1 The information views today

The first section of a group's information view holds the rows that concern the group as a whole. Admins see
"Create group link" or "Group link"; moderators see "Chats with members" and "Member reports"; members and
observers see "Chat with admins" when the group's member support is on, as does any member with a support chat;
otherwise nothing. A channel shows "Channel link" or the link's QR code, "Owners & subscribers" or "Owners",
"Chats with members" and "Chat with admins" under the same conditions. A business chat hides the link rows.

![Today: the first section on iOS (admin) and desktop (member)](images/1-01-group-info-today.svg)

A contact's information view holds, in order, the sections of preferences, of message deletion, of encryption,
of the contact's address when the profile holds one, of the servers, and of "Clear chat" and "Delete contact".

### 3.2 The report row

A group's or channel's view gets one row, "Report group" or "Report channel", as the last row of that section
(D12), when the app knows the link the person joined through, or the description has address, group or channel
links (D11). A business chat's view gets "Report contact" in the same place (D26). Once the chat is reported, the
row reads "Your report" and opens the report view of 3.5 (D23).

![The information view with the report row](images/1-02-group-info-report-row.svg)

A contact's view gets "Report contact" when the contact was connected through an address or the profile holds
one (D26), as the first row of the last section (Q23), and "Your report" after a report.

![The contact's information view with the report row](images/1-07-contact-info-report-row.svg)

### 3.3 The form

The row opens a form, as "Group link" does, that asks what the server's page asks (D2):
- "Report to servers": the links reported, one row each: for a group or channel, the link joined through and the
  links of its description, all of them (D9), the links of one server in one post (D8), at most five servers
  (D31); for a contact or business chat, the address (D26).
- "Reason": a drop-down with "Spam", "Content" and "Other" (D18). Nothing is chosen at first, and "Send report"
  stays disabled until a reason is.
- "Comment": a text field of up to 1000 characters, the page's limit, with a red footer when it is longer.
- "Also report to SimpleX Chat": a switch, on by default (D10), absent when every link is on a preset
  operator's server (D16).
- "Send report".

![The report form](images/1-03-report-form.svg)

### 3.4 The answers

One alert ends the report (D13):
- one server: its answer: "Report sent", "Link already blocked", "Link not found", or, for a server that did not
  take the report, "Error sending report" with the page's text, or with the proxy the server needs (D24);
- several servers: "Report sent" with the number of servers that took it, or "Error sending report" with how many
  of them did.

"Error sending report" offers the report to SimpleX Chat with the text of D5 and the buttons "Report" and
"Cancel" (D5, D15), unless the report went to SimpleX Chat already. When it went, the alert ends with "and to
SimpleX Chat."; when the send failed, with "Not sent to SimpleX Chat:" and the error.

![The fallback alert](images/1-04-fallback-alert.svg)

![Outcomes](images/1-05-outcomes.svg)

### 3.5 Your report

The app keeps one report per chat, with the servers' answers, and shows it under "Your report" (D23, D30):
- the reason and the time of the report, and the comment when there is one;
- "Report to servers": the links, one row each, with the server's answer: "sent", "already blocked", "not found",
  "not accepted now", "no report page", "failed" or "not sent";
- "Report to SimpleX Chat", with "sent" or "not sent", when the report was to go there: the switch was on, or
  the person chose "Report" in the alert;
- "Report again", when a server or SimpleX Chat did not take the report: the report goes once more to those
  alone, with the same alerts as the first time, and the view shows the new answers. A server that took the
  report is not asked again, and SimpleX Chat receives each report once (D27). A link not sent for want of a
  proxy goes once a proxy is set. A server's page takes one report from an address in five minutes, and three
  a day: "Report again" to the same server within five minutes is refused and shown as a failure.

![Your report](images/1-06-your-report.svg)

## 4. Flows

The screens of each story in order; the UI's steps and the core's steps apart.

U1, U4, U9: the report to the servers.

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant S as Servers
  P->>U: opens Report group, Report channel or Report contact, fills the form, taps Send report
  U->>C: report the chat: reason, comment, SimpleX Chat off
  loop each server, one post with its links
    C->>S: POST /report, via the SOCKS proxy when one is set
    S-->>C: the page with the answers
  end
  Note over C: a server reachable only via Tor, without a proxy: not sent, no post
  Note over C: the report stored with the chat: link, content, answers, reason, comment
  C-->>U: the stored report
  U->>P: the alert of 3.4
  Note over U: the row reads Your report
```

U2: the fallback, when a server did not take the report and the switch is off.

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant B as Support bot
  Note over C: the posts of U1 and the store, SimpleX Chat off, a server did not take the report
  U->>P: alert Error sending report, with Report and Cancel
  alt Report
    U->>C: send the stored report, SimpleX Chat on from now
    C->>B: service request, one-time connection, private message routing
    B-->>C: accepted
    C-->>U: the stored report, sent
    U->>P: alert Report sent to SimpleX Chat
  else Cancel
    Note over U: nothing more
  end
  Note over U: the row reads Your report
```

U3: the switch "Also report to SimpleX Chat" on.

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant B as Support bot
  U->>C: report the chat: reason, comment, SimpleX Chat on
  Note over C: the posts of U1, whatever the answers, and the store
  C-->>U: the stored report
  U->>C: send the stored report
  C->>B: service request, one-time connection, private message routing
  B-->>C: accepted
  C-->>U: the stored report, sent
  U->>P: the alert of U1 or U2, ending with and to SimpleX Chat, without Report and Cancel
  Note over U: the row reads Your report
```

U7, U8: Your report and Report again.

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant S as Servers
  participant B as Support bot
  P->>U: opens Your report
  U->>C: load the stored report
  C-->>U: the stored report
  U->>P: reason, time, comment, each link's answer, SimpleX Chat sent or not
  P->>U: taps Report again
  U->>C: report the chat again
  loop each server that did not take the report
    C->>S: POST /report with its links
    S-->>C: the page with the answers
  end
  Note over C: the report stored with the new answers, SimpleX Chat as before
  C-->>U: the stored report
  opt SimpleX Chat on and not yet accepted
    U->>C: send the stored report
    C->>B: service request
    B-->>C: accepted
    C-->>U: the stored report, sent
  end
  U->>P: the alerts of U1 and U2, the view with the new answers
```

## 5. Principles and rules

- R1 (U1, U9; D1, D3, D8, D9, D11, D12, D26): the information view of a group or channel has the row "Report
  group" or "Report channel" as the last row of its first section, when the app knows the link the person joined
  through or the description has links, and no report was made; a business chat's view has "Report contact"
  there; a contact's view has "Report contact" when the contact was connected through an address or its profile
  holds one. The report's links are, for a group or channel, the joined-through link, in its short form when the
  app has it, and the address, group and channel links in the group's description, all of them sent to at most
  five servers (D31); for a contact or business chat, the address.
- R2 (U1; D1, D2, D8, D18): the form asks exactly what the server's page asks: the links, a reason among Spam,
  Content and Other, and a comment of up to 1000 characters. One button sends the links of each server in one
  post to `/report` of that server, as the page's form does, with no Origin header, up to the page's limit of
  links per report.
- R3 (U5; D1, D25, D34): each request is sent by the app's core, through its SOCKS proxy when one is set, and
  through Tor when the proxy is Tor, on every platform.
- R4 (U4; D1, D2, D8, D13, D14, D17): the answers are read from the servers' pages. With one server, the alert
  states its answer: sent, link already blocked, link not found on this server, too many reports, reports not
  accepted now. With several, the alert says how many servers took the report. A server that gives any other
  answer, or none, or has no report page, did not take the report. A server is "not sent" when it is reachable
  only via Tor and the app applies no SOCKS proxy, and so are a server's links beyond the page's limit, as
  further posts of their own; a server not sent did not take the report (D24).
- R5 (U2; D5, D15, D16, D28): when a server did not take the report, whichever operator runs it, the alert "Error
  sending report" shows the server's text when there is one and, unless the report went to SimpleX Chat already,
  offers the report to SimpleX Chat with the text "Report group link to SimpleX Chat privately. The request is
  sent as a message via one-time connection, using private message routing" ("channel link" for a channel,
  "contact address" for a contact or business chat). "Report" sends it; "Cancel" closes the form.
- R6 (U3; D4, D6, D10, D16): unless every link is on a preset operator's server, the form offers "Also report to
  SimpleX Chat", on by default. When it is on, the report goes to SimpleX Chat after the servers' answers,
  whatever they were.
- R7 (U2, U3, U6; D5, D6, D7, D14, D15, D20, D21, D22, D24, D29, D31): a report to SimpleX Chat is one message:
  the link reported, what the link led to (R11), for every server of the links its host, the links and that
  server's answer to each, "not found", "too many reports" and "not sent" included, and the reason and the
  comment of the form. It goes from the app's core to the support bot's address, a constant of the core, as a
  service request: a one-time connection, routed through the person's own servers.
- R8 (U1, U5; D1, D25, D34): the apps open no browser and no web view for the report, and send no cookies; each
  request is a plain form post from the app's core.
- R9 (U7; D23, D30): the core stores one report per group or contact with the chat: the time of the first send,
  the report as last sent, whether it was to go to SimpleX Chat and when SimpleX Chat accepted it. From then on
  the row reads "Your report" and opens the view of 3.5, which loads the report; the form is not offered again.
- R12 (U1, U5; D34): the request to a server's page is made by the core through an HTTP/1.1 client of the
  simplexmq library, over the core's transport with its SOCKS and Tor settings; the page's certificate is
  validated against a store of certificate authorities (Q25).
- R10 (U8; D23, D24): "Report again" is offered while a server's answer is "not accepted now", "no report page",
  "failed" or "not sent", or the report was to go to SimpleX Chat and was not accepted. It posts to those servers
  their links once more, replaces their answers, and sends the report to SimpleX Chat when it was not accepted;
  the alerts are those of R4 and R5 for this round.
- R11 (U6; D32, D33): what the link led to is the profile as the app holds it: the name, the full name, the
  short and the long description, the welcome message when the app has it, and the SimpleX name with whether the
  app verified it; no image.

## 6. System design

```mermaid
flowchart LR
  subgraph D["Person's device"]
    UI["App: chat information, report form, Your report"]
    C["Core: the chat and its stored report"]
  end
  C -- "HTTPS POST /report per server<br/>(via SOCKS proxy or Tor, when set)" --> GS["Each link's server: report page"]
  C -- "chat: links, profile, the report's flag (existing)" --> UI
  UI -- "report; report again; send it; load it" --> C
  C -- "service request, private message routing" --> US["Person's SMP servers"]
  US -- "forwarded" --> BS["SimpleX Chat's SMP server: bot's address"]
  BS --> B["Support bot"]
  B -- "one message per report" --> G["Support group"]
  GS -. "operator reviews on /admin" .-> O["Server operator"]
```

The core posts to each server through simplexmq's HTTP/1.1 client (D25, D34), stores the report with the chat,
loads it and sends it to SimpleX Chat; the UI shows the form, the alerts and the report.

## 7. Core types

One declaration in the core, encoded by the apps and read by the bot from the generated client types (D21, D22,
D29, D31 to D33), and the stored report, loaded by the apps (D23, D30):

```haskell
data LinkReport = LinkReport
  { link :: ConnLinkContact,
    content :: ReportedLinkContent,
    serverReports :: [ServerReport],
    reason :: Maybe BlockingReason,
    comment :: Text
  }

data ReportedLinkContent = ReportedLinkContent
  { displayName :: Text,
    fullName :: Text,
    shortDescr :: Maybe Text,
    description :: Maybe Text,
    message :: Maybe Text,
    domainClaim :: Maybe SimplexDomainClaim,
    domainVerified :: Maybe DomainVerification
  }

data ServerReport = ServerReport
  { host :: TransportHost,
    links :: NonEmpty ConnLinkContact,
    result :: ServerReportResult
  }

data ServerReportResult
  = SRAnswered {results :: NonEmpty ReportResponse}
  | SRNoReportPage
  | SRFailed {status :: Maybe Int}
  | SRNotSent

data StoredLinkReport = StoredLinkReport
  { reportedAt :: UTCTime,
    report :: LinkReport,
    toService :: Bool,
    serviceSentAt :: Maybe UTCTime
  }
```

`ConnLinkContact`, `TransportHost`, `BlockingReason`, `SimplexDomainClaim` and `DomainVerification` exist;
`ReportResponse` is the page's answer per link, accepted, blocked, not hosted or busy, which simplexmq declares.
The group and the contact get the flag `linkReported :: Bool`; the contact also the address it was connected
through, `viaContactUri :: Maybe ConnLinkContact`.
