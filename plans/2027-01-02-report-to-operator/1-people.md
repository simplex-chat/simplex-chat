# Report a group or channel to its server operator

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)
- Specification: [3-spec.md](3-spec.md)

## 1. Problem

A person who finds illegal content in a public group or channel has no way to report it from the app.
Each server operator has a report page, but the person has to find the page, copy the link of the group and open
it in a browser, which connects to the operator's server from the person's own address.
Most people leave the group instead, and the operator never learns of the content.

![Today](images/1-01-group-info-today.svg)

## 2. User stories

- U1. A member of a group, or a subscriber of a channel, joined through a link, who finds illegal content in it:
  reports the group or channel to the operators of the servers that host its links, the link joined through and
  the links in the group's description, from the group's information, without a browser or a support chat.
- U2. The same person, when a server has no report page or does not take the report: reports the links to
  SimpleX Chat privately, through the SimpleX network.
- U3. The same person, when a server belongs to no preset operator: can send the report to SimpleX Chat as well
  as to the operators, and SimpleX Chat learns what each server answered.
- U4. The same person, after sending: sees what each server answered. The report was sent, a link was already
  blocked, a link is not on that server, too many reports were sent, or reports are not accepted now.
- U5. A person who routes the app through a SOCKS proxy or Tor: the report reaches the operators through that
  proxy, never from the person's own address.
- U6. SimpleX Chat's team, in its support group: sees one message per report, with every link, each server's
  answer, the reason and the comment (the support bot plan shows it).

## 3. Product surface

The information view of a group or channel gets one row, "Report group" or "Report channel", in a section of its own
above "Clear conversation" and "Leave group" (placement: Q3).
The row appears when the app knows the link the person joined through.

![With the report row](images/1-02-group-info-report-row.svg)

The row opens a form as simple as the server's report page: the links of the group, each with its server host,
to choose from (Q11); the reason, one of Spam, Content and Other; a comment of up to 1000 characters; one
button, "Send report". The links of one server go to that server's page in one post.
When a chosen link's server belongs to no preset operator, the form has the switch "Also report to SimpleX Chat"
(Q1).

![The report form](images/1-03-report-form.svg)

When a server's page does not take the report, an alert offers the report to SimpleX Chat instead.

![The fallback alert](images/1-04-fallback-alert.svg)

The servers' answers end in one alert, one line per server (Q12).

![Outcomes](images/1-05-outcomes.svg)

## 4. Flows

```mermaid
sequenceDiagram
  participant P as Person
  participant A as App
  participant S as Each server: /report
  participant X as SimpleX Chat's bot
  P->>A: Report group
  A->>P: form: links, reason, comment, Send report
  P->>A: Send report
  loop one post per server, with that server's links
    A->>S: POST /report (through the SOCKS proxy, when set)
    S-->>A: accepted, already blocked, not on this server, 429, 503, or no answer
  end
  alt every server took the report
    A->>P: Report sent, one line per server
  else a server did not take it
    A->>P: Error sending report, the servers' lines, Report / Cancel (Q6)
    P->>A: Report
    A->>X: all links, each server's answer, reason, comment
    X-->>A: accepted
    A->>P: Report sent
  end
  opt Also report to SimpleX Chat is on
    A->>X: the same, after the servers' answers
  end
```

## 5. Principles and rules

- R1 (U1; D1, D3, D8): the information view of a group or channel joined through a link has the row "Report
  group" or "Report channel". The report's links are the one the person joined through, in its short form when
  the app has it, and the address, group and channel links in the group's description; the person chooses
  among them (Q11).
- R2 (U1; D1, D2, D8): the form asks exactly what the server's page asks: the links, a reason among Spam,
  Content and Other, and a comment of up to 1000 characters. One button sends the links of each server in one
  post to `/report` of that server, as the page's form does, with no Origin header, up to the page's limit of
  links per report.
- R3 (U5; D1): each request is sent through the app's SOCKS proxy when one is set, and through Tor when the
  proxy is Tor. When the app cannot apply the proxy to the request, the request is not made (Q10).
- R4 (U4; D1, D2, D8): the servers' answers end in one alert, one line per server (Q12): sent, link already
  blocked, link not found on this server, too many reports, reports not accepted now. A server that gives any
  other answer, or none, or has no report page, did not take the report.
- R5 (U2; D5): when a server did not take the report, the alert "Error sending report" lists the servers'
  answers and offers the report to SimpleX Chat with the text "Report group link to SimpleX Chat privately.
  The request is sent as a message via one-time connection, using private message routing" ("channel link" for
  a channel). "Report" sends it; "Cancel" keeps the form.
- R6 (U3; D4, D6): when a chosen link's server belongs to no preset operator, the form offers "Also report to
  SimpleX Chat". When it is on, the report goes to SimpleX Chat after the servers' answers, whatever they were.
- R7 (U2, U3, U6; D5, D6, D7, D8): a report to SimpleX Chat is one message: every chosen link; for each server
  its host, the links sent to it and its answer; the reason and the comment. It goes from the app's core to the
  support bot's address as a service request: a one-time connection, routed through the person's own servers.
- R8 (U1, U5; D1): the apps open no browser and no web view for the report, and send no cookies; each request
  is a plain form post from the app.

## 6. System design

```mermaid
flowchart LR
  subgraph D["Person's device"]
    UI["App: group information, report form"]
    C["Core"]
  end
  UI -- "HTTPS POST /report per server<br/>(via SOCKS proxy or Tor, when set)" --> GS["Each link's server: report page"]
  C -- "links grouped by server" --> UI
  UI -- "links, each server's answer, reason, comment" --> C
  C -- "service request, private message routing" --> US["Person's SMP servers"]
  US -- "forwarded" --> BS["SimpleX Chat's SMP server: bot's address"]
  BS --> B["Support bot"]
  B -- "one message per report" --> G["Support group"]
  GS -. "operator reviews on /admin" .-> O["Server operator"]
```

The operators' pages receive the requests from the device, or from the proxy when one is set, so the report to
SimpleX Chat never goes that way: it travels as a message through the SimpleX network, where the servers of the
links and SimpleX Chat's server see only the person's own servers.

The row's visibility and the form's data come from the core: the link the person joined through, the links in
the group's description, their servers, each server's page address and whether it is a preset one. The app posts
to each server (Q14) and passes the answers back to the core, which builds the message to SimpleX Chat.

## 7. Core types

```haskell
data LinkReportInfo = LinkReportInfo
  { links :: NonEmpty ReportLink,
    servers :: NonEmpty ReportServer
  }

data ReportLink = ReportLink
  { link :: ConnectionLink 'CMContact,
    source :: ReportLinkSource,
    server :: SMPServer
  }

data ReportLinkSource = RLSJoined | RLSDescription

data ReportServer = ReportServer
  { server :: SMPServer,
    host :: Text,
    reportPage :: Maybe Text,
    presetServer :: Bool
  }

data OperatorReport = OperatorReport
  { host :: Text,
    links :: NonEmpty (ConnectionLink 'CMContact),
    result :: OperatorReportResult
  }

data OperatorReportResult
  = ORSent
  | ORAnswered {answers :: NonEmpty LinkAnswer}
  | ORFailed {status :: Int, text :: Maybe Text}
  | ORNoResponse
  | ORNoReportPage
  | ORNotSent

data LinkAnswer = LinkAnswer
  { link :: ConnectionLink 'CMContact,
    answer :: LinkAnswerType,
    reason :: Maybe BlockingReason
  }

data LinkAnswerType = LAAccepted | LABlocked | LANotHosted

data LinkReportRequest = LinkReportRequest
  { version :: Int,
    request :: LinkReportCommand
  }

data LinkReportCommand = LRCReportLinks
  { links :: NonEmpty (ConnectionLink 'CMContact),
    reason :: Maybe BlockingReason,
    comment :: Text,
    operatorReports :: NonEmpty OperatorReport,
    appVersion :: Text
  }
```

`LinkReportInfo` is what the app shows and posts, grouped by server; `LinkReportRequest` is the one message to
SimpleX Chat, shared with the support bot plan.
