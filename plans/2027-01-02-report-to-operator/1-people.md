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
  reports the group or channel to the operator of the server that hosts its link, from the group's information,
  without a browser or a support chat.
- U2. The same person, when the server has no report page or does not take the report: reports the link to
  SimpleX Chat privately, through the SimpleX network.
- U3. The same person, when the server belongs to no preset operator: can send the report to SimpleX Chat as well
  as to the operator, and SimpleX Chat learns whether the operator received it.
- U4. The same person, after sending: sees what happened. The report was sent, the link was already blocked, the
  link is not on that server, too many reports were sent, or reports are not accepted now.
- U5. A person who routes the app through a SOCKS proxy or Tor: the report reaches the operator through that
  proxy, never from the person's own address.
- U6. SimpleX Chat's team, in its support group: sees the link, its server, whether the operator received the
  report, the reason and the comment (the support bot plan shows it).

## 3. Product surface

The information view of a group or channel gets one row, "Report group" or "Report channel", in a section of its own
above "Clear conversation" and "Leave group" (placement: Q3).
The row appears when the app knows the link the person joined through.

![With the report row](images/1-02-group-info-report-row.svg)

The row opens a form as simple as the server's report page: the link, prefilled and read-only; the reason, one of
Spam, Content and Other; a comment of up to 1000 characters; one button, "Send report".
For a server of no preset operator, the form has the switch "Also report to SimpleX Chat" (Q1).

![The report form](images/1-03-report-form.svg)

When the server's page does not take the report, an alert offers the report to SimpleX Chat instead.

![The fallback alert](images/1-04-fallback-alert.svg)

Each answer of the server ends in one alert.

![Outcomes](images/1-05-outcomes.svg)

## 4. Flows

```mermaid
sequenceDiagram
  participant P as Person
  participant A as App
  participant S as Group's server: /report
  participant X as SimpleX Chat's bot
  P->>A: Report group
  A->>P: form: link, reason, comment, Send report
  P->>A: Send report
  A->>S: POST /report (through the SOCKS proxy, when set)
  alt 200 accepted
    S-->>A: Report sent
    A->>P: Report sent
  else 200 already blocked
    S-->>A: Connection blocked
    A->>P: Link already blocked
  else 404 link not on this server
    S-->>A: This link does not exist on this server
    A->>P: Link not found (Q4)
  else no answer, no page, 429, 503 or another answer
    A->>P: Error sending report, Report / Cancel (Q6)
    P->>A: Report
    A->>X: the link, server, outcome at the operator, reason, comment
    X-->>A: accepted
    A->>P: Report sent
  end
  opt Also report to SimpleX Chat is on
    A->>X: the same, with the operator's answer
  end
```

## 5. Principles and rules

- R1 (U1; D1, D3): the information view of a group or channel joined through a link has the row "Report group" or
  "Report channel". The link reported is the one the person joined through, in its short form when the app has it.
- R2 (U1; D1, D2): the form asks exactly what the server's page asks: the link, a reason among Spam, Content and
  Other, and a comment of up to 1000 characters. One button sends it as the page's form does, to `/report` of the
  server that hosts the link, with no Origin header.
- R3 (U5; D1): the request is sent through the app's SOCKS proxy when one is set, and through Tor when the proxy
  is Tor. When the app cannot apply the proxy to the request, the request is not made (Q10).
- R4 (U4; D1, D2): each answer of the server ends in an alert that states it: sent, link already blocked, link not
  on this server, too many reports, reports not accepted now. Any other answer, or no answer, is a failure.
- R5 (U2; D5): after a failure, the alert "Error sending report" offers the report to SimpleX Chat with the text
  "Report group link to SimpleX Chat privately. The request is sent as a message via one-time connection, using
  private message routing" ("channel link" for a channel). "Report" sends it; "Cancel" keeps the form.
- R6 (U3; D4, D6): for a server of no preset operator, the form offers "Also report to SimpleX Chat". When it is
  on, the report goes to SimpleX Chat after the operator's answer, whatever the answer was.
- R7 (U2, U3, U6; D5, D6, D7): a report to SimpleX Chat names the link, its server, whether the operator received
  the report and what the server answered, the reason and the comment. It goes from the app's core to the support
  bot's address as a service request: a one-time connection, routed through the person's own servers.
- R8 (U1, U5; D1): the apps open no browser and no web view for the report, and send no cookies; the request is
  a plain form post from the app.

## 6. System design

```mermaid
flowchart LR
  subgraph D["Person's device"]
    UI["App: group information, report form"]
    C["Core"]
  end
  UI -- "HTTPS POST /report<br/>(via SOCKS proxy or Tor, when set)" --> GS["Group's SMP server: report page"]
  UI -- "link, outcome, reason, comment" --> C
  C -- "service request, private message routing" --> US["Person's SMP servers"]
  US -- "forwarded" --> BS["SimpleX Chat's SMP server: bot's address"]
  BS --> B["Support bot"]
  B -- "report" --> G["Support group"]
  GS -. "operator reviews on /admin" .-> O["Server operator"]
```

The operator's page receives the request from the device, or from the proxy when one is set, so the fallback
report never goes that way: it travels as a message through the SimpleX network, where the group's server and
SimpleX Chat's server see only the person's own servers.

The row's visibility and the form's data come from the core: which link the person joined through, which server
hosts it, the page's address, and whether the server is a preset one.

## 7. Core types

```haskell
data LinkReportInfo = LinkReportInfo
  { link :: ConnectionLink 'CMContact,
    server :: SMPServer,
    reportPage :: Maybe Text,
    presetServer :: Bool
  }

data OperatorReportResult
  = ORNotSent
  | ORSent
  | ORBlocked {reason :: Maybe BlockingReason}
  | ORFailed {status :: Int, text :: Maybe Text}
  | ORNoResponse
  | ORNoReportPage

data LinkReportRequest = LinkReportRequest
  { version :: Int,
    request :: LinkReportCommand
  }

data LinkReportCommand = LRCReportLink
  { link :: ConnectionLink 'CMContact,
    reason :: Maybe BlockingReason,
    comment :: Text,
    operatorReport :: OperatorReportResult,
    appVersion :: Text
  }
```

`LinkReportInfo` is what the app shows and posts; `LinkReportRequest` is the message to SimpleX Chat, shared
with the support bot plan, which derives the server from the link.
