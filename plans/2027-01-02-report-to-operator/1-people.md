# Report a group or channel to its server operator

Part 1 of the plan, for people.
- Decisions: [2-decisions.md](2-decisions.md)
- Open questions: [questions.md](questions.md)
- Specification: [3-spec.md](3-spec.md)

## 1. Problem

A person who finds illegal content in a public group or channel has no way to report it from the app. Each
server operator has a report page, but the person has to find it, copy the group's link and open the page in a
browser. Most people leave the group instead, and the operator never learns of the content.

## 2. User stories

- U1. A member of a group, or a subscriber of a channel, joined through a link, who finds illegal content in it:
  reports the group or channel to the operators of the servers that host its links, the link joined through and
  the links in the group's description, from the group's information, without a browser or a support chat.
- U2. The same person, when a server has no report page or does not take the report: reports the links to
  SimpleX Chat privately, through the SimpleX network.
- U3. The same person, when a server belongs to no preset operator: sends the report to SimpleX Chat as well
  as to the operators, unless they turn it off, and SimpleX Chat learns what each server answered.
- U4. The same person, after sending: sees what the server answered, or how many servers took the report.
- U5. A person who routes the app through a SOCKS proxy or Tor: the report reaches the operators through that
  proxy, except on iOS 15 and 16 after a warning they accept.
- U6. SimpleX Chat's team, in its support group: sees one message per report, with the link joined through, the
  group's profile and each server's answer to each link (the support bot plan shows it).

## 3. Product surface

### 3.1 The information view today

The first section of a group's information view holds the rows that concern the group as a whole. Admins see
"Create group link" or "Group link"; moderators see "Chats with members" and "Member reports"; members and
observers see "Chat with admins", when the group's member support is on, or nothing. A channel shows "Channel
link" or the link's QR code, "Owners & subscribers" or "Owners", "Chats with members" and "Chat with admins" under
the same conditions.

![Today: the first section on iOS (admin) and desktop (member)](images/1-01-group-info-today.svg)

### 3.2 The report row

The view gets one row, "Report group" or "Report channel", as the last row of that section (D12), when the app
knows the link the person joined through, or the description has address, group or channel links (D11). Business
chats are Q15.

![The information view with the report row](images/1-02-group-info-report-row.svg)

### 3.3 The form

The row opens a form, as "Group link" does, that asks what the server's page asks (D2):
- "Report to servers": the links of the group, one row each. All of them are sent (D9); the links of one
  server go to that server's page in one post (D8).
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
  take the report, "Error sending report" with the page's text;
- several servers: "Report sent" with the number of servers that took it, or "Error sending report" with how many
  of them did.

"Error sending report" offers the report to SimpleX Chat with the text of D5 and the buttons "Report" and
"Cancel" (D5, D15).

![The fallback alert](images/1-04-fallback-alert.svg)

![Outcomes](images/1-05-outcomes.svg)

On iOS 15 and 16 with a SOCKS proxy set, "Send report" first shows the warning of D19, "SOCKS proxy not used",
with "Send" and "Cancel".

## 4. Flows

```mermaid
sequenceDiagram
  participant P as Person
  participant U as UI
  participant C as Core
  participant S as Each server: /report
  participant B as SimpleX Chat's bot
  P->>U: Report group
  U->>C: the group (existing): joined-through link, profile
  U->>C: parse the description (existing): its links and their servers
  U->>P: form: links, reason, comment, Send report
  P->>U: Send report
  loop one post per server, with that server's links
    U->>S: POST /report (through the SOCKS proxy, when set)
    S-->>U: accepted, already blocked, not on this server, 429, 503, or no answer
  end
  alt every server took the report
    U->>P: Report sent: the answer, or the number of servers
  else a server did not take it
    U->>P: Error sending report, Report / Cancel
    P->>U: Report
    U->>C: the report: joined-through link, profile, each link with its server and answer
    C->>B: service request (one-time connection, private message routing)
    B-->>C: accepted
    C-->>U: ok
    U->>P: Report sent
  end
  opt Also report to SimpleX Chat is on
    U->>C: the same, after the servers' answers
  end
```

## 5. Principles and rules

- R1 (U1; D1, D3, D8, D9, D11, D12): the information view of a group or channel has the row "Report group" or
  "Report channel" as the last row of its first section, when the app knows the link the person joined through or
  the description has links. The report's links are the joined-through link, in its short form when the app has
  it, and the address, group and channel links in the group's description; all of them are sent.
- R2 (U1; D1, D2, D8, D18): the form asks exactly what the server's page asks: the links, a reason among Spam,
  Content and Other, and a comment of up to 1000 characters. One button sends the links of each server in one
  post to `/report` of that server, as the page's form does, with no Origin header, up to the page's limit of
  links per report.
- R3 (U5; D1, D19): each request is sent through the app's SOCKS proxy when one is set, and through Tor when the
  proxy is Tor. On iOS 15 and 16, where the app cannot apply the proxy, the person is warned and the requests go
  without it only when they accept.
- R4 (U4; D1, D2, D8, D13, D14, D17): the answers are read from the servers' pages. With one server, the alert
  states its answer: sent, link already blocked, link not found on this server, too many reports, reports not
  accepted now. With several, the alert says how many servers took the report. A server that gives any other
  answer, or none, or has no report page, did not take the report.
- R5 (U2; D5, D15, D16): when a server did not take the report, whichever operator runs it, the alert "Error
  sending report" shows the server's text when there is one and offers the report to SimpleX Chat with the text
  "Report group link to SimpleX Chat privately. The request is sent as a message via one-time connection, using
  private message routing" ("channel link" for a channel). "Report" sends it; "Cancel" keeps the form.
- R6 (U3; D4, D6, D10, D16): unless every link is on a preset operator's server, the form offers "Also report to
  SimpleX Chat", on by default. When it is on, the report goes to SimpleX Chat after the servers' answers,
  whatever they were.
- R7 (U2, U3, U6; D5, D6, D7, D14, D15, D20, D21): a report to SimpleX Chat is one message: the link joined
  through, the group's profile without its image, and for every link posted the server it went to and that
  server's answer, "not found" and "too many reports" included. It goes from the app's core to the support bot's
  address, a constant of the core, as a service request: a one-time connection, routed through the person's
  own servers.
- R8 (U1, U5; D1): the apps open no browser and no web view for the report, and send no cookies; each request is
  a plain form post from the app.

## 6. System design

```mermaid
flowchart LR
  subgraph D["Person's device"]
    UI["App: group information, report form"]
    C["Core"]
  end
  UI -- "HTTPS POST /report per server<br/>(via SOCKS proxy or Tor, when set)" --> GS["Each link's server: report page"]
  C -- "group: links, profile (existing)" --> UI
  UI -- "the report" --> C
  C -- "service request, private message routing" --> US["Person's SMP servers"]
  US -- "forwarded" --> BS["SimpleX Chat's SMP server: bot's address"]
  BS --> B["Support bot"]
  B -- "one message per report" --> G["Support group"]
  GS -. "operator reviews on /admin" .-> O["Server operator"]
```

The UI has the form's data already: the group's joined-through link and profile come with the group, the
description's links and their servers from the markdown parser the apps use for every message, and the preset
operators' domains from the operators the apps hold. The UI posts to each server (Q14) and hands the report to
the core, which sends it to SimpleX Chat as it sends store requests and returns the bot's answer.

## 7. Core types

One declaration in the core, encoded by the apps and read by the bot from the generated client types (D21):

```haskell
data LinkReport = LinkReport
  { link :: ConnReqContact,
    groupProfile :: GroupProfile,
    reports :: [ServerLinkReport]
  }

data ServerLinkReport = ServerLinkReport
  { server :: SMPServer,
    link :: ConnReqContact,
    result :: LinkReportResult
  }

data LinkReportResult
  = LRRSent
  | LRRBlocked {reason :: BlockingReason}
  | LRRNotHosted
  | LRRBusy
  | LRRFailed {status :: Maybe Int}
```

`ConnReqContact`, `GroupProfile`, `SMPServer` and `BlockingReason` exist. Whether the form's reason and comment
are fields of `LinkReport` is Q16.
