# Report a group, channel or contact to its server operator: decisions

The user's decisions.

## The report to the operator

### D1. A form in the app posts the link to the server's report page
- Decision: the apps get a simple way to report a group or channel to its server operator, without a support
  chat. The link the person joined through is posted to the server's `/report` page by a form in the app, from
  the app's network stack, so that the app's SOCKS and Tor settings apply. The apps open no browser and no web
  view for it. A report through the SMP protocol was considered later the same day and dropped (D25): the post
  stays, made by the app's core (D34).
- Date and place: 2027-01-02, in conversation: the proposal of five options and the accepted recommendation of
  the fourth; the same day, the decision of D25.
- Shapes: U1, U5, R1, R2, R3, R8

### D2. The form is as simple as the server's page
- Decision: the in-app form asks what the server's report page asks, and no more.
- Date and place: 2027-01-02, in conversation, as the first item of the MVP.
- Shapes: R2, R4

### D3. The row is in the chat information view
- Decision: the report starts from a row in the information view of the group or channel, present when the app
  knows the link the person joined through.
- Date and place: 2027-01-02, in conversation: the first option's description and the second item of the MVP.
- Shapes: R1

### D25 (Q14). The report stays an HTTPS post
- Decision: the report goes to the servers' report pages over HTTPS with the app's proxy settings, and the
  results are the page's answers. A command of the SMP protocol in place of the post, with a limit of reports by
  the client's address, was considered and dropped the same day, since such a limit cannot be applied to a
  request that arrives through the proxy of private message routing.
- Date and place: 2027-01-02, in conversation, on the answers to the questions and, later that day, on the
  protocol route.
- Shapes: R3, R8

### D34. The core posts through an HTTP/1.1 client of simplexmq
- Decision: the post is made by the app's core, not by the apps: the simplexmq library gets an HTTP/1.1 client
  module for the report page, and the core posts through it over its own transport with the app's SOCKS and
  Tor settings; the apps call one core command per report.
- Date and place: 2027-01-02, in conversation, after the protocol route was dropped.
- Shapes: U5, R3, R8, R12

## The report to SimpleX Chat

### D4. "Also report to SimpleX Chat" for servers outside the preset operators
- Decision: for a group or channel on a server of no preset operator, the person can also send the report to
  SimpleX Chat.
- Date and place: 2027-01-02, in conversation, as the third item of the MVP.
- Shapes: R6

### D5. The fallback when the post fails
- Decision: when the post to the server fails, an alert titled "Error sending report" offers the report to
  SimpleX Chat with the text "Report group link to SimpleX Chat privately. The request is sent as a message via
  one-time connection, using private message routing", with "channel link" for a channel. The report travels as a
  request over the SimpleX network to the support bot.
- Date and place: 2027-01-02, in conversation, as the fourth item of the MVP.
- Shapes: R5, R7

### D6. A report to SimpleX Chat states the operator's outcome
- Decision: a report to SimpleX Chat about a group or channel on a server outside the preset operators states
  whether it was reported to the operator.
- Date and place: 2027-01-02, in conversation, after the MVP items.
- Shapes: R6, R7

### D7. The support bot receives the reports
- Decision: the support bot is extended, under its own plan, to accept reports as requests over the SimpleX
  network and to show them in the support group. This plan defines the message the bot receives.
- Date and place: 2027-01-02, in conversation, as the split of the work between two plans.
- Shapes: R7

## The links of a report

### D8 (Q5). A report names several links, posted per server
- Decision: a report names a list of links: the link the person joined through and the links in the group's
  description. The API takes a list of links in any case, as addresses on several servers are planned. The links
  are grouped by server; each server's page receives one post with that server's links, and each server's answer
  is kept. The report to SimpleX Chat is one message per report; reports are not grouped.
- Date and place: 2027-01-02, in conversation, after reading both plans.
- Shapes: R1, R2, R4, R7

### D9 (Q11). All links, without a choice
- Decision: the form shows every link of the group and sends them all; there are no checkboxes. The report
  covers the whole group.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R1

### D11 (Q2). No row without a link
- Decision: a group or channel without a joined-through link and without links in its description has no
  report row.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R1

### D12 (Q3). The row in the first section
- Decision: the row is in the first section of the information view, beside "Chat with admins" and "Member
  reports".
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R1

### D26 (Q15). Contacts and business chats are reported too
- Decision: a contact connected through an address, or whose profile holds an address, can be reported, the
  address being what is reported; so can a business chat. The row reads "Report contact" for both.
- Date and place: 2027-01-02, in conversation, on the answers to the questions.
- Shapes: U9, R1, R5

### D31 (Q22). One link and its content; at most five servers
- Decision: a report names one link and what it led to; it carries no list of links of its own. The servers
  reported to are limited to five, in the order of appearance, the server used to join first.
- Date and place: 2027-01-02, in conversation, on the answers to the questions.
- Shapes: R1, R7

## The answers of the servers

### D13 (Q12). Details for one server, a summary for several
- Decision: when the report went to one server, the alert states that server's answer; when it went to
  several, the alert is a summary.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R4

### D14 (Q4, Q13). A link a server does not have
- Decision: a server's answer that a link is not on it is shown as "link not found" for that server, without
  the fallback for that answer alone; the link stays in the report to SimpleX Chat with that answer.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R4, R7

### D15 (Q6). Too many reports
- Decision: a server's answer that too many reports were sent is shown with the server's text, and the
  fallback is offered; the report to SimpleX Chat records that answer.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R4, R5, R7

### D17 (Q8). The answers are read from the page
- Decision: the app tells the answers apart by the texts of the server's HTML page; the server is not changed.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R4

### D18 (Q9). Words
- Decision: the reasons are the page's words, "Spam", "Content" and "Other"; the alerts and buttons are as the
  plan lists them.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R2, R4, R5

### D24. A report not sent to a server
- Decision: the list of server reports may be empty. A server's answer has a case for a report the app did not
  send to it, for instance a server reachable only through Tor while the app has no proxy. Such a server counts
  as one that did not take the report, the report to SimpleX Chat is offered as after a failure, and the report
  can be sent to the server again once a proxy is set.
- Date and place: 2027-01-02, in conversation, on the amended type.
- Shapes: R4, R5, R7, R10

## The report to SimpleX Chat

### D10 (Q1). The switch, on by default
- Decision: "Also report to SimpleX Chat" is a switch in the form, on by default.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R6

### D16 (Q7). Preset servers
- Decision: the fallback after a failure is offered for every server, preset ones included. The switch "Also
  report to SimpleX Chat" is not shown when every link of the report is on a preset operator's server.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: R5, R6

### D20. The report address
- Decision: the report goes to a separate address constant in the core, which for now is the address of the
  SimpleX Chat support bot that the apps already offer as the SimpleX team's. A domain name as a fallback for a
  link the server no longer has is a later change, for this address and the store service's alike.
- Date and place: 2027-01-02, answers to the decision questions (the support bot's).
- Shapes: R7

### D21. The structure of the report to SimpleX Chat
- Decision: the report holds the link the group or channel was joined through, what the link led to, and the
  array of the results of the reports sent to the servers, named `serverReports` so that a list of relay reports
  can be added later. One entry stands for one server, with the links posted to it, since the links of a server
  go in one post. Its type is one declaration shared by the apps and the bot.
- Date and place: 2027-01-02, in conversation, after the review of the reworked plan and on the rendered type.
- Shapes: R7

### D22 (Q16). The reason and the comment travel in the report
- Decision: the report to SimpleX Chat carries the reason and the comment the form sent to the servers, as two
  fields of the type.
- Date and place: 2027-01-02, in conversation, on the rendered type.
- Shapes: R7

### D27 (Q17). SimpleX Chat receives each report once
- Decision: a report sent again to the servers that did not take it is not sent to SimpleX Chat again once
  SimpleX Chat accepted it.
- Date and place: 2027-01-02, in conversation, on the answers to the questions.
- Shapes: R10

### D29 (Q19). The entries name the host
- Decision: an entry of the report names the transport host the post went to, and no server with its key hash.
- Date and place: 2027-01-02, in conversation, on the answers to the questions.
- Shapes: R7

### D32. The content of the reported link
- Decision: what the link led to is carried as a record of the core with the fields of simplexmq's link
  content, as the servers' report pages and webhooks give it, without the image.
- Date and place: 2027-01-02, in conversation, on the content type.
- Shapes: R7, R11

### D33. The SimpleX name in the content
- Decision: the content carries the SimpleX name of the group or contact when the profile holds one.
- Date and place: 2027-01-02, in conversation, on the content type.
- Shapes: R11

## The report kept in the app

### D23. One report per group, shown as "Your report", repeated to the destinations that did not take it
- Decision: the app keeps track of the report made for a group or channel, so that a second report of it is not
  sent, and shows it: the row "Report group" or "Report channel" becomes "Your report". A report that some
  destinations did not take can be sent again to those destinations. The report view is designed from the
  current code, with the user experience of the paused pull request on reports to chat relays as material; that
  pull request is reworked after this plan, and reports to relays will go through this view.
- Date and place: 2027-01-02, in conversation, on the rendered type.
- Shapes: R1, R5, R9, R10

### D28 (Q18). "Cancel" in the fallback alert closes the form
- Decision: the report is stored before the fallback alert, so "Cancel" closes the form and the row reads "Your
  report".
- Date and place: 2027-01-02, in conversation, on the answers to the questions.
- Shapes: R5

### D30 (Q20, Q21). One column, a flag, one API to load
- Decision: the stored report is one column of the group and one of the contact, holding the report as JSON.
  The group and the contact carry a flag, read as the column being present, that decides which row the
  information view shows; the report itself is loaded by a separate API once it was sent.
- Date and place: 2027-01-02, in conversation, on the answers to the questions, after a review of how the relay
  reports pull request stored its report.
- Shapes: R9

## The proxy

### D19 (Q10). iOS 15 and 16 with a SOCKS proxy
- Decision: on iOS 15 and 16 with a SOCKS proxy set, the app warns the person and, when they accept, sends
  the report without the proxy. A VPN, Tor among them, covers the request as it covers the rest of the device.
  Superseded by D34 the same day: the core's transport applies the proxy on every platform, so the warning is
  not needed.
- Date and place: 2027-01-02, answers to the decision questions.
- Shapes: none since D34
