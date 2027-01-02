# Report a group or channel to its server operator: decisions

The user's decisions.

## The report to the operator

### D1. A form in the app posts the link to the server's report page
- Decision: the apps get a simple way to report a group or channel to its server operator, without a support
  chat. The link the person joined through is posted to the server's `/report` page by a form in the app, from
  the app's own network stack, so that the app's SOCKS and Tor settings apply. The apps open no browser and no web
  view for it. Reporting through the SMP protocol is a later step.
- Date and place: 2027-01-02, in conversation: the proposal of five options and the accepted recommendation of
  the fourth.
- Shapes: U1, U5, R1, R2, R3, R8

### D2. The form is as simple as the server's page
- Decision: the in-app form asks what the server's report page asks, and no more.
- Date and place: 2027-01-02, in conversation, as the first item of the MVP.
- Shapes: R2, R4

### D3. The row is in the chat information view
- Decision: the report starts from a row in the information view of the group or channel, present when the app
  knows the link the person joined through. Its place in the view is sketched for the user's choice (Q3).
- Date and place: 2027-01-02, in conversation: the first option's description and the second item of the MVP.
- Shapes: R1

## The report to SimpleX Chat

### D4. "Also report to SimpleX Chat" for servers outside the preset operators
- Decision: for a group or channel on a server of no preset operator, the person can also send the report to
  SimpleX Chat. Whether the option is shown for every such server, or offered after a successful report to the
  operator, is open (Q1).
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
  is kept. The report to SimpleX Chat is one message per report, with all links and each server's answer; reports
  are not grouped.
- Date and place: 2027-01-02, in conversation, after reading both plans.
- Shapes: R1, R2, R4, R7
