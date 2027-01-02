# Decisions

## Scope

- D1. The apps report a group or channel link to the server operator with a form in the app and a request from the
  app's own network stack, so that the app's proxy settings apply. Opening the server's report page in a browser or
  a web view is left out. Reporting within the SMP protocol is planned later. 2027-01-02, conversation.
- D2. The support bot receives reports about group and channel links from the apps over the SimpleX network and
  shows them in its team group. 2027-01-02, conversation.

## The apps

- D3. When the report to the operator's server fails, the app offers to send the report to SimpleX Chat from the
  error alert, and describes it to the person as a message over a one-time connection with private message routing.
  2027-01-02, conversation.
- D4. For a group on a server outside the preset operators, the app offers "Also report to SimpleX Chat" beside the
  report to the operator. A report sent so states whether the group was reported to the operator. 2027-01-02,
  conversation.
- D7. A report holds a list of links, which may be on different servers. The app sends one report per server with
  that server's links, and one report to SimpleX Chat with all the links and each server's answer. 2027-01-02,
  conversation. The content of the report to SimpleX Chat is D19.
- D12 (Q3). The app shows the alerts of the app plan for the bot's answer, `accepted`, an error or the request's
  timeout; the bot's answer holds no text. 2027-01-02, answers to the questions.

## Transport and address

- D10 (Q1). The report travels as a service request of the SMP agent over a one-time connection to the support bot's
  existing address, the one the apps hold as the SimpleX Chat team address; the bot is changed to handle service
  requests, and no new address is created. 2027-01-02, answers to the questions.
- D15 (Q7). The core holds a separate constant for the report address, set to the same address for now. A later,
  separate pull request adds a fallback by domain name when the address link returns AUTH, for the report address
  and the store service address alike. 2027-01-02, answers to the questions.
- D11 (Q2). A report about links on any servers is accepted, preset servers included. 2027-01-02, answers to the
  questions.

## The team group

- D5. A report in the team group names the links, whether the report to each operator was sent, failed with which
  response, or was not attempted, and the person's reason and comment. 2027-01-02, conversation.
- D8. Reports are not grouped: one message per report, with all its links and the answers per server. 2027-01-02,
  conversation.
- D9. Every report stays pending, shown as new at the bottom of the team group, until a member of the support team
  puts a checkmark on it. 2027-01-02, conversation.
- D13 (Q5). The bot runs no triage on reports. It tries every link and shows the state of each; the group's
  information shown is the report's profile, the name and the rest of the profile without the image. 2027-01-02,
  answers to the questions; the profile's source, the conversation on the report type.
- D14 (Q6). At most 50 reports per 24 hours are posted as messages; above that, a report is written to the log.
  2027-01-02, answers to the questions, and the review of the page.
- D16 (Q8). A checkmark reaction on a report's message marks it processed. Until then, the report's message is
  updated as new, with its content unchanged, once per period, so that it is last in the chat and unread; the
  bot posts no list of pending reports. The bot's card updates move to updates as new. 2027-01-02, answers to the
  questions, replaced by the review of the page.
- D17. Report messages are sent with the important priority; card updates are silent; new cards have the normal
  priority; `/team` escalations have the important priority. All of it is part of the same pull request.
  2027-01-02, answers to the questions.
- D18. The report message holds the links as they are, each with its state, and with its group's name only when it
  differs from the report's profile name; the report's profile once; one line per post to a server, with the host,
  the links' numbers and their results; the reason; the comment. Nothing else. 2027-01-02, review of the page; the
  profile and the host lines, the conversation on the report type.
- D19. The report is the link the group was joined through, the group's profile without the image, and the array
  of the results of the reports sent to servers, one entry per server with its links and its answer for each
  link. The type is declared once in the core, and the apps and the bot use it through the generated client types.
  The message shows the report's profile once and one line per entry, with the host as the app sent it, the
  links' numbers and their results. The array field is `serverReports`, possibly empty; a post's result is the
  answer per link, or no report page, not sent, or failed; the report form's reason and comment are two fields of
  the report. 2027-01-02, conversation on the report type.
- D20 (Q9). The bot reaches the servers through the network settings of the simplex-chat CLI's options, given to
  the bot with the CLI's names and values: the SOCKS proxy and its mode, the private routing mode and its fallback;
  the host mode follows the CLI's rule. 2027-01-02, answers on the bot plan.
- D21 (Q10). A pending report's message is updated as new every 24 hours by default. 2027-01-02, answers on the
  bot plan.
- D22 (Q12). Every report is a separate message; a repeated report is a new one, and the bot adds nothing to it.
  2027-01-02, answers on the bot plan.
- D23. The bot receives reports only when started with the option `--receive-link-reports`. 2027-01-02, answers
  on the bot plan.
- D24 (Q13). A report holds one link and the description, whose links are reported to their servers; its server
  entries are at most 5, in the order of appearance, the server joined through first. The bot refuses a report
  with more entries. 2027-01-02, answers on the app plan's questions.
- D25. The report's content is a record of the display name, full name, short description, description and
  welcome message, without an image, with the SimpleX name's claim and the app's verification of it, in place of
  the group's profile; a contact or a business chat is reported through its address, which is then the report's
  link and its one entry. 2027-01-02, answers on the app plan's questions.
