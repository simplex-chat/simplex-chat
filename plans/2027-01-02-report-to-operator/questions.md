# Report a group or channel to its server operator: open questions

Principles first, then details. Each answer goes to [2-decisions.md](2-decisions.md).

## Principles

### Q1. Where "Also report to SimpleX Chat" is offered (D4)
For a group or channel on a server of no preset operator.
- Options:
  - (a) A switch in the form, off by default. The person decides before sending; SimpleX Chat receives the
    report with the operator's answer in one step.
  - (b) The same switch, on by default. SimpleX Chat receives most reports about such servers; people who do
    not want that have to turn it off each time.
  - (c) An extra alert after a successful report to the operator: "Also report to SimpleX Chat?". One more
    tap for the person, and no second report when the operator's page failed (the fallback covers that case).
  - (d) Both (a) and (c).
- Recommendation: (a). One screen, one decision, and the report to SimpleX Chat is the person's choice.

### Q2. Groups and channels without a joining link (D3)
The app knows the link for a group or channel the person joined through one. It knows none for a group the
person created, was invited to directly, or joined before the link was recorded, and for a business chat.
- Options:
  - (a) No row. The person reports such a group through the operator's page or the support chat, as today;
    reporting through the SMP protocol (D1's later step) covers them.
  - (b) The row is shown, and the form reports the group's own link when the person is an admin and the group
    has one. Admins rarely report their own group; members still get no row.
- Recommendation: (a).

### Q3. The row: place and words (D3)
- Options:
  - (a) A section of its own above "Clear conversation" and "Leave group", row "Report group" or "Report
    channel", footer "The report goes to the operator of the server that hosts the group link: <host>." (the
    mockup). The row sits with the actions a person takes on the way out, apart from the moderation rows.
  - (b) In the first section, beside "Chat with admins" and "Member reports". It mixes a report to the operator
    with reports to the group's moderators, which have the same icon and word.
  - (c) Inside the last section, above "Clear conversation", without a footer. Shortest view; the person learns
    who receives the report only in the form.
- Recommendation: (a).

### Q4. The fallback when the server answers that the link is not on it (D5)
The page answers 404 "This link does not exist on this server." when the link's queue is not there: the link
was deleted, or the server named in the link is another one.
- Options:
  - (a) No fallback: the alert "Link not found" closes the form. A report to SimpleX Chat would name a link that
    no longer admits anyone.
  - (b) The fallback alert, as for a failure. SimpleX Chat learns of the link, with the answer "not hosted".
- Recommendation: (a). A server without any report page also answers 404, but with a plain "not found" page;
  that case is a failure and gets the fallback (R4, R5).

### Q5. One link or several (D2)
The page takes up to 20 links.
- Options:
  - (a) One link, the one the person joined through, read-only. The server's answer concerns one link and maps to
    one alert.
  - (b) An editable list, as the page has. The server answers with a list of results per link, and the alert has
    to show a list.
- Recommendation: (a).

### Q6. After "too many reports" (D5)
The page answers 429 when the person's address sent 5 reports in a minute, or the person's network 30; the
change in progress on the server makes it 1 report in 5 minutes and 3 a day for an address, 5 in 5 minutes and
10 a day for a network. People on Tor share exit addresses, so they meet the network limit first.
- Options:
  - (a) The fallback alert, with the server's text before the fallback text; "Cancel" keeps the form for a
    later try. People on Tor can still report, through the SimpleX network.
  - (b) An alert with the server's text only; the form stays for a later try.
- Recommendation: (a).

### Q7. Reports to SimpleX Chat about groups on preset servers (D4, D5)
- Options:
  - (a) The fallback after a failure is offered for every server, preset ones included: the same operator is
    reached through another path. The switch "Also report to SimpleX Chat" is not shown for preset servers.
  - (b) No fallback for preset servers: SimpleX Chat's servers are expected to answer.
- Recommendation: (a). Flux is a preset operator too, and a report about a Flux server still goes to Flux only.

## Details

### Q8. How the app tells the server's answers apart (D2)
The page answers with HTML; "sent" and "already blocked" are both 200, and "not on this server" and "no report
page" are both 404.
- Options:
  - (a) The server answers in JSON when the app asks for it with `Accept: application/json` (a small change to
    simplexmq); older servers answer HTML and the app treats 200 as sent and 404 as a failure. Exact alerts on
    current servers, and the answer's texts can change without breaking the apps.
  - (b) The app matches the page's English texts in the HTML. No server change; the alerts break when the page's
    words change.
- Recommendation: (a).

### Q9. Words (D2, D5)
- The reasons: "Spam", "Content", "Other", as the page shows them; or "Spam", "Inappropriate content", "Other
  reason", as the message report in the app words them.
- The alerts: the table in part 1 ("Report sent", "Link already blocked", "Link not found", "Error sending
  report"), with the server's own texts for "too many reports" and "not accepted now".
- The buttons of the fallback alert: "Report" and "Cancel".
- Recommendation: the page's words for the reasons, so that the form and the page read the same; the alerts and
  buttons as listed.

### Q10. iOS 15 and 16 with a SOCKS proxy (D1, D5)
URLSession applies a SOCKS proxy only from iOS 17. On iOS 15 and 16 with a proxy set, the app does not send
the request (R3).
- Options:
  - (a) The fallback alert, with a first line "Reports through a SOCKS proxy need iOS 17." before the fallback
    text.
  - (b) The fallback alert alone; the person does not learn why.
- Recommendation: (a).
