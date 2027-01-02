# Report a group or channel to its server operator: open questions

Principles first, then details. Each answer goes to [2-decisions.md](2-decisions.md).
Q5 is answered there: D8.

## Principles

### Q1. Where "Also report to SimpleX Chat" is offered (D4)
For a group or channel with a link on a server of no preset operator.
- Options:
  - (a) A switch in the form, off by default. The person decides before sending; SimpleX Chat receives the
    report with the servers' answers in one step.
  - (b) The same switch, on by default. SimpleX Chat receives most reports about such servers; people who do
    not want that have to turn it off each time.
  - (c) An extra alert after a successful report to the operators: "Also report to SimpleX Chat?". One more
    tap for the person, and no second report when a server failed (the fallback covers that case).
  - (d) Both (a) and (c).
- Recommendation: (a). One screen, one decision, and the report to SimpleX Chat is the person's choice.

### Q2. Groups and channels without a joining link (D3)
The app knows the link for a group or channel the person joined through one. It knows none for a group the
person created, was invited to directly, or joined before the link was recorded, and for a business chat.
- Options:
  - (a) No row. The person reports such a group through the operator's page or the support chat, as today;
    reporting through the SMP protocol (D1's later step) covers them.
  - (b) The row is shown, and the form reports the group's own link when the person is an admin and the group
    has one, and the links in the description. Admins rarely report their own group; members get the row only
    when the description has links.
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

### Q4. The fallback when a server answers that a link is not on it (D5)
The page answers 404 "This link does not exist on this server." when the link's queue is not there: the link
was deleted, or the server named in the link is another one.
- Options:
  - (a) No fallback for that answer alone: the server answered, and its line reads "link not found on this
    server". A report to SimpleX Chat would name a link that no longer admits anyone.
  - (b) The fallback alert, as for a failure. SimpleX Chat learns of the link, with the answer "not hosted".
- Recommendation: (a). A server without any report page also answers 404, but with a plain "not found" page;
  that case is a failure and gets the fallback (R4, R5).

### Q6. After "too many reports" (D5)
The page answers 429 when the person's address sent 5 reports in a minute, or the person's network 30; the
change in progress on the server makes it 1 report in 5 minutes and 3 a day for an address, 5 in 5 minutes and
10 a day for a network. People on Tor share exit addresses, so they meet the network limit first.
- Options:
  - (a) The fallback alert, with the server's text in that server's line before the fallback text; "Cancel"
    keeps the form for a later try. People on Tor can still report, through the SimpleX network.
  - (b) An alert with the server's text only; the form stays for a later try.
- Recommendation: (a).

### Q7. Reports to SimpleX Chat about links on preset servers (D4, D5)
- Options:
  - (a) The fallback after a failure is offered for every server, preset ones included: the same operator is
    reached through another path. The switch "Also report to SimpleX Chat" is shown only when a chosen link's
    server is outside the preset operators.
  - (b) No fallback for preset servers: SimpleX Chat's servers are expected to answer.
- Recommendation: (a). Flux is a preset operator too, and a report about a Flux server alone still goes to
  Flux only.

### Q11. Which links the form includes by default (D8)
The form lists the link the person joined through and the address, group and channel links in the group's
description, each with its server host. The page takes a limited number of links in one report (20 today, 5
after the change in progress), so the form stops at 5 per server.
- Options:
  - (a) All links with checkboxes, on. One tap sends everything; a person can leave out a link that does not
    belong, such as an address mentioned in the description.
  - (b) Checkboxes, the joined-through link on and the description links off. The report names the group's own
    link unless the person adds more; the description links are reported less often.
  - (c) All links, no checkboxes. Simplest form; a person cannot leave out a link, and a description with many
    links fills the report.
- Recommendation: (a).

### Q12. What the person sees when servers answer differently (D8)
- Options:
  - (a) One alert listing each server's answer, one line per server ("smp.example.org: sent", "smp.other.net:
    too many reports were sent…"), titled "Report sent" when every server took the report and "Error sending
    report" otherwise, with the fallback offer in the second case (the mockup).
  - (b) An alert per server, one after another. More taps, and the fallback offer has to come last.
  - (c) A summary: "Sent to 1 of 2 servers." The person does not learn which server refused or why.
- Recommendation: (a).

### Q13. A link a server does not have, in the report to SimpleX Chat (D8)
One server answers that a link is not on it, while the other servers take the report.
- Options:
  - (a) The link stays in the report to SimpleX Chat, with that server's answer "not found on this server".
    SimpleX Chat sees the whole report as the person sent it.
  - (b) The link is dropped from the report to SimpleX Chat. The message names only links that exist.
- Recommendation: (a).

## Details

### Q8. How the app tells the server's answers apart (D2)
The page answers with HTML; "sent" and "already blocked" are both 200, "not on this server" and "no report
page" are both 404, and a post of several links is always 200 with a list of results in the page.
- Options:
  - (a) The server answers in JSON when the app asks for it with `Accept: application/json` (a small change to
    simplexmq); older servers answer HTML and the app treats 200 as sent and 404 as a failure. Exact lines per
    server and per link on current servers, and the answer's texts can change without breaking the apps.
  - (b) The app matches the page's English texts in the HTML. No server change; the lines break when the page's
    words change, and the per-link results of a post of several links have to be read from the page's list.
- Recommendation: (a).

### Q9. Words (D2, D5)
- The reasons: "Spam", "Content", "Other", as the page shows them; or "Spam", "Inappropriate content", "Other
  reason", as the message report in the app words them.
- The alerts: "Report sent" and "Error sending report" with one line per server, as in part 1's table, with
  the server's own texts for "too many reports" and "not accepted now".
- The buttons of the fallback alert: "Report" and "Cancel".
- Recommendation: the page's words for the reasons, so that the form and the page read the same; the alerts and
  buttons as listed.

### Q10. iOS 15 and 16 with a SOCKS proxy (D1, D5)
URLSession applies a SOCKS proxy only from iOS 17. On iOS 15 and 16 with a proxy set, the app does not send
the requests (R3).
- Options:
  - (a) The fallback alert, with a first line "Reports through a SOCKS proxy need iOS 17." before the fallback
    text.
  - (b) The fallback alert alone; the person does not learn why.
- Recommendation: (a).

### Q14. Which component posts to the servers' pages (D1, D8)
What the code shows today:
- The server offers HTTP/1.1 only. On the port it shares with SMP, the server's ALPN list is `smp/1` and
  `http/1.1` (`Main.hs`, `mkTransportServerConfig ... (Just $ alpnSupportedSMPHandshakes <> [httpALPN11])`);
  a connection that sends a server name (SNI) is served as HTTPS (`Server.hs`, `runServer`, `sniUsed`) by Warp
  with HTTP/2 disabled (`Web.hs`, `warpSettings = W.setHTTP2Disabled ...`). The separate `[WEB] https`
  listener runs the same Warp settings (`Web.hs`, `mkSettings port`). `reportRoute` reads method, headers
  and body through WAI and needs nothing of HTTP/1.1; with h2 enabled in Warp it would serve as it is.
- The core's HTTP client speaks HTTP/2 only: `getVerifiedHTTP2Client` (`HTTP2/Client.hs`) runs the `http2`
  library's client over `runTLSTransportClient`, which takes the SOCKS proxy and credentials of the core's
  network settings. It cannot talk to an `http/1.1` server.
- The page's certificate is the operator's web certificate (`Main.hs`, `httpCredentials` from `[WEB] cert`
  and `key`, presented as the SNI credential), issued by a public authority. The core's TLS client validates a
  server either by the key hash of the server's own certificate, which the link names, or against a
  certificate store it is given (`Client.hs`, `mkTLSClientParams`, `onServerCert`); the core passes no store
  anywhere, and the only system store reader in simplexmq (`crypton-x509-system`) serves the push server and
  reads the stores of Linux and macOS, not iOS or Android.
- Options:
  - (a) The apps post, as part 3 has it: URLSession on iOS (SOCKS from iOS 17), `HttpURLConnection` with the
    link previews' proxy code on Android and desktop; the platforms' own certificate stores validate the
    pages' certificates. Two HTTP implementations; on iOS 15 and 16 a SOCKS proxy means no post (Q10).
    Works with every server that has a report page today.
  - (b) The core posts with its HTTP/2 client. Needs h2 on the server: `setHTTP2Disabled` removed in
    `Web.hs`, `h2` added to the shared port's ALPN, and a certificate store for the validation on every
    platform. Servers not yet updated answer nothing the client can read, so every report to them would go
    to the fallback. Not viable while deployed servers speak HTTP/1.1 only.
  - (c) The core posts with a small HTTP/1.1 client added to simplexmq's transport layer, over
    `runTLSTransportClient` with the core's SOCKS settings: one implementation for all platforms, the proxy
    behaviour of the rest of the core's traffic, iOS 15 and 16 included; works with today's servers. Needs a
    certificate store on the phones: a bundled list of public authorities in the core, updated with releases,
    or a store the app passes (Android's system store can be read; iOS exposes none to the core).
  - (d) As (c), but to the SMP port with the server's own certificate, validated by the key hash the link
    names: a server change attaches HTTP when `http/1.1` is negotiated without SNI, so no certificate store is
    needed, onion hosts work through Tor, and the person's proxy settings apply as for SMP. Only servers with
    the change take the report; the others get the fallback until they update.
- Recommendation: (a) for this plan, since it works with the servers deployed today and needs no server or
  trust-store change; then (d) as the next step, which also serves servers with onion hosts only and iOS 15
  and 16 with a proxy, on the way to reporting through the SMP protocol (D1).
