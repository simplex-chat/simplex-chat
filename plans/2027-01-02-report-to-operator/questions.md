# Report a group or channel to its server operator: open questions

Each answer goes to [2-decisions.md](2-decisions.md). Q1 to Q13 and Q16 are answered there: D8 to D24.
Line numbers are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555.

### Q14. Which component posts to the servers' pages (D1, D8)
What the code shows today:
- The server offers HTTP/1.1 only. On the port it shares with SMP, the server's ALPN list is `smp/1` and
  `http/1.1` (`Server/Main.hs:547`, `alpnSupportedSMPHandshakes <> [httpALPN11]`); a connection that sends a
  server name (SNI) is served as HTTPS (`Server.hs:212-214`, `sniUsed`, `attachHTTP`) by Warp with HTTP/2
  disabled (`Server/Web.hs:134-135`, `warpSettings = W.setHTTP2Disabled ...`). The separate `[WEB] https`
  listener runs the same settings (`mkSettings`, lines 137-138). `reportRoute` (`Web/Reports.hs:326-376`) reads
  method, headers and body through WAI and needs nothing of HTTP/1.1; with h2 enabled in Warp it would serve
  as it is.
- The core's HTTP client speaks HTTP/2 only: `getVerifiedHTTP2Client` (`Transport/HTTP2/Client.hs:119`) runs
  the `http2` library's client over `runTLSTransportClient` (line 216; `Transport/Client.hs:167`), which takes
  the SOCKS proxy and credentials of the core's network settings. It cannot talk to an `http/1.1` server.
- The page's certificate is the operator's web certificate (`Server/Main.hs:506`, `httpCredentials` from
  `[WEB] cert` and `key`, presented as the SNI credential), issued by a public authority. The core's TLS client
  validates a server either by the key hash of the server's own certificate, which the link names, or against
  a certificate store it is given (`Transport/Client.hs:290-305`, `mkTLSClientParams`, `onServerCert`); the core
  passes no store anywhere, and the only system store reader in simplexmq (`crypton-x509-system`) serves the
  push server and reads the stores of Linux and macOS, not iOS or Android.
- Options:
  - (a) The apps post, as part 3 has it: `URLSession` on iOS (SOCKS from iOS 17), `HttpURLConnection` with the
    link previews' proxy code on Android and desktop; the platforms' own certificate stores validate the
    pages' certificates. Two HTTP implementations; on iOS 15 and 16 a SOCKS proxy means a warning and a post
    without it (D19). Works with every server that has a report page today.
  - (b) The core posts with its HTTP/2 client. Needs h2 on the server: `setHTTP2Disabled` removed in
    `Server/Web.hs`, `h2` added to the shared port's ALPN, and a certificate store for the validation on every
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

### Q15. Business chats (D11, D12)
What the code shows today:
- A customer's chat with a business is a group created by the same store function as a group joined through
  a link, with its business information, and that function records the joined-through link, the business
  address (`createGroupViaLink'`, `Store/Groups.hs:887-907`). So the customer's side of a business chat meets
  the row rule of D11. The business's own copy of the chat is created from the request it receives, without a
  joined-through link (`Store/Groups.hs:2257-2265`), so it shows no row.
- The first section of a business chat hides "Create group link" and "Chats with members"
  (`businessChat == nil`, `GroupChatInfoView.swift:143, 146`; `GroupChatInfoView.kt:781, 789`) and keeps
  "Member reports" and "Chat with admins".
- A business address is a contact link, which the server's page accepts ("Only links of SimpleX addresses,
  groups and channels are accepted", `Web/Reports.hs`, `contactLinksOnlyText`).
- Options:
  - (a) Business chats follow the row rule: a customer can report the business address from the chat's
    information, as "Report group". Costs nothing beyond the rule.
  - (b) Business chats are excluded: the row is hidden when `businessChat` is set, as the link rows are. One
    condition in each app; a customer has no report row in a business chat.
- Recommendation: (a), since the customer is the person who sees the content, the page takes the address, and
  nothing else in the plan depends on it.

### Q17. SimpleX Chat after a repeat (D21, D23)
What the plan has: "Report again" posts to the servers that did not take the report and sends the report to
SimpleX Chat only while SimpleX Chat has not accepted it, so SimpleX Chat holds the servers' answers as they
were when it accepted the report.
- Options:
  - (a) Once: SimpleX Chat receives each report once; a later answer of a server is in the app's report view
    only. The support group gets one message per report.
  - (b) Again: a repeat that changes a server's answer sends the report to SimpleX Chat again, when it was sent
    there before, with the new answers. The support group gets a second message for the same report; the bot
    plan takes a repeated report as a new one.
- Recommendation: (a): the first message already says which servers did not take the report, and a second
  message for the same group would have to be matched to the first by hand.

### Q18. The fallback alert's "Cancel" (D5, D23)
What the plan has: the report is stored with the group before the alert, so "Cancel" closes the form and the
row reads "Your report", from which the report can be sent again.
- Options:
  - (a) "Cancel" closes the form.
  - (b) "Cancel" keeps the form open with "Send report" disabled, as a view of what was sent; the row reads
    "Your report" once the form is closed.
- Recommendation: (a): the form's inputs are fixed once sent, and the report view shows them.

### Q19. The server in a server report (D21)
What the code shows today: the apps read a message's links with the markdown parser, which gives each link's
hosts (`SimplexLink {linkType, simplexUri, smpHosts}`, `Markdown.hs:65`; `uriHosts`, lines 584 and 593;
`Format.simplexLink`, `ChatTypes.swift:6103`; `Format.SimplexLink`, `ChatModel.kt:5545`) and not its server with
the key hash; the link's `SMPServer` is decoded in the core only (`ConnReqContact`, `Types.hs:1892`).
- Options:
  - (a) `host :: TransportHost`: the host the request went to, one of the link's hosts; the apps have it; the
    key hash is in the link itself, which the entry carries.
  - (b) `server :: SMPServer`: the key hash and every host of the server; the apps would parse the server out of
    the link, or ask the core for it with a new command; the host the request went to is not named.
- Recommendation: (a). The plan builds it unless decided otherwise.

### Q20. Where the report is kept (D23)
What the code shows today: the group's row holds the group's own data, such as the link joined through, the
prepared link, the bots' custom data and the UI themes (`groups`, `chat_schema.sql:156-220`; `customData`,
`Types.hs:274`, set by `APISetGroupCustomData`, `Commands.hs:1738-1742`; `ui_themes`, `Store/Groups.hs:3735-3738`),
and every group query reads that row through `groupInfoQuery` (`Store/Shared.hs:863-895`).
- Options:
  - (a) Four columns of `groups`: the report as JSON text, the time of the first report, the flag for SimpleX
    Chat and the time SimpleX Chat accepted it; loaded with the group, no join, no new table.
  - (b) A table with one row per group: a join in every group query, or a second query for the information
    view; the same four values.
  - (c) The group's custom data: no migration; a bot that sets custom data overwrites the report.
  - (d) The app's own storage: not shared with the desktop app through remote control, lost on reinstall.
- Recommendation: (a). The plan builds it unless decided otherwise.

### Q21. The commands (D23)
What the code shows today: a command that changes one group value reads the group, writes the value and
answers `ok` (`APISetGroupCustomData`, `Commands.hs:1738-1742`); a command that sends a service request answers
with the service's reply (`APISendServiceRequest`, lines 1578-1579); an error answer carries no group.
- Options:
  - (a) Two commands: one stores the report with the flag for SimpleX Chat and answers with the group; one sends
    the stored report and answers with the group once SimpleX Chat accepted it. After a failed send the app
    holds the stored group, so the row reads "Your report" and the view offers "Report again".
  - (b) One command that stores and, when asked, sends: on a failed send the answer is an error without the
    group, so the app reads the group again to show the row.
- Recommendation: (a). The plan builds it unless decided otherwise.

### Q22. The number of links in a report to SimpleX Chat (D8, D21)
What the code shows today: a server's page takes at most 5 links in one post (`maxReportLinks`,
`Web/Reports.hs:290-291` on `ep/report-limits`); the report to SimpleX Chat lists every server of the group's
links, with the links of each, and the bot plan refuses a report beyond its limit.
- Options:
  - (a) Every link is posted to its server (D9); the report to SimpleX Chat holds the first 20 distinct links,
    the link joined through first, then the description's links in their order, each entry cut to them with
    their results; the links beyond are shown in "Your report" and not reported to SimpleX Chat; the bot
    refuses a report with more.
  - (b) No limit in the apps; the bot refuses a report beyond its limit, and the person sees "Error sending
    report" for a group with more than 20 links.
- Recommendation: (a). The plan builds it unless decided otherwise.
