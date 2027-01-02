# Report a group, channel or contact to its server operator: open questions

Each answer goes to [2-decisions.md](2-decisions.md). Q1 to Q22 are answered there: D8 to D34.
Line numbers are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555.

### Q23. The place of "Report contact" in a contact's information view (D3, D12, D26)
What the code shows today: a contact's view has, in order, the section of the security code, the preferences,
the receipts, the synchronization and the theme (`ChatInfoView.swift:184-206`; `ChatInfoView.kt:584-609`), the
message deletion (207-213; 611-615), the encryption (214-218; 619-622), the address with its QR code and "Share
address", shown only when the profile holds an address (219-236; 625-632), the servers (237-266; 636-669), and
"Clear chat" with "Delete contact" (267-275; 672-678). A contact connected through an address whose profile
holds none has no address section.
- Options:
  - (a) The first row of the last section, before "Clear chat": present for every reportable contact; the
    section holds the actions on the contact.
  - (b) A row under "Share address" in the address section: beside the address reported, but absent for a
    contact connected through an address whose profile holds none, which then needs another place.
- Recommendation: (a). The plan builds it unless decided otherwise.

### Q24. The source of the content (D32, D33)
What the code shows today: the app holds the group's profile (`GroupProfile`, `Types.hs:921-932`) and the
contact's profile (`LocalProfile`, lines 827-842) with the SimpleX name and its verification; the welcome
message of a link is in the link's data (`ContactShortLinkData.message`, `Protocol.hs:1718-1726`), which the core
reads when it connects (`getShortLinkConnReq`) and does not keep; the servers' report pages read the link's data
at report time (simplexmq `Server/Reports.hs:57-79`).
- Options:
  - (a) The profile as the app holds it, without the welcome message: no network request, what the person saw.
  - (b) The link's data fetched by the core at report time: the content as published now, with the welcome
    message; a request to the server per report, and nothing when the link is gone or the link is a full link
    without data.
- Recommendation: (a). The plan builds it unless decided otherwise.

### Q25. The validation of the report page's certificate (D34)
What the code shows today: the core's TLS client validates a server either by the key hash of the server's own
certificate, which the link names, or against a certificate store it is given (`runTLSTransportClient`, simplexmq
`Transport/Client.hs:167-168`; `mkTLSClientParams` and `onServerCert`, lines 290-305); the report page is served
with the operator's web certificate (`Server/Main.hs:592-595`, `[WEB] cert` and `key`), issued by a public
authority; the core passes no store anywhere, and the system store reader of simplexmq, `crypton-x509-system`,
is server-only (`simplexmq.cabal:507`) and reads the stores of Linux and macOS.
- Options:
  - (a) A bundle of public authorities embedded in the simplexmq library, updated with its releases: the same
    validation on every platform, one more file to keep current.
  - (b) The system store passed by the app where it exists: Android's directory of authorities; none on iOS,
    where the post would fail or need (a) as well.
  - (c) The post to the SMP port, validated by the key hash the link names, after a server change that serves
    the page on that port without a server name: no store, onion hosts too, only servers with the change.
- Recommendation: (a). The plan builds it unless decided otherwise.
