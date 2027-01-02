# Report a group or channel to its server operator: open questions

Each answer goes to [2-decisions.md](2-decisions.md). Q1 to Q13 are answered there: D8 to D20.
Line numbers are those of simplexmq master ad705f555.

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
