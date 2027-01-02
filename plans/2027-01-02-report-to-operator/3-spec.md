# Report a group, channel or contact to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions; the open points are
Q23 to Q25. Line numbers are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555; the limits
and the code of the report page are those of simplexmq branch `ep/report-limits` (8b1fbf2f, fork
evgeny-simplex/simplexmq).

## 1. Types

### Core

`src/Simplex/Chat/Types.hs`, after `GroupLink` (lines 614-621), with the JSON derivations beside those of
`PreparedGroup`, `GroupInfo` and `GroupLink` (lines 2400-2412):

```haskell
data LinkReport = LinkReport
  { link :: ConnLinkContact,
    content :: ReportedLinkContent,
    serverReports :: [ServerReport],
    reason :: Maybe BlockingReason,
    comment :: Text
  }

data ReportedLinkContent = ReportedLinkContent
  { displayName :: Text,
    fullName :: Text,
    shortDescr :: Maybe Text,
    description :: Maybe Text,
    message :: Maybe Text,
    domainClaim :: Maybe SimplexDomainClaim,
    domainVerified :: Maybe DomainVerification
  }

data ServerReport = ServerReport
  { host :: TransportHost,
    links :: NonEmpty ConnLinkContact,
    result :: ServerReportResult
  }

data ServerReportResult
  = SRAnswered {results :: NonEmpty ReportResponse}
  | SRNoReportPage
  | SRFailed {status :: Maybe Int}
  | SRNotSent

data StoredLinkReport = StoredLinkReport
  { reportedAt :: UTCTime,
    report :: LinkReport,
    toService :: Bool,
    serviceSentAt :: Maybe UTCTime
  }

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "SR") ''ServerReportResult)
$(JQ.deriveJSON defaultJSON ''ServerReport)
$(JQ.deriveJSON defaultJSON ''ReportedLinkContent)
$(JQ.deriveJSON defaultJSON ''LinkReport)
$(JQ.deriveJSON defaultJSON ''StoredLinkReport)

instance ToField StoredLinkReport where toField = toField . encodeJSON

instance FromField StoredLinkReport where fromField = fromTextField_ decodeJSON
```

- `LinkReport`: the report to SimpleX Chat (D21, D22, D31): `link`, the link reported, in the form the core
  posts it (section 4); `content`, what the link led to; `serverReports`, one per post, a list that may be empty
  (D24); `reason` and `comment`, what the form sent to the servers, `reason` `Nothing` for Other.
- `ReportedLinkContent` (D32, D33): the fields of simplexmq's `LinkContent` (`Server/Reports.hs:38-47`, read
  from a link's data at 57-79, `defaultJSON` at 111) without its `image`, and the SimpleX name, which that type
  lacks: `domainClaim`, the claim as the profile carries it (`SimplexDomainClaim {domain, proof}`,
  `Names.hs:49-52`; `Profile.contactDomain`, `Types.hs:748`; `PublicGroupAccess.groupDomainClaim`, line 907;
  `BusinessChatInfo.businessDomain`, line 1140), and `domainVerified`, the app's verification of it
  (`LocalProfile.contactDomainVerified`, line 840; `GroupInfo.groupDomainVerified`, line 542). A record of the
  core rather than simplexmq's type: simplexmq exposes `Server.Reports` only without `client_library`
  (`simplexmq.cabal:293, 323`), which every app core build sets (`scripts/desktop/build-lib-linux.sh:32-35`,
  `build-lib-mac.sh:34-37`, `build-lib-windows.sh:58`, `scripts/ci/ios-sim/build-core.sh:27-33`), and the client
  type generator names a type by its constructor (`bots/src/API/TypeInfo.hs:148`), under which the core's own
  `LinkContent` of link previews is emitted already (`Protocol.hs:255`; `Docs/Types.hs:336`; `types.ts:3505-3507`).
- `ServerReport`: one post to one server (D8, D21): the links it carried, in the order of the post, and the
  post's outcome; a host's links beyond `maxReportLinks` form further entries of that host, of at most
  `maxReportLinks` links each, not posted. `host` is the host the request went to (D29; `TransportHost`,
  simplexmq `Transport/Client.hs:71-75`, string JSON at lines 104-109).
- `ServerReportResult`: the page's answers, one per link in the order of the links, as the page's results list
  is ordered (`responsesPage`, simplexmq `Web/Reports.hs:381-391` on `ep/report-limits`); an answer that is not
  the report page's, the server having no report page (section 4); a request without a readable answer, with
  the HTTP status, or `Nothing` without a response; and a post the core did not make, a server with onion hosts
  only while no SOCKS proxy is set, or the entry of a host's links beyond the page's limit (D24). The page's
  answer per link is simplexmq's `ReportResponse` (`Web/Reports.hs:238` on `ep/report-limits`: `RRAccepted`,
  `RRBlocked BlockingReason`, `RRNotHosted`, `RRBusy`), which step 1 of section 8 moves to the client module
  with a record field `reason` and the JSON options `taggedObjectJSON $ dropPrefix "RR"`: the tags `accepted`,
  `blocked`, `notHosted` and `busy`. The payloads of both sums are record fields (the client type generator reads
  field names, `bots/src/API/TypeInfo.hs:141-142`), and the options are `taggedObjectJSON`, as the store's wire
  types (`StoreService.hs:255`; `sumTypeJSON` differs by platform, simplexmq `Parsers.hs:100-104`).
- `StoredLinkReport`: the chat's report as the core stores it (D23, D30): the time of the first send, the report
  with the results of the last send to each server, whether it is to go to SimpleX Chat, and when SimpleX Chat
  accepted it. Its field instances are those of `UIThemeEntityOverrides` (`Types/UITheme.hs:196-200`).
- Existing types carry the rest: `ConnLinkContact` (`Types.hs:1950`, `ConnectionLink 'CMContact`, a full or a
  short link: its string instance, simplexmq `Agent/Protocol.hs:1708-1713`, parses through the one of
  `AConnectionLink`, lines 1715-1720) has string JSON (lines 1722-1727); `BlockingReason`
  (`Protocol.hs:1798-1819`), `SimplexDomainClaim` and `DomainVerification` (`Types.hs:844`) are encoded by the
  core and decoded by the apps and the bot already; `NonEmpty` is an array in JSON and for the generator
  (`TypeInfo.hs:152-153`). Names follow the neighbours: constructors with the type's initials and record fields
  (`GroupLinkPlan`, `Controller.hs:1224-1233`).

`GroupInfo` (`Types.hs:518-544`) gets `linkReported :: Bool` after `groupDomainVerified` (line 542), read as
`link_report IS NOT NULL` (section 5; D30). `Contact` (lines 197-228) gets `linkReported :: Bool` and
`viaContactUri :: Maybe ConnLinkContact`, the address the contact was connected through, after `customData` (line
226): the short link of its connection when the connection has one, else the full link (section 5). Both JSON
instances are `defaultJSON` (lines 2408, 2483).

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig, beside storeServiceAddress (line 155)
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand, beside APISendServiceRequest (line 454)
| APIReportLink {chatRef :: ChatRef, toService :: Bool, reason :: Maybe BlockingReason, comment :: Text}
| APIReportLinkAgain {chatRef :: ChatRef}
| APISendLinkReport {chatRef :: ChatRef}
| APIGetLinkReport {chatRef :: ChatRef}

-- ChatResponse, beside CRGroupLink (line 958)
| CRLinkReport {user :: User, linkReport :: StoredLinkReport}
```

The four commands are answered by `CRLinkReport` with the stored report, or by a command error
(`CECommandError`, line 1628); the chat is a contact or a group without a scope, as `APISetChatUIThemes` takes it
(`Commands.hs:1728-1737`).

`src/Simplex/Chat.hs`, `defaultChatConfig` (line 63): `reportServiceAddress` beside `storeServiceAddress` (line
74), a short link decoded with `strDecode` (`StrEncoding (ConnectTarget m)`, `Types.hs:1929`). Its value is the
support bot's short link once the bot's address has link data with ratchet keys (step 3 of section 8), and
`Nothing` before: the full link the apps offer today, `adminContactReq` (`Library/Internal.hs:3578-3580`), has no
address ratchet keys, and a service request to it fails at once with `ASENotDRAddress` (simplexmq
`Agent.hs:1765-1766`; `testServiceRequestNonDRAddress`, `tests/ChatTests/Direct.hs:2443-2449`). D20: the same
address as "Ask SimpleX Team", under its own constant.

### The simplexmq client module

`src/Simplex/Messaging/Reports/Client.hs`, new, in every build of the library (step 1 of section 8; D34):

```haskell
data ReportResponse = RRAccepted | RRBlocked {reason :: BlockingReason} | RRNotHosted | RRBusy

data ReportPostError = RPENoReportPage | RPEFailed {status :: Maybe Int}

postReport ::
  TransportClientConfig -> Maybe SocksCredentials -> Maybe XS.CertificateStore -> TransportHost -> ServiceName ->
  NonEmpty ConnLinkContact -> Maybe BlockingReason -> Text -> IO (Either ReportPostError (NonEmpty ReportResponse))
```

`ReportResponse` moves here from `Server.Web.Reports`, which imports it; `ReportPostError` names the outcomes
of section 4 that are not the page's answers. `postReport` makes one request as section 4 states, over
`runTLSTransportClient` (`Transport/Client.hs:167-168`) with `clientALPN = Just ["http/1.1"]` and `useSNI`
(`TransportClientConfig`, lines 127-134), the certificate store of Q25 in place of a key hash (`mkTLSClientParams`,
`onServerCert`, lines 290-305), and the SOCKS credentials of the core's network settings
(`transportClientConfig`, `clientSocksCredentials`, `Client.hs:456-468`); it writes the request line, the headers
and the body, reads the status line, the headers and the body, with `Content-Length` or chunked, up to 64 KB,
follows no redirect, and gives up after `tcpConnectTimeout` of the configuration. The library has `http2`,
`http-types` and `tls` in every build (`simplexmq.cabal:445-446, 464`), while `http-client`, `http-client-tls`,
`wai`, `warp` and `crypton-x509-system` are server-only (lines 479-480, 486-489, 507); the module adds no
dependency.

### The generated client types

The bot reads the report as `T.LinkReport` of `@simplex-chat/types`, generated from the core
(`packages/simplex-chat-client/types/typescript/src/types.ts:2`; `docs/contributing/TESTS.md:114`). `tests/APIDocs.hs`
requires every type that a documented command, response or event uses to be registered (`testTypesHaveDocs`,
lines 115-142), so `APIGetLinkReport` is documented in `bots/src/API/Docs/Commands.hs` (`chatCommandsDocsData`,
lines 74-76; the entry of `APIGetGroupLink` at 146 as the model): `("APIGetLinkReport", [], "Get the report of a
chat.", ["CRLinkReport", "CRChatCmdError"], [], Nothing, "/_get link report " <> Param "chatRef")`, and
`CRLinkReport` in `bots/src/API/Docs/Responses.hs` (`chatResponsesDocsData`, lines 46-47, beside `CRGroupLink` at
71). `APIReportLink`, `APIReportLinkAgain` and `APISendLinkReport` go to `undocumentedCommands`
(`Docs/Commands.hs`, lines 360-460), as `APIReportMessage` (line 424). `bots/src/API/Docs/Types.hs` gets
`deriving instance Generic` for the six types (beside lines 497-650) and their entries in `chatTypesDocsData`:
`(sti @StoredLinkReport, STRecord, "", [], "", "")`, `(sti @LinkReport, STRecord, "", [], "", "")`,
`(sti @ReportedLinkContent, STRecord, "", [], "", "")`, `(sti @ServerReport, STRecord, "", [], "", "")`,
`(sti @ServerReportResult, STUnion, "SR", [], "", "")` and `(sti @ReportResponse, STUnion, "RR", [], "", "")`
(beside lines 232, 312 and 323). `ConnLinkContact` and `TransportHost` are emitted as strings
(`bots/src/API/TypeInfo.hs:216, 236`), `UTCTime` as a primitive (line 70); `BlockingReason`, `SimplexDomainClaim`
and `DomainVerification` are registered (`Types.hs:232, 405, 285`). The test rewrites `types.ts`, `commands.ts`,
`responses.ts`, the Python types and `bots/api/*.md`, and CI publishes the changed files as an artifact to commit
(`TESTS.md:125`). The unions are emitted as `type`-tagged TypeScript unions (`Generate/TypeScript.hs:103-121`).

### The apps

Each app declares the six types, beside its `GroupProfile`, and reads the new fields of the group and the
contact:

- iOS, `apps/ios/SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri: String?` and
  `GroupInfo.linkReported: Bool` (`GroupInfo`, lines 3063-3148); `Contact.viaContactUri: String?` and
  `Contact.linkReported: Bool` (`Contact`, lines 2646-2700); the six types as `Decodable`, the two sums reading
  `type` and its field, with the existing `BlockingReason` (`APITypes.swift:1098-1101`), `SimplexDomainClaim`
  (`ChatTypes.swift:3197-3208`) and `DomainVerification` (line 3210).
- Kotlin, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`:
  `GroupInfo.viaGroupLinkUri: String? = null` and `GroupInfo.linkReported: Boolean = false` (`GroupInfo`, lines
  2793-2902); `Contact.viaContactUri: String? = null` and `Contact.linkReported: Boolean = false` (`Contact`,
  lines 2046-2070); the six types as `@Serializable` classes, the two sums sealed with `@SerialName` tags, with
  the existing `BlockingReason` (`SimpleXAPI.kt:8618-8620`), `SimplexDomainClaim` and `DomainVerification`.

The form's own state, in the new view of each app (section 6): the links shown, the reason (`ReportReason`, whose
values `spam`, `content` and `other` are the page's, `ChatTypes.swift:6318-6330`, `ChatModel.kt:5847-5857`), the
comment and the switch.

## 2. State machines

The form and the report view, in both apps:

```
state      event                                     next       effect
editing    reason chosen                             editing    Send report enabled
editing    Send report                               reporting  apiReportLink, service = the switch, off
                                                                when the switch is absent
reporting  linkReport, to_service on                 sending    apiSendLinkReport; the chat's flag set
reporting  linkReport, to_service off,
           every server took it                      sent       alert "Report sent" (D13); the flag set
reporting  linkReport, to_service off,
           a server did not take it                  failed     fallback alert (D15, D24); the flag set
reporting  error                                     editing    alert "Error sending report" with the error
failed     Report                                    sending2   apiSendLinkReport
failed     Cancel                                    closed     the row reads "Your report"
sending2   linkReport                                sent       alert "Report sent", "The report was sent to
                                                                SimpleX Chat."
sending2   error                                     sent       alert "Error sending report" with the error
sending    linkReport                                sent       the alert of this round, ending "and to
                                                                SimpleX Chat."
sending    error                                     sent       the alert of this round, ending "Not sent to
                                                                SimpleX Chat:" and the error
sent       alert dismissed                           closed     the row reads "Your report"
view       opened                                    loading    apiGetLinkReport
loading    linkReport                                view       the rows of section 6
loading    error                                     closed     alert "Error loading report" with the error
view       Report again, a server to post to         reporting  apiReportLinkAgain; then as above, with the
                                                                stored to_service, and apiSendLinkReport only
                                                                while serviceSentAt is absent
view       Report again, no server to post to        sending    apiSendLinkReport
```

The alerts (D13), from the results of the links posted in this round:
- One server, every link accepted: "Report sent", "The report was sent to the server operator."
- One server, every link blocked: "Link already blocked", "The server operator has already blocked this link."
- One server, every link not hosted: "Link not found", "This link does not exist on this server."
- One server, answers of several kinds: "Report sent", one line per link.
- One server that did not take the report: "Error sending report", the page's text for a limit or a busy
  answer, "This server has no report page." for `noReportPage`, or, for a server the core did not post to,
  "This server is reachable only via Tor. Set a SOCKS proxy to send the report to it."
- Several servers, every one took it: "Report sent", "The report was sent to %d server operators."
- Several servers, one or more did not: "Error sending report", "The report was sent to %d of %d server
  operators."
- When the report went to SimpleX Chat in this round, the message ends with "and to SimpleX Chat."; when the
  send failed, with "Not sent to SimpleX Chat:" and the error; else, under "Error sending report", the fallback
  text follows, with the buttons "Report" and "Cancel" (D5, D15). After the fallback's "Report": "Report sent",
  "The report was sent to SimpleX Chat.", or "Error sending report" with the error when the send failed.

A server took the report when its result is `answered` with every link `accepted`, `blocked` or `notHosted`;
it did not take it when a link is `busy`, or its result is `noReportPage`, `failed` or `notSent` (D14, D15,
D24). The alerts count hosts: a host took the report when each of its entries did.

## 3. Flows

The first report:

```mermaid
sequenceDiagram
  participant U as UI (form)
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  U->>C: /_get chat (existing): the group with viaGroupLinkUri and linkReported
  U->>C: or the contact with viaContactUri and linkReported
  U->>C: parseSimpleXMarkdown (existing FFI): the description's links, shown in the form
  U->>C: /_report link, service as the switch, the reason, the comment
  Note over C: the links and their hosts (section 4), the content from the profile
  loop each host posted to, at the same time
    C->>S: POST https://host/report (no Origin, via the SOCKS proxy when set)
    S-->>C: status and page
  end
  Note over C: a ServerReportResult per host, from the page or without a post, and the report stored
  C-->>U: linkReport, the stored report
  Note over U: the chat's linkReported set in the model
  alt the switch on
    U->>C: /_send link report
    C->>B: service request to reportServiceAddress (one-time connection, private routing)
    B-->>C: accepted, or error with a code
    C-->>U: linkReport with serviceSentAt, or the error
    Note over U: the alert of section 2, ending with and to SimpleX Chat.
  else the switch off, every server took the report
    Note over U: the alert of section 2
  else the switch off, a server did not take the report
    Note over U: the fallback alert of section 2, Report or Cancel
    opt Report
      U->>C: /_send link report, which sets toService
      C->>B: service request to reportServiceAddress
      B-->>C: accepted, or error with a code
      C-->>U: linkReport with serviceSentAt, or the error
    end
  end
  Note over U: the row reads Your report
```

"Your report" and "Report again":

```mermaid
sequenceDiagram
  participant U as UI (report view)
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  U->>C: /_get link report
  C-->>U: linkReport, the stored report
  Note over U: the rows of section 6
  U->>C: /_report link again
  loop each host that did not take the report
    C->>S: POST https://host/report, its links
    S-->>C: status and page
  end
  Note over C: the entries of those hosts replaced, the report stored with the stored flag
  C-->>U: linkReport
  opt toService, no serviceSentAt
    U->>C: /_send link report
    C->>B: service request to reportServiceAddress
    B-->>C: accepted, or error with a code
    C-->>U: linkReport with serviceSentAt, or the error
  end
  Note over U: the alerts of section 2, the fallback as above when toService is off
  Note over U: with no host to post to, /_send link report alone
```

## 4. Protocol and API

### The request to a server's page

The core makes the requests through the simplexmq module of section 1 (D25, D34); the apps post nothing.

```
POST /report HTTP/1.1
Host: <host>
Content-Type: application/x-www-form-urlencoded
User-Agent: SimpleX Chat

links=<link>%0A<link>&reason=<spam|content|other>&comment=<comment>
```

- The link reported (D31): for a group or channel, the link the person joined through, as the short link of
  `preparedGroup.connLinkToConnect` (`Types.hs:596-603`; `CreatedConnLink`, simplexmq `Agent/Protocol.hs:1687`)
  when present, else `viaGroupLinkUri`; for a contact, the address: `preparedContact.connLinkToConnect`
  (`Types.hs:233-238`) when present, else `viaContactUri` (section 1), else the profile's `contactLink`
  (`Profile`, line 744; `LocalProfile`, line 834); for a business chat, the business's address, `viaGroupLinkUri`
  or `preparedGroup.connLinkToConnect` (D26; `createGroupViaLink'`, `Store/Groups.hs:887-908`).
- The links posted: the link reported and, for a group or channel, the links of type `contact`, `group` or
  `channel` in `groupProfile.shortDescr` and `groupProfile.description`, in the order of the text, each once,
  without the link reported: the `SimplexLink {linkType, simplexUri, smpHosts}` formats of
  `parseMaybeMarkdownList` (`Markdown.hs:65, 122, 192-193, 577-598`), invitation and relay links left out. The
  form shows the same links, read with the parser the apps call for every message (`Format.simplexLink`,
  `ChatTypes.swift:6103`; `Format.SimplexLink`, `ChatModel.kt:5545`).
- The servers: the server of the link reported first, then the servers of the other links in the order of the
  text, at most `maxReportServers = 5` of them (D31); the links of a later server are left out of the report. The
  server of a link is in its `AConnectionLink` (`CSLContact _ _ srv _` of a short link, the first queue of
  `crSmpQueues` of a full one, `Markdown.hs:580-593`). The host: the first host of the server that does not end in
  `.onion` (`THDomainName`, simplexmq `Transport/Client.hs:71-75`); with onion hosts only, the first host, through
  the SOCKS proxy when the network settings have one (`NetworkConfig.socksProxy`, simplexmq `Client.hs:319`),
  else the post is not made and the server's result is `notSent` under that host (D24).
- One request per host, with that host's links, one per line, at most `maxReportLinks` of them in the order
  above; a host's further links form further `ServerReport`s of that host, of at most `maxReportLinks` links
  each, with the result `notSent`, which "Report again" posts one by one, each entry as it is (a post of more
  links is refused with 400, `Web/Reports.hs:822` on `ep/report-limits`). The page takes one report per address
  in five minutes and three a day (`maxAddressReports`, `maxAddressReportsDay`, `allowReport`,
  `Web/Reports.hs:305-315, 587-597` on `ep/report-limits`), so a second post to the same host within five
  minutes, "Report again" for that second entry among them, is answered 429: `failed` 429, the alert of section
  2 with the page's text and the fallback; after five minutes the post is taken, and the third post of a day to a
  host is the last taken that day.
- HTTPS on port 443, the deployment convention for the operators' web sites: the `[WEB] https` port is an ini
  value without a default (simplexmq `Server/Main.hs:591-595`), the SMP transport's convention is 443
  (`Server/CLI.hs:450-453`), and the SMP port serves the page too, with SNI (`Server.hs:211-214`); the page's
  certificate is validated against the store of Q25; the link's server port is not used. A server without port
  443 gives `failed` without a status.
- No `Origin`, `Referer` or `Cookie` header; redirects are not followed; the request gives up after the
  network settings' `tcpConnectTimeout`. The requests to several hosts run at the same time, as
  `mapConcurrently` runs the connections to relays (`Library/Commands.hs:2432`).
- Fields as `reportForm` names them (`Web/Reports.hs:901-902`): `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it (line 827); the comment is cut at `maxCommentLength` (lines 296-297, checked at
  816) and keeps its line ends as `cleanComment` does (lines 831-832). The form is URL-encoded as a browser
  encodes it.
- Proxy: the requests go through the SOCKS proxy of the core's network settings, with the credentials the core
  gives its connections (`transportClientConfig`, `clientSocksCredentials`, simplexmq `Client.hs:456-468`), on
  every platform.
- A link is on a preset operator's server when one of the `serverDomains` of an operator of
  `ChatModel.conditions.serverOperators` (`ChatModel.swift:482`; `ChatModel.kt:280`; `ServerOperator`,
  `AppAPITypes.swift:1957`, `SimpleXAPI.kt:4959`) is a suffix of the link's host, the core's rule
  (`matchingHost`, `Operators.hs:465-468`; `operatorDomains`, lines 470-471, used at 510). The switch "Also
  report to SimpleX Chat" is shown unless every link is (D16).

### The server's answers

From `reportRoute` (`Web/Reports.hs:348-398` on `ep/report-limits`) and `withBody` (lines 795-809); with reports
off, `reportsMiddleware` passes `/report` to the static site (lines 338-340; `staticApp`, `Web.hs:143`), whose
`staticAppPieces` (wai-app-static 3.1.9.1) answers a POST with 405 and the text below:

| Status | Body | Meaning |
|---|---|---|
| 200 | page titled `reportSent`, one link | accepted |
| 200 | page titled "Connection blocked", one link | already blocked, with `blockedText` |
| 200 | page titled `reportSent` or "Report not sent", a list, several links | a result per link |
| 404 | page with `notHostedText`, one link | not on this server |
| 405 | `Only GET or HEAD is supported` | the static site: reports off, or an older server |
| 429, `Retry-After: <seconds>` | form page with `tooManyReportsText` | limit reached |
| 503 | form page with `busyText`, one link | store busy |
| 400 | form page with the error | invalid form, or more links than `maxReportLinks` |
| 403 | "Forbidden" | `Origin` host differs from `Host` |
| 413, 415 | text | body over 64 KB, other content type |

The module reads the answer from the page's texts (D17), which are constants of `reportRoute`
(`Web/Reports.hs:392-397` on `ep/report-limits`):

| Text | Constant |
|---|---|
| `Report sent` | `reportSent` |
| `Connection is already blocked by server operator: Spam.` | `blockedText BRSpam` |
| `Connection is already blocked by server operator: Content violates conditions of use.` | `blockedText BRContent` |
| `This link does not exist on this server.` | `notHostedText` |
| `Reports are not accepted now, please try again later.` | `busyText` |
| `Too many reports were sent from your network, please try again later.` | `tooManyReportsText` |

A list page (`responsesPage`, lines 381-391) holds `<ul class="reports-list">` with one `<li>` per link:
`<span class="reports-link">` with the link, HTML-escaped by `escapeHtml` (lines 874-875), and
`<span class="reports-meta">` with
one of the texts above. The module maps one request's answer to the post's result, `Right` with one
`ReportResponse` per link sent, and the core to the entry's `ServerReportResult`:

| Status | Body | Result of the post |
|---|---|---|
| 200 | a `reports-list` | `answered`: each link's `<li>`: `accepted`, `blocked` with its reason, `notHosted`, `busy` |
| 200 | `blockedText` | `answered`: `blocked` with its reason |
| 200 | `reportSent` | `answered`: `accepted` |
| 404 | `notHostedText` | `answered`: `notHosted` |
| 405 | `Only GET or HEAD is supported` | `noReportPage` |
| 200 or 404 | none of the texts | `noReportPage`: another server's page |
| 503 | any | `answered`: `busy` |
| any other status | | `failed` with the status |
| transport error, timeout | | `failed` without a status |
| not posted | | `notSent` |

The texts are matched as substrings of the decoded body; the reason is `spam` for the text ending in `Spam.` and
`content` for the other; the link of a `<li>` is unescaped before it is matched to a sent link. The page's text
of a 429 or 503 answer is kept by the core in the error it shows (section 2).

### The content

The core fills `content` from the chat as it holds it (Q24), without the image (D32): for a group or channel,
`groupProfile.displayName`, `fullName`, `shortDescr` and `description` (`GroupProfile`, `Types.hs:921-932`),
`domainClaim` from `groupProfile.publicGroup.publicGroupAccess.groupDomainClaim` and `domainVerified` from
`groupInfo.groupDomainVerified`; for a contact, the profile's `displayName`, `fullName`, `shortDescr` and
`description` (`LocalProfile`, lines 827-842), `domainClaim` from `profile.contactDomain` and `domainVerified`
from `profile.contactDomainVerified`; for a business chat, the group's profile and `businessChat.businessDomain`
with `groupInfo.groupDomainVerified`; `message` absent, since the core keeps no welcome message of a link.

### Core commands

Parsed in `chatCommandP` beside `"/_set theme "` (`Library/Commands.hs:7025`) and `"/_service_request "` (line
6999), with `chatRefP` (line 7471), `onOffP` (line 6904) and `textP`:

- `/_report link <chatRef> service=<on|off> reason=<spam|content|other> <comment>` → `CRLinkReport` (D30,
  D34). Processed as `APISetChatUIThemes` (lines 1728-1737): the contact or group is read; the links, the hosts
  and the content are built as above; `postReport` runs for each host posted to, at the same time; the
  `LinkReport` is stored with `reportedAt` now, `toService` as given and no `serviceSentAt`
  (`setLinkReport`, section 5); the stored report is answered. A comment over 1000 characters or a chat
  without a link gives a command error.
- `/_report link again <chatRef>` → `CRLinkReport`. The stored report is read; without one, `throwCmdError "no
  report"`; `postReport` runs for each entry that did not take the report (section 2), the entry's result
  replaced; the report is stored with its `reportedAt` and `toService` kept.
- `/_send link report <chatRef>` → `CRLinkReport`. The stored report is read; without one, `throwCmdError "no
  report"`; with `reportServiceAddress` absent, `throwCmdError "report service not configured"`; else
  `toService` is set and `sendServiceRequestTo nm user target Nothing Nothing report` runs (lines 6569-6591; the
  agent's `serviceRequestTimeout`, 30 s, simplexmq `Agent/Env/SQLite.hs:238`, applies, `Agent.hs:1767`), and the
  answer's `type`: `accepted` writes `serviceSentAt` and answers with the stored report; `error` gives
  `throwCmdError ("report not accepted: " <> code)`; anything else `throwCmdError "invalid report response"`. A
  timeout is the agent's error (`A_SERVICE ASETimeout`), as for any service request.
- `/_get link report <chatRef>` → `CRLinkReport` with the stored report; without one, `throwCmdError "no
  report"`.

### The message to SimpleX Chat

The `LinkReport` stored by `/_report link`, encoded by the core as the request body to the bot's address: a
one-time reply queue on the person's server, the request sent through the person's SMP proxy, one answer. One
message per report, whatever the number of links and hosts; a report repeated to servers (D23) is not sent to
SimpleX Chat again once accepted (D27). The support bot plan (`plans/2027-01-02-report-intake/`) reads it as
`T.LinkReport`:

```json
{
  "link": "<link>",
  "content": {
    "displayName": "<name>",
    "fullName": "<full name>",
    "shortDescr": "<text>",
    "description": "<text>",
    "domainClaim": {"domain": "<name>.simplex", "proof": "<proof>"},
    "domainVerified": "<failed|verified|moved>"
  },
  "serverReports": [
    {
      "host": "<host>",
      "links": ["<link>", "<link>"],
      "result": {"type": "answered", "results": [{"type": "accepted"}, {"type": "blocked", "reason": "<spam|content>"}]}
    },
    {"host": "<host>", "links": ["<link>"], "result": {"type": "failed", "status": <status>}},
    {"host": "<host>", "links": ["<link>"], "result": {"type": "notSent"}}
  ],
  "reason": "<spam|content>",
  "comment": "<comment>"
}
```

- `link`: the link reported, as posted: the short link when the core has it, else the full link; the same string
  as in its entry.
- `content`: the fields above; `message` absent (Q24); `domainClaim` and `domainVerified` absent without a
  SimpleX name, `domainVerified` one of `failed`, `verified` and `moved` (`DomainVerification`, `Types.hs:844`).
- `serverReports`: one per host, in the order of the links: the host the request went to, or would go to, the
  links and the post's result: `{"type": "answered", "results": [...]}` with one result per link in the order
  of the links, `{"type": "accepted"}`, `{"type": "blocked", "reason": "spam" | "content"}`,
  `{"type": "notHosted"}` or `{"type": "busy"}`; `{"type": "noReportPage"}`; `{"type": "failed", "status":
  <status>}` (`status` absent without a response); or `{"type": "notSent"}`. A link a server did not have stays
  with `notHosted`, a limit answer is `failed` with 429, and a post not made is `notSent` (D14, D15, D24).
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty; the same for every host.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest"}`. The bot answers `accepted`
once the report is valid; a repeated report is a new report to it.

### The stored report

`CRLinkReport.linkReport`, as the apps read it from the four commands:

```json
{
  "reportedAt": "<time>",
  "report": {"link": "<link>", "content": {}, "serverReports": [], "reason": "<spam|content>", "comment": "<comment>"},
  "toService": true,
  "serviceSentAt": "<time>"
}
```

- `reportedAt`: the time of the `/_report link` that stored the first report of the chat; unchanged by a
  repeat.
- `report`: the last stored report, a snapshot at report time: the link, the content and the links as sent,
  not refreshed from the chat; a repeat replaces the `ServerReport` of each server posted to again.
- `toService`: the switch of `/_report link`, or on after `/_send link report`.
- `serviceSentAt`: the time SimpleX Chat accepted the report; absent before.

## 5. Database

One migration (D30), `M20270102_link_reports`, in `src/Simplex/Chat/Store/SQLite/Migrations/` and
`src/Simplex/Chat/Store/Postgres/Migrations/`, listed in each `Migrations.hs` (`SQLite/Migrations.hs:188` and the
list's last entry; `Postgres/Migrations.hs:64` and its last entry) and in `simplex-chat.cabal` (lines 183 and
370), as `M20250729_member_contact_requests` (which adds columns to `contacts`,
`SQLite/.../M20250729_member_contact_requests.hs:11-15`, `Postgres/...:13-17`):

```sql
ALTER TABLE groups ADD COLUMN link_report TEXT;
ALTER TABLE contacts ADD COLUMN link_report TEXT;
```

The column holds the `StoredLinkReport` as JSON text, as `ui_themes` holds its JSON (`Store/Groups.hs:3735-3738`).
The down migration drops the two columns. The schema dumps and the query plans are rewritten by their tests
(section 7).

`src/Simplex/Chat/Store/Shared.hs`: `groupInfoQueryFields` (lines 865-886) selects `g.link_report IS NOT NULL`
after `g.group_domain_verified` (line 877), and so does the query of `Store/Connections.hs:153-190`, which selects
the group's columns by hand for a member's connection (line 163) and decodes them with `toGroupInfo` (lines
192-194); `GroupInfoRow` (line 725) and `toGroupInfo` (lines 733-745) read it into `linkReported`.
`contactQuery` (`Store/Direct.hs:997-1022`) selects `ct.link_report IS NOT NULL` and `c.via_contact_uri` beside
the contact's columns; `ContactRow'` (`Shared.hs:519`) and `toContact` (lines 525-526) read them into
`linkReported` and `viaContactUri = CLShort <$> viaShortLink <|> CLFull <$> viaContactUri_`, with `viaShortLink`
from the connection's row (`c.via_short_link_contact`, selected already).

`src/Simplex/Chat/Store/Groups.hs` and `Store/Direct.hs`, beside `setGroupUIThemes` (`Groups.hs:3735-3738`) and
`setContactUIThemes`:

```haskell
setLinkReport :: DB.Connection -> User -> ChatRef -> StoredLinkReport -> IO ()
-- UPDATE groups SET link_report = ?, updated_at = ? WHERE user_id = ? AND group_id = ?
-- UPDATE contacts SET link_report = ?, updated_at = ? WHERE user_id = ? AND contact_id = ?

getLinkReport :: DB.Connection -> User -> ChatRef -> IO (Maybe StoredLinkReport)
-- SELECT link_report FROM groups WHERE user_id = ? AND group_id = ?
-- SELECT link_report FROM contacts WHERE user_id = ? AND contact_id = ?
```

The column goes with the chat: a deleted group or contact deletes its report. `via_group_link_uri`
(`Store/Shared.hs:877`), `via_contact_uri` and `via_short_link_contact` (`Store/Direct.hs:181`), the prepared link
columns and the profiles already hold the report's inputs.

## 6. Changes by module

### simplexmq

- `src/Simplex/Messaging/Reports/Client.hs` (new): the module of section 1; `simplexmq.cabal`: the module in
  `exposed-modules` of the library (line 115).
- `src/Simplex/Messaging/Server/Web/Reports.hs`: `ReportResponse` imported from the new module, with the record
  field `reason` where it is built and matched (`ep/report-limits` lines 238, 376-391).
- `tests/ReportsTests.hs`: the posts of section 7, against the page served as `withReportsApp` serves it
  (lines 2225-2226, `newReportsWeb` at 1506).

### Core

- `Types.hs`: the five types of section 1 with their JSON and field instances; `GroupInfo.linkReported`;
  `Contact.linkReported` and `Contact.viaContactUri`.
- `Controller.hs`: `reportServiceAddress`; `APIReportLink`, `APIReportLinkAgain`, `APISendLinkReport`,
  `APIGetLinkReport`; `CRLinkReport`.
- `Chat.hs`: `reportServiceAddress` in `defaultChatConfig`.
- `Library/Commands.hs`: the parsers and the processing of section 4, with the network configuration from the
  agent (`getNetworkConfig`, simplexmq `Agent/Client.hs:992-993`).
- `View.hs`: `CRLinkReport` shown with `viewJSON`, as `CRServiceResponse` is (line 194).
- `Store/Shared.hs`, `Store/Groups.hs`, `Store/Direct.hs`, `Store/Connections.hs`, the migrations and
  `simplex-chat.cabal`: section 5.
- `cabal.project` and `scripts/nix/sha256map.nix`: the simplexmq commit of step 1 (section 8).
- `bots/src/API/Docs/Commands.hs`, `Docs/Responses.hs` and `Docs/Types.hs`: the entries of section 1; the
  generated files `bots/api/COMMANDS.md`, `RESPONSES.md`, `TYPES.md`,
  `packages/simplex-chat-client/types/typescript/src/commands.ts`, `responses.ts`, `types.ts`, the Python types,
  the schema dumps, `chat_query_plans.txt` and `tests/fixtures/api/previews.json`, committed from the CI
  artifact; `scripts/ci/README.md:81`, the fixture tests and their folders, with `/app fixtures: link reports/`
  and `tests/fixtures/api/reports`.

### iOS

- `SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`, `GroupInfo.linkReported`, `Contact.viaContactUri`,
  `Contact.linkReported`; the six types.
- `Shared/Model/AppAPITypes.swift`: `case apiReportLink(chatRef: ChatRef, toService: Bool, reason: ReportReason,
  comment: String)`, `case apiReportLinkAgain(chatRef: ChatRef)`, `case apiSendLinkReport(chatRef: ChatRef)` and
  `case apiGetLinkReport(chatRef: ChatRef)` beside `apiReportMessage` (line 56), with the strings
  `"/_report link \(ref(chatRef)) service=\(onOff(toService)) reason=\(reason.rawValue) \(comment)"`,
  `"/_report link again \(ref(chatRef))"`, `"/_send link report \(ref(chatRef))"` and
  `"/_get link report \(ref(chatRef))"` beside line 268 and their names beside line 485;
  `case linkReport(user: UserRef, linkReport: StoredLinkReport)` beside `groupLink` (line 1072) with its name
  beside line 834.
- `Shared/Model/SimpleXAPI.swift`: `apiReportLink(_:toService:reason:comment:)`, `apiReportLinkAgain(_:)`,
  `apiSendLinkReport(_:)` and `apiGetLinkReport(_:)`, each `async throws -> StoredLinkReport`, reading
  `.linkReport` as `apiGetGroupLink` reads `.groupLink` (lines 2177-2186) and throwing `r.unexpected` otherwise.
- `Shared/Views/Chat/Group/GroupChatInfoView.swift`: today the first section of a group (lines 142-155) holds
  "Create group link" or "Group link" (`groupLinkButton`, lines 662-671, `canAddMembers`, `ChatTypes.swift:3113-3115`),
  "Chats with members" (`memberSupportButton`, lines 796-814), "Member reports" (`GroupReportsChatNavLink`, line
  816, `canModerate`, `ChatTypes.swift:3117-3119`) and "Chat with admins" (`UserSupportChatNavLink`, lines
  764-794, `showUserSupportChat`, lines 104-106: an active member below moderator with member support on, whose
  default is on, `Types/Preferences.hs:613`, or any member with a support chat); a channel's first section is at
  lines 108-140, and a business chat hides the link rows (`businessChat == nil`, lines 143, 146). `reportButton()`
  is added as the last row of both sections (after line 134 and after line 153): with `groupInfo.linkReported`,
  a `NavigationLink` with `Label("Your report", systemImage: "exclamationmark.octagon")` to `LinkReportView`; else,
  when `groupInfo.viaGroupLinkUri != nil`, `groupInfo.preparedGroup != nil`, or the parsed `shortDescr` or
  `description` has a `simplexLink` format of type `contact`, `group` or `channel` (D11), a `NavigationLink` with
  `Label("Report group", systemImage: "exclamationmark.octagon")` to `ReportLinksView`, "Report channel" when
  `groupInfo.useRelays` and "Report contact" when `groupInfo.businessChat != nil` (D26), as `groupLinkButton`.
  The neighbours use `flag` three times (lines 781, 806, 835).
- `Shared/Views/Chat/ChatInfoView.swift`: today a contact's view has the sections of preferences (lines 184-206),
  the message deletion (207-213), the encryption (214-218), the address when the profile holds one (219-236),
  the servers (237-266) and "Clear chat" with "Delete contact" (267-275). The same `reportButton()` is added as
  the first row of the last section (before line 268; Q23): "Your report" with `contact.linkReported`; else
  "Report contact" when `contact.viaContactUri != nil`, `contact.preparedContact != nil` or
  `contact.contactLink != nil` (D26), `contactLink` being the profile's address (line 2694).
- `Shared/Views/Chat/ReportLinksView.swift` (new, the form for a group, channel, contact or business chat, with
  the chat's `ChatRef`, the links shown and the title of its row): a `List` as `GroupWelcomeView.editorView`
  (`GroupWelcomeView.swift:72-114`): the section "Report to servers" with one row per link, the link's text; the
  reason as `WrappedPicker("Reason", selection:)` over `ReportReason?` (`CustomTimePicker.swift:223-240`, as
  `ChatTTLOption`, `ChatInfoView.swift:672-682`, and `sendReceiptsOption`, `GroupChatInfoView.swift:978-989`),
  with no selection at first; the comment as a `TextEditor` with the footer "Comment too long" in red past 1000
  characters (as "Message too large", lines 106-109); the switch as a `Toggle` with its footer; the button as
  `saveButton` (lines 111-113), disabled until a reason is chosen or while the comment is too long. "Send
  report" calls `apiReportLink`, then `apiSendLinkReport` when the switch is on, and sets the chat's
  `linkReported` in the model (`chatModel.updateGroup`, `ChatModel.swift:669-671`; `updateContact`); the alerts of
  section 2 with `showAlert(_:message:actions:)` (`ShareSheet.swift:61-69`) and the fallback with
  `showAlert(title:message:buttonTitle:buttonAction:cancelButton:)` (lines 38-55). The reading of the stored
  report's results into the alerts and the calls of the commands are one function, `reportLinks(again:)`, that
  the report view calls too.
- `Shared/Views/Chat/LinkReportView.swift` (new, for a group, channel, contact or business chat): a `List` with
  the navigation title "Your report", loading the report with `apiGetLinkReport` on appearance: the first
  section with the row "‹Reason› · ‹time›" (`localTimestamp`, `ChatItemInfoView.swift:652`, of `reportedAt`)
  and, when the comment is not empty, the comment's row; the section "Report to servers" with one row per link
  of each `ServerReport`, the link's text and, at the trailing edge in `theme.colors.secondary`, the word of its
  answer or of the post's result: "sent", "already blocked", "not found", "not accepted now", "no report page",
  "failed", "not sent"; when `toService`, the section with the row "Report to SimpleX Chat" and "sent" or "not
  sent"; when a server did not take the report (section 2), or `toService` without `serviceSentAt`, the section
  with the button "Report again" and the footer "Sends the report to the servers that did not take it, and to
  SimpleX Chat when it was not sent." "Report again" calls `reportLinks(again: true)`; the view shows the
  report as the last command answered it. The layout is that of the relay reports branch's report view (fork
  `ep/relay-operator-reports`, `ChannelReportView.swift:10-46`: the first row with the reason and the time, the
  text, one row per destination with its status, a footer, and "Report again" in its own section), and the
  row's change of label after a report is that of its information view (`GroupChatInfoView.swift` on that
  branch, lines 784-786).
- Previews: `ReportLinksView_Previews` (the form with two hosts), `LinkReportView_Previews` (the view with an
  accepted, a blocked, a failed and a not-sent link, and "Report again"), `GroupChatInfoView_Report_Previews`
  (the view of `previewGroup(.member)`, line 1300, with `viaGroupLinkUri` set, and the same with `linkReported`)
  and `ChatInfoView_Report_Previews` (`Contact.sampleData` with `viaContactUri` set, as `ChatInfoView_Previews`,
  lines 1566-1577), added to `previewScenes()` (`SimpleX Snapshots/SnapshotTests.swift:1037-1239`); the commands
  they send are added to `previewCommands` of `testPreviewsFixture` (`tests/MobileTests.hs:209-222`), which writes
  `tests/fixtures/api/previews.json`, committed from the run (`TESTS.md:269-273`).
- `product/views/group-info.md` (the Group Management Section table, lines 49-56, and Channel Info Layout, lines
  141-149), `product/views/contact-info.md`, `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md`
  (2.3, line 96), `spec/impact.md` (the `GroupChatInfoView.swift` and `ChatInfoView.swift` rows and rows for the
  two new files).
- Strings: code literals, as the app's strings are (`LOCALIZATION.md`); the English export is
  `SimpleX Localizations/en.xcloc/Localized Contents/en.xliff`.

### Kotlin

- `model/ChatModel.kt`: `GroupInfo.viaGroupLinkUri`, `GroupInfo.linkReported`, `Contact.viaContactUri`,
  `Contact.linkReported`; the six types.
- `model/SimpleXAPI.kt`: `CC.ApiReportLink(chatRef, toService, reason, comment)`, `CC.ApiReportLinkAgain(chatRef)`,
  `CC.ApiSendLinkReport(chatRef)` and `CC.ApiGetLinkReport(chatRef)` beside `ApiReportMessage` (line 4139;
  strings beside 4351, names beside 4557); `CR.CRLinkReport(user, linkReport)` beside `CRGroupLink` (line 7044,
  name beside 7146); `ChatController.apiReportLink(rh, chatRef, toService, reason, comment): StoredLinkReport?`,
  `apiReportLinkAgain(rh, chatRef)`, `apiSendLinkReport(rh, chatRef)` and `apiGetLinkReport(rh, chatRef)`, reading
  `CR.CRLinkReport` as `apiGetGroupLink` reads `CRGroupLink` (lines 2707-2712) and otherwise showing the error
  with `apiErrorAlert`, as `sendCommandOkResp` does (lines 2859-2864), and returning null.
- `views/chat/group/GroupChatInfoView.kt`: today the first `SectionView` of a group (lines 780-805) holds
  `CreateGroupLinkButton` or `GroupLinkButton` (lines 1339-1357), `MemberSupportButton` (1118-1132),
  `GroupReportsButton` (1144-1158) and `UserSupportChatButton` (572-604), the link rows hidden for a business
  chat (`businessChat == null`, lines 781, 789), and the divider after it is drawn only when a row is shown
  (`anyTopSectionRowShow`, lines 731 and 807-808); a channel's first section is at lines 737-763.
  `reportLinks: () -> Unit` and `showLinkReport: () -> Unit` are added to `GroupChatInfoLayout` (line 606), and
  `ReportButton` (a `SettingsActionItem` with `ic_report`, `SettingsView.kt:393-399`; the icon exists,
  `DeveloperView.kt:74`) as the last row of both sections (after line 762 and after line 804): with
  `groupInfo.linkReported` the text "Your report" and `showLinkReport`; else, under the condition of iOS
  (`parseToMarkdown`, as `hostFromRelayLink`, `ChannelRelaysView.kt:209-221`), "Report group", "Report channel"
  or "Report contact" and `reportLinks`; both set `anyTopSectionRowShow`. `GroupChatInfoView` opens each view
  with `ModalManager.end.showCustomModal` as the welcome message (line 156). `LinkAlertsTest` (`desktopTest`,
  lines 103-134) passes the new parameters.
- `views/chat/ChatInfoView.kt`: the same two parameters on `ChatInfoLayout` (lines 509-530) and `ReportButton`
  as the first row of the last `SectionView` (line 672, before `ClearChatButton`; Q23), under the contact
  condition of iOS.
- `views/chat/ReportLinksView.kt` (new): `ModalView` with `ColumnWithScrollBar` and `AppBarTitle` as
  `GroupWelcomeView` (`WelcomeMessageView.kt:60-95`); the section "Report to servers" as `SectionView` rows with
  the links' text; the reason with `ExposedDropDownSettingRow` (`ExposedDropDownSettingRow.kt:156-171`, as
  `SendReceiptsOption`, `GroupChatInfoView.kt:1163-1170`, and `RoleSelectionRow`, `GroupMemberInfoView.kt:931-938`),
  with no selection at first; the comment with `TextEditor` (`TextEditor.kt:29-39`) and `SectionTextFooter` in
  red past 1000 characters (as `WelcomeMessageView.kt:112-115`); the switch with `PreferenceToggle`
  (`SettingsView.kt:446-459`); the button as `SaveButton` (lines 165-171), calling the commands and setting the
  chat's flag in the model (`chatModel.chatsContext.updateGroup`, `ChatModel.kt:535`; `updateContact`); the alerts
  with `AlertManager.shared.showAlertMsg` (`AlertManager.kt:222-269`) and, for the fallback, `showAlertDialog`
  (lines 135-184). The reading of the results and the commands are one function, `reportLinks`, shared with the
  report view.
- `views/chat/LinkReportView.kt` (new): `ModalView` with `AppBarTitle("Your report")`, loading the report with
  `apiGetLinkReport`; the rows of the iOS view as `SectionView` rows, the result's word at the trailing edge in
  `MaterialTheme.colors.secondary`; the time with `localTimestamp` (`ChatModel.kt:4368`); "Report again" as a
  `SectionItemView` button with `SectionTextFooter`.
- Previews: `PreviewReportLinksLayout`, `PreviewLinkReportLayout`, `PreviewGroupChatInfoLayoutReport` (the row in
  both states) and `PreviewChatInfoLayoutReport` (the contact's row, as `ChatInfoLayoutPreview`, line 1548), each
  added to `previewScenes` of `SnapshotTest.kt` (lines 67-201), which `everyPreviewIsRendered` (lines 248-251)
  requires.
- `moko-resources/base/strings.xml`: the strings below, beside `group_reports_member_reports` (line 576),
  `button_support_chat` (line 2068) and `member_support` (line 2608).
- `product/views/group-info.md` (Group Management Section, lines 49-60), `product/views/contact-info.md` and
  `spec/impact.md`, as for iOS.

### Strings

| Key (English) | Where |
|---|---|
| Report group | the row, a group |
| Report channel | the row, a channel |
| Report contact | the row, a contact or a business chat |
| Your report | the row after a report; the report view's title |
| Report to servers | form section; report view section |
| Reason | the drop-down |
| Spam | drop-down value (exists) |
| Content | drop-down value |
| Other | drop-down value |
| Comment | form section |
| Comment too long | form footer |
| Also report to SimpleX Chat | the switch |
| Sent privately as a message via one-time connection, using private message routing. | the switch's footer |
| Send report | the button |
| Report sent | alert title |
| The report was sent to the server operator. | alert, one server |
| The report was sent to %d server operators. | alert, several servers |
| The report was sent to %d of %d server operators. | alert, several servers, a failure |
| and to SimpleX Chat. | appended when the report went to SimpleX Chat |
| Not sent to SimpleX Chat: %@ | appended when the send to SimpleX Chat failed |
| The report was sent to SimpleX Chat. | alert, after the fallback |
| Link already blocked | alert title, one server |
| The server operator has already blocked this link. | alert, one server |
| Link not found | alert title, one server |
| This link does not exist on this server. | alert, one server |
| %@: sent | a link's line, one server with mixed answers |
| %@: already blocked | a link's line |
| %@: not found on this server | a link's line |
| %@: not accepted now | a link's line |
| Error sending report | alert title (exists on iOS) |
| Error loading report | alert title, the report view |
| the fallback text of D5, with "group link" | fallback alert |
| the fallback text of D5, with "channel link" | fallback alert |
| the fallback text of D5, with "contact address" | fallback alert, a contact or a business chat |
| Report | fallback alert button (exists) |
| Cancel | (exists) |
| %@ · %@ | the report view's first row: reason, time |
| Report to SimpleX Chat | report view row |
| sent | a link's or SimpleX Chat's result |
| no report page | a link's result |
| not sent | a link's or SimpleX Chat's result |
| This server has no report page. | alert, one server without a report page |
| This server is reachable only via Tor. Set a SOCKS proxy to send the report to it. | alert, one server not posted to |
| already blocked | a link's result |
| not found | a link's result |
| not accepted now | a link's result |
| failed | a link's result |
| Report again | report view button |
| Sends the report to the servers that did not take it, and to SimpleX Chat when it was not sent. | its footer |

## 7. Tests

For each rule, the test that checks it. App tests run on the core's recorded responses
(`docs/contributing/TESTS.md`, "App fixtures", line 141).

simplexmq, `tests/ReportsTests.hs`, the page served with TLS by `testWithApplication` (line 53) on
`reportsMiddleware` over `newReportsWeb` (lines 1506, 2225-2226) and a certificate the test passes as the store:
- `postReport` gives each body of section 4 its result: one link and a list page, the link unescaped; `405`
  from the static site as `noReportPage`; a 429 and a 503 as `failed` 429 and `answered` `busy`; a closed port as
  `failed` without a status; a redirect not followed; more links than `maxReportLinks` refused; through a SOCKS
  proxy of the test (`Transport/Client.hs:167-168` takes the credentials).

Core, `describe "link reports"` in `tests/ChatTests/Groups.hs`, with the page of the test server served as
above and its certificate as the store:
- `app fixtures: link reports`, writing `tests/fixtures/api/reports/` with `apiFixture`
  (`tests/ChatTests/Utils.hs:1018-1021`), as `testGroupNoticeFixtures` does (`Groups.hs:3717-3721`, listed at line
  199); `stableJSON` gets `link` and `viaContactUri` in its string keys (`Utils.hs:1111`), `reportedAt` and
  `serviceSentAt` in its time keys (line 1108), and `links` as `groupRelays` is handled (line 1113):
  - `group-joined-via-link`: bob joins alice's group through its short link; the group's description holds an
    address link on the second test server and a group link on the first; `/_get chat #<id> count=0` and the
    markdown parses of the description texts.
  - `channel-joined-via-link`: the same for a channel without description links (`memberJoinChannel`,
    `Groups.hs:12664-12702`).
  - `group-without-link`: alice's own group; `/_get chat #<id> count=0` with no `viaGroupLinkUri`.
  - `contact-via-address`: bob connects to alice's address, as `testPlanAddressContactViaAddress` does
    (`tests/ChatTests/Profiles.hs:136`); `/_get chat @<id> count=0` with `viaContactUri`.
  - `business-chat`: the customer's side of a business chat (`createGroupViaLink'`, `Store/Groups.hs:887-908`);
    `/_get chat #<id> count=0` with `businessChat` and `viaGroupLinkUri`.
  - `report-stored`: bob's `/_report link #<id> service=on reason=spam <comment>` against the pages of the two
    test servers, one accepting and one with reports off, and a link of a server that is not running; the
    answer's `linkReport` with an answered, a `noReportPage` and a `failed` entry, `reportedAt` and `toService`;
    `/_get chat #<id> count=0` after it with `linkReported`; `/_get link report #<id>`.
  - `report-sent`: `/_send link report #<id>` answered `accepted` by a third client started with
    `/_start main=on snd_files=on service_requests=on`, whose address is `reportServiceAddress` of bob's config,
    as `testServiceRequestResponse` does (`tests/ChatTests/Direct.hs:2380-2400`); the answer's `serviceSentAt`.
  - `report-repeated`: `/_report link again #<id>` with the failed server started; its entry replaced,
    `reportedAt` and `toService` unchanged.
  - `contact-report-stored`: `/_report link @<id> service=off reason=content` for the contact; `/_get chat
    @<id> count=0` after it with `linkReported`.
- `report links of a group` (R1, R2, R4, R7, R11): the posts carry the link reported first, then the
  description's links, grouped by host with at most `maxReportLinks` each, the reason and the comment; a sixth
  server's links are left out; a server with onion hosts only gets `notSent` without a proxy and is posted to
  through the test proxy with one; the stored report holds the content of the group with its SimpleX name and
  verification, every host with its links and result.
- `report a contact and a business chat` (R1, R11): the address alone, the contact's profile as content.
- `send link report to the report service` (R7): the service checks each field of the `LinkReport` as section 4
  encodes it and answers `accepted`.
- `send link report not accepted`: `{"type": "error", "code": "badRequest"}` gives the command error and no
  `serviceSentAt`.
- `send link report without a report service`: the error with `reportServiceAddress = Nothing`; the timeout
  error with no service answering and `serviceRequestTimeout = 2` in the test's agent config; the error for a
  chat without a report; `/_get link report` for a chat without a report.
- `/Bot API docs/` (`tests/APIDocs.hs`: the documented command and response, the registrations, the generated
  files), `/Schema dump/` and `/Postgres schema dump/` (the dumps, the down migration, STRICT tables),
  `/Save query plans/` and `/previews recorded for the apps/` (`tests/MobileTests.hs:95`): the generated files
  change in the same commit (`TESTS.md:60, 114-125`).

iOS (`SimpleX Unit Tests`, `RecordedCore.replay`, `RecordedCore.swift:16-49`) and Kotlin (`desktopTest`,
`runComposeUiTest`, `LinkAlertsTest.kt:153-162`), each as `LinkAlertsTests` and `LinkAlertsTest` render
`GroupChatInfoView` and `GroupChatInfoLayout` (`LinkAlertsTest.kt:97-143`), and `ChatInfoView` and
`ChatInfoLayout`:
- R1, R9: the row is shown as the last row of the first section for `group-joined-via-link` and
  `channel-joined-via-link`, with the group's or channel's word, "Report contact" for `business-chat`, and hidden
  for `group-without-link`; the contact's row is shown for `contact-via-address` and for a contact whose profile
  holds an address, and hidden for a contact with neither; it reads "Your report" for `report-stored` and
  `contact-report-stored` and opens the report view; the form lists the recorded links, the link reported
  first, then the description's contact, group and channel links, each once.
- R2: "Send report" sends `/_report link` with the chat, the switch, the reason and the comment; the button is
  disabled until a reason is chosen or while the comment is over 1000 characters.
- R4: the answered, `noReportPage` and `failed` entries of `report-stored` give the alert of section 2; one
  host gives its answer, two hosts the summary.
- R5: a host that did not take the report shows the fallback alert with the page's text, the decided text and
  the buttons "Report" and "Cancel"; "Report" sends `/_send link report`, then "Report sent"; "Cancel" closes
  the form, and the row reads "Your report".
- R6: the switch is shown unless every link's host is under a `serverDomains` entry of the recorded operators,
  and is on; on, `/_report link` has `service=on` and `/_send link report` follows.
- R9: `report-stored` renders the report view from `/_get link report` with the reason, the time, the comment,
  each link with its result and "Report to SimpleX Chat" with "not sent"; `report-sent` with "sent"; the form is
  not reachable.
- R10: "Report again" is shown for `report-stored` and sends `/_report link again`, then `/_send link report`
  while `serviceSentAt` is absent; the view shows the new results; the button is absent when every link is
  `accepted`, `blocked` or `notHosted` and SimpleX Chat is sent or not a destination.
- Snapshots: the form, the report view, the group's and the contact's information views with the row in both
  states, in the iOS previews and the desktop snapshots.

## 8. Order of work

1. simplexmq, a branch of the fork, one pull request: the client module, `ReportResponse` moved with its JSON,
   the tests of section 7.
2. simplex-chat, this branch, one pull request opened as a draft with the title starting `DO NOT MERGE` and
   `cabal.project` referencing the commit of step 1 on the fork, each description starting with the link to the
   other (`~/.claude/agents/prompts/good-workflow-v1.md:38`): the migration, the core types, the commands, the
   docs entries and the regenerated files; iOS; Kotlin; tests and recordings; the app documents. No server
   change (D17). While `reportServiceAddress` is `Nothing`, `/_send link report` ends in the error of section
   4, shown as "Error sending report", and the report view shows "not sent".
3. The support bot is built with `LIBS=source` from a checkout of both simplex-chat branches, this one for the
   generated types and `ep/report-intake` for the bot, and deployed before either pull request merges; it
   accepts the report at the SimpleX team's address and gives that address link data with ratchet keys and a
   short link: the bot plan's order of work (`plans/2027-01-02-report-intake/3-spec.md`).
4. The pull request of step 1 merges; `cabal.project` references that simplex-chat/simplexmq commit,
   `scripts/nix/sha256map.nix` is updated, `DO NOT MERGE` leaves the title, `reportServiceAddress` is set to the
   short link of step 3, and the pull request of step 2 merges.
5. The user makes the library release on master, which publishes the packages: `core-release` with a new core
   version, which bumps the types version, then `prepare nodejs` (`docs/contributing/RELEASES.md:42-58,
   86-110`); the publish job publishes a version that is not on npm yet (`scripts/ci/packages_release.py:925-936`;
   `.github/workflows/build.yml:1907-1917`), and the in-tree versions, 7.2.1, are published already.
6. The bot's pull request bumps its `package.json` and `package-lock.json` to the published packages and merges
   last.
