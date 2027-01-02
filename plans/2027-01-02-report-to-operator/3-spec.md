# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions; the open points are
Q14, Q15 and Q17 to Q22. Line numbers are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555;
the limits of the report page are those of simplexmq branch `ep/report-limits` (8b1fbf2f, fork
evgeny-simplex/simplexmq).

## 1. Types

### Core

`src/Simplex/Chat/Types.hs`, after `GroupLink` (lines 614-621), with the JSON derivations beside those of
`PreparedGroup`, `GroupInfo` and `GroupLink` (lines 2400-2412):

```haskell
data LinkReport = LinkReport
  { link :: ConnLinkContact,
    profile :: GroupProfile,
    serverReports :: [ServerReport],
    reason :: Maybe BlockingReason,
    comment :: Text
  }

data ServerReport = ServerReport
  { host :: TransportHost,
    links :: NonEmpty ConnLinkContact,
    result :: ServerReportResult
  }

data ServerReportResult
  = SRAnswered {results :: NonEmpty LinkReportResult}
  | SRNoReportPage
  | SRFailed {status :: Maybe Int}
  | SRNotSent

data LinkReportResult
  = LRSent
  | LRBlocked {reason :: BlockingReason}
  | LRNotHosted
  | LRBusy

data GroupLinkReport = GroupLinkReport
  { reportedAt :: UTCTime,
    report :: LinkReport,
    toService :: Bool,
    serviceSentAt :: Maybe UTCTime
  }

$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "LR") ''LinkReportResult)
$(JQ.deriveJSON (taggedObjectJSON $ dropPrefix "SR") ''ServerReportResult)
$(JQ.deriveJSON defaultJSON ''ServerReport)
$(JQ.deriveJSON defaultJSON ''LinkReport)
$(JQ.deriveJSON defaultJSON ''GroupLinkReport)

instance ToField LinkReport where toField = toField . encodeJSON

instance FromField LinkReport where fromField = fromTextField_ decodeJSON
```

- `LinkReport`: the report to SimpleX Chat (D21, D22): `link`, the link the person joined through, in the form
  the app posts it (section 4): the short link when the app has it, else the full link the core keeps
  (`viaGroupLinkUri :: Maybe ConnReqContact`, `Types.hs:541`); `profile`, the group's profile with `image` set to
  `Nothing` (`GroupProfile`, lines 921-932); `serverReports`, one per post, a list that may be empty (D24);
  `reason` and `comment`, what the form sent to the servers, `reason` `Nothing` for Other.
- `ServerReport`: one post to one server (D8, D21): the links it carried, in the order of the post, and the
  post's outcome; a host's links beyond `maxLinksPerServer` form further entries of that host, of at most
  `maxLinksPerServer` links each, not posted. `host` is the host the request went to (`TransportHost`, simplexmq
  `Transport/Client.hs:71-75`, string JSON at lines 104-109): the apps have the link's hosts from the markdown
  parser and not its `SMPServer`, which also names the key hash (section 4; Q19).
- `ServerReportResult`: the page's answers, one per link in the order of the links, as the page's results list
  is ordered (`responsesPage`, simplexmq `Web/Reports.hs:359-364`; `processReport`, lines 584-585, called at
  346-348); an answer that is not the report page's, the server having no report page (section 4); a request
  without a readable answer, with the HTTP status, or `Nothing` without a response; and a post the app did not
  make, a
  server with onion hosts only while no SOCKS proxy is applied, or the entry of a host's links beyond the
  page's limit (D24).
- `LinkReportResult`: the page's answers `RRAccepted`, `RRBlocked reason`, `RRNotHosted` and `RRBusy`
  (`Web/Reports.hs:354-358, 365-369`). The payloads of both sums are record fields (the client type generator
  reads field names, `bots/src/API/TypeInfo.hs:141-142`), and the options are `taggedObjectJSON`, as the store's
  wire types (`StoreService.hs:255`; `sumTypeJSON` differs by platform, simplexmq `Parsers.hs:100-104`).
- `GroupLinkReport`: the group's report as the core stores it (D23): the time of the first send, the report with
  the results of the last send to each server, whether it is to go to SimpleX Chat, and when SimpleX Chat accepted
  it. The field instances of `LinkReport` are those of `UIThemeEntityOverrides` (`Types/UITheme.hs:196-200`).
- Existing types carry the rest: `ConnLinkContact` (`Types.hs:1950`, `ConnectionLink 'CMContact`, a full or a
  short link: its string instance, simplexmq `Agent/Protocol.hs:1708-1713`, parses through the one of
  `AConnectionLink`, lines 1715-1720) has string JSON (lines 1722-1727); `GroupProfile` and
  `BlockingReason` (`Protocol.hs:1798-1819`) are encoded by the core and decoded by the apps and the bot already;
  `NonEmpty` is an array in JSON and for the generator (`TypeInfo.hs:152-153`). Names follow the neighbours:
  constructors with the type's initials and record fields (`GroupLinkPlan`, `Controller.hs:1224-1233`).

`GroupInfo` (`Types.hs:518-544`) gets `linkReport :: Maybe GroupLinkReport` after `groupDomainVerified` (line
542): `Nothing` before a report. Its JSON instance is `defaultJSON` (line 2408), which omits absent fields
(simplexmq `Parsers.hs:143`), so the field is absent before a report.

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig, beside storeServiceAddress (line 155)
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand, beside APISendServiceRequest (line 454)
| APISetLinkReport {groupId :: GroupId, toService :: Bool, report :: LinkReport}
| APISendLinkReport {groupId :: GroupId}
```

Both commands are answered by `CRGroupInfo {user, groupInfo}` (line 852), the answer of `APIGroupInfo`
(`Commands.hs:2036-2037`), with the group as stored after the command, or by a command error (`CECommandError`,
line 1628).

`src/Simplex/Chat.hs`, `defaultChatConfig` (line 63): `reportServiceAddress` beside `storeServiceAddress` (line
74), a short link decoded with `strDecode` (`StrEncoding (ConnectTarget m)`, `Types.hs:1929`). Its value is the
support bot's short link once the bot's address has link data with ratchet keys (step 3 of the bot plan's order
of work, `plans/2027-01-02-report-intake/3-spec.md` on branch `ep/report-intake`), and `Nothing` before: the
full link the apps offer today, `adminContactReq` (`Library/Internal.hs:3578-3580`), has no address ratchet
keys, and a service request to it fails at once with `ASENotDRAddress` (simplexmq `Agent.hs:1765-1766`;
`testServiceRequestNonDRAddress`, `tests/ChatTests/Direct.hs:2443-2449`). D20: the same address as "Ask SimpleX
Team", under its own constant.

### The generated client types

The bot reads the report as `T.LinkReport` of `@simplex-chat/types`, generated from the core
(`packages/simplex-chat-client/types/typescript/src/types.ts:2`; `docs/contributing/TESTS.md:114`). `tests/APIDocs.hs`
requires every type that a documented command, response or event uses to be registered (`testTypesHaveDocs`,
lines 115-142), and `GroupInfo` is a field of documented responses, so `bots/src/API/Docs/Types.hs` gets
`deriving instance Generic` for the five types (beside lines 497-650) and their entries in `chatTypesDocsData`:
`(sti @GroupLinkReport, STRecord, "", [], "", "")`, `(sti @LinkReport, STRecord, "", [], "", "")`,
`(sti @ServerReport, STRecord, "", [], "", "")`, `(sti @ServerReportResult, STUnion, "SR", [], "", "")` and
`(sti @LinkReportResult, STUnion, "LR", [], "", "")` (beside lines 232, 312 and 323). `ConnLinkContact` and
`TransportHost` are emitted as strings (`bots/src/API/TypeInfo.hs:216, 236`), `UTCTime` as a primitive (line 70);
`GroupProfile` and `BlockingReason` are registered (`Types.hs:323, 232`).
The two commands are listed in `undocumentedCommands` (`bots/src/API/Docs/Commands.hs`, lines 360-460), as
`APIReportMessage` is (line 424), because `testCommandsHaveDocs` (`tests/APIDocs.hs:76-85`) requires each command
documented or listed. The test rewrites `types.ts`, the Python types and `bots/api/*.md`, and CI publishes the
changed files as an artifact to commit (`TESTS.md:125`). The unions are emitted as `type`-tagged TypeScript unions
(`Generate/TypeScript.hs:103-121`).

### The apps

Each app declares the five types, beside its `GroupProfile`, and reads two new fields of the group:

- iOS, `apps/ios/SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri: String?` and
  `GroupInfo.linkReport: GroupLinkReport?`, with the default `nil` as `relayOwnStatus` (`GroupInfo`, lines
  3063-3148); `LinkReport`, `ServerReport`, `ServerReportResult`, `LinkReportResult` and `GroupLinkReport` as
  `Codable`, the two sums reading and writing `type` and its field, with the existing `BlockingReason`
  (`APITypes.swift:1098-1101`, which gains `Encodable`); `GroupProfile` is `Codable` (line 3245).
- Kotlin, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`:
  `GroupInfo.viaGroupLinkUri: String? = null` and `GroupInfo.linkReport: GroupLinkReport? = null` (`GroupInfo`,
  lines 2793-2902); the five types as `@Serializable` classes, the two sums sealed with `@SerialName` tags,
  with the existing `BlockingReason` (`SimpleXAPI.kt:8618-8620`); `GroupProfile` is `@Serializable`
  (`ChatModel.kt:2977`).

The form's own state, in the new view of each app (section 6): the links, the reason (`ReportReason`, whose
values `spam`, `content` and `other` are the page's, `ChatTypes.swift:6318-6330`, `ChatModel.kt:5847-5857`), the
comment and the switch; `var postLinkReport`, a function variable like `sendSimpleXCmdStr`
(`SimpleXChat/API.swift:132`) and `chatSendCmdRetry` (replaced by `LinkAlertsTest.kt:158`), taking the report
page's URL, the links, the reason and the comment and returning a `ServerReportResult`; the constant
`maxLinksPerServer = 5`, the page's limit of links in one report (`maxReportLinks`, `Web/Reports.hs:290-291` on
`ep/report-limits`).

## 2. State machines

The form and the report view, in both apps:

```
state     event                                      next      effect
editing   reason chosen                              editing   Send report enabled
editing   Send report, iOS 15 or 16 with a proxy     warning   alert of D19: Send / Cancel
warning   Send                                       posting   as below, without the proxy
warning   Cancel                                     editing   form kept
editing   Send report                                posting   one postLinkReport per server with its links,
                                                               at most maxLinksPerServer; notSent for a
                                                               post not made (section 4)
posting   every server answered                      storing   apiSetLinkReport, service = the switch,
                                                               off when the switch is absent
storing   groupInfo, to_service on                   sending   apiSendLinkReport
storing   groupInfo, to_service off,
          every server took it                       sent      alert "Report sent" (D13)
storing   groupInfo, to_service off,
          a server did not take it                   failed    fallback alert (D15, D24)
storing   error                                      editing   alert "Error sending report" with the error
failed    Report                                     storing2  apiSetLinkReport service=on
failed    Cancel                                     closed    the row reads "Your report"
storing2  groupInfo                                  sending2  apiSendLinkReport
storing2  error                                      closed    alert "Error sending report" with the error;
                                                               the row reads "Your report"
sending2  groupInfo                                  sent      alert "Report sent", "The report was sent to
                                                               SimpleX Chat."
sending2  error                                      sent      alert "Error sending report" with the error
sending   groupInfo                                  sent      the alert of this round, ending "and to
                                                               SimpleX Chat."
sending   error                                      sent      the alert of this round, ending "Not sent to
                                                               SimpleX Chat:" and the error
sent      alert dismissed                            closed    the row reads "Your report"
view      Report again                               posting   the entries that did not take it, each as
                                                               one post; then as above, with the stored
                                                               to_service, and apiSendLinkReport only while
                                                               serviceSentAt is absent; with no server to post
                                                               to, sending at once, without apiSetLinkReport
```

The alerts (D13), from the results of the links posted in this round:
- One server, every link sent: "Report sent", "The report was sent to the server operator."
- One server, every link blocked: "Link already blocked", "The server operator has already blocked this link."
- One server, every link not hosted: "Link not found", "This link does not exist on this server."
- One server, answers of several kinds: "Report sent", one line per link.
- One server that did not take the report: "Error sending report", the page's text for a limit or a busy
  answer, "This server has no report page." for `noReportPage`, or, for a server the app did not post to, "This
  server is reachable only via Tor. Set a SOCKS proxy to send the report to it."
- Several servers, every one took it: "Report sent", "The report was sent to %d server operators."
- Several servers, one or more did not: "Error sending report", "The report was sent to %d of %d server
  operators."
- When the report went to SimpleX Chat in this round, the message ends with "and to SimpleX Chat."; when the
  send failed, with "Not sent to SimpleX Chat:" and the error; else, under
  "Error sending report", the fallback text follows, with the buttons "Report" and "Cancel" (D5, D15). After the
  fallback's "Report": "Report sent", "The report was sent to SimpleX Chat.", or "Error sending report" with the
  error when the send failed.

A server took the report when its result is `answered` with every link `sent`, `blocked` or `notHosted`; it did
not take it when a link is `busy`, or its result is `noReportPage`, `failed` or `notSent` (D14, D15, D24). The
alerts count hosts: a host took the report when each of its entries did.

## 3. Flows

The first report:

```mermaid
sequenceDiagram
  participant U as UI (form)
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  U->>C: /_get chat (existing): groupInfo with viaGroupLinkUri, linkReport, preparedGroup, groupProfile
  U->>C: parseSimpleXMarkdown (existing FFI): the description's links and hosts
  loop each server posted to
    U->>S: POST https://host/report (no Origin, via the SOCKS proxy when set)
    S-->>U: status and page
  end
  Note over U: a ServerReportResult per server, from the page or without a post
  U->>C: /_set link report, service as the switch, the LinkReport
  C-->>U: groupInfo with linkReport
  alt the switch on
    U->>C: /_send link report
    C->>B: service request to reportServiceAddress (one-time connection, private routing)
    B-->>C: accepted, or error with a code
    C-->>U: groupInfo with serviceSentAt, or the error
    Note over U: the alert of section 2, ending with and to SimpleX Chat.
  else the switch off, every server took the report
    Note over U: the alert of section 2
  else the switch off, a server did not take the report
    Note over U: the fallback alert of section 2, Report or Cancel
    opt Report
      U->>C: /_set link report service=on, the same LinkReport
      C-->>U: groupInfo with linkReport
      U->>C: /_send link report
      C->>B: service request to reportServiceAddress
      B-->>C: accepted, or error with a code
      C-->>U: groupInfo with serviceSentAt, or the error
    end
  end
  Note over U: the row reads Your report
```

"Report again":

```mermaid
sequenceDiagram
  participant U as UI (report view)
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  loop each server that did not take the report
    U->>S: POST https://host/report, its links
    S-->>U: status and page
  end
  U->>C: /_set link report with the stored flag, the entries of those servers replaced
  C-->>U: groupInfo with linkReport
  opt toService, no serviceSentAt
    U->>C: /_send link report
    C->>B: service request to reportServiceAddress
    B-->>C: accepted, or error with a code
    C-->>U: groupInfo with serviceSentAt, or the error
  end
  Note over U: the alerts of section 2, the fallback as above when toService is off
  Note over U: with no server to post to, /_send link report alone
```

## 4. Protocol and API

### The request to a server's page

The apps make the requests (Q14).

```
POST /report HTTP/1.1
Host: <host>
Content-Type: application/x-www-form-urlencoded
User-Agent: SimpleX Chat

links=<link>%0A<link>&reason=<spam|content|other>&comment=<comment>
```

- The links: the link the person joined through, as the short link of `preparedGroup.connLinkToConnect`
  (`Types.hs:596-603`; `CreatedConnLink`, simplexmq `Agent/Protocol.hs:1687`) when present, else
  `viaGroupLinkUri`; then the links of type `contact`, `group` or `channel` in `groupProfile.shortDescr` and
  `groupProfile.description`, in the order of the text, each once, without the joined-through link; every one of
  them is posted (D9), and the report to SimpleX Chat holds the first 20 distinct ones (Q22, below). The apps
  read them with the markdown parser they call for every message:
  `Format.simplexLink(showText, linkType, simplexUri, smpHosts)` (`ChatTypes.swift:6103`; `SimplexLinkType`,
  lines 6183-6188) and `Format.SimplexLink` (`ChatModel.kt:5545`; `SimplexLinkType`, lines 5717-5722), from
  `SimplexLink {linkType, simplexUri, smpHosts}`
  (`Markdown.hs:65, 122, 577-598`). Invitation and relay links are left out.
- The host of a link: `smpHosts` holds every host of the link's server (`uriHosts`, `Markdown.hs:584, 593`);
  the request goes to the first host that does not end in `.onion` (the core's `THDomainName`, simplexmq
  `Transport/Client.hs:71-75`), as `hostFromRelayLink` takes a host (`ChannelRelaysView.swift:161-171`;
  `ChannelRelaysView.kt:209-221`); with onion hosts only, to the first host, through the SOCKS proxy when one is
  set and applied (below), else the post is not made and the server's result is `notSent` under that host (D24).
- One request per host, with that host's links, one per line, at most `maxLinksPerServer` of them in the order
  above; a host's further links form further `ServerReport`s of that host, of at most `maxLinksPerServer` links
  each, with the result `notSent`, which "Report again" posts one by one, each entry as it is (a post of more
  links is refused with 400, `Web/Reports.hs:822` on `ep/report-limits`). The page takes one report per address
  in five minutes and three a day
  (`maxAddressReports`, `maxAddressReportsDay`, `allowReport`, `Web/Reports.hs:305-315, 587-597` on
  `ep/report-limits`), so a second post to the same host within five minutes, "Report again" for that second
  entry among them, is answered 429: `failed` 429, the alert of section 2 with the page's text and the fallback;
  after five minutes the post is taken, and the third post of a day to a host is the last taken that day.
- HTTPS on port 443, the deployment convention for the operators' web sites: the `[WEB] https` port is an ini
  value without a default (simplexmq `Server/Main.hs:591-595`), the SMP transport's convention is 443
  (`Server/CLI.hs:450-453`), and the SMP port serves the page too, with SNI (`Server.hs:211-214`); the system's
  certificate trust; the link's server port is not used. A server without port 443 gives `failed` without a
  status.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds. On iOS the requests to several hosts run at the same time; in Kotlin one at a
  time, under `previewMutex`, since `Authenticator.setDefault` is process-wide (`LinkPreviews.kt:45-48, 75-87`).
- Fields as `reportForm` names them (`Web/Reports.hs:860-876`): `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it (`Web/Reports.hs:786-788`); the comment is cut at `maxCommentLength` (lines
  286-287, checked at 775-776) and keeps its line ends as `cleanComment` does (lines 790-791). The form is
  URL-encoded as a browser encodes it.
- Proxy: when the core's `NetCfg.socksProxy` is set (`APITypes.swift:261`, `SimpleXAPI.kt:5436`), each request
  goes through that SOCKS5 proxy. The proxy is read from the same settings the core uses (`networkProxyDefault`
  on iOS, `AdvancedNetworkSettings.swift:40`; `appPrefs.networkProxy` in Kotlin, `NetworkAndServers.kt:60`
  and `SimpleXAPI.kt:3977-4028`). With `NetworkProxyAuth.isolate`, each request uses a random username and
  password, as `getLinkPreview` does (`LinkPreviews.kt:61-90`), so that Tor gives it its own circuit. iOS applies
  the proxy with `URLSessionConfiguration.proxyConfigurations` (Apple's API, iOS 17 and later, outside both
  repositories; the app's deployment target
  is 15.0, `SimpleX.xcodeproj/project.pbxproj:2399`); on iOS 15 and 16 with a proxy set, the form shows the
  warning of D19 and, on "Send", posts without the proxy, so a server with onion hosts only is `notSent`. Kotlin
  uses `URL.openConnection(proxy)` with the
  `Authenticator` gate of `getLinkPreview` (lines 48-90 and 124).
- A link is on a preset operator's server when one of the `serverDomains` of an operator of
  `ChatModel.conditions.serverOperators` (`ChatModel.swift:482`; `ChatModel.kt:280`; `ServerOperator`,
  `AppAPITypes.swift:1957`, `SimpleXAPI.kt:4959`) is a suffix of the link's host, the core's rule
  (`matchingHost`, `Operators.hs:465-468`; `operatorDomains`, lines 470-471, used at 510). The switch "Also
  report to SimpleX Chat" is shown unless every link is (D16).

### The server's answers

From `reportRoute` (`Web/Reports.hs:326-376`) and `withBody` (`Web/Reports.hs:754-768`); with reports off,
`reportsMiddleware` passes `/report` to the static site (`Web/Reports.hs:318`; `staticApp`, `Web.hs:143`), whose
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

The app reads the answer from the page's texts (D17), which are constants of `reportRoute`
(`Web/Reports.hs:370-376`; `tooManyReportsText` as on `ep/report-limits`, line 395):

| Text | Constant |
|---|---|
| `Report sent` | `reportSent` |
| `Connection is already blocked by server operator: Spam.` | `blockedText BRSpam` |
| `Connection is already blocked by server operator: Content violates conditions of use.` | `blockedText BRContent` |
| `This link does not exist on this server.` | `notHostedText` |
| `Reports are not accepted now, please try again later.` | `busyText` |
| `Too many reports were sent from your network, please try again later.` | `tooManyReportsText` |

A list page (`responsesPage`, `Web/Reports.hs:359-364`) holds `<ul class="reports-list">` with one `<li>` per
link: `<span class="reports-link">` with the link, HTML-escaped by `escapeHtml` (`Web/Reports.hs:833-840`), and
`<span class="reports-meta">` with one of the texts above. The app maps one request's answer to the
`ServerReportResult` of the post, `answered` with one `LinkReportResult` per link sent:

| Status | Body | Result of the post |
|---|---|---|
| 200 | a `reports-list` | `answered`: each link's `<li>`: `sent`, `blocked` with its reason, `notHosted`, `busy` |
| 200 | `blockedText` | `answered`: `blocked` with its reason |
| 200 | `reportSent` | `answered`: `sent` |
| 404 | `notHostedText` | `answered`: `notHosted` |
| 405 | `Only GET or HEAD is supported` | `noReportPage` |
| 200 or 404 | none of the texts | `noReportPage`: another server's page |
| 503 | any | `answered`: `busy` |
| any other status | | `failed` with the status |
| transport error, timeout | | `failed` without a status |
| not posted | | `notSent` |

The texts are matched as substrings of the decoded body; the reason is `spam` for the text ending in `Spam.` and
`content` for the other; the link of a `<li>` is unescaped before it is matched to a sent link. The page's text
of a 429 or 503 answer is shown in the alert of section 2.

### Core commands

Parsed in `chatCommandP` beside `"/_set custom #"` (`Library/Commands.hs:7026`) and `"/_service_request "` (line
6999), with `onOffP` (line 6904) and `jsonP` (line 7411):

- `/_set link report #<groupId> service=<on|off> <json>`, `json` a `LinkReport` → `CRGroupInfo` (Q21). Processed as
  `APISetGroupCustomData` (lines 1738-1742): the group is read, `setGroupLinkReport` (section 5) writes the
  report, the time of the first report and the flag, and the group is read again for the answer.
- `/_send link report #<groupId>` → `CRGroupInfo`. The group is read; without `linkReport`, `throwCmdError "no
  report"`; with `reportServiceAddress` absent, `throwCmdError "report service not configured"`; else
  `sendServiceRequestTo nm user target Nothing Nothing report` (lines 6569-6591; the agent's
  `serviceRequestTimeout`, 30 s, simplexmq `Agent/Env/SQLite.hs:238`, applies, `Agent.hs:1767`), with the stored
  report's `serverReports` cut to the first 20 distinct links (Q22): in each entry, in its order, the links among
  those 20 stay with their results, and an entry left without links is dropped; and the answer's `type`:
  `accepted` writes `serviceSentAt` (`setGroupLinkReportSent`, section 5) and answers with the group read again;
  `error` gives `throwCmdError ("report not accepted: " <> code)`; anything else `throwCmdError "invalid report
  response"`. A timeout is the agent's error (`A_SERVICE ASETimeout`), as for any service request.

### The message to SimpleX Chat

The `LinkReport` stored by `/_set link report`, encoded by the core as the request body to the bot's address: a
one-time reply queue on the person's server, the request sent through the person's SMP proxy, one answer. One
message per report, whatever the number of links and hosts; a report repeated to servers (D23) is not sent to
SimpleX Chat again once accepted. The support bot plan (`plans/2027-01-02-report-intake/`) reads it as
`T.LinkReport`:

```json
{
  "link": "<link>",
  "profile": {"displayName": "<name>", "fullName": "<full name>", "shortDescr": "<text>", "description": "<text>"},
  "serverReports": [
    {
      "host": "<host>",
      "links": ["<link>", "<link>"],
      "result": {"type": "answered", "results": [{"type": "sent"}, {"type": "blocked", "reason": "<spam|content>"}]}
    },
    {"host": "<host>", "links": ["<link>"], "result": {"type": "failed", "status": <status>}},
    {"host": "<host>", "links": ["<link>"], "result": {"type": "notSent"}}
  ],
  "reason": "<spam|content>",
  "comment": "<comment>"
}
```

- `link`: the link the person joined through, as posted: the short link when the app has it, else the full
  link; the same string as in its entry.
- `profile`: the profile as the apps hold it, without `image`; its `shortDescr` and `description` carry the
  description's links.
- `serverReports`: one per host, in the order of the links: the host the request went to, or would go to, the
  links and the post's result: `{"type": "answered", "results": [...]}` with one result per link in the order
  of the links, `{"type": "sent"}`, `{"type": "blocked", "reason": "spam" | "content"}`, `{"type": "notHosted"}`
  or `{"type": "busy"}`; `{"type": "noReportPage"}`; `{"type": "failed", "status": <status>}` (`status` absent
  without a response); or `{"type": "notSent"}`. A link a server did not have stays with `notHosted`, a limit
  answer is `failed` with 429, and a post not made is `notSent` (D14, D15, D24).
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty; the same for every host.

The report holds the first 20 distinct links of the stored report, since the bot refuses a report with more
(Q22): each entry keeps, in its order, its links among them with their results, and an entry left without links
is dropped; the links beyond are posted and shown in the report view, not reported to SimpleX Chat. The
response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest"}`. The bot answers `accepted` once
the report is valid; a repeated report is a new report to it.

### The stored report

`GroupInfo.linkReport`, as the apps read it from `/_get chat` and the answers of the two commands:

```json
{
  "reportedAt": "<time>",
  "report": {"link": "<link>", "profile": {}, "serverReports": [], "reason": "<spam|content>", "comment": "<comment>"},
  "toService": true,
  "serviceSentAt": "<time>"
}
```

- `reportedAt`: the time of `/_set link report` that stored the first report of the group; unchanged by a
  repeat.
- `report`: the last stored report, a snapshot at report time: the link, the profile and the links as sent,
  not refreshed from the group; a repeat replaces the `ServerReport` of each server posted to again.
- `toService`: the flag of the last `/_set link report`: the switch, or on after the fallback alert's "Report".
- `serviceSentAt`: the time SimpleX Chat accepted the report; absent before.

## 5. Database

One migration (Q20), `M20270102_link_reports`, in `src/Simplex/Chat/Store/SQLite/Migrations/` and
`src/Simplex/Chat/Store/Postgres/Migrations/`, listed in each `Migrations.hs` (`SQLite/Migrations.hs:188` and the
list's last entry; `Postgres/Migrations.hs:64` and its last entry) and in `simplex-chat.cabal` (lines 183 and
370), as `M20261107_link_notices` (which adds columns to `groups`, `SQLite/.../M20261107_link_notices.hs:21`,
`Postgres/.../M20261107_link_notices.hs:22`):

```sql
ALTER TABLE groups ADD COLUMN link_report TEXT;
ALTER TABLE groups ADD COLUMN link_reported_at TEXT;
ALTER TABLE groups ADD COLUMN link_report_service INTEGER NOT NULL DEFAULT 0;
ALTER TABLE groups ADD COLUMN link_report_service_sent_at TEXT;
```

PostgreSQL: `link_reported_at` and `link_report_service_sent_at` `TIMESTAMPTZ`, `link_report_service` `SMALLINT`,
as `silently_removed` and `relay_inactive_at` (`Postgres/Migrations/chat_schema.sql:1220`). The down migration
drops the four columns. The schema dumps and the query plans are rewritten by their tests (section 7).

`src/Simplex/Chat/Store/Shared.hs`: `groupInfoQueryFields` (lines 865-886) selects the four columns after
`g.group_domain_verified` (line 877), and so does the query of `Store/Connections.hs:153-190`, which selects the
group's columns by hand for a member's connection (line 163) and decodes them with `toGroupInfo` (lines
192-194); `GroupInfoRow` (line 725) and `toGroupInfo` (lines 733-745) read them into
`linkReport = GroupLinkReport <$> reportedAt_ <*> report_ <*> pure (unBI toService) <*> pure serviceSentAt_`.

`src/Simplex/Chat/Store/Groups.hs`, beside `setGroupCustomData` (lines 3730-3733):

```haskell
setGroupLinkReport :: DB.Connection -> User -> GroupInfo -> Bool -> LinkReport -> IO ()
-- UPDATE groups SET link_report = ?, link_reported_at = COALESCE(link_reported_at, ?), link_report_service = ?,
--   updated_at = ? WHERE user_id = ? AND group_id = ?

setGroupLinkReportSent :: DB.Connection -> User -> GroupInfo -> UTCTime -> IO ()
-- UPDATE groups SET link_report_service_sent_at = ?, updated_at = ? WHERE user_id = ? AND group_id = ?
```

The columns go with the group: a deleted group deletes its report. `via_group_link_uri` (`Store/Shared.hs:877`),
the prepared group's link columns and the group profile already hold the report's inputs.

## 6. Changes by module

### Core

- `Types.hs`: the four types of section 1 with their JSON and field instances; `GroupInfo.linkReport`.
- `Controller.hs`: `reportServiceAddress`; `APISetLinkReport`, `APISendLinkReport`.
- `Chat.hs`: `reportServiceAddress` in `defaultChatConfig`.
- `Library/Commands.hs`: the parsers and the processing of section 4.
- `Store/Shared.hs`, `Store/Groups.hs`, the migrations and `simplex-chat.cabal`: section 5.
- `bots/src/API/Docs/Commands.hs` and `bots/src/API/Docs/Types.hs`: the entries of section 1; the generated
  files `bots/api/TYPES.md`, `packages/simplex-chat-client/types/typescript/src/types.ts`, the Python types, the
  schema dumps, `chat_query_plans.txt` and `tests/fixtures/api/previews.json`, committed from the CI artifact;
  `scripts/ci/README.md:81`, the fixture tests and their folders, with `/app fixtures: link reports/` and
  `tests/fixtures/api/reports`.

### iOS

- `SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`, `GroupInfo.linkReport`; the four types.
- `SimpleXChat/APITypes.swift`: `BlockingReason: Encodable`.
- `Shared/Model/AppAPITypes.swift`: `case apiSetLinkReport(groupId: Int64, toService: Bool, report: LinkReport)` and
  `case apiSendLinkReport(groupId: Int64)` beside `apiReportMessage` (line 56), with the strings
  `"/_set link report #\(groupId) service=\(onOff(toService)) \(encodeJSON(report))"` and
  `"/_send link report #\(groupId)"` beside line 268 and their names beside line 485.
- `Shared/Model/SimpleXAPI.swift`: `apiSetLinkReport(_:toService:report:) async throws -> GroupInfo` and
  `apiSendLinkReport(_:) async throws -> GroupInfo`, reading `.groupInfo` as `apiGetUpdatedGroupLinkData` does
  (lines 961-965) and throwing `r.unexpected` otherwise, as `apiContactInfo` (lines 967-970).
- `Shared/Views/Chat/Group/GroupChatInfoView.swift`: today the first section of a group (lines 142-155) holds
  "Create group link" or "Group link" (`groupLinkButton`, lines 662-671, `canAddMembers`, `ChatTypes.swift:3113-3115`),
  "Chats with members" (`memberSupportButton`, lines 796-814), "Member reports" (`GroupReportsChatNavLink`, line
  816, `canModerate`, `ChatTypes.swift:3117-3119`) and "Chat with admins" (`UserSupportChatNavLink`, lines
  764-794, `showUserSupportChat`, lines 104-106: an active member below moderator with member support on, whose
  default is on, `Types/Preferences.hs:613`, or any member with a support chat); a
  channel's first section is at lines 108-140. `reportGroupButton()` is added as the last row of both sections
  (after line 134 and after line 153): with `groupInfo.linkReport != nil`, a `NavigationLink` with
  `Label("Your report", systemImage: "exclamationmark.octagon")` to `LinkReportView`; else, when
  `groupInfo.viaGroupLinkUri != nil` or the parsed `shortDescr` or `description` has a `simplexLink` format of type
  `contact`, `group` or `channel` (D11; Q15 for business chats), a `NavigationLink` with `Label("Report group",
  systemImage: "exclamationmark.octagon")` to `ReportGroupLinksView`, "Report channel" when `groupInfo.useRelays`,
  as `groupLinkButton`. The neighbours use `flag` three times (lines 781, 806, 835).
- `Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new): a `List` as `GroupWelcomeView.editorView`
  (`GroupWelcomeView.swift:72-114`): the section "Report to servers" with one row per link, the link's text;
  the reason as `WrappedPicker("Reason", selection:)` over `ReportReason?` (`CustomTimePicker.swift:223-240`, as
  `ChatTTLOption`, `ChatInfoView.swift:672-682`, and `sendReceiptsOption`, `GroupChatInfoView.swift:978-989`),
  with no selection at first; the comment as a `TextEditor` with the footer "Comment too long" in red past 1000
  characters (as "Message too large", lines 106-109); the switch as a `Toggle` with its footer; the button as
  `saveButton` (lines 111-113), disabled until a reason is chosen or while the comment is too long.
  `postLinkReport` with `URLSession(configuration:)` built from `.ephemeral` with `httpCookieStorage` nil,
  `urlCache` nil and the proxy of section 4, a delegate that refuses redirects; one request per host with a
  task group; the answers read as section 4 states; then `apiSetLinkReport`, `apiSendLinkReport` and
  `chatModel.updateGroup` (`ChatModel.swift:669-671`) with each answer; the alerts of section 2 with
  `showAlert(_:message:actions:)` (`ShareSheet.swift:61-69`) and the fallback and the warning of D19 with
  `showAlert(title:message:buttonTitle:buttonAction:cancelButton:)` (lines 38-55). The posting, the reading of
  the answers and the calls of the two commands are one function, `sendLinkReport(servers:)`, that the report
  view calls too.
- `Shared/Views/Chat/Group/LinkReportView.swift` (new): a `List` with the navigation title "Your report": the
  first section with the row "‹Reason› · ‹time›" (`localTimestamp`, `ChatItemInfoView.swift:652`, of
  `reportedAt`) and, when the comment is not empty, the comment's row; the section "Report to servers" with one
  row per link of each `ServerReport`, the link's text and, at the trailing edge in `theme.colors.secondary`,
  the word of its answer or of the post's result: "sent", "already blocked", "not found", "not accepted now",
  "no report page", "failed", "not sent"; when `toService`, the section with the row "Report to SimpleX Chat" and
  "sent" or "not sent"; when a server did not take the report (section 2), or `toService` without
  `serviceSentAt`, the section with the button "Report again" and the footer "Sends the report to the servers
  that did not take it, and to SimpleX Chat when it was not sent." "Report again" calls
  `sendLinkReport(servers:)` with the entries that did not take the report, each as one post; the view shows
  the group's `linkReport` as the model holds it, so it is current after each answer. The layout is that of the
  relay reports branch's report view (fork `ep/relay-operator-reports`, `ChannelReportView.swift:10-46`: the
  first row with the reason and the time, the text, one row per
  destination with its status, a footer, and "Report again" in its own section), and the row's change of label
  after a report is that of its information view (`GroupChatInfoView.swift` on that branch, lines 784-786).
- Previews: `ReportGroupLinksView_Previews` (the form with two hosts), `LinkReportView_Previews` (the view with
  a sent, a blocked and a failed link, and "Report again") and `GroupChatInfoView_Report_Previews` (the view of
  `previewGroup(.member)`, line 1300, with `viaGroupLinkUri` set, and the same with `linkReport` set), added to
  `previewScenes()` (`SimpleX Snapshots/SnapshotTests.swift:1037-1239`); the commands they send are added to
  `previewCommands` of `testPreviewsFixture` (`tests/MobileTests.hs:209-222`), which writes
  `tests/fixtures/api/previews.json`, committed from the run (`TESTS.md:269-273`).
- `product/views/group-info.md` (the Group Management Section table, lines 49-56, and Channel Info Layout, lines
  141-149), `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md` (2.3, line 96), `spec/impact.md`
  (the `GroupChatInfoView.swift` row, line 67, and rows for the two new files).
- Strings: code literals, as the app's strings are (`LOCALIZATION.md`); the English export is
  `SimpleX Localizations/en.xcloc/Localized Contents/en.xliff`.

### Kotlin

- `model/ChatModel.kt`: `GroupInfo.viaGroupLinkUri`, `GroupInfo.linkReport`; the four types.
- `model/SimpleXAPI.kt`: `CC.ApiSetLinkReport(groupId, toService, report)` and `CC.ApiSendLinkReport(groupId)`
  beside `ApiReportMessage` (line 4139; strings beside 4351, names beside 4557);
  `ChatController.apiSetLinkReport(rh, groupId, toService, report): GroupInfo?` and
  `apiSendLinkReport(rh, groupId): GroupInfo?`, reading `CR.CRGroupInfo` as `apiGetUpdatedGroupLinkData` does
  (lines 1588-1592) and otherwise showing the error with `apiErrorAlert`, as `sendCommandOkResp` does (lines
  2859-2864), and returning null.
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  (lines 48-91) under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: today the first `SectionView` of a group (lines 780-805) holds
  `CreateGroupLinkButton` or `GroupLinkButton` (lines 1339-1357), `MemberSupportButton` (1118-1132),
  `GroupReportsButton` (1144-1158) and `UserSupportChatButton` (572-604), and the divider after it is drawn only
  when a row is shown (`anyTopSectionRowShow`, lines 731 and 807-808); a channel's first section is at lines
  737-763. `reportGroupLinks: () -> Unit` and `showLinkReport: () -> Unit` are added to `GroupChatInfoLayout`
  (line 606), and `ReportGroupButton` (a `SettingsActionItem` with `ic_report`, `SettingsView.kt:393-399`; the
  icon exists, `DeveloperView.kt:74`) as the last row of both sections (after line 762 and after line 804): with
  `groupInfo.linkReport != null` the text "Your report" and `showLinkReport`; else, under the condition of iOS
  (`parseToMarkdown`, as `hostFromRelayLink`, `ChannelRelaysView.kt:209-221`), "Report group" or "Report channel"
  and `reportGroupLinks`; both set `anyTopSectionRowShow`. `GroupChatInfoView` opens each view with
  `ModalManager.end.showCustomModal` as the welcome message (line 156). `LinkAlertsTest` (`desktopTest`, lines
  103-134) passes the new parameters.
- `views/chat/group/ReportGroupLinksView.kt` (new): `ModalView` with `ColumnWithScrollBar` and `AppBarTitle` as
  `GroupWelcomeView` (`WelcomeMessageView.kt:60-95`); the section "Report to servers" as `SectionView` rows with
  the links' text; the reason with `ExposedDropDownSettingRow` (`ExposedDropDownSettingRow.kt:156-171`, as
  `SendReceiptsOption`, `GroupChatInfoView.kt:1163-1170`, and `RoleSelectionRow`, `GroupMemberInfoView.kt:931-938`),
  with no selection at first; the comment with `TextEditor` (`TextEditor.kt:29-39`) and `SectionTextFooter` in
  red past 1000 characters (as `WelcomeMessageView.kt:112-115`); the switch with `PreferenceToggle`
  (`SettingsView.kt:446-459`); the button as `SaveButton` (lines 165-171). `postLinkReport` with
  `HttpURLConnection`, `instanceFollowRedirects = false`, the headers of section 4, one request per host, one at
  a time under `previewMutex`; the answers read as section 4 states; then the two commands and
  `chatModel.chatsContext.updateGroup` (`ChatModel.kt:535`) with each answer; the alerts with
  `AlertManager.shared.showAlertMsg` (`AlertManager.kt:222-269`) and, for the fallback and the warning,
  `showAlertDialog` (lines 135-184). The
  posting, the reading and the commands are one function, `sendLinkReport`, shared with the report view.
- `views/chat/group/LinkReportView.kt` (new): `ModalView` with `AppBarTitle("Your report")`; the rows of the iOS
  view as `SectionView` rows, the result's word at the trailing edge in `MaterialTheme.colors.secondary`; the
  time with `localTimestamp` (`ChatModel.kt:4368`); "Report again" as a `SectionItemView` button with
  `SectionTextFooter`.
- Previews: `PreviewReportGroupLinksLayout`, `PreviewLinkReportLayout` and `PreviewGroupChatInfoLayoutReport` (the
  row in both states), each added to `previewScenes` of `SnapshotTest.kt` (lines 67-201), which
  `everyPreviewIsRendered` (lines 248-251) requires.
- `moko-resources/base/strings.xml`: the strings below, beside `group_reports_member_reports` (line 576),
  `button_support_chat` (line 2068) and `member_support` (line 2608).
- `product/views/group-info.md` (Group Management Section, lines 49-60) and `spec/impact.md`, as for iOS.

### Strings

| Key (English) | Where |
|---|---|
| Report group | the row, a group |
| Report channel | the row, a channel |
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
| the fallback text of D5, with "group link" | fallback alert |
| the fallback text of D5, with "channel link" | fallback alert |
| Report | fallback alert button (exists) |
| SOCKS proxy not used | warning title (D19, iOS 15 and 16) |
| Reports through a SOCKS proxy need iOS 17. Send the report without the proxy? | warning (D19) |
| Send | warning button (exists) |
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
(`docs/contributing/TESTS.md`, "App fixtures", line 141); HTTP is replaced through `postLinkReport`.

Core, `describe "link reports"` in `tests/ChatTests/Groups.hs`:
- `app fixtures: link reports`, writing `tests/fixtures/api/reports/` with `apiFixture`
  (`tests/ChatTests/Utils.hs:1018-1021`), as `testGroupNoticeFixtures` does (`Groups.hs:3717-3721`, listed at line
  199); `stableJSON` gets `link` in its string keys (`Utils.hs:1111`), `reportedAt` and `serviceSentAt` in its time
  keys (line 1108), and `links` as `groupRelays` is handled (line 1113):
  - `group-joined-via-link`: bob joins alice's group through its short link; the group's description holds an
    address link on the second test server and a group link on the first; `/_get chat #<id> count=0` and the
    markdown parses of the description texts.
  - `channel-joined-via-link`: the same for a channel without description links (`memberJoinChannel`,
    `Groups.hs:12664-12702`).
  - `group-without-link`: alice's own group; `/_get chat #<id> count=0` with no `viaGroupLinkUri`.
  - `report-stored`: bob's `/_set link report #<id> service=on {...}` with an answered server (a sent, a blocked
    and a not-hosted link), a server without a report page, a failed and a not-sent server; the answer's
    `linkReport` with `reportedAt` and `toService`; `/_get chat #<id> count=0` after it.
  - `report-sent`: `/_send link report #<id>` answered `accepted` by a third client started with
    `/_start main=on snd_files=on service_requests=on`, whose address is `reportServiceAddress` of bob's config,
    as `testServiceRequestResponse` does (`tests/ChatTests/Direct.hs:2380-2400`); the answer's `serviceSentAt`.
  - `report-repeated`: `/_set link report #<id> service=off {...}` with the failed server's result replaced;
    `reportedAt` unchanged.
- `send link report to the report service` (R7): the service checks each field of the `LinkReport` as section 4
  encodes it and answers `accepted`; a stored report with 21 distinct links reaches it with the first 20, the
  21st link and its result removed from its entry, or the entry removed (Q22).
- `send link report not accepted`: `{"type": "error", "code": "badRequest"}` gives the command error and no
  `serviceSentAt`.
- `send link report without a report service`: the error with `reportServiceAddress = Nothing`; the timeout
  error with no service answering and `serviceRequestTimeout = 2` in the test's agent config; the error for a
  group without a report.
- `/Bot API docs/` (`tests/APIDocs.hs`: the registrations, the generated files), `/Schema dump/` and
  `/Postgres schema dump/` (the dumps, the down migration, STRICT tables), `/Save query plans/` and
  `/previews recorded for the apps/` (`tests/MobileTests.hs:95`): the generated files change in the same commit
  (`TESTS.md:60, 114-125`).

iOS (`SimpleX Unit Tests`, `RecordedCore.replay`, `RecordedCore.swift:16-49`) and Kotlin (`desktopTest`,
`runComposeUiTest`, `LinkAlertsTest.kt:153-162`), each as `LinkAlertsTests` and `LinkAlertsTest` render
`GroupChatInfoView` and `GroupChatInfoLayout` (`LinkAlertsTest.kt:97-143`):
- R1, R9: the row is shown as the last row of the first section for `group-joined-via-link` and
  `channel-joined-via-link`, with the group's or channel's word, and hidden for `group-without-link`; it reads
  "Your report" for `report-stored` and opens the report view; the form lists the recorded links, the short
  joined-through link first, then the description's contact, group and channel links, each once.
- R2: the form posts to `https://<host>/report` of each host with the method, headers and body of section 4,
  that host's links one per line and at most `maxLinksPerServer`; the button is disabled until a reason is
  chosen; the comment is cut at 1000 characters and sent to every host.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16 the warning of D19 is
  shown, "Cancel" posts nothing, "Send" posts without the proxy.
- R4: each body of section 4 gives the `LinkReportResult` of its row, for one link and for a list page, with the
  link unescaped; one host gives the alert of section 2 for its answers; two hosts give the summary; a server
  with onion hosts only gets `notSent` without a request while no proxy is applied, and is posted to through
  the proxy when one is; a host's links beyond `maxLinksPerServer` form a second entry with `notSent`.
- R5: a host that did not take the report shows the fallback alert with the page's text, the decided text and
  the buttons "Report" and "Cancel"; "Report" sends `/_set link report` with `service=on` and `/_send link
  report`, then "Report sent"; "Cancel" closes the form, and the row reads "Your report".
- R6: the switch is shown unless every link's host is under a `serverDomains` entry of the recorded operators,
  and is on; on, `/_set link report` has `service=on` and `/_send link report` follows the servers' answers.
- R7: the `LinkReport` sent holds the joined-through link, the profile without `image`, every host with its
  links and result, a `notHosted` link, a `failed` 429 and a `notSent` among them, the reason and the comment.
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `failed`; Kotlin:
  `instanceFollowRedirects` is false).
- R9: `report-stored` renders the report view with the reason, the time, the comment, each link with its result
  and "Report to SimpleX Chat" with "not sent"; `report-sent` with "sent"; the form is not reachable.
- R10: "Report again" is shown for `report-stored` and posts only the links of the servers that did not take
  the report, the onion host among them once a proxy is set; the answers give
  `/_set link report` with the stored flag and the replaced results, then `/_send link report` while
  `serviceSentAt` is absent; the view shows the new results; the button is absent when every link is `sent`,
  `blocked` or `notHosted` and SimpleX Chat is sent or not a destination.
- Snapshots: the form, the report view and the information view with the row in both states, in the iOS
  previews and the desktop snapshots.

## 8. Order of work

1. simplex-chat, this branch, one pull request: the migration, the core types, the commands, the docs entries and
   the regenerated files; iOS; Kotlin; tests and recordings; the app documents. No server change (D17). While
   `reportServiceAddress` is `Nothing`, `/_send link report` ends in the error of section 4, shown as "Error
   sending report", and the report view shows "not sent".
2. The support bot is built with `LIBS=source` from a checkout of both branches, this one for the generated
   types and `ep/report-intake` for the bot, and deployed before either pull request merges; it accepts the
   report at the SimpleX team's address and gives that address link data with ratchet keys and a short link:
   the bot plan's order of work (`plans/2027-01-02-report-intake/3-spec.md`).
3. The pull request of step 1 sets `reportServiceAddress` to that short link and merges.
4. The user makes the library release on master, which publishes the packages: `core-release` with a new core
   version, which bumps the types version, then `prepare nodejs` (`docs/contributing/RELEASES.md:42-58,
   86-110`); the publish job publishes a version that is not on npm yet (`scripts/ci/packages_release.py:925-936`;
   `.github/workflows/build.yml:1907-1917`), and the in-tree versions, 7.2.1, are published already.
5. The bot's pull request bumps its `package.json` and `package-lock.json` to the published packages and merges
   last.
