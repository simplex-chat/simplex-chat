# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions.
The one open point, Q14, is written here as recommended. Line numbers are those of simplex-chat master
cbd99fbd8 and simplexmq master ad705f555.

## 1. Types

### Core

`src/Simplex/Chat/Types.hs`, after `GroupLink` (lines 614-621):

```haskell
data LinkReportInfo = LinkReportInfo
  { links :: NonEmpty ReportLink,
    servers :: NonEmpty ReportServer,
    reportService :: Bool
  }

data ReportLink = ReportLink
  { link :: ConnectionLink 'CMContact,
    source :: ReportLinkSource,
    server :: SMPServer
  }

data ReportLinkSource = RLSJoined | RLSDescription

data ReportServer = ReportServer
  { server :: SMPServer,
    host :: Text,
    reportPage :: Maybe Text,
    presetServer :: Bool
  }

data OperatorReport = OperatorReport
  { host :: Text,
    links :: NonEmpty (ConnectionLink 'CMContact),
    result :: OperatorReportResult
  }

data OperatorReportResult
  = ORSent
  | ORAnswered {answers :: NonEmpty LinkAnswer}
  | ORFailed {status :: Int, text :: Maybe Text}
  | ORNoResponse
  | ORNoReportPage
  | ORNotSent

data LinkAnswer = LinkAnswer
  { link :: ConnectionLink 'CMContact,
    answer :: LinkAnswerType,
    reason :: Maybe BlockingReason
  }

data LinkAnswerType = LAAccepted | LABlocked | LANotHosted | LABusy

data LinkReportRequest = LinkReportRequest
  { version :: Int,
    request :: LinkReportCommand
  }

data LinkReportCommand = LRCReportLinks
  { links :: NonEmpty (ConnectionLink 'CMContact),
    reason :: Maybe BlockingReason,
    comment :: Text,
    operatorReports :: NonEmpty OperatorReport,
    appVersion :: Text
  }

data LinkReportResponse
  = LRRAccepted
  | LRRError {code :: Text}
```

- `links`: first the link the person joined through (`RLSJoined`): the short link when the app has it
  (`preparedGroup.connLinkToConnect`, `Types.hs:596-603`, `CreatedConnLink`, simplexmq `Agent/Protocol.hs:1687`),
  else the full link (`viaGroupLinkUri`, `Types.hs:541`; written by `setPreparedGroupLinkInfo_` and
  `setViaGroupLinkUri`, `Store/Shared.hs:1002-1030`, called from `Store/Direct.hs:194-195`, `Store/Groups.hs:907`,
  `Store/Groups.hs:2344` and `Library/Subscriber.hs:2848`); then the address, group and channel links of
  `groupProfile.shortDescr` and `groupProfile.description` (`RLSDescription`), in the order of the text, each
  once, without the joined-through link. The description links are the `SimplexLink` formats of
  `parseMaybeMarkdownList` (`Markdown.hs:192-193`) whose `linkType` is `XLContact`, `XLGroup` or `XLChannel`
  (`Markdown.hs:65, 122, 577-598`); invitation and relay links are left out.
- `servers`: one entry per distinct `server` of `links`, in the order of the links. `server` is `qServer` of the
  first queue of a full link (`ConnReqUriData.crSmpQueues`, `Agent/Protocol.hs:1895-1898`; `SMPQueueAddress.smpServer`,
  lines 1483-1487) or the server of a short link (`CSLContact _ _ srv _`, line 1622), as `uriHosts` takes it for
  the markdown (`Markdown.hs:584, 593`). `host` is the first `THDomainName` host of the server
  (`TransportHost`, simplexmq `Transport/Client.hs:71-75`), or its first host when it has none. `reportPage` is
  `https://<host>/report`, `Nothing` when the server has no domain host. `presetServer`: a host of `server` is
  a host of an SMP server of an operator of `presetServers` in `ChatConfig` (`Controller.hs:168`; `Chat.hs:83-104`;
  the lists `simplexChatSMPServers` and `fluxSMPServers`, `Operators/Presets.hs:56-59`); `allPresetServers`
  (`Presets.hs:51-54`) is not used, as it holds a test server "not preset in the clients".
- `reportService`: `reportServiceAddress` of `ChatConfig` is set; the apps show the switch "Also report to
  SimpleX Chat" (D10, D16) and offer the fallback's "Report" button only when it is true.
- `OperatorReport`: one per server the app posted to, or would have: `host` is the server's `host`; `links`
  the links the app sent to it, or meant to.
- `OperatorReportResult`: `ORSent`, the page answered 200 with none of the texts of section 4; `ORAnswered`,
  the page's answer for each link; `ORFailed`, another HTTP status with the page's text when the app has it;
  `ORNoResponse`, a connection failure or timeout; `ORNoReportPage`, a server without a report page or without
  a domain host; `ORNotSent`, an attempt the app did not make.
- `appVersion`: `versionNumber` of the core (`Controller.hs:117`).
- JSON, placed with the derivations of `PreparedGroup`, `GroupInfo` and `GroupLink` (`Types.hs:2400-2412`):
  `LinkReportInfo`, `ReportLink`, `ReportServer`, `OperatorReport`, `LinkAnswer` and `LinkReportRequest` with
  `defaultJSON`; `ReportLinkSource` with `enumJSON $ dropPrefix "RLS"`; `LinkAnswerType` with
  `enumJSON $ dropPrefix "LA"`; `OperatorReportResult` with `taggedObjectJSON $ dropPrefix "OR"`;
  `LinkReportCommand` with `taggedObjectJSON $ dropPrefix "LRC"`; `LinkReportResponse` with
  `taggedObjectJSON $ dropPrefix "LRR"`. `BlockingReason`, `SMPServer` and `ConnectionLink` have string JSON
  instances in simplexmq (`Protocol.hs:1350, 1798-1819`; `Agent/Protocol.hs:1722`).

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig, beside storeServiceAddress (line 155)
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand, beside APIGetGroupLink (line 497) and APIReportMessage (line 432)
| APIGetLinkReportInfo {groupId :: GroupId}
| APISendLinkReport
    { groupId :: GroupId,
      operatorReports :: NonEmpty OperatorReport,
      reason :: Maybe BlockingReason,
      comment :: Text
    }

-- ChatResponse, beside CRGroupLink (line 958)
| CRLinkReportInfo {user :: User, groupInfo :: GroupInfo, linkReportInfo :: LinkReportInfo}
| CRLinkReportSent {user :: User}
```

`src/Simplex/Chat.hs`, `defaultChatConfig` (line 63): `reportServiceAddress`, beside `storeServiceAddress` (line
74), which is a short link decoded with `strDecode` (`StrEncoding (ConnectTarget m)`, `Types.hs:1929`;
`ConnectTarget`, lines 1894-1898). Its value is `Nothing` until the support bot's address has a short link with
ratchet keys, then that short link, as `storeServiceAddress` names the store's (D20: the same address as "Ask
SimpleX Team", under its own constant). The full link the apps offer today, `adminContactReq`
(`Library/Internal.hs:3578-3580`, `simplexTeamContactProfile`, lines 3588-3596), is a v1 contact link without
address ratchet keys: a service request to it fails at once with `ASENotDRAddress` (simplexmq `Agent.hs:1765-1766`;
`testServiceRequestNonDRAddress`, `tests/ChatTests/Direct.hs:2443-2449`). The bot gets the short link with
`APIAddMyAddressShortLink` and `pqRatchet` on (`Controller.hs:602`; `Library/Commands.hs:2608-2611`,
`setMyAddressData`, lines 4266-4281), as the bot plan's "The bot's address today and after" and step 3 of its
order of work state (`plans/2027-01-02-report-intake/3-spec.md` on branch `ep/report-intake`); the core resolves
a short link target to a request with keys (`resolveShortLink`, `Library/Commands.hs:6591`).

### iOS

`apps/ios/SimpleXChat/ChatTypes.swift`, `GroupInfo` (lines 3063-3148) and beside `PreparedGroup` (lines
3150-3154):

```swift
public struct GroupInfo {
    // existing fields
    public var viaGroupLinkUri: String? = nil
}

public enum BlockingReason: String, Codable, Hashable {
    case spam
    case content
}

public struct LinkReportInfo: Decodable {
    public var links: [ReportLink]
    public var servers: [ReportServer]
    public var reportService: Bool
}

public struct ReportLink: Decodable, Identifiable {
    public var link: String
    public var source: ReportLinkSource
    public var server: String
    public var id: String { link }
}

public enum ReportLinkSource: String, Decodable {
    case joined
    case description
}

public struct ReportServer: Decodable {
    public var server: String
    public var host: String
    public var reportPage: String?
    public var presetServer: Bool
}

public struct OperatorReport: Encodable {
    public var host: String
    public var links: [String]
    public var result: OperatorReportResult
}

public enum OperatorReportResult: Encodable {
    case sent
    case answered(answers: [LinkAnswer])
    case failed(status: Int, text: String?)
    case noResponse
    case noReportPage
    case notSent
}

public struct LinkAnswer: Encodable {
    public var link: String
    public var answer: LinkAnswerType
    public var reason: BlockingReason?
}

public enum LinkAnswerType: String, Encodable {
    case accepted
    case blocked
    case notHosted
    case busy
}
```

`OperatorReportResult` encodes as the core decodes it: `{"type": "sent"}`, `{"type": "answered", "answers": [...]}`,
`{"type": "failed", "status": 503, "text": "..."}`.

`apps/ios/Shared/Model/AppAPITypes.swift`, beside `apiReportMessage` (line 56) and `apiGetGroupLink` (line 93),
with the command strings (lines 268 and 312) and names (line 523), and beside the response `groupLink` (line 1072):

```swift
// ChatCommand
case apiGetLinkReportInfo(groupId: Int64)                      // "/_report info #\(groupId)"
case apiSendLinkReport(groupId: Int64, operatorReports: [OperatorReport], reason: BlockingReason?, comment: String)
                                                                // "/_report links #\(groupId) \(json)"
// ChatResponse2
case linkReportInfo(user: UserRef, groupInfo: GroupInfo, linkReportInfo: LinkReportInfo)
case linkReportSent(user: UserRef)
```

`apps/ios/Shared/Model/SimpleXAPI.swift`, beside `apiGetGroupLink` (lines 2177-2186):
`apiGetLinkReportInfo(_ groupId: Int64) async throws -> LinkReportInfo` and
`apiSendLinkReport(_ groupId: Int64, operatorReports:reason:comment:) async throws`, both through `chatApiSendCmd`
(line 122) with `throw r.unexpected` on any other result, as `apiGetGroupLink` has it (line 2184).

`apps/ios/Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new):

```swift
enum ServerAnswer {
    case sent
    case answered([LinkAnswer])
    case tooManyReports(retryAfter: Int?)
    case busy
    case noReportPage
    case failed(status: Int?, text: String?)
}

struct LinkReportForm {
    var links: [String]
    var reason: BlockingReason?
    var comment: String
}

var postLinkReport: (URL, LinkReportForm, Bool) async -> ServerAnswer

let maxLinksPerServer = 5
```

`postLinkReport` is a variable, like `sendSimpleXCmdStr` (`SimpleXChat/API.swift:132`) and `chatJsonLength`
(line 179), so that tests replace it; its `Bool` is whether the proxy is applied. `maxLinksPerServer` is the
page's limit of links in one report after the change in progress in simplexmq (`maxReportLinks`,
`Web/Reports.hs:283-284`, 20 today).

### Kotlin

`apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`, `GroupInfo` (lines
2793-2902) and beside `PreparedGroup` (lines 2904-2909): the same types as `@Serializable` classes:
`GroupInfo.viaGroupLinkUri: String? = null`; `BlockingReason`; `LinkReportInfo(links, servers, reportService)`;
`ReportLink(link, source, server)`; `ReportLinkSource` (`joined`, `description`);
`ReportServer(server, host, reportPage, presetServer)`; `OperatorReport(host, links, result)`;
`OperatorReportResult` as a sealed class with `@SerialName` `sent`, `answered`, `failed`, `noResponse`,
`noReportPage`, `notSent`; `LinkAnswer(link, answer, reason)`; `LinkAnswerType` (`accepted`, `blocked`,
`notHosted`, `busy`).

`model/SimpleXAPI.kt`: `CC.ApiGetLinkReportInfo(groupId)` and `CC.ApiSendLinkReport(groupId, operatorReports,
reason, comment)` beside `ApiReportMessage` (line 4139, its command string at 4351 and name at 4557);
`CR.LinkReportInfo(user, groupInfo, linkReportInfo)` and `CR.LinkReportSent(user)` beside `CRGroupLink` (line
7044); `ChatController.apiGetLinkReportInfo(rh, groupId): LinkReportInfo?` and
`ChatController.apiSendLinkReport(rh, groupId, operatorReports, reason, comment): Boolean`, beside
`apiGetGroupLink` (lines 2707-2712), each through `sendCmd` (line 1012) with `apiErrorAlert` on any other
result, as `apiReportMessage` does (lines 1339-1344).

`views/chat/group/ReportGroupLinksView.kt` (new): `ServerAnswer`, `LinkReportForm` and `MAX_LINKS_PER_SERVER` as
on iOS; `var postLinkReport: suspend (URL, LinkReportForm) -> ServerAnswer`, a variable as `chatSendCmdRetry`
and `chatParseMarkdown` are (replaced by `LinkAlertsTest.kt:158-160`).

## 2. State machines

The form, in both apps:

```
state     event                                      next      effect
editing   reason chosen                              editing   Send report enabled
editing   Send report, iOS 15 or 16 with a proxy     warning   alert of D19: Send / Cancel
warning   Send                                       sending   as below, without the proxy
warning   Cancel                                     editing   form kept
editing   Send report                                sending   one postLinkReport per server with its links,
                                                               at most maxLinksPerServer of them; none for a
                                                               server without reportPage
sending   every server: sent, or answered            sent      alert "Report sent" (D13); also-report when on
sending   a server: tooManyReports, busy,            failed    also-report on: apiSendLinkReport with every
          noReportPage, failed                                 server's result
                                                               also-report off: fallback alert (D15)
failed    Report                                     sending2  apiSendLinkReport with every server's result
failed    Cancel                                     editing   form kept
sending2  linkReportSent                             sent      alert "Report sent" (to SimpleX Chat)
sending2  error                                      editing   alert "Error sending report" with the error
sent      alert dismissed                            closed
```

A server's `ServerAnswer` maps to its `OperatorReportResult`: sent → `sent`; answered → `answered` with the
page's answers; tooManyReports → `failed` 429 with the page's text; busy → `failed` 503 with the page's text;
`failed` with a status → `failed` with it and the text; `failed` without a status → `noResponse`;
noReportPage, or `reportPage` absent → `noReportPage`. `notSent` is not produced by the apps after D19; the
core and the bot keep it for a later client that makes no attempt.

The alerts (D13):
- One server, every link accepted, or `sent`: "Report sent", "The report was sent to the server operator."
- One server, every link blocked: "Link already blocked", "The server operator has already blocked this link."
- One server, every link not hosted: "Link not found", "This link does not exist on this server."
- One server, answers of several kinds: "Report sent", one line per link answer.
- One server that did not take the report: "Error sending report", the page's text for tooManyReports and
  busy, then the fallback text.
- Several servers, every one took it: "Report sent", "The report was sent to %d server operators."
- Several servers, one or more did not: "Error sending report", "The report was sent to %d of %d server
  operators.", then the fallback text.
- When also-report is on, the message ends with "and to SimpleX Chat."; after the fallback, "The report was
  sent to SimpleX Chat."

## 3. Flows

```mermaid
sequenceDiagram
  participant V as Report form
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  V->>C: /_report info #42
  C-->>V: linkReportInfo {links, servers}
  loop each server
    V->>S: POST https://host/report (no Origin)
    S-->>V: status + HTML page
  end
  alt a server did not take it and Report pressed, or Also report on
    V->>C: /_report links #42 {operatorReports, reason, comment}
    C->>B: service request: LinkReportRequest (one-time connection, private routing)
    B-->>C: {"type": "accepted"}
    C-->>V: linkReportSent
  end
```

## 4. Protocol and API

### The request to a server's page

The apps make the requests (Q14); the core groups the links and builds the message to SimpleX Chat.

```
POST /report HTTP/1.1
Host: <host of the server>
Content-Type: application/x-www-form-urlencoded
User-Agent: SimpleX Chat

links=<link>%0A<link>&reason=<spam|content|other>&comment=<comment>
```

- One request per server, with that server's links, one per line, at most `maxLinksPerServer`.
- HTTPS, default port, system certificate trust; the link's server port is not used.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds. The requests to several servers run at the same time.
- Fields as `reportForm` names them (`Web/Reports.hs:860-876`): `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it (`Web/Reports.hs:786-788`); the comment is cut at `maxCommentLength` (lines
  286-287, checked at 775-776) and has its line ends as `cleanComment` keeps them (lines 790-791). The form is
  URL-encoded as a browser encodes it.
- Proxy: when the core's `NetCfg.socksProxy` is set (`APITypes.swift:261`, `SimpleXAPI.kt:5436`), each request
  goes through that SOCKS5 proxy. The proxy is read from the same settings the core uses (`networkProxyDefault`
  on iOS, `AdvancedNetworkSettings.swift:40`; `appPrefs.networkProxy` in Kotlin, `NetworkAndServers.kt:60`
  and `SimpleXAPI.kt:3977-4028`). With `NetworkProxyAuth.isolate`, each request uses a random username and
  password, as `getLinkPreview` does (`LinkPreviews.kt:61-90`), so that Tor gives it its own circuit. iOS applies
  the proxy with `URLSessionConfiguration.proxyConfigurations` (iOS 17 and later; the app's deployment target
  is 15.0, `SimpleX.xcodeproj/project.pbxproj:2399`); on iOS 15 and 16 with a proxy set, the form shows the
  warning of D19 and, on "Send", posts without the proxy. Kotlin uses `URL.openConnection(proxy)` with the
  `Authenticator` gate of `getLinkPreview` (lines 48-90 and 124).
- The iOS app makes no HTTP request today (no `URLSession` under `apps/ios`; link previews use
  `LPMetadataProvider`, `ImageUtils.swift:461`); the desktop updater uses OkHttp with the SOCKS proxy without
  credentials and follows redirects (`AppUpdater.kt:342-352`), so it is not reused.

### The server's answers

From `reportRoute` (`Web/Reports.hs:326-376`) and `withBody` (`Web/Reports.hs:754-768`):

| Status | Body | Meaning |
|---|---|---|
| 200 | page titled `reportSent`, one link | accepted |
| 200 | page titled "Connection blocked", one link | already blocked, with `blockedText` |
| 200 | page titled `reportSent` or "Report not sent", a list, several links | a result per link |
| 404 | form page with `notHostedText`, one link | not on this server |
| 404 | the static site's not-found answer | the server has no report page, or reports are off |
| 429, `Retry-After: 60` | form page with `tooManyReportsText` | limit reached |
| 503 | form page with `busyText`, one link | store busy |
| 400 | form page with the error | invalid form, or more links than `maxReportLinks` |
| 403 | "Forbidden" | `Origin` host differs from `Host` |
| 405, 413, 415 | text | other method, body over 64 KB, other content type |

The app reads the answer from the page's texts (D17), which are constants of `reportRoute`
(`Web/Reports.hs:370-376`):

| Text | Constant |
|---|---|
| `Report sent` | `reportSent` |
| `Connection is already blocked by server operator: Spam.` | `blockedText BRSpam` |
| `Connection is already blocked by server operator: Content violates conditions of use.` | `blockedText BRContent` |
| `This link does not exist on this server.` | `notHostedText` |
| `Reports are not accepted now, please try again later.` | `busyText` |
| `Too many reports were sent from your network, please try again in a minute.` | `tooManyReportsText` |

A list page (`responsesPage`, `Web/Reports.hs:359-369`) holds `<ul class="reports-list">` with one `<li>` per
link: `<span class="reports-link">` with the link, HTML-escaped by `escapeHtml` (`Web/Reports.hs:833-840`), and
`<span class="reports-meta">` with one of the texts above. The app maps a server's answer:

| Status | Body | `ServerAnswer` |
|---|---|---|
| 200 | a `reports-list` | `answered`, one `LinkAnswer` per `<li>`, as the note below states |
| 200 | `blockedText` | `answered` with `blocked` and its `reason` |
| 200 | `reportSent` | `answered` with `accepted` |
| 200 | none of the texts | `sent` |
| 404 | `notHostedText` | `answered` with `notHosted` |
| 404 | anything else | `noReportPage` |
| 429 | any | `tooManyReports(retryAfter)` |
| 503 | any | `busy` |
| other status | | `failed(status, text)` |
| transport error, timeout | | `failed(nil, error)` |

The texts are matched as substrings of the decoded body; `reason` is `spam` for the text ending in `Spam.` and
`content` for the other. In a list page, each `<li>` gives one `LinkAnswer`: the link of `reports-link`,
unescaped, and the answer of `reports-meta`: `accepted` for `reportSent`, `blocked` with its `reason` for a
`blockedText`, `notHosted` for `notHostedText`, `busy` for `busyText`. A simplexmq test that pins the six
texts is optional and changes no behaviour.

### Core commands

Parsed in `chatCommandP` beside `"/_report #"` (`Library/Commands.hs:6977`) and `"/_get link #"` (line 7165);
`"/_report #"` takes the group id right after the space, so the new strings cannot be read by it:

- `/_report info #<groupId>` → `CRLinkReportInfo`. Processed beside `APIGetGroupLink` (lines 3494-3497): the
  group by `getGroupInfo`, then `groupLinkReportInfo`. Errors: `CECommandError "group has no link to report"`
  when the group has no joined-through link and no contact link in its description.
- `/_report links #<groupId> <json>` with `json` = `{"operatorReports": [...], "reason": "spam" | "content",
  "comment": "..."}` (`reason` absent for Other) → `CRLinkReportSent`. Processed beside `APISendServiceRequest`
  (lines 1576-1577): the core takes `links` as the links of `operatorReports` in order, builds
  `LinkReportRequest` with `appVersion`, sends it with
  `sendServiceRequestTo NRMInteractive user reportServiceAddress (Just 30) Nothing` (lines 6569-6591), and
  parses `LinkReportResponse`. Errors: `CECommandError "report service not configured"`;
  `CECommandError "report not accepted: <code>"` on `LRRError`; the agent's error on a timeout
  (`A_SERVICE ASETimeout`).

### The message to SimpleX Chat

`LinkReportRequest`, version 1, as the request body of `APISendServiceRequest` (`Controller.hs:454`) to the
bot's address: a one-time reply queue on the person's server, the request sent through the person's SMP proxy,
one answer. One message per report, whatever the number of links and servers. The support bot plan (services,
`plans/2027-01-02-report-intake/`) reads the same format; `docs/protocol/link-reports.md`, added by this plan
beside `badges-rpc.md`, states it:

```json
{
  "version": 1,
  "request": {
    "type": "reportLinks",
    "links": ["https://smp.example.org/g#...", "https://smp.example.org/c#...", "https://smp.other.net/a#..."],
    "reason": "content",
    "comment": "...",
    "operatorReports": [
      {
        "host": "smp.example.org",
        "links": ["https://smp.example.org/g#...", "https://smp.example.org/c#..."],
        "result": {
          "type": "answered",
          "answers": [
            {"link": "https://smp.example.org/g#...", "answer": "accepted"},
            {"link": "https://smp.example.org/c#...", "answer": "blocked", "reason": "spam"}
          ]
        }
      },
      {
        "host": "smp.other.net",
        "links": ["https://smp.other.net/a#..."],
        "result": {"type": "failed", "status": 429, "text": "..."}
      }
    ],
    "appVersion": "6.5.1"
  }
}
```

- `links`: every link of the report, short or full, as strings; the links of `operatorReports` in order.
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty; the same for every server.
- `operatorReports`: one per server, in the order of the servers; `host` is the host the app posted to or would
  have; `links` the links sent to it; `result` one of `{"type": "sent"}`, `{"type": "answered", "answers":
  [...]}` with one answer per link (`accepted`, `blocked` with `reason`, `notHosted`, `busy`),
  `{"type": "failed", "status": 429, "text": "..."}` (`text` when the page gave one), `{"type": "noResponse"}`,
  `{"type": "noReportPage"}`, `{"type": "notSent"}`. A link a server did not have stays in the report with its
  `notHosted` answer, and a 429 stays as its `failed` (D14, D15).
- `appVersion`: the core's version.
- Unknown fields are ignored by the bot.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest" | "unsupportedVersion"}`.
The bot answers `accepted` once the report is valid; a repeated report is a new report to it, and the app does
not stop a person from sending one.

## 5. Database

None. `via_group_link_uri` in `groups` (`Store/Shared.hs:877`), the prepared group's link columns and the group
profile already hold the data.

## 6. Changes by module

### Core

- `Types.hs`: the types of section 1 with their JSON instances.
- `Controller.hs`: `reportServiceAddress`; the two commands; the two responses.
- `Chat.hs`: `reportServiceAddress` in `defaultChatConfig`.
- `Library/Commands.hs`: the parsers of section 4 in `chatCommandP`; `groupLinkReportInfo :: ChatConfig ->
  GroupInfo -> Maybe LinkReportInfo`, which reads the joined-through link, parses the description texts with
  `parseMaybeMarkdownList` for the `SimplexLink` formats of section 1, and groups the links by server; the
  processing of section 4.
- `View.hs`: one line for each response, beside `CRGroupLink` (line 282) and `CRServiceResponse` (line 194).
- `docs/protocol/link-reports.md`: the message and the response of section 4.
- The generated command docs, regenerated by the tests.

### iOS

- `SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`; the types of section 1.
- `Shared/Model/AppAPITypes.swift`: the commands and responses.
- `Shared/Model/SimpleXAPI.swift`: `apiGetLinkReportInfo(_:)`, `apiSendLinkReport(_:operatorReports:reason:comment:)`.
- `Shared/Views/Chat/Group/GroupChatInfoView.swift`: `reportGroupButton()` as the last row of the first section,
  in the channel branch (after line 134) and the group branch (after line 153), when
  `groupInfo.viaGroupLinkUri != nil` or the parsed `shortDescr` or `description` has a `simplexLink` format of
  type contact, group or channel (D11), parsed with `parseSimpleXMarkdown` as `hostFromRelayLink` parses a link
  (`ChannelRelaysView.swift:161-171`); a `NavigationLink` with `Label("Report group", systemImage:
  "exclamationmark.octagon")`, "Report channel" when `groupInfo.useRelays`, as `groupLinkButton` (lines 662-671).
- `Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new): a `List` as `GroupWelcomeView.editorView`
  (`GroupWelcomeView.swift:72-114`): the links section, one row per `ReportLink` with `Text(host)` and the
  source as secondary text; the reason as a `Picker` with `.pickerStyle(.inline)` over `BlockingReason?`;
  the comment as a `TextEditor` with the footer "Comment too long" in red past 1000 characters (as
  "Message too large", lines 106-109); the switch as a `Toggle` with its footer; the button as `saveButton`
  (lines 111-113), disabled until a reason is chosen or while the comment is too long. `postLinkReport` with
  `URLSession(configuration:)` built from `.ephemeral` with `httpCookieStorage` nil, `urlCache` nil and the
  proxy of section 4, a delegate that refuses redirects; one request per server with a task group; the answers
  read as section 4 states; the alerts of section 2 with `showAlert(_:message:actions:)`
  (`ShareSheet.swift:61-69`) and the fallback and the warning of D19 with
  `showAlert(title:message:buttonTitle:buttonAction:cancelButton:)` (lines 38-55).
- Previews: `ReportGroupLinksView_Previews` (the form with two servers) and `GroupChatInfoView_Report_Previews`
  (the view of `previewGroup(.member)`, line 1300, with `viaGroupLinkUri` set), added to `previewScenes()`
  (`SimpleX Snapshots/SnapshotTests.swift:1037-1239`) and to `tests/fixtures/api/previews.json` for the commands
  they send, as the other scenes (line 32).
- `product/views/group-info.md` (the Group Management Section table, lines 49-56, and Channel Info Layout, lines
  141-149), `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md` (2.3, line 96, and 2.5, line 143),
  `spec/impact.md` (the `GroupChatInfoView.swift` row, line 67, and a row for the new file).
- Strings: code literals, as the app's strings are (`LOCALIZATION.md`); the English export is
  `SimpleX Localizations/en.xcloc/Localized Contents/en.xliff`.

### Kotlin

- `model/ChatModel.kt`: `GroupInfo.viaGroupLinkUri`; the types of section 1.
- `model/SimpleXAPI.kt`: the commands, responses and controller functions.
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  (lines 48-91) under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: `reportGroupLinks: () -> Unit` in `GroupChatInfoLayout` (line 606);
  `ReportGroupButton` (a `SettingsActionItem` with `ic_report`, as `GroupLinkButton`, lines 1339-1347) as the
  last row of the first `SectionView` in both branches (after line 762 and after line 804), under the same
  condition as on iOS (`parseToMarkdown`, as `hostFromRelayLink`, `ChannelRelaysView.kt:209-221`), setting
  `anyTopSectionRowShow` (line 731); `GroupChatInfoView` opens the form with `ModalManager.end.showCustomModal`
  as the welcome message (line 156). `LinkAlertsTest` (`desktopTest`, lines 103-134) passes the new parameter.
- `views/chat/group/ReportGroupLinksView.kt` (new): `ModalView` with `ColumnWithScrollBar` and `AppBarTitle`
  as `GroupWelcomeView` (`WelcomeMessageView.kt:60-95`); the links as `SectionView` rows; the reason with
  `SectionViewSelectable` (`Section.kt:155-175`); the comment with `TextEditor` (`TextEditor.kt:29-39`) and
  `SectionTextFooter` in red past 1000 characters (as lines 112-115); the switch with `PreferenceToggle`
  (`SettingsView.kt:446-459`); the button as `SaveButton` (lines 165-171). `postLinkReport` with
  `HttpURLConnection`, `instanceFollowRedirects = false`, the headers of section 4, one request per server with
  `async`; the answers read as section 4 states; the alerts with `AlertManager.shared.showAlertMsg`
  (`AlertManager.kt:222-269`) and, for the fallback and the warning, `showAlertDialog` (lines 135-184).
- Previews: `PreviewReportGroupLinksLayout` and `PreviewGroupChatInfoLayoutReport`, each added to
  `previewScenes` of `SnapshotTest.kt` (lines 67-201), which `everyPreviewIsRendered` (lines 248-251) requires.
- `moko-resources/base/strings.xml`: the strings below, beside `group_reports_member_reports` (line 576),
  `button_support_chat` (line 2068) and `member_support` (line 2608).
- `product/views/group-info.md` (Group Management Section, lines 49-60) and `spec/impact.md`, as for iOS.

### Strings

| Key (English) | Where |
|---|---|
| Report group | the row, a group |
| Report channel | the row, a channel |
| Links | form section |
| joined through | a link's source |
| in the description | a link's source |
| Reason | form section |
| Spam | reason (exists) |
| Content | reason |
| Other | reason |
| Comment | form section |
| Comment too long | form footer |
| Also report to SimpleX Chat | the switch |
| Sent privately as a message via one-time connection, using private message routing. | the switch's footer |
| Send report | the button |
| Report sent | alert title |
| The report was sent to the server operator. | alert, one server |
| The report was sent to %d server operators. | alert, several servers |
| The report was sent to %d of %d server operators. | alert, several servers, a failure |
| and to SimpleX Chat. | appended when the switch is on |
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

The server's texts for 429 and 503 are shown as received, before the fallback text.

## 7. Tests

For each rule, the test that checks it. App tests run on the core's recorded responses
(`docs/contributing/TESTS.md`, "App fixtures", line 141); HTTP is replaced through `postLinkReport`.

Recording tests, in `tests/ChatTests/Groups.hs`, writing `tests/fixtures/api/reports/` with `apiFixture`
(`tests/ChatTests/Utils.hs:1018-1021`) and the link placeholders of its list, as `testGroupNoticeFixtures` does
(`Groups.hs:3717-3721`); `viaGroupLinkUri` is already replaced by `stableJSON` (`Utils.hs:1111`):
- `group-joined-via-link`: bob joins alice's group through its short link; the group's description holds an
  address link on the second test server and a group link on the first; `/_get chat #<id> count=0`,
  `/_report info #<id>`, `/_report links #<id> {...}` with two servers' results, answered by a third client
  started with `/_start main=on snd_files=on service_requests=on`, whose address is `reportServiceAddress` of
  bob's config, as `testServiceRequestResponse` does (`tests/ChatTests/Direct.hs:2380-2400`).
- `channel-joined-via-link`: the same for a channel without description links, with `reason` absent
  (`memberJoinChannel`, `Groups.hs:12664-12702`).
- `group-without-link`: alice's own group; `/_get chat #<id> count=0` and the error of `/_report info #<id>`.
- `group-on-preset-server`: a config whose `presetServers` name the test server; `presetServer` is true.

Core tests:
- R1: `/_report info` returns the joined-through link first, short for a group joined through one, full for a
  group joined with `/c <full link>`, the channel link for a channel; then the contact links of the description,
  each once, without invitation links and without the joined-through link; the links of a group without a
  joined-through link but with description links; the error for a group without any. Links of one server
  share one `ReportServer`; `host` and `reportPage` follow section 1.
- R7: `/_report links` sends `LinkReportRequest` as section 4 encodes it, with `links` in the order of
  `operatorReports`, to a test service that checks each field and answers `accepted`; the timeout error with
  `timeout=2` and no service; the error with `reportServiceAddress = Nothing`.
- `presetServer` is true for a server of `presetServers` and false otherwise.

iOS (`SimpleX Unit Tests`, `RecordedCore.replay`, `RecordedCore.swift:16-49`) and Kotlin (`desktopTest`,
`runComposeUiTest`, `LinkAlertsTest.kt:153-162`), each as `LinkAlertsTests` and `LinkAlertsTest` render
`GroupChatInfoView` and `GroupChatInfoLayout` (`LinkAlertsTest.kt:97-143`):
- R1: the row is shown as the last row of the first section for `group-joined-via-link` and
  `channel-joined-via-link`, with the group's or channel's word, and hidden for `group-without-link`; the form
  lists the recorded links with their sources and hosts, without checkboxes.
- R2: the form posts to each server's `reportPage` with the method, headers and body of section 4, that
  server's links one per line and at most `maxLinksPerServer`; the button is disabled until a reason is
  chosen; the comment is cut at 1000 characters and sent to every server.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16 the warning of D19 is
  shown, "Cancel" posts nothing, "Send" posts without the proxy.
- R4: each body of section 4 gives the `ServerAnswer` of its row, for one link and for a list page, with the
  link unescaped; one server gives the alert of section 2 for its answer; two servers give the summary.
- R5: a server that did not take the report shows the fallback alert with the page's text, the decided text
  and the buttons "Report" and "Cancel"; "Report" sends `/_report links` with every server's result of
  section 2, then "Report sent"; "Cancel" keeps the form.
- R6: the switch is shown unless every link's server has `presetServer` true, and is on; on, `/_report links`
  follows the servers' answers with their results.
- R7: the `operatorReports` sent name each server's host, its links and its result; a `notHosted` answer and a
  429 keep their link and result.
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `failed`; Kotlin:
  `instanceFollowRedirects` is false).
- Snapshots: the form and the information view with the row, in the iOS previews and the desktop snapshots.

## 8. Order of work

1. simplex-chat, this branch, one pull request: core types, config, commands, tests and recordings; iOS;
   Kotlin; docs. No server change (D17).
2. The support bot accepts `LinkReportRequest` at the SimpleX team's address and gives that address link data
   with ratchet keys and a short link: step 3 of the bot plan's order of work
   (`plans/2027-01-02-report-intake/3-spec.md`, branch `ep/report-intake`). Once the bot is deployed and its short
   link is known, a core change sets `reportServiceAddress` to that short link (D20: a separate constant, the
   same address once it has that form). Until then `reportServiceAddress` is `Nothing`: the fallback ends in
   `CECommandError "report service not configured"`, shown as the error of "Error sending report", and the
   switch "Also report to SimpleX Chat" and the fallback's "Report" button are hidden (`reportService` false).
