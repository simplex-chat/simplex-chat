# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions.
The open points of [questions.md](questions.md) are written here as recommended, marked with their Q.

## 1. Types

Core, `src/Simplex/Chat/Types.hs`, after `GroupLink`:

```haskell
data LinkReportInfo = LinkReportInfo
  { links :: NonEmpty ReportLink,
    servers :: NonEmpty ReportServer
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

data LinkAnswerType = LAAccepted | LABlocked | LANotHosted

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
  (`preparedGroup.connLinkToConnect`), else the full link (`viaGroupLinkUri`); then the address, group and
  channel links found in `groupProfile.shortDescr` and `groupProfile.description` (`RLSDescription`), in the
  order of the text, each once, without the joined-through link.
- `servers`: one entry per distinct `server` of `links`, in the order of the links. `host` is the first
  `THDomainName` host of the server, or its first host when it has none. `reportPage` is
  `https://<host>/report`, `Nothing` when the server has no domain host. `presetServer`: a host of `server` is
  a host of an SMP server of `presetServers` in `ChatConfig`.
- `OperatorReport`: one per server the app posted to, or would have: `host` is the server's `host`; `links`
  the links the app sent to it, or meant to.
- `OperatorReportResult`: `ORSent`, the page answered 200 without per-link answers; `ORAnswered`, the page's
  JSON answers for each link; `ORFailed`, another HTTP status with the page's text when the app has it;
  `ORNoResponse`, a connection failure or timeout; `ORNoReportPage`, a server without a report page or without
  a domain host; `ORNotSent`, an attempt the app did not make.
- `appVersion`: `versionNumber` of the core.
- JSON: `LinkReportInfo`, `ReportLink`, `ReportServer`, `OperatorReport`, `LinkAnswer` and `LinkReportRequest`
  with `defaultJSON`; `ReportLinkSource` with `enumJSON $ dropPrefix "RLS"`; `LinkAnswerType` with
  `enumJSON $ dropPrefix "LA"`; `OperatorReportResult` with `taggedObjectJSON $ dropPrefix "OR"`;
  `LinkReportCommand` with `taggedObjectJSON $ dropPrefix "LRC"`; `LinkReportResponse` with
  `taggedObjectJSON $ dropPrefix "LRR"`. `BlockingReason`, `SMPServer` and `ConnectionLink` have string JSON
  instances in simplexmq.

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand
| APIGetLinkReportInfo {groupId :: GroupId}
| APISendLinkReport
    { groupId :: GroupId,
      operatorReports :: NonEmpty OperatorReport,
      reason :: Maybe BlockingReason,
      comment :: Text
    }

-- ChatResponse
| CRLinkReportInfo {user :: User, groupInfo :: GroupInfo, linkReportInfo :: LinkReportInfo}
| CRLinkReportSent {user :: User}
```

`src/Simplex/Chat.hs`, `defaultChatConfig`: `reportServiceAddress = Nothing` until the support bot's address
exists; then its double-ratchet address, as `storeServiceAddress` is set.

iOS, `apps/ios/SimpleXChat/ChatTypes.swift`:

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
}
```

`OperatorReportResult` encodes as the core decodes it: `{"type": "sent"}`, `{"type": "answered", "answers": [...]}`,
`{"type": "failed", "status": 503, "text": "..."}`.

iOS, `apps/ios/Shared/Model/AppAPITypes.swift`:

```swift
// ChatCommand
case apiGetLinkReportInfo(groupId: Int64)                      // "/_report_info #\(groupId)"
case apiSendLinkReport(groupId: Int64, operatorReports: [OperatorReport], reason: BlockingReason?, comment: String)
                                                                // "/_report_links #\(groupId) \(json)"
// ChatResponse
case linkReportInfo(user: UserRef, groupInfo: GroupInfo, linkReportInfo: LinkReportInfo)
case linkReportSent(user: UserRef)
```

iOS, `apps/ios/Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new):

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

var postLinkReport: (URL, LinkReportForm) async -> ServerAnswer

let maxLinksPerServer = 5
```

`postLinkReport` is a variable, like `sendSimpleXCmdStr`, so that tests replace it. `maxLinksPerServer` is the
page's limit of links in one report after the change in progress in simplexmq (`maxReportLinks`, 20 today).

Kotlin, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`: the same
types as `@Serializable` classes: `GroupInfo.viaGroupLinkUri: String? = null`; `BlockingReason`;
`LinkReportInfo(links, servers)`; `ReportLink(link, source, server)`; `ReportLinkSource` (`joined`,
`description`); `ReportServer(server, host, reportPage, presetServer)`; `OperatorReport(host, links, result)`;
`OperatorReportResult` as a sealed class with `@SerialName` `sent`, `answered`, `failed`, `noResponse`,
`noReportPage`, `notSent`; `LinkAnswer(link, answer, reason)`; `LinkAnswerType` (`accepted`, `blocked`,
`notHosted`).

Kotlin, `SimpleXAPI.kt`: `CC.ApiGetLinkReportInfo(groupId)`, `CC.ApiSendLinkReport(groupId, operatorReports,
reason, comment)`, `CR.LinkReportInfo(user, groupInfo, linkReportInfo)`, `CR.LinkReportSent(user)`;
`ChatController.apiGetLinkReportInfo(rh, groupId): LinkReportInfo?` and
`ChatController.apiSendLinkReport(rh, groupId, operatorReports, reason, comment): Boolean`.

Kotlin, `views/chat/group/ReportGroupLinksView.kt` (new): `ServerAnswer`, `LinkReportForm` and
`MAX_LINKS_PER_SERVER` as on iOS; `var postLinkReport: suspend (URL, LinkReportForm) -> ServerAnswer`.

## 2. State machines

The form, in both apps:

```
state     event                                      next      effect
editing   link checked or unchecked                  editing   at most maxLinksPerServer per server (Q11)
editing   reason chosen                              editing   Send report enabled when a link is chosen
editing   Send report                                sending   one postLinkReport per server with chosen links;
                                                               none for a server without reportPage, or when
                                                               the proxy cannot be applied (iOS 15, 16)
sending   every server: sent, or answered            sent      alert "Report sent", one line per server (Q12);
                                                               also-report when on
sending   a server: tooManyReports, busy,            failed    also-report on: apiSendLinkReport with every
          noReportPage, failed, or no request                  server's result
                                                               also-report off: fallback alert with the
                                                               servers' lines (Q6, Q10)
failed    Report                                     sending2  apiSendLinkReport with every server's result
failed    Cancel                                     editing   form kept
sending2  linkReportSent                             sent      alert "Report sent" (to SimpleX Chat)
sending2  error                                      editing   alert "Error sending report" with the error
sent      alert dismissed                            closed
```

A server's `ServerAnswer` maps to its `OperatorReportResult`: sent → `sent`; answered → `answered` with the
page's answers; tooManyReports → `failed` 429 with the page's text; busy → `failed` 503 with the page's text;
`failed` with a status → `failed` with it and the text; `failed` without a status → `noResponse`;
noReportPage, or `reportPage` absent → `noReportPage`; no request because the proxy cannot be applied →
`notSent`.

A server's line in the alerts: `answered` with every link accepted, or `sent` → "sent"; `answered` otherwise →
one line per link that was blocked or not found; tooManyReports and busy → the page's text; noReportPage →
"no report page"; noResponse → "no answer"; `failed` → "error <status>"; notSent → "not sent".

When also-report is on, the final alert names both recipients: "The report was sent to the server operators
and to SimpleX Chat.", or "The report was sent to SimpleX Chat." after the servers' lines.

## 3. Flows

```mermaid
sequenceDiagram
  participant V as Report form
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  V->>C: /_report_info #42
  C-->>V: linkReportInfo {links, servers}
  loop each server with chosen links
    V->>S: POST https://host/report (Accept: application/json, no Origin)
    S-->>V: status + JSON (or HTML from an older server)
  end
  alt a server did not take it and Report pressed, or Also report on
    V->>C: /_report_links #42 {operatorReports, reason, comment}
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
Accept: application/json
User-Agent: SimpleX Chat

links=<link>%0A<link>&reason=<spam|content|other>&comment=<comment>
```

- One request per server, with that server's chosen links, one per line, at most `maxLinksPerServer`.
- HTTPS, default port, system certificate trust; the link's server port is not used.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds. The requests to several servers run at the same time.
- Fields as `reportForm` in simplexmq's Reports.hs names them: `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it. The form is URL-encoded as a browser encodes it.
- Proxy: when the core's `NetCfg.socksProxy` is set, each request goes through that SOCKS5 proxy. The proxy is
  read from the same settings the core uses (`networkProxyDefault` on iOS; `appPrefs.networkProxy` in Kotlin).
  With `NetworkProxyAuth.isolate`, each request uses a random username and password, as `getLinkPreview` does,
  so that Tor gives it its own circuit. iOS applies the proxy with `URLSessionConfiguration.proxyConfigurations`
  (iOS 17 and later); on iOS 15 and 16 with a proxy set, `postLinkReport` is not called and every server's
  result is `notSent` (Q10). Kotlin uses `URL.openConnection(proxy)` with the `Authenticator` gate of
  `getLinkPreview`.

### The server's answers

Today, from `reportRoute` in Reports.hs:

| Status | Body | Meaning |
|---|---|---|
| 200 | page "Report sent" | one link: accepted; several: at least one accepted, a list per link |
| 200 | page "Report not sent" | several links, none accepted, a list per link |
| 200 | page "Connection blocked" | one link, already blocked |
| 404 | page "Report a link" with "This link does not exist on this server." | one link, not on this server |
| 404 | the static site's not-found answer | the server has no report page, or reports are off |
| 429, `Retry-After: 60` | form page with the text `tooManyReportsText` | limit reached |
| 503 | form page with the text `busyText` | one link, store busy |
| 400 | form page with the error | invalid form, or more links than `maxReportLinks` |
| 403 | "Forbidden" | `Origin` host differs from `Host` |
| 405, 413, 415 | text | other method, body over 64 KB, other content type |

With `Accept: application/json` (Q8, a simplexmq change in `reportRoute`), the POST answers keep their status and
carry JSON:

```
200, 404, 503: {"results": [{"link": "<link>", "response": <response>}]}
  <response>:  {"type": "accepted" | "blocked" | "notHosted" | "busy", "reason": "spam" | "content"}
400, 429:      {"error": "<the page's text>"}
```

`reason` is present for `blocked` only; `results` has one entry per link sent. The `Retry-After` header stays.
GET and the HTML answers are unchanged.

The app maps a server's answer:

| Status | JSON | HTML or none | `ServerAnswer` |
|---|---|---|---|
| 200, 404 | `results` | | `answered`, one `LinkAnswer` per result |
| 200 | | any | `sent` |
| 404 | | any | `noReportPage` |
| 429 | any | any | `tooManyReports(retryAfter)` |
| 503 | any | any | `busy` |
| other status | | | `failed(status, text)` |
| transport error, timeout | | | `failed(nil, error)` |

A `LinkAnswer` is `accepted`, `blocked` with the `reason` of the result, or `notHosted`, for the link of the result.

### Core commands

- `/_report_info #<groupId>` → `CRLinkReportInfo`. Errors: `CECommandError "group has no link to report"` when
  both `preparedGroup` and `viaGroupLinkUri` are absent.
- `/_report_links #<groupId> <json>` with `json` = `{"operatorReports": [...], "reason": "spam" | "content",
  "comment": "..."}` (`reason` absent for Other) → `CRLinkReportSent`. The core takes `links` as the links of
  `operatorReports` in order, builds `LinkReportRequest` with `appVersion`, sends it with
  `sendServiceRequestTo NRMInteractive user reportServiceAddress (Just 30) Nothing`, and parses
  `LinkReportResponse`. Errors: `CECommandError "report service not configured"`;
  `CECommandError "report not accepted: <code>"` on `LRRError`; the agent's error on a timeout
  (`A_SERVICE ASETimeout`).

### The message to SimpleX Chat

`LinkReportRequest`, version 1, as the request body of `APISendServiceRequest` to the bot's address: a one-time
reply queue on the person's server, the request sent through the person's SMP proxy, one answer. One message per
report, whatever the number of links and servers. The support bot plan (services,
`plans/2027-01-02-report-intake/`) reads the same format; `docs/protocol/link-reports.md`, added by this plan,
states it:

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

- `links`: every chosen link, short or full, as strings; the links of `operatorReports` in order.
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty; the same for every server.
- `operatorReports`: one per server, in the order of the servers; `host` is the host the app posted to or would
  have; `links` the links sent to it; `result` one of `{"type": "sent"}`, `{"type": "answered", "answers":
  [...]}` with one answer per link (`accepted`, `blocked` with `reason` when known, `notHosted`),
  `{"type": "failed", "status": 429, "text": "..."}` (`text` when the page gave one), `{"type": "noResponse"}`,
  `{"type": "noReportPage"}`, `{"type": "notSent"}`. A link a server did not have stays in the report with its
  `notHosted` answer (Q13).
- `appVersion`: the core's version.
- Unknown fields are ignored by the bot.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest" | "unsupportedVersion"}`.
The bot answers `accepted` once the report is valid; a repeated report is a new report to it, and the app does
not stop a person from sending one.

## 5. Database

None. `via_group_link_uri` in `groups`, the prepared group's link columns and the group profile already hold
the data.

## 6. Changes by module

Core:
- `Types.hs`: the types of section 1 with their JSON instances.
- `Controller.hs`: `reportServiceAddress`; the two commands; the two responses.
- `Chat.hs`: `reportServiceAddress = Nothing` in `defaultChatConfig`.
- `Library/Commands.hs`: the parsers `"/_report_info #"` and `"/_report_links #"`; `groupLinkReportInfo ::
  ChatConfig -> GroupInfo -> Maybe LinkReportInfo`, which reads the joined-through link, parses the
  description texts with `parseMaybeMarkdownList` for `SimplexLink` formats whose `simplexUri` is a contact
  link, and groups the links by server; the processing of section 4, beside `sendServiceRequestTo`.
- `View.hs`: one line for each response.
- `docs/protocol/link-reports.md`: the message and the response of section 4.
- The generated command docs, regenerated by the tests.

iOS:
- `ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`; the types of section 1.
- `AppAPITypes.swift`: the commands and responses.
- `SimpleXAPI.swift`: `apiGetLinkReportInfo(_:)`, `apiSendLinkReport(_:operatorReports:reason:comment:)`.
- `GroupChatInfoView.swift`: the section with `reportGroupButton()` when `groupInfo.viaGroupLinkUri != nil &&
  groupInfo.businessChat == nil` (Q2), above the section with `clearChatButton()`; the footer names the host
  of the joined-through link's server once loaded.
- `ReportGroupLinksView.swift` (new): the form with the links as checkboxes grouped by server (Q11);
  `postLinkReport` with `URLSession(configuration:)` built from `.ephemeral` with cookies off, cache off and the
  proxy of section 4, a delegate that refuses redirects; one request per server with a task group; the alerts of
  part 1 with one line per server (Q12); the fallback alert with `showAlert(_:message:actions:)`.
- Previews: the form; the information view with the row.
- `product/views/group-info.md`, `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md`,
  `spec/impact.md`.

Kotlin:
- `ChatModel.kt`: `GroupInfo.viaGroupLinkUri`; the types of section 1.
- `SimpleXAPI.kt`: the commands, responses and controller functions.
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: `reportGroupLinks: () -> Unit` in `GroupChatInfoLayout`; the
  section with `ReportGroupButton` under the same condition as on iOS; `ModalManager.end.showCustomModal` opens
  the form. `LinkAlertsTest` passes the new parameter.
- `views/chat/group/ReportGroupLinksView.kt` (new): the form; `postLinkReport` with `HttpURLConnection`,
  `instanceFollowRedirects = false`, the headers of section 4, one request per server with `async`; the alerts
  with `AlertManager.shared`.
- Previews: the form; the information view with the row.
- `moko-resources/base/strings.xml`: the strings below.
- `product/` and `spec/` of `apps/multiplatform`, as for iOS.

simplexmq (Q8):
- `Server/Web/Reports.hs`, `reportRoute`: JSON answers when `Accept` contains `application/json`.
- `tests/WebTests.hs`: one test per answer with the header, and the HTML answers without it.

### Strings

| Key (English) | Where |
|---|---|
| Report group | the row, a group |
| Report channel | the row, a channel |
| The report goes to the operator of the server that hosts the group link: %@. | the row's footer, a group |
| The report goes to the operator of the server that hosts the channel link: %@. | the row's footer, a channel |
| Links | form section |
| joined through | a link's source |
| in the description | a link's source |
| Sent to the server operators: %@. Up to %d links per server. | form footer |
| Reason | form section |
| Spam | reason (exists) |
| Content | reason |
| Other | reason |
| Comment (optional) | comment placeholder |
| Also report to SimpleX Chat | the switch |
| Sent privately as a message via one-time connection, using private message routing. | the switch's footer |
| Send report | the button |
| Report sent | alert title |
| The report was sent to the server operators: %@. | alert, every server took it |
| The report was sent to SimpleX Chat. | alert |
| The report was sent to the server operators and to SimpleX Chat. | alert |
| %@: sent | a server's line |
| %@: link already blocked | a server's line, one link |
| %@: link not found on this server | a server's line, one link |
| %@: %@ already blocked | a server's line, several links, the list |
| %@: %@ not found on this server | a server's line, several links, the list |
| %@: no report page | a server's line |
| %@: no answer | a server's line |
| %@: error %d | a server's line |
| %@: not sent | a server's line |
| Error sending report | alert title (exists on iOS) |
| the fallback text of D5, with "group link" | fallback alert |
| the fallback text of D5, with "channel link" | fallback alert |
| Reports through a SOCKS proxy need iOS 17. | fallback alert, first line (Q10, iOS) |
| Report | fallback alert button (exists) |
| Cancel | (exists) |

The server's texts for 429 and 503 are shown as received, in that server's line.

## 7. Tests

For each rule, the test that checks it. App tests run on the core's recorded responses (docs/contributing/TESTS.md,
"App fixtures"); HTTP is replaced through `postLinkReport`.

Recording tests, in `tests/ChatTests/Groups.hs`, writing `tests/fixtures/api/reports/`:
- `group-joined-via-link`: bob joins alice's group through its short link; the group's description holds an
  address link on the second test server and a group link on the first; `/_get chat #<id> count=0`,
  `/_report_info #<id>`, `/_report_links #<id> {...}` with two servers' results, answered by a third client
  started with `service_requests=on`, whose address is `reportServiceAddress` of bob's config, as
  `testServiceRequestResponse` does.
- `channel-joined-via-link`: the same for a channel without description links, with `reason` absent.
- `group-without-link`: alice's own group; `/_get chat #<id> count=0` and the error of `/_report_info #<id>`.
- `group-on-preset-server`: a config whose `presetServers` name the test server; `presetServer` is true.

Core tests:
- R1: `/_report_info` returns the joined-through link first, short for a group joined through one, full for a
  group joined with `/c <full link>`, the channel link for a channel; then the contact links of the description,
  each once, without invitation links and without the joined-through link; the error for a group without a
  link. Links of one server share one `ReportServer`; `host` and `reportPage` follow section 1.
- R7: `/_report_links` sends `LinkReportRequest` as section 4 encodes it, with `links` in the order of
  `operatorReports`, to a test service that checks each field and answers `accepted`; the timeout error with
  `timeout=2` and no service; the error without `reportServiceAddress`.
- `presetServer` is true for a server of `presetServers` and false otherwise.

iOS (`SimpleX Unit Tests`, `RecordedCore`) and Kotlin (`desktopTest`, `runComposeUiTest`), each as
`LinkAlertsTests` and `LinkAlertsTest` render `GroupChatInfoView` and `GroupChatInfoLayout`:
- R1: the row is shown for `group-joined-via-link` and `channel-joined-via-link`, with the group's or channel's
  word, and hidden for `group-without-link`; the form lists the recorded links with their sources and hosts, all
  on (Q11), and refuses a sixth link of one server.
- R2: the form posts to each server's `reportPage` with the method, headers and body of section 4, that
  server's links one per line; the button is disabled until a reason is chosen and a link is on; the comment is
  cut at 1000 characters and sent to every server.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16, no request, every
  server `notSent`, and the fallback alert with its first line (Q10).
- R4: each `ServerAnswer` gives the line of section 2; two servers with different answers give one alert with
  both lines (Q12).
- R5: a server that did not take the report shows the fallback alert with the servers' lines, the decided text
  and the buttons "Report" and "Cancel"; "Report" sends `/_report_links` with every server's result of section
  2, then "Report sent"; "Cancel" keeps the form.
- R6: the switch is shown only when a chosen link's server has `presetServer` false; on, `/_report_links`
  follows the servers' answers with their results.
- R7: the `operatorReports` sent name each server's host, its links and its result; a `notHosted` answer keeps
  its link (Q13).
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `failed`; Kotlin:
  `instanceFollowRedirects` is false).
- Snapshots: the form and the information view with the row, in the iOS previews and the desktop snapshots.

simplexmq (`tests/WebTests.hs`): each answer of section 4 with `Accept: application/json`, for one link and for
several, and the HTML answers without it.

## 8. Order of work

1. simplexmq: JSON answers of `/report` (Q8), one pull request, after `ep/report-limits` (both change
   `reportRoute`).
2. simplex-chat, this branch, one pull request: core types, config, commands, tests and recordings; iOS;
   Kotlin; docs. The branch has no dependency on the simplexmq change: an HTML answer is handled as section 4
   states.
3. `reportServiceAddress` is set when the support bot plan deploys the bot's address; until then the fallback
   ends in "report service not configured", and the apps show it as the error of "Error sending report".
