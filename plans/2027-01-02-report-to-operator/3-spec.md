# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions.
The open points of [questions.md](questions.md) are written here as recommended, marked with their Q.

## 1. Types

Core, `src/Simplex/Chat/Types.hs`, after `GroupLink`:

```haskell
data LinkReportInfo = LinkReportInfo
  { link :: ConnectionLink 'CMContact,
    server :: SMPServer,
    reportPage :: Maybe Text,
    presetServer :: Bool
  }

data OperatorReportResult
  = ORNotSent
  | ORSent
  | ORBlocked {reason :: Maybe BlockingReason}
  | ORFailed {status :: Int, text :: Maybe Text}
  | ORNoResponse
  | ORNoReportPage

data LinkReportRequest = LinkReportRequest
  { version :: Int,
    request :: LinkReportCommand
  }

data LinkReportCommand = LRCReportLink
  { link :: ConnectionLink 'CMContact,
    reason :: Maybe BlockingReason,
    comment :: Text,
    operatorReport :: OperatorReportResult,
    appVersion :: Text
  }

data LinkReportResponse
  = LRRAccepted
  | LRRError {code :: Text}
```

- `link`: the short link when the app has it (`preparedGroup.connLinkToConnect`), else the full link
  (`viaGroupLinkUri`).
- `reportPage`: `https://<host>/report` for the first `THDomainName` host of `server`; `Nothing` when the server
  has only onion or IP hosts.
- `presetServer`: a host of `server` is a host of an SMP server of `presetServers` in `ChatConfig`.
- `OperatorReportResult`: what the operator's page answered. `ORFailed` holds the HTTP status and the page's
  text when the app has it; `ORNoResponse` is a connection failure or timeout; `ORNoReportPage` is a server
  without a report page, or without a host to post to; `ORNotSent` is an attempt the app did not make.
- `appVersion`: `versionNumber` of the core.
- JSON: `LinkReportInfo` and `LinkReportRequest` with `defaultJSON`; `OperatorReportResult` with
  `taggedObjectJSON $ dropPrefix "OR"`; `LinkReportCommand` with `taggedObjectJSON $ dropPrefix "LRC"`;
  `LinkReportResponse` with `taggedObjectJSON $ dropPrefix "LRR"`. `BlockingReason`, `SMPServer` and
  `ConnectionLink` have string JSON instances in simplexmq.

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand
| APIGetLinkReportInfo {groupId :: GroupId}
| APISendLinkReport
    { groupId :: GroupId,
      operatorReport :: OperatorReportResult,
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
    public var link: String
    public var server: String
    public var reportPage: String?
    public var presetServer: Bool
}

public enum OperatorReportResult: Encodable {
    case notSent
    case sent
    case blocked(reason: BlockingReason?)
    case failed(status: Int, text: String?)
    case noResponse
    case noReportPage
}
```

`OperatorReportResult` encodes as the core decodes it: `{"type": "sent"}`, `{"type": "blocked", "reason": "spam"}`,
`{"type": "failed", "status": 503, "text": "..."}`.

iOS, `apps/ios/Shared/Model/AppAPITypes.swift`:

```swift
// ChatCommand
case apiGetLinkReportInfo(groupId: Int64)                                    // "/_report_info #\(groupId)"
case apiSendLinkReport(groupId: Int64, operatorReport: OperatorReportResult, reason: BlockingReason?, comment: String)
                                                                              // "/_report_link #\(groupId) \(json)"
// ChatResponse
case linkReportInfo(user: UserRef, groupInfo: GroupInfo, linkReportInfo: LinkReportInfo)
case linkReportSent(user: UserRef)
```

iOS, `apps/ios/Shared/Views/Chat/Group/ReportGroupLinkView.swift` (new):

```swift
enum OperatorPageAnswer {
    case accepted
    case blocked(reason: BlockingReason?)
    case notHosted
    case tooManyReports(retryAfter: Int?)
    case busy
    case noReportPage
    case failed(status: Int?, text: String?)
}

struct LinkReportForm {
    var link: String
    var reason: BlockingReason?
    var comment: String
}

var postLinkReport: (URL, LinkReportForm) async -> OperatorPageAnswer
```

`postLinkReport` is a variable, like `sendSimpleXCmdStr`, so that tests replace it.

Kotlin, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`:

```kotlin
data class GroupInfo(
  // existing fields
  val viaGroupLinkUri: String? = null,
)

@Serializable
enum class BlockingReason {
  @SerialName("spam") Spam,
  @SerialName("content") Content,
}

@Serializable
data class LinkReportInfo(
  val link: String,
  val server: String,
  val reportPage: String? = null,
  val presetServer: Boolean
)

@Serializable
sealed class OperatorReportResult {
  @Serializable @SerialName("notSent") object NotSent: OperatorReportResult()
  @Serializable @SerialName("sent") object Sent: OperatorReportResult()
  @Serializable @SerialName("blocked") data class Blocked(val reason: BlockingReason? = null): OperatorReportResult()
  @Serializable @SerialName("failed")
  data class Failed(val status: Int, val text: String? = null): OperatorReportResult()
  @Serializable @SerialName("noResponse") object NoResponse: OperatorReportResult()
  @Serializable @SerialName("noReportPage") object NoReportPage: OperatorReportResult()
}
```

Kotlin, `SimpleXAPI.kt`: `CC.ApiGetLinkReportInfo(groupId)`, `CC.ApiSendLinkReport(groupId, operatorReport,
reason, comment)`, `CR.LinkReportInfo(user, groupInfo, linkReportInfo)`, `CR.LinkReportSent(user)`;
`ChatController.apiGetLinkReportInfo(rh, groupId): LinkReportInfo?` and
`ChatController.apiSendLinkReport(rh, groupId, operatorReport, reason, comment): Boolean`.

Kotlin, `views/chat/group/ReportGroupLinkView.kt` (new): `OperatorPageAnswer` and `LinkReportForm` as on iOS;
`var postLinkReport: suspend (URL, LinkReportForm) -> OperatorPageAnswer`.

## 2. State machines

The form, in both apps:

```
state     event                                      next      effect
editing   reason chosen                              editing   Send report enabled
editing   Send report                                sending   postLinkReport; no request when reportPage is
                                                               Nothing or the proxy cannot be applied (iOS 15, 16)
sending   accepted                                   sent      alert "Report sent"; also-report when on
sending   blocked                                    sent      alert "Link already blocked"; also-report when on
sending   notHosted                                  sent      alert "Link not found"; also-report when on (Q4)
sending   tooManyReports, busy, noReportPage,        failed    also-report on: apiSendLinkReport with the answer
          failed, no request                                   also-report off: fallback alert (Q6, Q10)
failed    Report                                     sending2  apiSendLinkReport
failed    Cancel                                     editing   form kept
sending2  linkReportSent                             sent      alert "Report sent" (to SimpleX Chat)
sending2  error                                      editing   alert "Error sending report" with the error
sent      alert dismissed                            closed
```

`also-report when on`: `apiSendLinkReport` follows with the operator's answer mapped to `OperatorReportResult`:
accepted → `sent`; blocked → `blocked` with the reason when known; notHosted → `failed` 404 with the page's text;
tooManyReports → `failed` 429; busy → `failed` 503; `failed` with a status → `failed` with it and the text;
`failed` without a status → `noResponse`; noReportPage, or `reportPage` absent → `noReportPage`; no request
because the proxy cannot be applied → `notSent`. The alert then names both recipients:
"The report was sent to the server operator and to SimpleX Chat.", or
"The server operator could not be reached. The report was sent to SimpleX Chat."

## 3. Flows

```mermaid
sequenceDiagram
  participant V as Report form
  participant C as Core
  participant S as Server /report
  participant B as Support bot
  V->>C: /_report_info #42
  C-->>V: linkReportInfo {link, server, reportPage, presetServer}
  V->>S: POST https://host/report (Accept: application/json, no Origin)
  S-->>V: status + JSON (or HTML from an older server)
  alt not accepted and Report pressed, or Also report on
    V->>C: /_report_link #42 {operatorReport, reason, comment}
    C->>B: service request: LinkReport (one-time connection, private routing)
    B-->>C: {"type": "accepted"}
    C-->>V: linkReportSent
  end
```

## 4. Protocol and API

### The request to the server's page

```
POST /report HTTP/1.1
Host: <first domain host of the link's server>
Content-Type: application/x-www-form-urlencoded
Accept: application/json
User-Agent: SimpleX Chat

links=<link>&reason=<spam|content|other>&comment=<comment>
```

- HTTPS, default port, system certificate trust; the link's server port is not used.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds.
- Fields as `reportForm` in simplexmq's Reports.hs names them: `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it. The form is URL-encoded as a browser encodes it.
- Proxy: when the core's `NetCfg.socksProxy` is set, the request goes through that SOCKS5 proxy. The proxy is
  read from the same settings the core uses (`networkProxyDefault` on iOS; `appPrefs.networkProxy` in Kotlin).
  With `NetworkProxyAuth.isolate`, the request uses a random username and password, as `getLinkPreview` does,
  so that Tor gives it its own circuit. iOS applies the proxy with `URLSessionConfiguration.proxyConfigurations`
  (iOS 17 and later); on iOS 15 and 16 with a proxy set, `postLinkReport` is not called and the form goes to
  `failed` (Q10). Kotlin uses `URL.openConnection(proxy)` with the `Authenticator` gate of `getLinkPreview`.

### The server's answers

Today, from `reportRoute` in Reports.hs:

| Status | Body | Meaning |
|---|---|---|
| 200 | page "Report sent" | accepted |
| 200 | page "Connection blocked" | the link is already blocked |
| 404 | page "Report a link" with "This link does not exist on this server." | the link's queue is not on this server |
| 404 | the static site's not-found answer | the server has no report page, or reports are off |
| 429, `Retry-After: 60` | form page with the text `tooManyReportsText` | limit reached |
| 503 | form page with the text `busyText` | store busy |
| 400 | form page with the error | invalid form |
| 403 | "Forbidden" | `Origin` host differs from `Host` |
| 405, 413, 415 | text | other method, body over 64 KB, other content type |

With `Accept: application/json` (Q8, a simplexmq change in `reportRoute`), the POST answers keep their status and
carry JSON:

```
200, 404, 503: {"results": [{"link": "<link>", "response": <response>}]}
  <response>:  {"type": "accepted" | "blocked" | "notHosted" | "busy", "reason": "spam" | "content"}
400, 429:      {"error": "<the page's text>"}
```

`reason` is present for `blocked` only. The `Retry-After` header stays. GET and the HTML answers are unchanged.

The app maps the answer:

| Status | JSON | HTML or none | `OperatorPageAnswer` |
|---|---|---|---|
| 200 | `accepted` | any | `accepted` |
| 200 | `blocked` | | `blocked(reason)` |
| 404 | `notHosted` | | `notHosted` |
| 404 | | any | `noReportPage` |
| 429 | | any | `tooManyReports(retryAfter)` |
| 503 | | any | `busy` |
| other status | | | `failed(status, text)` |
| transport error, timeout | | | `failed(nil, error)` |

### Core commands

- `/_report_info #<groupId>` → `CRLinkReportInfo`. Errors: `CECommandError "group has no link to report"` when
  both `preparedGroup` and `viaGroupLinkUri` are absent.
- `/_report_link #<groupId> <json>` with `json` = `{"operatorReport": {...}, "reason": "spam" | "content",
  "comment": "..."}` (`reason` absent for Other) → `CRLinkReportSent`. The core builds `LinkReportRequest` from
  the same `LinkReportInfo`, sends it with `sendServiceRequestTo NRMInteractive user reportServiceAddress
  (Just 30) Nothing`, and parses `LinkReportResponse`. Errors: `CECommandError "report service not configured"`;
  `CECommandError "report not accepted: <code>"` on `LRRError`; the agent's error on a timeout
  (`A_SERVICE ASETimeout`).

### The message to SimpleX Chat

`LinkReportRequest`, version 1, as the request body of `APISendServiceRequest` to the bot's address: a one-time
reply queue on the person's server, the request sent through the person's SMP proxy, one answer. The support bot
plan (services, `plans/2027-01-02-report-intake/`) reads the same format; `docs/protocol/link-reports.md`, added
by this plan, states it:

```json
{
  "version": 1,
  "request": {
    "type": "reportLink",
    "link": "https://smp.example.org/g#...",
    "reason": "content",
    "comment": "...",
    "operatorReport": {"type": "sent"},
    "appVersion": "6.5.1"
  }
}
```

- `link`: the short or full link, as a string; the bot derives the server from it.
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty.
- `operatorReport`: `{"type": "sent"}`; `{"type": "blocked", "reason": "spam"}` (`reason` when known);
  `{"type": "failed", "status": 429, "text": "..."}` (`text` when the page gave one); `{"type": "noResponse"}`;
  `{"type": "noReportPage"}`; `{"type": "notSent"}`.
- `appVersion`: the core's version.
- Unknown fields are ignored by the bot.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest" | "unsupportedVersion"}`.
The bot answers `accepted` once the report is valid; a repeated report of one link is a new report to it, and
the app does not stop a person from sending one.

## 5. Database

None. `via_group_link_uri` in `groups` and the prepared group's link columns already hold the data.

## 6. Changes by module

Core:
- `Types.hs`: the types of section 1 with their JSON instances.
- `Controller.hs`: `reportServiceAddress`; the two commands; the two responses.
- `Chat.hs`: `reportServiceAddress = Nothing` in `defaultChatConfig`.
- `Library/Commands.hs`: the parsers `"/_report_info #"` and `"/_report_link #"`; `groupLinkReportInfo ::
  ChatConfig -> GroupInfo -> Maybe LinkReportInfo`, used by both commands; the processing of section 4, beside
  `sendServiceRequestTo`.
- `View.hs`: one line for each response.
- `docs/protocol/link-reports.md`: the message and the response of section 4.
- The generated command docs, regenerated by the tests.

iOS:
- `ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`; `BlockingReason`; `LinkReportInfo`; `OperatorReportResult`.
- `AppAPITypes.swift`: the commands and responses.
- `SimpleXAPI.swift`: `apiGetLinkReportInfo(_:)`, `apiSendLinkReport(_:operatorReport:reason:comment:)`.
- `GroupChatInfoView.swift`: the section with `reportGroupButton()` when `groupInfo.viaGroupLinkUri != nil &&
  groupInfo.businessChat == nil` (Q2), above the section with `clearChatButton()`; the footer names the host of
  `linkReportInfo.server` once loaded.
- `ReportGroupLinkView.swift` (new): the form; `postLinkReport` with `URLSession(configuration:)` built from
  `.ephemeral` with cookies off, cache off and the proxy of section 4, a delegate that refuses redirects; the
  alerts of part 1; the fallback alert with `showAlert(_:message:actions:)`.
- Previews: the form; the information view with the row.
- Strings: the keys of section 7, in code; the English xliff as the project exports it.
- `product/views/group-info.md`, `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md`,
  `spec/impact.md`.

Kotlin:
- `ChatModel.kt`: `GroupInfo.viaGroupLinkUri`; `BlockingReason`; `LinkReportInfo`; `OperatorReportResult`.
- `SimpleXAPI.kt`: the commands, responses and controller functions.
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: `reportGroupLink: () -> Unit` in `GroupChatInfoLayout`; the section
  with `ReportGroupButton` under the same condition as on iOS; `ModalManager.end.showCustomModal` opens the
  form. `LinkAlertsTest` passes the new parameter.
- `views/chat/group/ReportGroupLinkView.kt` (new): the form; `postLinkReport` with `HttpURLConnection`,
  `instanceFollowRedirects = false`, the headers of section 4; the alerts with `AlertManager.shared`.
- Previews: the form; the information view with the row.
- `moko-resources/base/strings.xml`: the strings of section 7.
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
| Link | form section |
| Sent to the server operator: %@. | form footer |
| Reason | form section |
| Spam | reason (exists) |
| Content | reason |
| Other | reason |
| Comment (optional) | comment placeholder |
| Also report to SimpleX Chat | the switch |
| Sent privately as a message via one-time connection, using private message routing. | the switch's footer |
| Send report | the button |
| Report sent | alert title |
| The report was sent to the server operator. | alert |
| The report was sent to SimpleX Chat. | alert |
| The report was sent to the server operator and to SimpleX Chat. | alert |
| The server operator could not be reached. The report was sent to SimpleX Chat. | alert |
| Link already blocked | alert title |
| The server operator has already blocked this link. | alert |
| Link not found | alert title |
| This link does not exist on this server. | alert |
| Error sending report | alert title (exists on iOS) |
| the fallback text of D5, with "group link" | fallback alert |
| the fallback text of D5, with "channel link" | fallback alert |
| Reports through a SOCKS proxy need iOS 17. | fallback alert, first line (Q10, iOS) |
| Report | fallback alert button (exists) |
| Cancel | (exists) |

The server's texts for 429 and 503 are shown as received, before the fallback text.

## 7. Tests

For each rule, the test that checks it. App tests run on the core's recorded responses (docs/contributing/TESTS.md,
"App fixtures"); HTTP is replaced through `postLinkReport`.

Recording tests, in `tests/ChatTests/Groups.hs`, writing `tests/fixtures/api/reports/`:
- `group-joined-via-link`: bob joins alice's group through its short link; `/_get chat #<id> count=0`,
  `/_report_info #<id>`, `/_report_link #<id> {...}` answered by a third client started with
  `service_requests=on`, whose address is `reportServiceAddress` of bob's config, as `testServiceRequestResponse`
  does.
- `channel-joined-via-link`: the same for a channel, with `reason` absent.
- `group-without-link`: alice's own group; `/_get chat #<id> count=0` and the error of `/_report_info #<id>`.
- `group-on-preset-server`: a config whose `presetServers` name the test server; `presetServer` is true.

Core tests:
- R1: `/_report_info` returns the short link for a group joined through one, the full link for a group joined
  with `/c <full link>`, the channel link for a channel, the error for a group without a link.
- R7: `/_report_link` sends `LinkReportRequest` as section 4 encodes it, to a test service that checks each
  field and answers `accepted`; the timeout error with `timeout=2` and no service; the error without
  `reportServiceAddress`.
- `presetServer` is true for a server of `presetServers` and false otherwise.

iOS (`SimpleX Unit Tests`, `RecordedCore`) and Kotlin (`desktopTest`, `runComposeUiTest`), each as
`LinkAlertsTests` and `LinkAlertsTest` render `GroupChatInfoView` and `GroupChatInfoLayout`:
- R1: the row is shown for `group-joined-via-link` and `channel-joined-via-link`, with the group's or channel's
  word, and hidden for `group-without-link`.
- R2: the form posts to `reportPage` with the method, headers and body of section 4; the button is disabled
  until a reason is chosen; the comment is cut at 1000 characters; one link.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16, no request and the
  fallback alert with its first line (Q10).
- R4: each `OperatorPageAnswer` ends in the alert of part 1's table.
- R5: a failure shows the fallback alert with the decided text and the buttons "Report" and "Cancel"; "Report"
  sends `/_report_link` with the `operatorReport` of section 2 for that answer, then "Report sent"; "Cancel"
  keeps the form.
- R6: the switch is shown only when `presetServer` is false; on, `/_report_link` follows the operator's answer
  with `sent`, `blocked`, `failed`, `noResponse`, `noReportPage` or `notSent`, as section 2 maps them.
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `notAccepted`;
  Kotlin: `instanceFollowRedirects` is false).
- Snapshots: the form and the information view with the row, in the iOS previews and the desktop snapshots.

simplexmq (`tests/WebTests.hs`): each answer of section 4 with `Accept: application/json`, and the HTML answers
without it.

## 8. Order of work

1. simplexmq: JSON answers of `/report` (Q8), one pull request, after `ep/report-limits` (both change
   `reportRoute`).
2. simplex-chat, this branch, one pull request: core types, config, commands, tests and recordings; iOS;
   Kotlin; docs. The branch has no dependency on the simplexmq change: an HTML answer is handled as section 4
   states.
3. `reportServiceAddress` is set when the support bot plan deploys the bot's address; until then the fallback
   ends in "report service not configured", and the apps show it as the error of "Error sending report".
