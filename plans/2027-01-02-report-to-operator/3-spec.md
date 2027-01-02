# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions.
The open points, Q14 and Q15, are written here as recommended. Line numbers are those of simplex-chat master
cbd99fbd8 and simplexmq master ad705f555.

## 1. Types

### What exists and is reused

- The group's links: `GroupInfo.viaGroupLinkUri :: Maybe ConnReqContact` (`Types.hs:541`), the full link the person
  joined through, already in the JSON of every group that has it (`tests/fixtures/api/links/channel-web-page.json:167`);
  `GroupInfo.preparedGroup.connLinkToConnect :: CreatedLinkContact` (`Types.hs:596-603`; `CreatedConnLink`,
  simplexmq `Agent/Protocol.hs:1687`), the short link with the full one, decoded by the apps as `CreatedConnLink`
  (`APITypes.swift:175-191`; `SimpleXAPI.kt:7577`); `GroupInfo.groupProfile :: GroupProfile` (`Types.hs:921-932`),
  decoded and encoded by the apps (`ChatTypes.swift:3245`, `Codable`; `ChatModel.kt:2977`, `@Serializable`),
  whose `shortDescr` and `description` hold the description links.
- Links and their hosts from text: the markdown parser's `SimplexLink {linkType, simplexUri, smpHosts}`
  (`Markdown.hs:65, 122, 577-598`; `uriHosts` at 584 and 593), which the apps already call and read
  (`parseSimpleXMarkdown` and `Format.simplexLink(showText, linkType, simplexUri, smpHosts)`,
  `ChatTypes.swift:6103`, `SimplexLinkType` at 6183-6188; `parseToMarkdown` and `Format.SimplexLink`,
  `ChatModel.kt:5545`, `SimplexLinkType` at 5717-5722), as `hostFromRelayLink` does
  (`ChannelRelaysView.swift:161-171`; `ChannelRelaysView.kt:209-221`).
- Preset operators and their domains: `ServerOperator.serverDomains` (`Operators.hs:156`; `AppAPITypes.swift:1957`;
  `SimpleXAPI.kt:4959`), held by the apps in `ChatModel.conditions` (`ChatModel.swift:482`; `ChatModel.kt:280`).
  The core assigns a server to an operator when one of the operator's domains is a suffix of the server's host
  (`matchingHost` and `operatorDomains`, `Operators.hs:466-471`, used at 510).
- The reason: `ReportReason` (`Types.hs`; `ChatTypes.swift:6288-6345`, encoded as `spam`, `content`, `other`;
  `ChatModel.kt:5810-5858`), whose values `spam`, `content` and `other` are the page's field values
  (`reasonP`, simplexmq `Web/Reports.hs:786-788`).
- The reason a link is already blocked: `BlockingReason` (`Protocol.hs:1798-1819`; `APITypes.swift:1098-1101`;
  `SimpleXAPI.kt:8618-8620`).
- The message to SimpleX Chat: `APISendServiceRequest {userId, sendTarget, requestTimeout, signKey, request ::
  J.Object}` (`Controller.hs:454`) already sends any JSON object to a service address and returns the service's
  JSON answer; `sendServiceRequestTo` (`Library/Commands.hs:6569-6591`) resolves the target.
- The core's answers to the apps: `CRCmdOk` (`Controller.hs:875`), decoded by both apps (`AppAPITypes.swift:1099`;
  `SimpleXAPI.kt:7105`) through `sendCommandOkResp` (`SimpleXAPI.swift:2002`; `SimpleXAPI.kt:2859`); errors as
  `CECommandError {message}` (`Controller.hs:1628`).
- The service address type: `ConnectTarget 'CMContact` (`Types.hs:1894-1898`), read from a string by
  `StrEncoding (ConnectTarget m)` (`Types.hs:1929`), as `storeServiceAddress` is (`Chat.hs:74`).

Types that exist but do not fit: `ProtocolTestFailure {testStep, testError :: AgentErrorType}` (simplexmq
`Agent/Client.hs:1318-1337`) names the steps of an SMP or XFTP server test and carries an agent error; the page's
answers are HTTP statuses and texts, which no case of `AgentErrorType` or `ChatErrorType` (`Controller.hs:1556-1639`)
names.

### Core

No new data types. `src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig, beside storeServiceAddress (line 155)
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand, beside APISendServiceRequest (line 454)
| APISendLinkReport {userId :: UserId, report :: J.Object}
```

`src/Simplex/Chat.hs`, `defaultChatConfig` (line 63): `reportServiceAddress` beside `storeServiceAddress` (line 74),
as a short link decoded with `strDecode`. Its value is the support bot's short link once the bot's address has
link data with ratchet keys (the bot plan's "The bot's address today and after" and step 3 of its order of
work, `plans/2027-01-02-report-intake/3-spec.md` on branch `ep/report-intake`), and `Nothing` before: the full
link the apps offer today, `adminContactReq` (`Library/Internal.hs:3578-3580`), has no address ratchet keys, and a
service request to it fails at once with `ASENotDRAddress` (simplexmq `Agent.hs:1765-1766`;
`testServiceRequestNonDRAddress`, `tests/ChatTests/Direct.hs:2443-2449`). D20: the same address as "Ask SimpleX
Team", under its own constant.

### The apps

One new field and three new declarations on each platform; everything else is reused.

`apps/ios/SimpleXChat/ChatTypes.swift`, `GroupInfo` (lines 3063-3148): `public var viaGroupLinkUri: String? = nil`.

`apps/ios/Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new):

```swift
enum LinkReportResult: Encodable {
    case accepted
    case blocked(reason: BlockingReason)
    case notHosted
    case busy
    case tooManyReports
    case noReportPage
    case noResponse
    case failed(status: Int, text: String?)
}

struct LinkReport: Encodable {
    var link: String
    var host: String
    var result: LinkReportResult
}

struct LinkReportRequest: Encodable {
    var groupProfile: GroupProfile
    var reports: [LinkReport]
    var reason: ReportReason?
    var comment: String
    var appVersion: String
}
```

- `LinkReportResult`: the page's answer for one link. Kept because no existing type names an answer of the report
  page; `blocked` carries the existing `BlockingReason`.
- `LinkReport`: one link, the host it was posted to, its answer: where a link was reported, and with which
  result. Kept because no existing record pairs a link with a host and an answer.
- `LinkReportRequest`: the message to SimpleX Chat. Kept because the message is new; its fields are the existing
  `GroupProfile` (with `image` set to `nil` before encoding), `LinkReport`, `ReportReason` and strings. Its
  encoder writes the envelope of section 4: `{"version": 1, "request": {"type": "reportLinks", ...}}`.
- `LinkReportResult` encodes as a tagged object, as the core's `taggedObjectJSON` types do: `{"type": "accepted"}`,
  `{"type": "blocked", "reason": "spam"}`, `{"type": "failed", "status": 503, "text": "..."}`. `BlockingReason`
  gains `Encodable` (`APITypes.swift:1098`).
- `var postLinkReport: (URL, [String], ReportReason?, String) async -> [LinkReportResult]`, one result per link
  posted, a variable like `sendSimpleXCmdStr` (`SimpleXChat/API.swift:132`) so that tests replace it.
- `let maxLinksPerServer = 5`: the page's limit of links in one report after the change in progress in simplexmq
  (`maxReportLinks`, `Web/Reports.hs:283-284`, 20 today).

`apps/ios/Shared/Model/AppAPITypes.swift`: `case apiSendLinkReport(userId: Int64, report: LinkReportRequest)`
beside `apiReportMessage` (line 56), with the string `"/_report links \(userId) \(encodeJSON(report))"` beside
line 268 and its name beside line 523. `Shared/Model/SimpleXAPI.swift`: `apiSendLinkReport(_ report:) async throws`
through `sendCommandOkResp` (line 2002), as `apiSetMemberSettings` (lines 957-959).

`apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`, `GroupInfo` (lines
2793-2902): `val viaGroupLinkUri: String? = null`. `views/chat/group/ReportGroupLinksView.kt` (new): the same
three declarations as `@Serializable` classes, `LinkReportResult` sealed with `@SerialName` tags, `LinkReport`,
`LinkReportRequest`; `var postLinkReport: suspend (URL, List<String>, ReportReason?, String) -> List<LinkReportResult>`,
a variable as `chatSendCmdRetry` is (replaced by `LinkAlertsTest.kt:158`); `MAX_LINKS_PER_SERVER`.
`model/SimpleXAPI.kt`: `CC.ApiSendLinkReport(userId, report)` beside `ApiReportMessage` (line 4139; string beside
4351, name beside 4557); `ChatController.apiSendLinkReport(rh, report): Boolean` through `sendCommandOkResp` (line
2859), as `apiSetMemberSettings` (lines 1585-1586).

## 2. State machines

The form, in both apps:

```
state     event                                      next      effect
editing   reason chosen                              editing   Send report enabled
editing   Send report, iOS 15 or 16 with a proxy     warning   alert of D19: Send / Cancel
warning   Send                                       sending   as below, without the proxy
warning   Cancel                                     editing   form kept
editing   Send report                                sending   one postLinkReport per host with its links,
                                                               at most maxLinksPerServer of them; noReportPage
                                                               for the links of a server without a domain host
sending   every link: accepted, blocked, notHosted   sent      alert "Report sent" (D13); also-report when on
sending   a link: busy, tooManyReports,              failed    also-report on: apiSendLinkReport
          noReportPage, noResponse, failed                     also-report off: fallback alert (D15)
failed    Report                                     sending2  apiSendLinkReport
failed    Cancel                                     editing   form kept
sending2  cmdOk                                      sent      alert "Report sent" (to SimpleX Chat)
sending2  error                                      editing   alert "Error sending report" with the error
sent      alert dismissed                            closed
```

The alerts (D13), from the results of all links:
- One host, every link accepted: "Report sent", "The report was sent to the server operator."
- One host, every link blocked: "Link already blocked", "The server operator has already blocked this link."
- One host, every link not hosted: "Link not found", "This link does not exist on this server."
- One host, answers of several kinds: "Report sent", one line per link.
- One host that did not take the report: "Error sending report", the page's text for tooManyReports and busy,
  then the fallback text.
- Several hosts, every one took it: "Report sent", "The report was sent to %d server operators."
- Several hosts, one or more did not: "Error sending report", "The report was sent to %d of %d server
  operators.", then the fallback text.
- When also-report is on, the message ends with "and to SimpleX Chat."; after the fallback, "The report was
  sent to SimpleX Chat."

## 3. Flows

```mermaid
sequenceDiagram
  participant U as UI (form)
  participant C as Core
  participant S as Server /report (each host)
  participant B as Support bot
  U->>C: /_get chat #id (existing): groupInfo with viaGroupLinkUri, preparedGroup, groupProfile
  U->>C: parseSimpleXMarkdown (existing FFI): links and hosts of the description
  Note over U: links, one host each; preset by serverDomains; the form
  loop each host
    U->>S: POST https://host/report (no Origin, via the SOCKS proxy when set)
    S-->>U: status and page
  end
  Note over U: one LinkReportResult per link, read from the page
  alt a link was not taken and Report pressed, or Also report on
    U->>C: /_report links <userId> {version, request}
    C->>B: service request to reportServiceAddress (one-time connection, private routing)
    B-->>C: {"type": "accepted"} or {"type": "error", "code"}
    C-->>U: cmdOk, or the error
  end
  Note over U: the alert of section 2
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

- The links: the link the person joined through, as the short link of `preparedGroup.connLinkToConnect` when
  present, else `viaGroupLinkUri`; then the `simplexLink` formats of type `contact`, `group` or `channel` in
  `groupProfile.shortDescr` and `groupProfile.description`, in the order of the text, each once, without the
  joined-through link. Invitation and relay links are left out.
- The host of a link: the first of its `smpHosts` that does not end in `.onion` (the core's `THDomainName`,
  simplexmq `Transport/Client.hs:71-75`); a link with none has no report page.
- One request per host, with that host's links, one per line, at most `maxLinksPerServer`.
- HTTPS, default port, system certificate trust; the link's server port is not used.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds. The requests to several hosts run at the same time.
- Fields as `reportForm` names them (`Web/Reports.hs:860-876`): `links`, `reason`, `comment`; `other` means no
  reason, as `reasonP` reads it (`Web/Reports.hs:786-788`); the comment is cut at `maxCommentLength` (lines
  286-287, checked at 775-776) and keeps its line ends as `cleanComment` does (lines 790-791). The form is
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
- A link is on a preset operator's server when one of the `serverDomains` of an operator of
  `ChatModel.conditions.serverOperators` is a suffix of the link's host, the core's rule (`Operators.hs:466-471`).
  The switch "Also report to SimpleX Chat" is shown unless every link is (D16).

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
`<span class="reports-meta">` with one of the texts above. The app maps one request's answer to the
`LinkReportResult` of each link it sent:

| Status | Body | Result of each link |
|---|---|---|
| 200 | a `reports-list` | the answer of the link's `<li>`: `accepted`, `blocked` with its reason, `notHosted`, `busy` |
| 200 | `blockedText` | `blocked` with its reason |
| 200 | `reportSent` | `accepted` |
| 200 | none of the texts | `accepted` |
| 404 | `notHostedText` | `notHosted` |
| 404 | anything else | `noReportPage` |
| 429 | any | `tooManyReports` |
| 503 | any | `busy` |
| other status | | `failed(status, text)`, `text` the page's error text when the body has one |
| transport error, timeout | | `noResponse` |

The texts are matched as substrings of the decoded body; the reason is `spam` for the text ending in `Spam.` and
`content` for the other; the link of a `<li>` is unescaped before it is matched to a sent link. A simplexmq test
that pins the six texts is optional and changes no behaviour.

### Core command

Parsed in `chatCommandP` beside `"/_service_request "` (`Library/Commands.hs:6999`) and `"/_report #"` (line
6977), which takes the group id right after the space and so cannot read the new string:

- `/_report links <userId> <json>` → `CRCmdOk`. Processed beside `APISendServiceRequest` (lines 1576-1577):
  with `reportServiceAddress` absent, `throwCmdError "report service not configured"`; else
  `sendServiceRequestTo nm user target (Just 30) Nothing report`, and the answer's `type`: `accepted` gives
  `CRCmdOk (Just user)`; `error` gives `throwCmdError ("report not accepted: " <> code)`; anything else
  `throwCmdError "invalid report response"`. A timeout is the agent's error (`A_SERVICE ASETimeout`), as for any
  service request.

### The message to SimpleX Chat

The `json` of the command, sent as the request body to the bot's address: a one-time reply queue on the person's
server, the request sent through the person's SMP proxy, one answer. One message per report, whatever the number
of links and hosts. The support bot plan (`plans/2027-01-02-report-intake/`) reads the same format;
`docs/protocol/link-reports.md`, added by this plan beside `badges-rpc.md`, states it:

```json
{
  "version": 1,
  "request": {
    "type": "reportLinks",
    "groupProfile": {
      "displayName": "<name>", "fullName": "<full name>", "shortDescr": "<text>", "description": "<text>"
    },
    "reports": [
      {"link": "<link>", "host": "<host>", "result": {"type": "accepted"}},
      {"link": "<link>", "host": "<host>", "result": {"type": "blocked", "reason": "spam"}},
      {"link": "<link>", "host": "<host>", "result": {"type": "failed", "status": 429, "text": "<the page's text>"}}
    ],
    "reason": "content",
    "comment": "<comment>",
    "appVersion": "<platform> <version>"
  }
}
```

- `groupProfile`: the group's profile as the apps hold it (`GroupProfile`), without `image`; its `shortDescr` and
  `description` carry the description's links, so they are not listed again.
- `reports`: one per link posted, in the order of the links: the link, the host it was posted to and its result,
  `{"type": "accepted"}`, `{"type": "blocked", "reason": "spam" | "content"}`, `{"type": "notHosted"}`,
  `{"type": "busy"}`, `{"type": "tooManyReports"}`, `{"type": "noReportPage"}`, `{"type": "noResponse"}` or
  `{"type": "failed", "status": <status>, "text": "<text>"}` (`text` when the page gave one). A link a server did
  not have stays with `notHosted`, and a limit answer with `tooManyReports` (D14, D15).
- `reason`: `spam` or `content`; absent for Other, as the page's form.
- `comment`: up to 1000 characters, possibly empty; the same for every host.
- `appVersion`: the platform and the app's version (`appVersion`, `SettingsView.swift:18`;
  `BuildConfigCommon.ANDROID_VERSION_NAME` and `DESKTOP_VERSION_NAME`, `VersionInfoView.kt:38-41`).
- Unknown fields are ignored by the bot.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest" | "unsupportedVersion"}`.
The bot answers `accepted` once the report is valid; a repeated report is a new report to it, and the app does
not stop a person from sending one.

## 5. Database

None. `via_group_link_uri` in `groups` (`Store/Shared.hs:877`), the prepared group's link columns and the group
profile already hold the data.

## 6. Changes by module

### Core

- `Controller.hs`: `reportServiceAddress`; `APISendLinkReport`.
- `Chat.hs`: `reportServiceAddress` in `defaultChatConfig`.
- `Library/Commands.hs`: the parser and the processing of section 4.
- `docs/protocol/link-reports.md`: the message and the response of section 4.
- The generated command docs, regenerated by the tests.

### iOS

- `SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`.
- `SimpleXChat/APITypes.swift`: `BlockingReason: Encodable`.
- `Shared/Model/AppAPITypes.swift`: the command.
- `Shared/Model/SimpleXAPI.swift`: `apiSendLinkReport(_:)`.
- `Shared/Views/Chat/Group/GroupChatInfoView.swift`: `reportGroupButton()` as the last row of the first section,
  in the channel branch (after line 134) and the group branch (after line 153), when
  `groupInfo.viaGroupLinkUri != nil` or the parsed `shortDescr` or `description` has a `simplexLink` format of
  type `contact`, `group` or `channel` (D11; Q15 for business chats), parsed with `parseSimpleXMarkdown` as
  `hostFromRelayLink` parses a link (`ChannelRelaysView.swift:161-171`); a `NavigationLink` with
  `Label("Report group", systemImage: "exclamationmark.octagon")`, "Report channel" when `groupInfo.useRelays`,
  as `groupLinkButton` (lines 662-671).
- `Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new): the declarations of section 1; a `List` as
  `GroupWelcomeView.editorView` (`GroupWelcomeView.swift:72-114`): the section "Report to servers" with one row
  per link, the link's text; the reason as `WrappedPicker("Reason", selection:)` over `ReportReason?`
  (`CustomTimePicker.swift:223-240`, as `ChatTTLOption`, `ChatInfoView.swift:672-682`, and `sendReceiptsOption`,
  `GroupChatInfoView.swift:978-989`), with no selection at first; the comment as a `TextEditor` with the footer
  "Comment too long" in red past 1000 characters (as "Message too large", lines 106-109); the switch as a `Toggle`
  with its footer; the button as `saveButton` (lines 111-113), disabled until a reason is chosen or while the
  comment is too long. `postLinkReport` with `URLSession(configuration:)` built from `.ephemeral` with
  `httpCookieStorage` nil, `urlCache` nil and the proxy of section 4, a delegate that refuses redirects; one
  request per host with a task group; the answers read as section 4 states; the alerts of section 2 with
  `showAlert(_:message:actions:)` (`ShareSheet.swift:61-69`) and the fallback and the warning of D19 with
  `showAlert(title:message:buttonTitle:buttonAction:cancelButton:)` (lines 38-55).
- Previews: `ReportGroupLinksView_Previews` (the form with two hosts) and `GroupChatInfoView_Report_Previews`
  (the view of `previewGroup(.member)`, line 1300, with `viaGroupLinkUri` set), added to `previewScenes()`
  (`SimpleX Snapshots/SnapshotTests.swift:1037-1239`) and to `tests/fixtures/api/previews.json` for the commands
  they send, as the other scenes (line 32).
- `product/views/group-info.md` (the Group Management Section table, lines 49-56, and Channel Info Layout, lines
  141-149), `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md` (2.3, line 96), `spec/impact.md`
  (the `GroupChatInfoView.swift` row, line 67, and a row for the new file).
- Strings: code literals, as the app's strings are (`LOCALIZATION.md`); the English export is
  `SimpleX Localizations/en.xcloc/Localized Contents/en.xliff`.

### Kotlin

- `model/ChatModel.kt`: `GroupInfo.viaGroupLinkUri`.
- `model/SimpleXAPI.kt`: the command and the controller function.
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  (lines 48-91) under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: `reportGroupLinks: () -> Unit` in `GroupChatInfoLayout` (line 606);
  `ReportGroupButton` (a `SettingsActionItem` with `ic_report`, as `GroupLinkButton`, lines 1339-1347) as the
  last row of the first `SectionView` in both branches (after line 762 and after line 804), under the same
  condition as on iOS (`parseToMarkdown`, as `hostFromRelayLink`, `ChannelRelaysView.kt:209-221`), setting
  `anyTopSectionRowShow` (line 731); `GroupChatInfoView` opens the form with `ModalManager.end.showCustomModal`
  as the welcome message (line 156). `LinkAlertsTest` (`desktopTest`, lines 103-134) passes the new parameter.
- `views/chat/group/ReportGroupLinksView.kt` (new): the declarations of section 1; `ModalView` with
  `ColumnWithScrollBar` and `AppBarTitle` as `GroupWelcomeView` (`WelcomeMessageView.kt:60-95`); the section
  "Report to servers" as `SectionView` rows with the links' text; the reason with `ExposedDropDownSettingRow`
  (`ExposedDropDownSettingRow.kt:156-171`, as `SendReceiptsOption`, `GroupChatInfoView.kt:1163-1170`, and
  `RoleSelectionRow`, `GroupMemberInfoView.kt:931-938`), with no selection at first; the comment with
  `TextEditor` (`TextEditor.kt:29-39`) and `SectionTextFooter` in red past 1000 characters (as
  `WelcomeMessageView.kt:112-115`); the switch with `PreferenceToggle` (`SettingsView.kt:446-459`); the button as
  `SaveButton` (lines 165-171). `postLinkReport` with `HttpURLConnection`, `instanceFollowRedirects = false`, the
  headers of section 4, one request per host with `async`; the answers read as section 4 states; the alerts
  with `AlertManager.shared.showAlertMsg` (`AlertManager.kt:222-269`) and, for the fallback and the warning,
  `showAlertDialog` (lines 135-184).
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
| Report to servers | form section |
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
| The report was sent to the server operator. | alert, one host |
| The report was sent to %d server operators. | alert, several hosts |
| The report was sent to %d of %d server operators. | alert, several hosts, a failure |
| and to SimpleX Chat. | appended when the switch is on |
| The report was sent to SimpleX Chat. | alert, after the fallback |
| Link already blocked | alert title, one host |
| The server operator has already blocked this link. | alert, one host |
| Link not found | alert title, one host |
| This link does not exist on this server. | alert, one host |
| %@: sent | a link's line, one host with mixed answers |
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
(`Groups.hs:3717-3721`); `viaGroupLinkUri` and `connShortLink` are already replaced by `stableJSON` (`Utils.hs:1111`):
- `group-joined-via-link`: bob joins alice's group through its short link; the group's description holds an
  address link on the second test server and a group link on the first; `/_get chat #<id> count=0`, the markdown
  parses of the description texts, `/_report links <userId> {...}` answered `accepted` by a third client started
  with `/_start main=on snd_files=on service_requests=on`, whose address is `reportServiceAddress` of bob's
  config, as `testServiceRequestResponse` does (`tests/ChatTests/Direct.hs:2380-2400`).
- `channel-joined-via-link`: the same for a channel without description links, with `reason` absent
  (`memberJoinChannel`, `Groups.hs:12664-12702`).
- `group-without-link`: alice's own group; `/_get chat #<id> count=0` with no `viaGroupLinkUri`.

Core tests:
- R7: `/_report links` sends the `json` as given to the test service, which checks the fields of section 4 and
  answers `accepted`, giving `CRCmdOk`; `{"type": "error", "code": "badRequest"}` gives the command error; the
  timeout error with `timeout=2` and no service; the error with `reportServiceAddress = Nothing`.

iOS (`SimpleX Unit Tests`, `RecordedCore.replay`, `RecordedCore.swift:16-49`) and Kotlin (`desktopTest`,
`runComposeUiTest`, `LinkAlertsTest.kt:153-162`), each as `LinkAlertsTests` and `LinkAlertsTest` render
`GroupChatInfoView` and `GroupChatInfoLayout` (`LinkAlertsTest.kt:97-143`):
- R1: the row is shown as the last row of the first section for `group-joined-via-link` and
  `channel-joined-via-link`, with the group's or channel's word, and hidden for `group-without-link`; the form
  lists the recorded links, the short joined-through link first, then the description's contact, group and
  channel links, each once.
- R2: the form posts to `https://<host>/report` of each host with the method, headers and body of section 4, that
  host's links one per line and at most `maxLinksPerServer`; the button is disabled until a reason is chosen;
  the comment is cut at 1000 characters and sent to every host.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16 the warning of D19 is
  shown, "Cancel" posts nothing, "Send" posts without the proxy.
- R4: each body of section 4 gives the `LinkReportResult` of its row, for one link and for a list page, with the
  link unescaped; one host gives the alert of section 2 for its answers; two hosts give the summary.
- R5: a host that did not take the report shows the fallback alert with the page's text, the decided text and
  the buttons "Report" and "Cancel"; "Report" sends `/_report links` with every link's host and result, then
  "Report sent"; "Cancel" keeps the form.
- R6: the switch is shown unless every link's host is under a `serverDomains` entry of the recorded operators,
  and is on; on, `/_report links` follows the servers' answers.
- R7: the `json` sent holds the profile without `image`, every link with its host and result, a `notHosted`
  and a `tooManyReports` among them, the reason and the comment.
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `failed`; Kotlin:
  `instanceFollowRedirects` is false).
- Snapshots: the form and the information view with the row, in the iOS previews and the desktop snapshots.

## 8. Order of work

1. The support bot accepts the message of section 4 at the SimpleX team's address and gives that address link
   data with ratchet keys and a short link: step 3 of the bot plan's order of work
   (`plans/2027-01-02-report-intake/3-spec.md`, branch `ep/report-intake`).
2. simplex-chat, this branch, one pull request, merged once the bot's short link is known: `reportServiceAddress`
   set to it; the core command; iOS; Kotlin; docs; tests and recordings. No server change (D17). With
   `reportServiceAddress` still `Nothing`, the fallback and the switch end in the error of section 4, shown as
   "Error sending report".
