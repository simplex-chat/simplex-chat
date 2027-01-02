# Report a group or channel to its server operator: specification

Part 3, for the agents who implement and review. Parts 1 and 2 hold the rules and decisions; the open points are
Q14 to Q16. Line numbers are those of simplex-chat master cbd99fbd8 and simplexmq master ad705f555.

## 1. Types

### Core

`src/Simplex/Chat/Types.hs`, after `GroupLink` (lines 614-621), with the JSON derivations beside those of
`PreparedGroup`, `GroupInfo` and `GroupLink` (lines 2400-2412):

```haskell
data LinkReport = LinkReport
  { link :: ConnReqContact,
    groupProfile :: GroupProfile,
    reports :: [ServerLinkReport]
  }

data ServerLinkReport = ServerLinkReport
  { server :: SMPServer,
    link :: ConnReqContact,
    result :: LinkReportResult
  }

data LinkReportResult
  = LRRSent
  | LRRBlocked {reason :: BlockingReason}
  | LRRNotHosted
  | LRRBusy
  | LRRFailed {status :: Maybe Int}

$(JQ.deriveJSON defaultJSON ''ServerLinkReport)
$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "LRR") ''LinkReportResult)
$(JQ.deriveJSON defaultJSON ''LinkReport)
```

- `LinkReport`: the report to SimpleX Chat (D21): `link`, the link the person joined through, as the core keeps it
  (`viaGroupLinkUri :: Maybe ConnReqContact`, `Types.hs:541`); `groupProfile`, the group's profile with `image`
  set to `Nothing` (`GroupProfile`, lines 921-932); `reports`, one per link posted to a server. Q16 decides
  whether the form's reason and comment are fields of it.
- `ServerLinkReport`: one link posted to one server and the server's answer. The page answers per link
  (`processReport`, simplexmq `Web/Reports.hs:346-360`), so a result belongs to a link on a server; a request
  that fails gives every link of that server the same `LRRFailed`.
- `LinkReportResult`: the page's answers `RRAccepted`, `RRBlocked reason`, `RRNotHosted` and `RRBusy`
  (`Web/Reports.hs:349-352, 365-369`) and, for a request without a readable answer, the HTTP status, or
  `Nothing` without a response.
- Existing types carry the rest: `ConnReqContact` (`Types.hs:1892`) and `SMPServer` (`Protocol.hs:1186`) have
  string JSON (`Agent/Protocol.hs:1722`; `Protocol.hs:1350`); `GroupProfile` and `BlockingReason`
  (`Protocol.hs:1798-1819`) are encoded by the core and decoded by the apps and the bot already. Names follow the
  neighbours: the field `server :: SMPServer` (`Controller.hs:1054`), the field `groupProfile` (`GroupInfo`,
  `Types.hs:523`), constructors with the type's initials and record fields (`GroupLinkPlan`,
  `Controller.hs:1224-1233`, derived at 1913).
- Rejected: `ProtocolTestFailure {testStep, testError :: AgentErrorType}` (simplexmq `Agent/Client.hs:1318-1337`)
  names SMP and XFTP test steps and agent errors, none of which is a page answer; `ChatErrorType`
  (`Controller.hs:1556-1639`) names the core's errors; `StoreServiceRequest {version, purchaseKey, request}`
  (`StoreService.hs:72-76`) is the store protocol's envelope, which `sendServiceRequestTo` does not need: it
  sends any `ToJSON` value (`Library/Commands.hs:6569`).

`src/Simplex/Chat/Controller.hs`:

```haskell
-- ChatConfig, beside storeServiceAddress (line 155)
reportServiceAddress :: Maybe (ConnectTarget 'CMContact)

-- ChatCommand, beside APISendServiceRequest (line 454)
| APISendLinkReport {userId :: UserId, report :: LinkReport}
```

The command is answered by `CRCmdOk` (line 875) or a command error (`CECommandError`, line 1628).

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
(`packages/simplex-chat-client/types/typescript/src/types.ts:2`; `docs/contributing/TESTS.md:114`). A type
reaches the file when a documented command names it: `tests/APIDocs.hs` requires every command to be documented
or listed as undocumented (`testCommandsHaveDocs`, lines 76-85) and every type a documented command uses to be
registered (`testTypesHaveDocs`, lines 115-142). So `bots/src/API/Docs/Commands.hs` gets the entry of
`APISendLinkReport` in `chatCommandsDocsData` (structure at lines 74-76; an entry with a JSON parameter at 137),
with the syntax `"/_report links " <> Param "userId" <> " " <> Json "report"` and the responses `CRCmdOk` and
`CRChatCmdError`; `bots/src/API/Docs/Types.hs` gets `deriving instance Generic` for the three types (beside
lines 497-650) and their entries in `chatTypesDocsData`: `(sti @LinkReport, STRecord, "", [], "", "")`,
`(sti @ServerLinkReport, STRecord, "", [], "", "")` and `(sti @LinkReportResult, STUnion, "LRR", [], "", "")`
(beside lines 232, 312 and 323). `ConnReqContact` and `SMPServer` are emitted as strings
(`bots/src/API/TypeInfo.hs:218, 229`); `GroupProfile` and `BlockingReason` are registered (`Types.hs:323, 232`).
The test rewrites `types.ts`, `commands.ts`, the Python types and `bots/api/*.md`, and CI publishes the changed
files as an artifact to commit (`TESTS.md:125`). The union is emitted as a `type`-tagged TypeScript union
(`Generate/TypeScript.hs:103-121`).

### The apps

Each app declares the same three types for encoding, beside its `GroupProfile`, and reads one new field:

- iOS, `apps/ios/SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri: String?` (`GroupInfo`, lines 3063-3148);
  `LinkReport`, `ServerLinkReport` and `LinkReportResult` as `Encodable`, the last as a `type`-tagged enum with
  the existing `BlockingReason` (`APITypes.swift:1098-1101`, which gains `Encodable`); `GroupProfile` is `Codable`
  (line 3245).
- Kotlin, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt`:
  `GroupInfo.viaGroupLinkUri: String? = null` (`GroupInfo`, lines 2793-2902); the three types as `@Serializable`
  classes, `LinkReportResult` sealed with `@SerialName` tags, with the existing `BlockingReason`
  (`SimpleXAPI.kt:8618-8620`); `GroupProfile` is `@Serializable` (`ChatModel.kt:2977`).

The form's own state, in the new view of each app (section 6): the links, the reason (`ReportReason`, whose
values `spam`, `content` and `other` are the page's, `ChatTypes.swift:6318-6330`, `ChatModel.kt:5847-5857`), the
comment and the switch; `var postLinkReport`, a function variable like `sendSimpleXCmdStr`
(`SimpleXChat/API.swift:132`) and `chatSendCmdRetry` (replaced by `LinkAlertsTest.kt:158`), taking the report
page's URL, the links, the reason and the comment and returning one `LinkReportResult` per link; the constant
`maxLinksPerServer = 5`, the page's limit of links in one report after the change in progress in simplexmq
(`maxReportLinks`, `Web/Reports.hs:283-284`, 20 today).

## 2. State machines

The form, in both apps:

```
state     event                                      next      effect
editing   reason chosen                              editing   Send report enabled
editing   Send report, iOS 15 or 16 with a proxy     warning   alert of D19: Send / Cancel
warning   Send                                       sending   as below, without the proxy
warning   Cancel                                     editing   form kept
editing   Send report                                sending   one postLinkReport per server with its links,
                                                               at most maxLinksPerServer of them
sending   every link: sent, blocked, notHosted       sent      alert "Report sent" (D13); also-report when on
sending   a link: busy, failed                       failed    also-report on: apiSendLinkReport
                                                               also-report off: fallback alert (D15)
failed    Report                                     sending2  apiSendLinkReport
failed    Cancel                                     editing   form kept
sending2  cmdOk                                      sent      alert "Report sent" (to SimpleX Chat)
sending2  error                                      editing   alert "Error sending report" with the error
sent      alert dismissed                            closed
```

The alerts (D13), from the results of all links:
- One server, every link sent: "Report sent", "The report was sent to the server operator."
- One server, every link blocked: "Link already blocked", "The server operator has already blocked this link."
- One server, every link not hosted: "Link not found", "This link does not exist on this server."
- One server, answers of several kinds: "Report sent", one line per link.
- One server that did not take the report: "Error sending report", the page's text for a limit or a busy
  answer, then the fallback text.
- Several servers, every one took it: "Report sent", "The report was sent to %d server operators."
- Several servers, one or more did not: "Error sending report", "The report was sent to %d of %d server
  operators.", then the fallback text.
- When also-report is on, the message ends with "and to SimpleX Chat."; after the fallback, "The report was
  sent to SimpleX Chat."

## 3. Flows

```mermaid
sequenceDiagram
  participant U as UI (form)
  participant C as Core
  participant S as Server /report (each)
  participant B as Support bot
  U->>C: /_get chat #id (existing): groupInfo with viaGroupLinkUri, preparedGroup, groupProfile
  U->>C: parseSimpleXMarkdown (existing FFI): links and hosts of the description
  Note over U: links, one server each; preset by serverDomains; the form
  loop each server
    U->>S: POST https://host/report (no Origin, via the SOCKS proxy when set)
    S-->>U: status and page
  end
  Note over U: one LinkReportResult per link, read from the page
  alt a link was not taken and Report pressed, or Also report on
    U->>C: /_report links <userId> <LinkReport>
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

- The links: the link the person joined through, as the short link of `preparedGroup.connLinkToConnect`
  (`Types.hs:596-603`; `CreatedConnLink`, simplexmq `Agent/Protocol.hs:1687`) when present, else
  `viaGroupLinkUri`; then the links of type `contact`, `group` or `channel` in `groupProfile.shortDescr` and
  `groupProfile.description`, in the order of the text, each once, without the joined-through link. The apps
  read them with the markdown parser they call for every message: `Format.simplexLink(showText, linkType,
  simplexUri, smpHosts)` (`ChatTypes.swift:6103`; `SimplexLinkType`, lines 6183-6188) and `Format.SimplexLink`
  (`ChatModel.kt:5545`; `SimplexLinkType`, lines 5717-5722), from `SimplexLink {linkType, simplexUri, smpHosts}`
  (`Markdown.hs:65, 122, 577-598`). Invitation and relay links are left out.
- The server of a link: `smpHosts` holds every host of the link's server (`uriHosts`, `Markdown.hs:584, 593`);
  the request goes to the first host that does not end in `.onion` (the core's `THDomainName`, simplexmq
  `Transport/Client.hs:71-75`), as `hostFromRelayLink` takes a host (`ChannelRelaysView.swift:161-171`;
  `ChannelRelaysView.kt:209-221`). A link with only onion hosts is not posted and has no entry in `reports`.
- One request per server, with that server's links, one per line, at most `maxLinksPerServer`.
- HTTPS, default port, system certificate trust; the link's server port is not used.
- No `Origin`, `Referer` or `Cookie` header; cookies are not stored; redirects are not followed; the request
  times out after 30 seconds. The requests to several servers run at the same time.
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
  `LPMetadataProvider`, `ImageUtils.swift:461`); the desktop updater's OkHttp client uses the SOCKS proxy
  without credentials and follows redirects (`AppUpdater.kt:342-352`), so it is not reused.
- A link is on a preset operator's server when one of the `serverDomains` of an operator of
  `ChatModel.conditions.serverOperators` (`ChatModel.swift:482`; `ChatModel.kt:280`; `ServerOperator`,
  `AppAPITypes.swift:1957`, `SimpleXAPI.kt:4959`) is a suffix of the link's host, the core's rule
  (`matchingHost`, `Operators.hs:466-471`, used at 510). The switch "Also report to SimpleX Chat" is shown
  unless every link is (D16).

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
| 200 | a `reports-list` | the answer of the link's `<li>`: `sent`, `blocked` with its reason, `notHosted`, `busy` |
| 200 | `blockedText` | `blocked` with its reason |
| 200 | `reportSent`, or none of the texts | `sent` |
| 404 | `notHostedText` | `notHosted` |
| 503 | any | `busy` |
| any other status | | `failed` with the status |
| transport error, timeout | | `failed` without a status |

The texts are matched as substrings of the decoded body; the reason is `spam` for the text ending in `Spam.` and
`content` for the other; the link of a `<li>` is unescaped before it is matched to a sent link. The page's text
of a 429 or 503 answer is shown in the alert of section 2.

### Core command

Parsed in `chatCommandP` beside `"/_service_request "` (`Library/Commands.hs:6999`) and `"/_report #"` (line
6977), which takes the group id right after the space and so cannot read the new string:

- `/_report links <userId> <json>`, `json` a `LinkReport` → `CRCmdOk`. Processed beside `APISendServiceRequest`
  (lines 1576-1577): with `reportServiceAddress` absent, `throwCmdError "report service not configured"`; else
  `sendServiceRequestTo nm user target (Just 30) Nothing report` (lines 6569-6591), and the answer's `type`:
  `accepted` gives `CRCmdOk (Just user)`; `error` gives `throwCmdError ("report not accepted: " <> code)`;
  anything else `throwCmdError "invalid report response"`. A timeout is the agent's error (`A_SERVICE
  ASETimeout`), as for any service request.

### The message to SimpleX Chat

The `LinkReport` of the command, encoded by the core as the request body to the bot's address: a one-time reply
queue on the person's server, the request sent through the person's SMP proxy, one answer. One message per
report, whatever the number of links and servers. The support bot plan (`plans/2027-01-02-report-intake/`)
reads it as `T.LinkReport`:

```json
{
  "link": "<link>",
  "groupProfile": {"displayName": "<name>", "fullName": "<full name>", "shortDescr": "<text>", "description": "<text>"},
  "reports": [
    {"server": "<server>", "link": "<link>", "result": {"type": "sent"}},
    {"server": "<server>", "link": "<link>", "result": {"type": "blocked", "reason": "spam"}},
    {"server": "<server>", "link": "<link>", "result": {"type": "failed", "status": 429}}
  ]
}
```

- `link`: the link the person joined through, the full link (`viaGroupLinkUri`).
- `groupProfile`: the profile as the apps hold it, without `image`; its `shortDescr` and `description` carry the
  description's links.
- `reports`: one per link posted, in the order of the links: the server's address, the link as posted and the
  result, `{"type": "sent"}`, `{"type": "blocked", "reason": "spam" | "content"}`, `{"type": "notHosted"}`,
  `{"type": "busy"}` or `{"type": "failed", "status": <status>}` (`status` absent without a response). A link a
  server did not have stays with `notHosted`, and a limit answer with `failed` and 429 (D14, D15).
- Q16: `reason` and `comment`, when the user adds them.

The response is `{"type": "accepted"}` or `{"type": "error", "code": "badRequest" | "unsupportedVersion"}`. The
bot answers `accepted` once the report is valid; a repeated report is a new report to it, and the app does not
stop a person from sending one.

## 5. Database

None. `via_group_link_uri` in `groups` (`Store/Shared.hs:877`), the prepared group's link columns and the group
profile already hold the data.

## 6. Changes by module

### Core

- `Types.hs`: the three types of section 1 with their JSON derivations.
- `Controller.hs`: `reportServiceAddress`; `APISendLinkReport`.
- `Chat.hs`: `reportServiceAddress` in `defaultChatConfig`.
- `Library/Commands.hs`: the parser and the processing of section 4.
- `bots/src/API/Docs/Commands.hs` and `bots/src/API/Docs/Types.hs`: the entries of section 1; the generated
  files `bots/api/COMMANDS.md`, `bots/api/TYPES.md`, `packages/simplex-chat-client/types/typescript/src/commands.ts`,
  `types.ts` and the Python types, committed from the CI artifact.

### iOS

- `SimpleXChat/ChatTypes.swift`: `GroupInfo.viaGroupLinkUri`; the three types.
- `SimpleXChat/APITypes.swift`: `BlockingReason: Encodable`.
- `Shared/Model/AppAPITypes.swift`: `case apiSendLinkReport(userId: Int64, report: LinkReport)` beside
  `apiReportMessage` (line 56), with the string `"/_report links \(userId) \(encodeJSON(report))"` beside line 268
  and its name beside line 523.
- `Shared/Model/SimpleXAPI.swift`: `apiSendLinkReport(_ report: LinkReport) async throws` through
  `sendCommandOkResp` (line 2002), as `apiSetMemberSettings` (lines 957-959).
- `Shared/Views/Chat/Group/GroupChatInfoView.swift`: today the first section of a group (lines 142-155) holds
  "Create group link" or "Group link" (`groupLinkButton`, lines 662-671, `canAddMembers`, `ChatTypes.swift:3113-3115`),
  "Chats with members" (`memberSupportButton`, lines 796-814), "Member reports" (`GroupReportsChatNavLink`, line
  816, `canModerate`, `ChatTypes.swift:3117-3119`) and "Chat with admins" (`UserSupportChatNavLink`, lines
  764-794, `showUserSupportChat`, lines 104-106, whose preference default is on, `Types/Preferences.hs:613`); a
  channel's first section is at lines 108-140. `reportGroupButton()` is added as the last row of both sections
  (after line 134 and after line 153), when `groupInfo.viaGroupLinkUri != nil` or the parsed `shortDescr` or
  `description` has a `simplexLink` format of type `contact`, `group` or `channel` (D11; Q15 for business
  chats): a `NavigationLink` with `Label("Report group", systemImage: "exclamationmark.octagon")`, "Report channel"
  when `groupInfo.useRelays`, as `groupLinkButton`. The neighbours use `flag` three times (lines 781, 806, 835).
- `Shared/Views/Chat/Group/ReportGroupLinksView.swift` (new): a `List` as `GroupWelcomeView.editorView`
  (`GroupWelcomeView.swift:72-114`): the section "Report to servers" with one row per link, the link's text;
  the reason as `WrappedPicker("Reason", selection:)` over `ReportReason?` (`CustomTimePicker.swift:223-240`, as
  `ChatTTLOption`, `ChatInfoView.swift:672-682`, and `sendReceiptsOption`, `GroupChatInfoView.swift:978-989`),
  with no selection at first; the comment as a `TextEditor` with the footer "Comment too long" in red past 1000
  characters (as "Message too large", lines 106-109); the switch as a `Toggle` with its footer; the button as
  `saveButton` (lines 111-113), disabled until a reason is chosen or while the comment is too long.
  `postLinkReport` with `URLSession(configuration:)` built from `.ephemeral` with `httpCookieStorage` nil,
  `urlCache` nil and the proxy of section 4, a delegate that refuses redirects; one request per server with a
  task group; the answers read as section 4 states; the alerts of section 2 with `showAlert(_:message:actions:)`
  (`ShareSheet.swift:61-69`) and the fallback and the warning of D19 with
  `showAlert(title:message:buttonTitle:buttonAction:cancelButton:)` (lines 38-55).
- Previews: `ReportGroupLinksView_Previews` (the form with two servers) and `GroupChatInfoView_Report_Previews`
  (the view of `previewGroup(.member)`, line 1300, with `viaGroupLinkUri` set), added to `previewScenes()`
  (`SimpleX Snapshots/SnapshotTests.swift:1037-1239`) and to `tests/fixtures/api/previews.json` for the commands
  they send, as the other scenes (line 32).
- `product/views/group-info.md` (the Group Management Section table, lines 49-56, and Channel Info Layout, lines
  141-149), `product/concepts.md`, `spec/client/chat-view.md`, `spec/api.md` (2.3, line 96), `spec/impact.md`
  (the `GroupChatInfoView.swift` row, line 67, and a row for the new file).
- Strings: code literals, as the app's strings are (`LOCALIZATION.md`); the English export is
  `SimpleX Localizations/en.xcloc/Localized Contents/en.xliff`.

### Kotlin

- `model/ChatModel.kt`: `GroupInfo.viaGroupLinkUri`; the three types.
- `model/SimpleXAPI.kt`: `CC.ApiSendLinkReport(userId, report)` beside `ApiReportMessage` (line 4139; string
  beside 4351, name beside 4557); `ChatController.apiSendLinkReport(rh, report): Boolean` through
  `sendCommandOkResp` (line 2859), as `apiSetMemberSettings` (lines 1585-1586).
- `views/helpers/LinkPreviews.kt`: `withSocksProxy`, the proxy and `Authenticator` setup of `getLinkPreview`
  (lines 48-91) under `previewMutex`, now a function that `getLinkPreview` and `postLinkReport` call.
- `views/chat/group/GroupChatInfoView.kt`: today the first `SectionView` of a group (lines 780-805) holds
  `CreateGroupLinkButton` or `GroupLinkButton` (lines 1339-1357), `MemberSupportButton` (1118-1132),
  `GroupReportsButton` (1144-1158) and `UserSupportChatButton` (572-604), and the divider after it is drawn only
  when a row is shown (`anyTopSectionRowShow`, lines 731 and 803-805); a channel's first section is at lines
  737-763. `reportGroupLinks: () -> Unit` is added to `GroupChatInfoLayout` (line 606) and `ReportGroupButton`
  (a `SettingsActionItem` with `ic_report`, `SettingsView.kt:393-399`; the icon exists, `DeveloperView.kt:74`)
  as the last row of both sections (after line 762 and after line 804), under the condition of iOS
  (`parseToMarkdown`, as `hostFromRelayLink`, `ChannelRelaysView.kt:209-221`), setting `anyTopSectionRowShow`;
  `GroupChatInfoView` opens the form with `ModalManager.end.showCustomModal` as the welcome message (line 156).
  `LinkAlertsTest` (`desktopTest`, lines 103-134) passes the new parameter.
- `views/chat/group/ReportGroupLinksView.kt` (new): `ModalView` with `ColumnWithScrollBar` and `AppBarTitle` as
  `GroupWelcomeView` (`WelcomeMessageView.kt:60-95`); the section "Report to servers" as `SectionView` rows with
  the links' text; the reason with `ExposedDropDownSettingRow` (`ExposedDropDownSettingRow.kt:156-171`, as
  `SendReceiptsOption`, `GroupChatInfoView.kt:1163-1170`, and `RoleSelectionRow`, `GroupMemberInfoView.kt:931-938`),
  with no selection at first; the comment with `TextEditor` (`TextEditor.kt:29-39`) and `SectionTextFooter` in
  red past 1000 characters (as `WelcomeMessageView.kt:112-115`); the switch with `PreferenceToggle`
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
- `channel-joined-via-link`: the same for a channel without description links (`memberJoinChannel`,
  `Groups.hs:12664-12702`).
- `group-without-link`: alice's own group; `/_get chat #<id> count=0` with no `viaGroupLinkUri`.

Core tests:
- R7: `/_report links` sends the `LinkReport` as section 4 encodes it to the test service, which checks each field
  and answers `accepted`, giving `CRCmdOk`; `{"type": "error", "code": "badRequest"}` gives the command error;
  the timeout error with `timeout=2` and no service; the error with `reportServiceAddress = Nothing`.
- `tests/APIDocs.hs`: the generated files change in the same commit.

iOS (`SimpleX Unit Tests`, `RecordedCore.replay`, `RecordedCore.swift:16-49`) and Kotlin (`desktopTest`,
`runComposeUiTest`, `LinkAlertsTest.kt:153-162`), each as `LinkAlertsTests` and `LinkAlertsTest` render
`GroupChatInfoView` and `GroupChatInfoLayout` (`LinkAlertsTest.kt:97-143`):
- R1: the row is shown as the last row of the first section for `group-joined-via-link` and
  `channel-joined-via-link`, with the group's or channel's word, and hidden for `group-without-link`; the form
  lists the recorded links, the short joined-through link first, then the description's contact, group and
  channel links, each once.
- R2: the form posts to `https://<host>/report` of each server with the method, headers and body of section 4,
  that server's links one per line and at most `maxLinksPerServer`; the button is disabled until a reason is
  chosen; the comment is cut at 1000 characters and sent to every server.
- R3: with a proxy set, the session's proxy configuration (iOS 17) or the `Proxy` passed to `openConnection`
  (Kotlin) is the SOCKS proxy with random credentials under `isolate`; on iOS 15 and 16 the warning of D19 is
  shown, "Cancel" posts nothing, "Send" posts without the proxy.
- R4: each body of section 4 gives the `LinkReportResult` of its row, for one link and for a list page, with the
  link unescaped; one server gives the alert of section 2 for its answers; two servers give the summary.
- R5: a server that did not take the report shows the fallback alert with the page's text, the decided text and
  the buttons "Report" and "Cancel"; "Report" sends `/_report links` with every link's server and result, then
  "Report sent"; "Cancel" keeps the form.
- R6: the switch is shown unless every link's host is under a `serverDomains` entry of the recorded operators,
  and is on; on, `/_report links` follows the servers' answers.
- R7: the `LinkReport` sent holds the joined-through link, the profile without `image`, every link posted with
  its server and result, a `notHosted` and a `failed` 429 among them.
- R8: the session stores no cookies and follows no redirect (iOS: a redirect answer ends as `failed`; Kotlin:
  `instanceFollowRedirects` is false).
- Snapshots: the form and the information view with the row, in the iOS previews and the desktop snapshots.

## 8. Order of work

1. simplex-chat, this branch, one pull request: the core types, the command, the docs entries and the
   regenerated client types; iOS; Kotlin; tests and recordings; the app documents. No server change (D17).
   While `reportServiceAddress` is `Nothing`, the fallback and the switch end in the error of section 4, shown
   as "Error sending report".
2. The support bot reads `T.LinkReport` from the published `@simplex-chat/types`, accepts the report at the
   SimpleX team's address and gives that address link data with ratchet keys and a short link: the bot plan's
   order of work (`plans/2027-01-02-report-intake/3-spec.md`, branch `ep/report-intake`).
3. The pull request of step 1 is merged once the bot's short link is known, with `reportServiceAddress` set to
   it.
