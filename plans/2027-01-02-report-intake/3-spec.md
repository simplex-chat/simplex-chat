# Specification

The bot is `apps/simplex-support-bot` (TypeScript), running on the `simplex-chat` npm package
(`packages/simplex-chat-nodejs`) and `@simplex-chat/types` (`packages/simplex-chat-client/types/typescript`). Its
user is the profile "Ask SimpleX Team" (`src/index.ts:97`), its team group is `config.teamGroup`
(`src/index.ts:216-266`). File and line references are to master `cbd99fbd8` of simplex-chat, and to simplexmq
`ad705f55` where named.

## Transport

The report is a service request of the SMP agent to the bot's address:

- the app sends `APISendServiceRequest` (`src/Simplex/Chat/Controller.hs:454`; `Library/Commands.hs:1578-1579`,
  `6569-6591`); the agent creates a reply queue on the person's server, sends the request as the first message to
  the address and waits up to `serviceRequestTimeout`, 30 seconds (simplexmq `Agent.hs:1759-1780`,
  `Agent/Env/SQLite.hs:238`). The address link must hold ratchet keys: a link without them fails at once with
  `ASENotDRAddress` (`Agent.hs:1766`; test `tests/ChatTests/Direct.hs:156`, `2443-2449`);
- the bot's core receives the request on the address queue (`Agent.hs:4006-4042`) and delivers it as the event
  `serviceRequest` (`Library/Subscriber.hs:1447-1454`; client type `events.ts:477-483`: `requestId`, `requestData`)
  only when the chat was started with service requests on; otherwise the core refuses it before the bot sees it
  (`Subscriber.hs:1452-1454`);
- the bot answers with `/_service_response <userId> <requestId> <json>` (`Commands.hs:1580-1583`, `7008`; client
  command `commands.ts:1071-1085`, response `responses.ts:546-550`); the agent sends the answer on the reply queue
  and deletes the connection (`Agent.hs:1714-1744`); an answer later than `serviceResponseTimeout`, 180 seconds, is
  refused (`Agent.hs:1731-1737`, `Env/SQLite.hs:239`).

The store service is the existing user of this path: it starts with service requests on and reads the event
(`apps/simplex-store-service/src/StoreService/Service.hs:301-305`, `668-676`, `678-688`).

### The bot's address today and after

- The address is created by `bot.run` through `apiCreateUserAddress(userId)`
  (`packages/simplex-chat-nodejs/src/bot.ts:158-174`, `api.ts:365-369`), which sends `/_address <userId>` without
  `pq_ratchet` (`commands.ts:13-24`): the core creates
  it without ratchet keys (`Commands.hs:2573-2576`, `pqRatchet_ = Nothing`). The apps hold it as the full link
  `adminContactReq`, a `v=1` link without keys (`Library/Internal.hs:3578-3580`, in `simplexTeamContactProfile`
  `:3588-3601`).
- After this plan, at every start with `--receive-link-reports` (D23), the bot calls
  `APIAddMyAddressShortLink userId (Just True)` (`Commands.hs:2608-2611`, parser `:7234`
  `/_short_link_address <userId> pq_ratchet=on`): the address has had a short link and link data since its creation
  (`shortenCreatedLink`, `:2578`; `Store/Profiles.hs:478-482`), and the keys are in the link data alone, so the flag
  `shortLinkDataSet` (`types.ts:6003-6009`) tells nothing about them. The core's `setMyAddressData`
  (`Commands.hs:4266-4281`) writes the link data, the profile and the address settings, with ratchet keys
  (`setConnShortLink ... False pqInitKeys`, `:4277`); the agent keeps the keys it has and creates them once
  (simplexmq `Agent.hs:1188-1192`, `rotateKeys` false); the full link is kept and the short link stored
  (`:4278-4280`). Contacts and customers are unaffected: the queue is the same.
- The bot re-reads the address (`apiGetUserAddress`, `api.ts:385-397`) and logs it; `util.contactAddressStr`
  prefers the short link (`packages/simplex-chat-nodejs/src/util.ts:44-46`), so the business address line
  (`src/index.ts:348-351`) and the reply to a direct message (`src/bot.ts:403-409`) carry the short link. That
  short link is the value of the core constant `reportServiceAddress` of the app plan
  (`plans/2027-01-02-report-to-operator/3-spec.md`, section 1), beside `storeServiceAddress`
  (`src/Simplex/Chat.hs:74`): a short link resolves to a link with keys (`Commands.hs:6581`, `6591`), so the request
  is accepted; the full link `adminContactReq` stays for contacts.
- The address settings `businessAddress: true, autoAccept: true` (`src/index.ts:100-104`) are unchanged: a service
  request is handled by the core before the address's contact logic (`Subscriber.hs:1447` against `:1436-1446`).

## Types

The wire type is the core's `LinkReport`, declared in the app plan (`plans/2027-01-02-report-to-operator/3-spec.md`
at `72b7f486a`, section 1, lines 16-61): the link reported, the one the group was joined through or a contact's or
business chat's address (its entry alone in `serverReports`); the content the link led to; `serverReports`, one
entry per post, each with the host, the links of the post and its result, at most 5 servers in the order of
appearance (D24), and empty when nothing was posted, a host's links beyond the server form's limit per post
forming further entries of that host, of at most five links each, not posted (lines 79-80); the report form's
reason and comment. The content (lines 24-32, 67-77) is the display name, full name, short description,
description and welcome message, without an image, and the SimpleX name: its claim, and its verification as the
app found it. A post's result is `answered`, with one answer per link in the order of the links, the report page's
`ReportResponse` of simplexmq (lines 86-90): `accepted`, `blocked` with the operator's reason, `notHosted` or
`busy`; `noReportPage`; `failed`, with the HTTP status when there was one; or `notSent`. The types reach
`@simplex-chat/types` through the documented command `APIGetLinkReport` and its response (section 1, "The
generated client types", lines 164-183), so the bot imports them:

```typescript
T.LinkReport           {link: string, content: T.ReportedLinkContent, serverReports: T.ServerReport[],
                        reason?: T.BlockingReason, comment: string}
T.ReportedLinkContent  {displayName: string, fullName: string, shortDescr?: string, description?: string,
                        message?: string, domainClaim?: T.SimplexDomainClaim, domainVerified?: T.DomainVerification}
T.ServerReport         {host: string, links: string[], result: T.ServerReportResult}
T.ServerReportResult   {type: "answered", results: T.ReportResponse[]} | {type: "noReportPage"}
                       | {type: "failed", status?: number} | {type: "notSent"}
T.ReportResponse       {type: "accepted"} | {type: "blocked", reason: T.BlockingReason} | {type: "notHosted"}
                       | {type: "busy"}
```

A link is a `ConnLinkContact`, full or short, as the core posted it, in its string form (simplexmq
`Agent/Protocol.hs:1684`, `1722-1727`); `link` and its entry hold the same form. A host is its string form
(`Transport/Client.hs:104-109`); `T.BlockingReason` is `spam` or `content` (`types.ts:449-452`;
`Protocol.hs:1816-1826`); `T.SimplexDomainClaim` holds `domain` and an optional `proof`, and `T.DomainVerification`
is `failed`, `verified` or `moved` (`types.ts:4888-4891`, `2583-2587`); `status` is absent when the server gave no
response. The answer is the bot's own type, read by the app as `accepted` or as the `code` of an error (the app
plan's section 4, lines 527-528). In `src/reports.ts`:

```typescript
export type LinkReportResponse = {type: "accepted"} | {type: "error", code: "badRequest"}

export const maxReportServers = 5
export const maxLinksPerPost = 5
export const maxReportCommentLength = 1000
```

`maxReportServers` bounds the entries of a report (D24); `maxLinksPerPost` and `maxReportCommentLength` are the
limits of the server's report form, the links of one post and the comment (simplexmq branch `ep/report-limits` at
`8b1fbf2f`, `Simplex/Messaging/Server/Web/Reports.hs:290-291`, `296-297`).

The state of the reports, kept in the team group's custom data, which the bot reads with `getGroupInfo` and writes
with `apiSetGroupCustomData` (`api.ts:930-934`, core `Commands.hs:1738-1742`), as the cards keep `CardData` in the
customer groups' custom data (`src/cards.ts:19-23`, `221-241`):

```typescript
export interface ReportsData {
  entries: ReportEntry[]
  day?: {start: string, received: number}
}

export interface ReportEntry {
  itemId: number
  updatedAt: string
}
```

An entry is a posted report, pending until its message gets a checkmark: the message's item ID and the time it was
sent or last updated as new. The team group's custom data is unused today (`src/index.ts:239-266` sets none), so
`ReportsData` is its whole content. The state of a link is the core's `T.ConnectionPlan` (`types.ts:2372-2406`),
the first element of the tuple `apiConnectPlan` returns (`api.ts:741-745`), or the `core.ChatAPIError` it throws
(`packages/simplex-chat-nodejs/src/core.ts:50-57`, `154-158`); the group profile of a link is the core's
`T.GroupProfile` from the plan.

## State machines

The daily count: `countReport(limit, now, day) -> [day, withinLimit]`, a pure function in `src/reports.ts`: a new
day starts when `now >= day.start + 24 h` or `day` is absent, `received` is incremented, `withinLimit` is
`limit === 0 || received <= limit`.

The pending reports, pure functions on `ReportsData` in `src/reports.ts`:

```
addEntry(data, entry)               data.entries = [...data.entries, entry]
markProcessed(data, itemId)         data.entries = data.entries.filter(e => e.itemId !== itemId)
dueEntries(data, now, period)       data.entries.filter(e => now >= e.updatedAt + period)
```

Each change is written under a mutex of the bot for the team group's custom data, as
`CardManager.getCustomDataMutex` (`src/cards.ts:82-89`) does for the customer groups.

Once a minute, a timer of the bot (as the card flush interval, `src/cards.ts:69-72`) takes `dueEntries` and, for
each, reads the message with `apiGetChatItemInfo(Group, teamGroupId, itemId)` (`api.ts:981-985`;
`responses.ts:179-184`, the text in `chatItem.chatItem.content.msgContent`) and calls
`apiUpdateChatItem(Group, teamGroupId, itemId, {type: "text", text}, false, 1, true)` (`api.ts:491-503`) with that
text, then sets its `updatedAt`. The core accepts an update as new without a change of text (`Commands.hs:874`:
the condition holds when `newTs_` is set), sends the update with the as-new flag (`:879`), which shows the item
last and unread to every member (test `tests/ChatTests/Groups.hs:362`, `7506-7535`: the receivers' item is
`rcv_new`), moves the bot's own item to the end of the chat (`:892`), keeps the high priority on it (`:873`,
`:887`; test `:364`, `7537-7567`: an update as new without a change of text, with the high priority) and sets the
notification flag, so that the apps alert as for a new important message (`:881`; `Protocol.hs:1454-1457`). An
unchanged text leaves the message without the edited mark (`Commands.hs:886`). A refused read or update is a
thrown `core.ChatAPIError` with the core's `chatError` (`core.ts:50-57`, `154-158`), written to the log; when
`chatError` is `errorStore` with `storeError.type` `chatItemNotFound` (`types.ts:1306-1309`, `5309`) or `error`
with `errorType.type` `invalidChatItemUpdate` (`:1294-1297`, `1773`), tested as `isChatNotFound` tests store errors
(`src/util.ts:7-12`), the message is gone or is no longer a text message (`src/Simplex/Chat/Store/Messages.hs:3192`,
`Commands.hs:906-907`), and the entry is removed; after another error the entry is kept and is due again a minute
later.

Edits of the bot's own messages in the team group are limited today to the item's time plus 24 hours plus 6 hours
(`src/Simplex/Chat/Messages.hs:581-591`, `Commands.hs:867`), and an update as new restarts that limit from the
update's time. So that a message or a card idle for longer can still be updated, the team group's preferences gain
`editing: {enable: "on", role: "owner"}` (`types.ts:2599-2603`) in `teamGroupPreferences` (`src/index.ts:231-237`,
applied at creation `:239-249` and when the stored preferences differ `:250-265`): with the feature allowed for the
bot's role, the limit is absent (`src/Simplex/Chat/Messages.hs:583`).

A checkmark removed from a message changes nothing: a report is processed once.

## Flows

```mermaid
sequenceDiagram
  participant A as App
  participant U as Person's servers
  participant B as Support bot
  participant L as Servers of the links
  participant G as Team group
  participant T as Team member
  A->>U: service request with the report, one-time reply queue
  U->>B: serviceRequest event
  B->>B: decode, check the link, content, results and comment
  alt invalid
    B->>U: error badRequest
    U->>A: response
  else valid
    B->>U: accepted
    U->>A: response
    B->>B: countReport, written
    alt within the daily limit
      B->>B: line in the log
      B->>L: apiConnectPlan for each link
      L-->>B: plan, or error
      B->>G: report message, priority 1
      B->>B: addEntry, written
    else over the daily limit
      B->>B: line in the log, marked not posted
    end
  end
  loop once a minute
    B->>G: each due entry's message updated as new, unchanged, priority 1
  end
  T->>G: checkmark on a report message
  G->>B: chatItemReaction event
  B->>B: markProcessed
```

The answer is sent before the links are read, so that it is within the app's 30 seconds whatever the links'
servers do. Counting, reading the links, posting and writing the entries run one report at a time, in the order of
arrival, so that two reports arriving together are posted in order and counted once each; the links of a report
over the limit are not read. A post that fails is written to the log by `sendToGroup` (`src/bot.ts:860-869`), and
the report has no message and no entry.

## Protocol and API

The request object, the core's `LinkReport` with one entry per post:

```json
{
  "link": "<link the group was joined through>",
  "content": {
    "displayName": "<name>",
    "fullName": "<full name>",
    "shortDescr": "<short description>",
    "description": "<description>",
    "domainClaim": {"domain": "<simplex name>", "proof": "<proof>"},
    "domainVerified": "<failed | verified | moved>"
  },
  "serverReports": [
    {"host": "<host A>", "links": ["<link the group was joined through>", "<link 2>"],
     "result": {"type": "failed", "status": "<HTTP status>"}},
    {"host": "<host B>", "links": ["<link 3>"],
     "result": {"type": "answered", "results": [{"type": "blocked", "reason": "<spam | content>"}]}}
  ],
  "reason": "<spam | content, absent for other>",
  "comment": "<up to 1000 characters, may be empty>"
}
```

The response object: `{"type": "accepted"}`, or `{"type": "error", "code": "badRequest"}`. A report above the
daily limit is accepted (R5).

Checks, in this order, in `decodeLinkReport(requestData) -> T.LinkReport | "badRequest"`: the object has `link` a
non-empty string, `content` an object with `displayName` and `fullName` strings, `domainClaim` absent or an object
with a `domain` string and `domainVerified` absent or one of `failed`, `verified` and `moved`, `serverReports` an
array of at most `maxReportServers` entries (D24) `{host, links, result}` with `host` a non-empty string, `links` a
non-empty array of non-empty strings, at most `maxLinksPerPost` for `answered`, and a `result` of the four types,
with as many `results` as `links` for `answered`, `comment` a string, and `reason` absent or `spam` or `content`,
else `badRequest`; `comment.length <= maxReportCommentLength`, else `badRequest`. The strings of the links are
passed to the core as they are (`apiConnectPlan` takes the link as a string, `api.ts:741`); a string the core
cannot parse gives an error state. `signerKey` of the event is ignored.

The event: `chat.on("serviceRequest", ...)` registered in the `events` of `bot.run` (`src/index.ts:109-120`); the
handler returns when `evt.user.userId !== mainUserId`, as the other handlers do (`src/bot.ts:188`).

The link states come from `apiConnectPlan(mainUserId, link)` (`api.ts:741-745`), run under `withMainProfile`
(`src/bot.ts:122-127`): a short link is read from its server (`Commands.hs:4749-4751`,
`Library/Internal.hs:1744-1751`); a full link gives a plan from the bot's database without a server read
(`Commands.hs:4670-4672`, `4911-4916`). Two functions of `src/reports.ts` read the first element of the tuple, the
`T.ConnectionPlan` (`types.ts:2372-2406`), or the thrown `core.ChatAPIError`, and a third names the link's kind:

- `linkStateText(plan | error)`: for `groupLink` by `groupLinkPlan.type` (`types.ts:3133-3201`): `ok`, `known
  group`, `own link`, `connecting` (`connectingConfirmReconnect`, `connectingProhibit`), `no relays`, `update
  required`, `removal notice` (`linkNotice`, a notice the bot's database holds after a removal,
  `Commands.hs:4950`, `4974`); for `contactAddress` by `contactAddressPlan.type` (`types.ts:2455-2502`): `ok`,
  `known contact`, `contact via address`, `own link`, `connecting` and `removal notice` likewise; `invitationLink`
  gives `one-time link`; `error` gives `error: ` with `chatError.type`; a thrown `core.ChatAPIError` whose
  `chatError` is `errorAgent` with `agentError.type` `SMP` and `smpErr.type` `BLOCKED` gives `blocked: ` with
  `blockInfo.reason` (`types.ts:1299-1304`, `126-130`, `2668-2671`; the server answers so to a link read on a
  blocked queue, simplexmq `Server.hs:1704`, `1938-1941`, and the core rethrows it, `Internal.hs:1744-1751`,
  `Commands.hs:2263-2264`); any other thrown error gives `error: ` with `chatError.type`.
- `linkProfile(plan)`: the `T.GroupProfile` of `groupSLinkData_` (`types.ts:3333-3336`) for a group link's `ok`,
  `noRelays` and `updateRequired`, of `groupInfo` for its `known`; the `profile` of `contactSLinkData_`
  (`types.ts:2467-2469`, `2503-2509`) for a contact address's `ok`, of `contact` (`types.ts:2420`) for its `known`
  and `contactViaAddress` (`types.ts:2485-2494`); otherwise none. Its `displayName` is compared with the report's
  content name for the name after a link's state.
- `linkKind(plan)`: `#` for `groupLink`, `@` for `contactAddress`, none otherwise; the prefix of the SimpleX name
  on the content line.

### The messages in the team group

A report, one message, sent with `sendToGroup(teamGroupId, text, 1)`, where `sendToGroup` (`src/bot.ts:860-869`)
gains the `priority` argument of `apiSendTextMessage` (`api.ts:472-474`; `ComposedMessage.priority`,
`types.ts:2172-2178`). The core keeps the high priority because the bot is the group's owner and the group's
`msgPriority` preference is the default, on for admins (`Types/Preferences.hs:617`; `Protocol.hs:701-704`;
`Commands.hs:5487`).

```
1. <link the group was joined through> <state>
2. <link 2> <state>, <group name>
...
<name> (<#simplex name | @simplex name>, <verified | failed | moved>): <full name>; <short description>;
  <description | welcome: <description>>; welcome: <message>
<host>: <number> <accepted | blocked: <spam | content> | not hosted | busy>, <number> <answer>, ...
<host> (<numbers of its links>): <no report page | not sent | failed <status> | failed>
...
reason: <spam | content | none> · comment: `<comment, backticks removed, on one line>`
```

- Link 1 is the report's `link`; the links of the entries of `serverReports` that differ from it and from each
  other follow in the order of the entries and of their `links`. Each is written as it is, so that the apps show
  its server.
- The state is the text of `linkStateText` for the bot's own read of the link.
- A group name follows a link's state only when the read's profile has a name and it differs from the report's
  content name.
- The content line is the report's `content`: `displayName`; then, when `domainClaim` is present, in parentheses
  the SimpleX name, `domain` without its `.simplex` suffix as the apps show it
  (`apps/ios/SimpleXChat/ChatTypes.swift:3205-3207`), with `#` before it for a group or channel link and `@` for a
  contact's or business chat's address, by `linkKind` of link 1, and `domainVerified` after it when present; then
  `fullName`, `shortDescr`, `description` and `message` when present, without an image. `description` is
  labelled `welcome:` for a group or channel link, the field's use in a group's profile (`Types.hs:925`), and
  `message`, a link's welcome message (simplexmq `Server/Reports.hs:41`, `70`), is labelled `welcome:`.
- One line per entry of `serverReports`: its `host` as the app sent it, then, for `answered`, each of its links'
  numbers with its answer, in the order of `links`; for `noReportPage`, `notSent` and `failed`, its links' numbers
  and the result, `failed` without a status when the server gave no response. A report without entries gives
  the link, the content line and the last line.
- The last line holds `reason`, `none` when absent, and the comment in backticks with backticks removed and line
  breaks replaced by spaces, as the cards escape markdown (`src/cards.ts:35-37`); an empty comment gives
  `comment: none`.
- The text is bounded at 12,000 UTF-8 bytes, under the core's limit on a message's encoding (`maxEncodedMsgLength`
  15602, `src/Simplex/Chat/Protocol.hs:1025-1026`; an encoding over it is refused with the store error `largeMsg`,
  `Protocol.hs:1083-1090`, `Store/Messages.hs:245-249`, `Library/Internal.hs:2823-2829`, `types.ts:5304`). When
  the text passes the bound, the description is cut first, then the message, then the comment, each to fit and
  ending with `…`; the log line keeps the full text; one report stays one message (D8).

The log line of every report, posted or over the limit, with `log` of `src/util.ts:39-46`: `report <link> <content
name> results: <host> <links> <results> ... reason: <reason> comment: <comment on one line>`, and `not posted:
over the daily limit` for a report over the limit.

### The checkmark

`onChatItemReaction` (`src/bot.ts:207-215`) returns today for a group without `businessChat` (`:213`). It gains a
branch before it: when `groupInfo.groupId === this.config.teamGroup.id` and `evt.added` and
`util.reactionText(evt.reaction) === "✅"` (`packages/simplex-chat-nodejs/src/util.ts:90-93`; the apps offer this
emoji, `Protocol.hs:628-630`): the item `evt.reaction.chatReaction.chatItem.meta.itemId` is matched against the
entries, then `markProcessed`.

### The cards

`CardManager.createCard` (`src/cards.ts:95-104`) gains `priority = 0` and passes it in the composed message.
`CardManager.updateCard` (`:257-287`) replaces the deletion (`:266-273`) and the new message (`:277-281`) with
`apiUpdateChatItem(Group, teamGroupId, cardItemId, {type: "text", text}, false, priority, true)`, `priority` `-1`
by default, and keeps `cardItemId`; when the update is refused because the card is gone or is not editable, it
sends a new card as `createCard` does and stores the new `cardItemId`, which keeps the retry of `flushOne`
(`:118-128`). `refreshAllCards` (`:130-165`) then updates cards as new silently at start, in the order of their
item IDs, which is their creation order once updates keep the IDs (`:151-154`). `activateTeam`
(`src/bot.ts:763-803`) calls `this.cards.updateNow(groupId, 1)` after the team members are added: an immediate
update as new with the high priority, which the apps show as a mention-level alert; when the card is absent, as
for a `/team` sent as the first message (`src/bot.ts:486-491`; `updateCard` returns without a card,
`src/cards.ts:262-263`), `createCard(groupId, groupInfo, 1)` follows instead. The callers that schedule a debounced
update afterwards (`:505-508`) keep doing so.

## Database

None. The pending reports, each as its message's item ID and last update time, and the daily count are in the
team group's custom data of the chat database, written with every change, so that a restart keeps them (R12)
and the timer resumes from the stored times; the cards keep their state the same way. The state file
`data/state.json` keeps its three ids (`src/index.ts:11-24`).

## Configuration

- `--report-limit <n>`, config key `bot.report_limit`: reports posted as messages per 24 hours, 50 by default, 0
  for no limit (D14). In `src/config.ts`: `Config` gains `reportLimit: number` (`:12-28`), `buildCommand` the
  option with `parseNonNegativeInt` (`:58-80`), `configFlags.bot` the key (`:113-135`); `README.md` gains both
  (`:45-64`, `:70-85`).
- `--report-repeat-hours <n>`, config key `bot.report_repeat_hours`: the period after which a pending report's
  message is updated as new again, 24 by default (D21). Added to `Config`, `buildCommand` with `parsePositiveInt`
  (`:48-56`), `configFlags.bot` and `README.md` as the limit is.
- `--receive-link-reports`, config key `bot.receive_link_reports` (D23), a boolean: `configOptionArg`
  (`src/config.ts:172-176`) gains a case that emits the bare flag for `true`. With it, the bot starts the chat with
  service requests on, adds the address link data, registers the `serviceRequest` handler and starts the timer of
  the due entries; without it, the bot runs as today, and the core drops a service request without a reply
  (`Subscriber.hs:1452-1454`; simplexmq `Agent.hs:1697-1701`, a rejection without a reason), so that the app's
  request ends with its timeout of 30 seconds.
- The network options of the simplex-chat CLI (`src/Simplex/Chat/Options.hs:130-177`), with its names and values
  (D20): `-x` or `--socks-proxy <SOCKS5>`, `[user:password@|@]ipv4:port` or `:port`, `-x` for `:9050`
  isolated by authentication (simplexmq `Transport/Client.hs:235-283`); `--socks-mode <always|onion>`;
  `--smp-proxy <always|unknown|unprotected|never>`; `--smp-proxy-fallback <yes|protected|no>` (simplexmq
  `Client.hs:306-314`, `397-421`). Config keys `bot.socks_proxy`, `bot.socks_mode`, `bot.smp_proxy` and
  `bot.smp_proxy_fallback`. The bot passes a function to the `networkConfig` option of `bot.run` (step 1), which
  `run` applies with `apiGetNetworkConfig` and `apiSetNetworkConfig` (`api.ts:1001-1015`) before `startChat`, so
  that the start's subscriptions use the settings. The function returns the current `T.NetworkConfig`
  (`types.ts:3949-3966`) with `socksProxy` the option's string, or absent; `socksMode` the option's, or `always`;
  `hostMode` by the CLI's rule in every case, `onionViaSocks` with a proxy isolating by authentication and `public`
  otherwise (`Options.hs:355-361`, `393-396`; `types.ts:3431-3435`; the core's default is `onionViaSocks`,
  simplexmq `Client.hs:440`); `smpProxyMode` and `smpProxyFallback` as given, with `yes`, `protected` and `no` as
  `allow`, `allowProtected` and `prohibit` (`types.ts:4825-4836`), and without their options as read, as the CLI
  (`Library/Commands.hs:423-429`). The values read are the agent's defaults, `never` and `allow`
  (`src/Simplex/Chat.hs:106`, `Mobile.hs:289-297`; simplexmq `Client.hs:438-444`), while the CLI sets `unknown` and
  `protected` beside its options (`src/Simplex/Chat/Terminal.hs:58-63`): the bot's defaults of `--smp-proxy` and
  `--smp-proxy-fallback` are Q14.
- The team group's preferences gain the editing feature for the owner (section State machines).
- The bot is built with `LIBS=source` (`scripts/support-bot/Dockerfile:3-5`, `62-105`) or linked to the in-tree
  packages (`README.md:169-183`) until the packages with the types and the client change are published (section
  Order of work).

## Changes by module

Step 1, the client:

- `bots/src/API/Docs/Commands.hs`: `APIAddMyAddressShortLink` moves from `undocumentedCommands` (`:361-369`) to the
  address commands beside `APICreateMyAddress` (`:80`), with the syntax `/_short_link_address <userId>
  [pq_ratchet=on|off]` (`Commands.hs:7234`); the generated files are regenerated by the tests (`tests/APIDocs.hs`),
  among them `commands.ts`.
- `packages/simplex-chat-nodejs/src/api.ts`: `startChat(serviceRequests = false)` passes the flag to
  `StartChat.cmdString` (`:131-147`, today `serviceRequests: false` at `:138`; `commands.ts:1090-1104`);
  `apiSendServiceResponse(userId, requestId, responseData)` with `APISendServiceResponse.cmdString`
  (`commands.ts:1071-1085`), returning the `connectionId` of `serviceReplyAccepted` (`responses.ts:546-550`);
  `apiAddUserAddressShortLink(userId, pqRatchet)` with the generated command.
- `packages/simplex-chat-nodejs/src/bot.ts`: `BotOptions.serviceRequests?: boolean`, default false (`:12-34`);
  `run` passes it to `startChat` (`:57`). `BotConfig.networkConfig?: (current: T.NetworkConfig) =>
  T.NetworkConfig`: `run` applies it with `apiGetNetworkConfig` and `apiSetNetworkConfig` after `createBotUser`
  and before `startChat` (`:56-57`), where the command has its user and runs before the start
  (`Library/Commands.hs:1980`, `Internal.hs:3526-3529`), so that the subscriptions of the start
  (`Commands.hs:253-277`) use the settings.

Step 2, the bot:

- `src/reports.ts` (new): the types above, `decodeLinkReport`, `countReport`, `addEntry`, `markProcessed`,
  `dueEntries`, `linkStateText`, `linkProfile`, `linkKind`, `reportMessage`, `reportLogLine`.
- `src/bot.ts`: `onServiceRequest(evt)`; the checkmark branch of `onChatItemReaction`; `sendToGroup` with
  `priority`; `activateTeam` with the immediate high-priority card update; the timer of the due entries.
- `src/cards.ts`: `createCard` with `priority`; `updateCard` with the update as new and the fallback;
  `updateNow(groupId, priority)`.
- `src/config.ts`, `README.md`, `scripts/support-bot/config/config.toml.example`: `--report-limit`,
  `report_limit`, `--report-repeat-hours`, `report_repeat_hours`, `--receive-link-reports`,
  `receive_link_reports` with the boolean case of `configOptionArg`, and the network options with their keys.
- `src/index.ts`: `serviceRequests: config.receiveLinkReports` in the options of `bot.run` (`:99-108`) and the
  `networkConfig` function of D20 in its configuration; under the option, the short link of the address at start,
  the `serviceRequest` event in `events` (`:109-120`) and the timer; `teamGroupPreferences.editing`.
- `bot.test.ts`: the tests below; `test/__mocks__/simplex-chat.js` unchanged; the mock `ChatApi` of the tests gains
  `apiUpdateChatItem`, `apiGetChatItemInfo`, `apiConnectPlan`, `apiSendServiceResponse`,
  `apiAddUserAddressShortLink`, `apiGetNetworkConfig` and `apiSetNetworkConfig`.

## Tests

`bot.test.ts`, vitest with the mocks of `vitest.config.ts:9-14`, run by `npm test` in the image build
(`scripts/support-bot/Dockerfile:121`):

- R1, R6: a valid report with three links on two hosts, and one with an empty `serverReports`, are decoded; an
  object without `link`, one without `content`, a `content` without `displayName`, a `domainVerified` outside its
  three values, one whose `serverReports` is not an array, an entry without `host`, an entry with empty `links`,
  an entry whose `result` has another type, an `answered` entry with fewer `results` than `links`, an `answered`
  entry with six links, a report with six entries, a comment of 1001 characters and a `reason` outside `spam` and
  `content` are answered `badRequest`; an unknown field is ignored; the answer is sent with
  `apiSendServiceResponse` before `apiConnectPlan` is called.
- R3: the message numbers the report's link first and the other distinct links in the order of the entries and
  of their links, each with its state; a link whose read profile name differs from the report's content name
  carries its name, and one with the same name does not; the content line holds the name, then the SimpleX name
  without its suffix with `#` for a group link and `@` for an address and its verification when present, then the
  full name, short description, description and message of the report's content, the description labelled
  `welcome:` for a group link alone and the message always; each entry's line has its host and, for `answered`,
  each link's number with its answer for each of the four answers, or its links' numbers with `no report page`,
  `not sent` or `failed` with and without a status; a report with an empty `serverReports` has no host line; the
  reason, `none` when absent, and the comment close the message; the message holds no other line; a report whose
  text passes 12,000 bytes is cut in the description first, then in the message, then in the comment, each ending
  with `…`, to a text within the bound, and the log line holds the full text.
- R5: `countReport` answers within the limit up to the limit, over it afterwards, within it again after 24 hours,
  and always within it for the limit 0; an over-limit report is written to the log with its mark, no link is read,
  and nothing is sent.
- R1: an event of another profile is ignored.
- R8: the rendered comment holds no backtick and no line break.
- R10: each `GroupLinkPlan` type, the contact address plan, the invitation link plan, the error plan, a thrown
  blocked error with each reason and another thrown error give the expected state text and profile; every distinct
  link is read once.
- R11: `addEntry` appends with the message's item ID and time; `markProcessed` of an entry's item removes it, and
  of another item changes nothing; `dueEntries` returns the entries whose `updatedAt` is a period or more ago and
  none of the others; the timer reads each due entry's message with `apiGetChatItemInfo`, updates it with `asNew`,
  priority `1` and its own text, and sets its `updatedAt`; a read or update refused with `chatItemNotFound` or
  `invalidChatItemUpdate` removes the entry, and one refused with another error keeps it; a `✅` on a pending
  report's message removes its entry, and another emoji, `added: false` or a message of another chat changes
  nothing.
- R12: the entries and the daily count are read from the team group's custom data after a start, and the timer
  updates the entries due since then.
- R13: the report message is sent with priority `1`.
- R14: a card is created with priority `0`, updated with `asNew` and priority `-1` without a deletion, and updated at
  once with priority `1` on `/team`; a `/team` sent as the first message creates the card with priority `1`; a
  refused update posts a new card and stores its id.
- R15: without `--receive-link-reports`, `bot.run` is started with `serviceRequests: false` and the short link,
  the handler and the timer are skipped; with it, all four are set.
- R16: the network options and their keys are read, a word outside the CLI's is refused, and the function given
  to `bot.run` returns the configuration read with the given fields, `onionViaSocks` for `-x`, `public` for a
  proxy with a username and for no proxy, and the routing fields as read when their options are absent.
- Options: `--report-limit` and `report_limit` are read, 50 by default, and a negative value is refused;
  `--report-repeat-hours` and `report_repeat_hours` are read, 24 by default, and zero is refused;
  `--receive-link-reports` and `receive_link_reports` are read, off by default.

The transport and the update as new are tested in the core (`tests/ChatTests/Direct.hs:153-156`,
`tests/ChatTests/Groups.hs:362-364`). The end-to-end check of the bot is manual: a simplex-chat CLI sends
`/_service_request <userId> <short link> {"link":"...","content":{...},"serverReports":[...],...}` and prints
`service response: {"type":"accepted"}`, and the team group shows the message.

## Order of work

1. This plan.
2. `bots, nodejs: service requests, address short link and network settings in the client`: the changes of step
   1 above, with the regenerated client types. Testable by the client's build and `tests/APIDocs.hs`; the pull
   request's `ci-tests` block gains `/Bot API docs/` (`docs/contributing/TESTS.md:59`).
3. `support bot: reports about group and channel links from the apps`: the changes of step 2 above, with the
   tests. The bot is built with `LIBS=source` from a checkout of this branch and the app plan's branch, and deployed
   before either pull request merges; its short link is then known. The app plan's pull request sets
   `reportServiceAddress` to it and merges. The user then makes the release of `docs/contributing/RELEASES.md` on
   master: `core-release <version>` with a new core version, committed and pushed, whose run publishes the library
   and `@simplex-chat/types` (`RELEASES.md:7-10`, `42-58`; `.github/workflows/build.yml:97`, `1831`), then
   `prepare nodejs`, committed and pushed, whose run publishes `simplex-chat` (`RELEASES.md:86-110`;
   `scripts/ci/packages_release.py:925-936`, a version absent from npm). This pull request then bumps the bot's
   `package.json` and `package-lock.json` to the published versions (today `7.1.0-beta.9.1` and `7.1.0-beta.10.2`,
   `apps/simplex-support-bot/package-lock.json:786-787`, `1581-1582`), so that CI's `npm ci`, `npm run build` and
   `npm test` against them pass (`scripts/ci/scope-tests.sh:25-27`), and merges last.
4. Later, separate: a fallback by domain name when the address link returns AUTH, for `reportServiceAddress` and
   `storeServiceAddress` alike (D15).
