# Channel reports to chat relay operators: specification

Part 3 of the plan. People: [1-people.md](1-people.md).
Open questions: [questions.md](questions.md); a point marked with a question is built after its answer.

Base: origin/master d7fcafd7a, chat protocol version 23.
Names: core and protocol use the term public group, and app model types keep the core names;
app view files follow the app's views (`ChannelRelaysView`, `ChannelMembersView`);
UI strings and user documents say channel.

## 1. Types

`src/Simplex/Chat/Protocol.hs`:

```haskell
-- 24 - reports of public groups to relay operators, relay notices (2026-12-24)
currentChatVersion :: VersionChat
currentChatVersion = VersionChat 24

relayReportsVersion :: VersionChat
relayReportsVersion = VersionChat 24

data RelayCapabilities = RelayCapabilities
  { webDomain :: Maybe Text,
    reports :: BoolDef
  }

defaultRelayCapabilities :: RelayCapabilities
defaultRelayCapabilities = RelayCapabilities {webDomain = Nothing, reports = BoolDef False}

data ChatRelayNotice
  = CRNStopped
  | CRNUnknown {tag :: Text, json :: J.Object}

data ChatMsgEvent (e :: MsgEncoding) where
  XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
  XGrpRelayReportOk :: SharedMsgId -> ChatMsgEvent 'Json
  XGrpRelayNotice :: ChatRelayNotice -> ChatMsgEvent 'Json

data CMEventTag (e :: MsgEncoding) where
  XGrpRelayReport_ :: CMEventTag 'Json
  XGrpRelayReportOk_ :: CMEventTag 'Json
  XGrpRelayNotice_ :: CMEventTag 'Json
```

`ChatRelayNotice` JSON: as `LinkContent` (Protocol.hs:270-282):
`taggedObjectJSON $ dropPrefix "CRN"` for known tags, `CRNUnknown` with the `type` field and the whole object otherwise;
`CRNUnknown` is encoded as its stored object.
Q4, option B, adds the constructor `CRNResumed`.

`ReportReason` is the type of message reports.
A relay accepts `RRSpam`, `RRContent` and `RROther` in `x.grp.relay.report`; the apps offer these three.

`src/Simplex/Chat/Types/Shared.hs`:

```haskell
data RelayStatus
  = RSNew
  | RSInvited
  | RSAccepted
  | RSAcknowledgedRoster
  | RSActive
  | RSInactive
  | RSRejected
  | RSLinkBlocked
  | RSLinkAuth
  | RSStopped -- "stopped", only the relay's own status
```

`src/Simplex/Chat/Delivery.hs`:

```haskell
data DeliveryJobSpec
  = DJDeliveryJob {includePending :: Bool}
  | DJRelayRemoved
  | DJRelayDeleted
  | DJRelayEvent
  | DJModerators

data DeliveryJobSpecTag
  = DJSTDeliveryJob -- "delivery_job"
  | DJSTRelayRemoved -- "relay_removed"
  | DJSTRelayDeleted -- "relay_deleted"
  | DJSTRelayEvent -- "relay_event"
  | DJSTModerators -- "moderators"
```

`DJRelayDeleted`: as `DJRelayRemoved`, then the group is deleted with its jobs.
The existing uses of `DJRelayRemoved` (Subscriber.hs:1130, :3869; Commands.hs:3379) are unchanged.

`DJRelayEvent`: a job of one message of the relay itself, sent to all members whatever the relay's own status.
`jobSpecImpliedPending DJRelayEvent = True`.

`src/Simplex/Chat/Messages/CIContent/Events.hs`:

```haskell
data RcvGroupEvent
  = ...
  | RGERelayNotice {notice :: ChatRelayNotice}
```

The item content is stored as JSON in `chat_items.item_content` (`DBRcvGroupEvent`);
`CRNUnknown` keeps the received object, so an item of an unknown notice is parsed as the known notice after an upgrade.
Item text: `CRNStopped` "stopped delivering this channel."; `CRNUnknown` "relay notice".
`ciRequiresAttention` of `RGERelayNotice`: Q9.

`src/Simplex/Chat/Types.hs`:

```haskell
data PublicGroupReport = PublicGroupReport
  { reason :: ReportReason,
    text :: Text,
    sentAt :: UTCTime,
    relays :: [PublicGroupReportRelay],
    reportAgain :: Bool
  }

data PublicGroupReportRelay = PublicGroupReportRelay
  { relayMember :: GroupMember,
    status :: ReportRelayStatus
  }

data ReportRelayStatus = RRSNew | RRSSent | RRSReceived | RRSPosted
  deriving (Eq, Ord, Show)

-- the first 9 bytes of a public group ID; StrEncoding: 12 base64url characters
newtype PublicGroupShortId = PublicGroupShortId ByteString
  deriving (Eq, Show)

publicGroupShortId :: B64UrlByteString -> PublicGroupShortId
```

JSON: `PublicGroupReport` and `PublicGroupReportRelay` with `defaultJSON`,
`ReportRelayStatus` with `enumJSON $ dropPrefix "RRS"`;
the database form of `ReportRelayStatus` is its JSON text: `new`, `sent`, `received`, `posted`.

`src/Simplex/Chat/Controller.hs`:

```haskell
data RelayCommand = RelayCommand
  { action :: RelayCommandAction,
    publicGroupId :: PublicGroupShortId,
    groupName :: GroupName,
    confirmed :: Bool
  }

data RelayCommandAction = RCAStop | RCAResume | RCALeave | RCAAllow | RCADelete

data RelayOperatorsEvent
  = ROECommand {groupMemberId :: GroupMemberId, text :: Text}
  | ROEFirstOwner {groupMemberId :: GroupMemberId}

data ChatConfig = ChatConfig
  { ...,
    relayReportDelay :: NominalDiffTime, -- 10 s
    relayReportInterval :: NominalDiffTime, -- 12 h
    reportAgainInterval :: NominalDiffTime, -- 24 h
    operatorsLinkTTL :: NominalDiffTime -- 10 min
  }

data ChatController = ChatController
  { ...,
    relayOperatorsQ :: TBQueue RelayOperatorsEvent,
    relayOperatorsAsync :: TVar (Maybe (Async ()))
  }

data ChatCommand
  = ...
  | APIGetPublicGroupReport {groupId :: GroupId}
  | APIReportPublicGroup {groupId :: GroupId, reason :: ReportReason, text :: Text}
  | APICreateOperatorsGroup
  | APIJoinOperatorsGroup {groupLink :: ShortLinkContact}
  | APIDeleteOperatorsGroup
  | APIStopRelayGroup {groupId :: GroupId}
  | APIResumeRelayGroup {groupId :: GroupId}

data ChatResponse
  = ...
  | CRPublicGroupReport {user :: User, groupInfo :: GroupInfo, report :: Maybe PublicGroupReport}
  | CROperatorsGroupLink {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink}
  | CROperatorsGroupJoining {user :: User, groupInfo :: GroupInfo}
  | CROperatorsGroupDeleted {user :: User}
  | CRRelayGroupStopped {user :: User, groupInfo :: GroupInfo}
  | CRRelayGroupResumed {user :: User, groupInfo :: GroupInfo}

data ChatEvent
  = ...
  | CEvtPublicGroupReportUpdated {user :: User, groupInfo :: GroupInfo, report :: PublicGroupReport}
```

`src/Simplex/Chat/Library/Internal.hs`:

```haskell
reportPost :: GroupInfo -> GroupMember -> ReportReason -> Text -> Text
reportPostSharedMsgId :: B64UrlByteString -> MemberId -> ReportReason -> SharedMsgId
reportPostSharedMsgId publicGroupId memberId reason =
  SharedMsgId $ B64.encode $ B.take 12 $ C.sha256Hash $ smpEncode (publicGroupId, memberId, strEncode reason)
postPublicGroupReport :: User -> GroupInfo -> GroupMember -> ReportReason -> Text -> SharedMsgId -> CM ()
relayTakesReports :: User -> CM (Maybe GroupInfo)
operatorsGroupProfile :: GroupProfile
```

`reportPost`: the text of R10.
The group name is `displayName` of the group profile, not `localDisplayName`,
in the post, the replies and the comparison of a command;
full names are shown when not empty and different from the names;
the reason is `Spam`, `Content` or `Other`; `: ‹text›` is added for a text that is not empty;
the reporter's address is `contactLink` of the member profile (Q11); the link is `groupLink` of `PublicGroupProfile`.
Cut and limit of long fields: Q10. Command line in the post or after it: Q5.
`reportPostSharedMsgId` has the form of the IDs of `encodedRandomBytes` (Store/Shared.hs:667-668).

`src/Simplex/Chat/Library/Commands.hs`:

```haskell
relayCommandP :: Parser RelayCommand
relayCommandReply :: RelayCommandAction -> PublicGroupShortId -> GroupName -> Text
renamedGroupReply :: RelayCommandAction -> PublicGroupShortId -> GroupName -> Text
runRelayOperators :: User -> CM ()
```

`relayCommandP`, of a whole message text: `/`, the keyword (`stop`, `resume`, `leave`, `allow`, `delete`), a space,
12 base64url characters, `:'`, the rest of the line; the end of the rest is `' confirm` (confirmed) or `'`;
the name is the text before that end, so a name may contain `'`.

`src/Simplex/Chat/Options.hs`:

```haskell
data OperatorsGroupOption = OGOCreate | OGOJoin ShortLinkContact | OGODelete

data CoreChatOpts = CoreChatOpts
  { ...,
    operatorsGroup :: Maybe OperatorsGroupOption
  }
```

`src/Simplex/Chat/Types.hs`, `GroupMember`:

```haskell
data GroupMember = GroupMember
  { ...,
    presetRelay :: BoolDef -- group_members.relay_preset = 1
  }
```

The check of Q8 runs where a subscriber reads a relay's link data: `connectToRelay` (Commands.hs:4114-4118)
and `LDATA` of `connectToRelayAsync` (Subscriber.hs:1266-1275); under Q8 B also in `syncSubscriberRelays`
(Commands.hs:4124-4133), for each current relay member with `relay_preset` NULL
and a version that supports reports.
Results: 1 for a verified signature by a preset key; 0 for a key outside the preset list or a failed verification;
NULL kept for link data without the signature and for a failed read.

`presetRelay` is optional in JSON, False when absent, for the compatibility of remote desktop sessions.

Apps: `RELAY_REPORTS_VERSION = 24` beside `LINK_NOTICE_VERSION`
(`model/SimpleXAPI.kt:85`, `SimpleXChat/ChatTypes.swift:24`); `GroupMember.presetRelay`;
`GroupMember.canReceiveReports`:
`memberRole == Relay && memberCurrent && sndReady && versionRange.maxVersion >= RELAY_REPORTS_VERSION && presetRelay`,
as `supportsLinkNotice` (`model/ChatModel.kt:3269`).

## 2. State machines

### The relay's own status in a public group

Rows of this plan; the other transitions are unchanged.

| Event | From | To | Effect |
|---|---|---|---|
| `APIStopRelayGroup` | accepted, acknowledged_roster, active | stopped | `groups.relay_resume_status` = the status before; `sendRelayGroupEvent`: delivery tasks and jobs of the group deleted, `x.grp.relay.notice {"notice":{"type":"stopped"}}` in a relay event job; web preview: Q3 |
| `APIStopRelayGroup` | stopped | stopped | |
| `APIResumeRelayGroup` | stopped | `relay_resume_status` | `relay_resume_status` = NULL; web preview: Q3; a notice: Q4 |
| `APIResumeRelayGroup` | accepted, acknowledged_roster, active | unchanged | |
| relay link check | stopped | stopped | not read by `getRelayServedGroups` |
| the owner removes the relay, `xGrpMemDel` | stopped | inactive | as for every status except rejected |
| `APILeaveGroup` | stopped | rejected | as for the other statuses |
| `APIDeleteChat` full, membership current | any | inactive, then the row deleted | items and files deleted; in the job `DJRelayDeleted`, the relay sends `x.grp.leave`, then deletes the connections and the group with its jobs |
| `APIDeleteChat` full, membership not current | rejected, inactive | row deleted | unchanged |

```
relayServesGroup status:
  Nothing, invited, accepted, acknowledged_roster, active -> True
  inactive, rejected, link_blocked, link_auth, stopped    -> False
```

Stopped: owners' messages are received and stored; delivery tasks are created only for relay removal
(`MSG` in Subscriber.hs:1036-1040); their delivery after `/resume` and new subscribers of a stopped group: Q3.
`/resume` restores the status before `/stop`, so the promotion by the link check (Commands.hs:6794-6800)
works as before. The roster acknowledgement (Subscriber.hs:3695-3698) also runs in `stopped`
with `relay_resume_status` `accepted` or `acknowledged_roster`,
and then sets `relay_resume_status` to `acknowledged_roster`, so that a roster received while stopped is acknowledged.

Delivery workers: `runDeliveryTaskWorker` and `runDeliveryJobWorker` read the group for each operation,
in place of once at their start (Subscriber.hs:4335-4347, :4429-4440, and its TODO at :4339-4340),
so a worker started while the group is stopped delivers after `/resume`.

### A report on the subscriber, per relay

`public_group_report_relays.report_status`:

| Event | To |
|---|---|
| the report is sent to the relay by `APIReportPublicGroup` | new |
| `SENT` of the report's agent message on the relay's connection | sent |
| `RCVD` of the report's agent message on the relay's connection | received |
| `x.grp.relay.report.ok` from the relay with the report's `msgId` | posted |

A status is set only above the stored one: new < sent < received < posted.
`CEvtPublicGroupReportUpdated` on each change.

```
APIGetPublicGroupReport g -> CRPublicGroupReport (the stored report of g, or Nothing)
  reportAgain = now >= sentAt + reportAgainInterval && all (< RRSReceived) relays

report relays g = relay members of g:
  current, sndReady, version >= relayReportsVersion, presetRelay

APIReportPublicGroup g reason text:
  not useRelays, membership owner or not current (Q2)  -> error
  reason not spam, content, other                      -> error
  a stored report without reportAgain                  -> error "already reported"
  report relays empty                                  -> error "no relays to report to"
  otherwise -> sendGroupMessage' to report relays: XGrpRelayReport reason text
               replace the stored report: shared msg id, reason, text, now, relays with status new
               -> CRPublicGroupReport (Just r)
```

Apps: the row "Report channel to operators" when `useRelays`, the membership is not an owner's (Q2),
no stored report, and `canReceiveReports` of one or more members of `ChatModel.groupMembers`;
"You reported this channel" when a report is stored.

`group_members.relay_reports`: `reports` of `x.grp.relay.cap` from a relay member, stored by subscribers.

### A report on the relay

```
on XGrpRelayReport reason text from member m of group g, message with shared msg id s:
  the agent message is acknowledged with a receipt (checkSendRcpt)
  g without relays, the user not its relay, m a relay -> messageError
  reason not spam, content, other                     -> messageError
  relayTakesReports user = Nothing                    -> ignored
  m.report_received_at > now - relayReportInterval    -> ignored
  otherwise:
    m.report_received_at = now
    k = g.relay_link_position, 0 when absent
    after relayReportDelay * k: postPublicGroupReport user g m reason text s

postPublicGroupReport:
  og = relayTakesReports user, members = its current members
  p = reportPostSharedMsgId g.publicGroupId m.memberId reason
  og has a chat item with shared msg id p             -> no post
  otherwise -> XMsgNew (MCText (reportPost g m reason text)) with shared msg id p to members,
               the sent chat item saved
  XGrpRelayReportOk s to m

relayTakesReports user = the group of users.operators_group_id
                         when the relay's membership in it is current, with the role member or above
```

The wait is in a thread of the relay: a report accepted less than 10 s × k before a restart is not posted.

### The operators' group on the relay

| Event | From | To | Effect |
|---|---|---|---|
| `APICreateOperatorsGroup` | none | owner | `APINewGroup` with `operatorsGroupProfile`, `users.operators_group_id` set, `APICreateGroupLink` with the role member, its deletion after `operatorsLinkTTL` |
| `APICreateOperatorsGroup` | owner | owner | `APIDeleteGroupLink` when a link remains, `APICreateGroupLink`, its deletion after `operatorsLinkTTL` |
| `APICreateOperatorsGroup` | member | member | error of `APICreateGroupLink`, which requires the role admin (Commands.hs:3467) |
| start of the relay | owner, link | owner, no link | `APIDeleteGroupLink`, before the options |
| a member connects via the relay's group link | owner, link | owner, no link | `ROEFirstOwner`: `APIMembersRole` owner, `APIDeleteGroupLink` |
| a member connects via the relay's group link | owner, no link | owner, no link | none; the member keeps the role member |
| `operatorsLinkTTL` after the link was created | owner, the same link | owner, no link | `APIDeleteGroupLink` |
| `APIJoinOperatorsGroup` | none | member | `APIConnectPlan`, `APIPrepareGroup`, `users.operators_group_id` set, `APIConnectPreparedGroup` |
| `APIJoinOperatorsGroup` | owner or member | unchanged | error "the relay has an operators' group" |
| `APIDeleteOperatorsGroup` | owner or member | none | Q6 |
| removal of the relay, or deletion of the group by an owner | owner or member | membership not current | `relayTakesReports` = Nothing |

`users.operators_group_id` references `groups` with `ON DELETE SET NULL`.
Command menu: `groupPreferences.commands` of `operatorsGroupProfile`,
one `CBCCommand` per action, parameter `ID:'Name'`, labels of Q7.

### Commands in the operators' group

```
on XMsgNew from member m in group og of the relay user, og without relays:
  the chat item is created as for any message
  og = relayTakesReports user, m may give commands (Q1), the text starts with "/"
    -> ROECommand m.groupMemberId text to relayOperatorsQ

on CON of member m that joined og via the relay's group link (Connection viaUserContactLink):
  og = the group of users.operators_group_id -> ROEFirstOwner m.groupMemberId to relayOperatorsQ

runRelayOperators, a thread of the relay user, for each ROECommand:
  relayCommandP fails                                  -> no reply (Q7)
  rows    = public groups of the relay whose public group ID starts with c.publicGroupId
  targets = rows that the action fits:
    stop, resume: accepted, acknowledged_roster, active, stopped; leave: membership current, or rejected;
    allow: rejected; delete: every row
  targets empty                                        -> no reply (Q7)
  c.groupName /= name of the first target, not confirmed -> reply renamedGroupReply
  otherwise -> for each target: APIStopRelayGroup | APIResumeRelayGroup
               | APILeaveGroup, none for a rejected row | APIAllowRelayGroup | APIDeleteChat full;
               then reply relayCommandReply
replies: APISendMessages to og; command line in a reply or after it: Q5
```

## 3. Flows

The report, relays 1 and 2 of one operator at places 0 and 1:

```mermaid
sequenceDiagram
  participant A as Subscriber's app
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant G as Operators' group
  A->>R1: x.grp.relay.report {reason, text}
  A->>R2: x.grp.relay.report {reason, text}
  Note over A: SENT on each connection: ✓
  R1-->>A: receipt: ✓✓
  R2-->>A: receipt: ✓✓
  R1->>G: post with shared msg id p
  R1->>A: x.grp.relay.report.ok {msgId}: blue ✓✓
  Note over R2: 10 s after the report
  R2->>R2: G has an item with shared msg id p
  R2->>A: x.grp.relay.report.ok {msgId}: blue ✓✓
```

The stop:

```mermaid
sequenceDiagram
  participant P as Operator
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant M as Owners and subscribers
  P->>R1: /stop ID:'Name' in the operators' group
  P->>R2: the same message
  R1->>R1: relayOperatorsQ, APIStopRelayGroup
  R1->>M: x.grp.relay.notice stopped, relay event job
  R1->>P: Delivery stopped: Name
  R2->>R2: relayOperatorsQ, APIStopRelayGroup
  R2->>M: x.grp.relay.notice stopped, relay event job
  R2->>P: Delivery stopped: Name
```

The operators' group:

```mermaid
sequenceDiagram
  participant C as Relay start
  participant R as Relay core
  participant P as First operator
  participant T as Team
  participant R2 as Another relay
  C->>R: --operators-group-create: APICreateOperatorsGroup
  R-->>C: group link, printed
  P->>R: joins by the link
  R->>R: ROEFirstOwner: APIMembersRole owner, APIDeleteGroupLink
  P->>T: invites from the app
  P->>R2: a group link, created in the app
  R2->>P: --operators-group-join LINK: joins as a member
  Note over R: operatorsLinkTTL after the start: the link is deleted when it remains
```

## 4. Protocol and API

### Messages

Chat version 24, `relayReportsVersion`.
The new messages are in neither `isForwardedGroupMsg`, `requiresSignature` nor `hasNotification`.

| Message | From, to | `params` |
|---|---|---|
| `x.grp.relay.report` | a subscriber, to each report relay | `reason`: `"spam"`, `"content"` or `"other"`; `text`: string, possibly empty |
| `x.grp.relay.report.ok` | a relay, to the reporter | `msgId`: the `msgId` of the report |
| `x.grp.relay.notice` | a relay, to all members, in a relay event job; to a new subscriber: Q3 | `notice`: object with `type`; `"stopped"` now |
| `x.grp.relay.cap` | unchanged: a relay, to owners (`sendRelayCapIfNeeded`) | `relayCap` with `reports`: boolean, false when absent; relays send false now |

```json
{"v":"9-24","msgId":"V2luZG93czEyMzQ1","event":"x.grp.relay.report","params":{"reason":"spam","text":"..."}}
{"v":"9-24","msgId":"MTIzNDU2Nzg5MDEy","event":"x.grp.relay.report.ok","params":{"msgId":"V2luZG93czEyMzQ1"}}
{"v":"9-24","msgId":"QUJDREVGR0hJSktM","event":"x.grp.relay.notice","params":{"notice":{"type":"stopped"}}}
```

Receiving:

| Message | Receiver | Processing |
|---|---|---|
| `x.grp.relay.notice` | a member, from a relay member | `RGERelayNotice` item from the relay member; from a member that is not a relay: `messageError` |
| `x.grp.relay.cap` | an owner | as now (Subscriber.hs:1115-1117) |
| `x.grp.relay.cap` | another member, from a relay member | `reports` stored in `group_members.relay_reports`, in place of the warning of Subscriber.hs:1118 |
| `x.grp.relay.report.ok` | the reporter | status posted of the relay, when `msgId` is the stored report's |

Receipts: the result of `checkSendRcpt` (Subscriber.hs:1157-1167) is True for a batch with `x.grp.relay.report`,
whatever the member count and the receipt settings; for other messages, the current rule is kept.

The post in the operators' group: `x.msg.new` with `MCText`, `msgId` = `reportPostSharedMsgId`.

### Commands

| Command | Syntax | Response |
|---|---|---|
| `APIGetPublicGroupReport` | `/_get public group report #<groupId>` | `CRPublicGroupReport` |
| `APIReportPublicGroup` | `/_report public group #<groupId> <reason> <text>` | `CRPublicGroupReport` |
| `APICreateOperatorsGroup` | `/_operators group create` | `CROperatorsGroupLink` |
| `APIJoinOperatorsGroup` | `/_operators group join <link>` | `CROperatorsGroupJoining` |
| `APIDeleteOperatorsGroup` | `/_operators group delete` | `CROperatorsGroupDeleted` |
| `APIStopRelayGroup` | `/_relay stop #<groupId>` | `CRRelayGroupStopped` |
| `APIResumeRelayGroup` | `/_relay resume #<groupId>` | `CRRelayGroupResumed` |
| `APIDeleteChat` of a relay's group with current membership | `/_delete #<groupId> full` | `CRGroupDeletedUser` |

Relay commands follow `/_relay allow #` (Commands.hs:7056); forms by group name are not added.
Operators' group, stop and resume commands: relay user only.
`APIDeleteChat` of a relay's group with current membership: leave and delete, in place of the role error
(Commands.hs:1443-1446).

Event: `CEvtPublicGroupReportUpdated`, on each status change of a stored report.

### Relay options

| Option | At the start |
|---|---|
| `--operators-group-create` | `APICreateOperatorsGroup`; the link printed |
| `--operators-group-join LINK` | `APIJoinOperatorsGroup LINK` |
| `--operators-group-delete` | `APIDeleteOperatorsGroup` |

Mutually exclusive; valid only with `--relay`; run in `runSimplexChat` after `askCreateRelayAddress`,
in a condition of `chatRelay` alone, as `askCreateRelayAddress` runs only when `chatRelay && not testView`
(Core.hs:99-101); the response printed with `putStrLn` unless `testView`. Printed texts: Q7.
Core tests of R15 send the API commands and read their responses; test clients set `testView`.

## 5. Database

Three migrations, SQLite and PostgreSQL, dated at implementation, one per core pull request; the SQLite form:

`M2026xxxx_relay_operators_group`:

```sql
ALTER TABLE users ADD COLUMN operators_group_id INTEGER REFERENCES groups ON DELETE SET NULL;
CREATE INDEX idx_users_operators_group_id ON users(operators_group_id);
```

`M2026xxxx_public_group_reports`:

```sql
ALTER TABLE groups ADD COLUMN relay_link_position INTEGER;
ALTER TABLE group_members ADD COLUMN relay_reports INTEGER NOT NULL DEFAULT 0;
ALTER TABLE group_members ADD COLUMN relay_preset INTEGER;
ALTER TABLE group_members ADD COLUMN report_received_at TEXT;

CREATE TABLE public_group_reports(
  group_id INTEGER PRIMARY KEY REFERENCES groups ON DELETE CASCADE,
  shared_msg_id BLOB NOT NULL,
  reason TEXT NOT NULL,
  report_text TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE TABLE public_group_report_relays(
  group_id INTEGER NOT NULL REFERENCES public_group_reports ON DELETE CASCADE,
  group_member_id INTEGER NOT NULL REFERENCES group_members ON DELETE CASCADE,
  report_status TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  PRIMARY KEY(group_id, group_member_id)
) STRICT;

CREATE INDEX idx_public_group_report_relays_group_member_id ON public_group_report_relays(group_member_id);
```

`M2026xxxx_relay_stop`:

```sql
ALTER TABLE groups ADD COLUMN relay_resume_status TEXT;
```

| Column | Side | Holds |
|---|---|---|
| `users.operators_group_id` | relay | the operators' group |
| `groups.relay_link_position` | relay | the relay's place in the sorted relay link keys, written at each link check |
| `groups.relay_resume_status` | relay | the own status before `/stop`, restored by `/resume` |
| `group_members.relay_reports` | subscriber | `reports` of the relay member's `x.grp.relay.cap` |
| `group_members.relay_preset` | subscriber | NULL before the check of Q8; 1 for a preset relay, 0 otherwise |
| `group_members.report_received_at` | relay | the time of the member's last accepted report |
| `public_group_reports` | subscriber | the report of the group |
| `public_group_report_relays` | subscriber | the status of the report per relay member |

PostgreSQL: `BIGINT`, `SMALLINT` for booleans, `BYTEA`, `TIMESTAMPTZ`, without `STRICT`.
Down migrations: indexes, tables, columns, in reverse order.

Queries:
- groups of a command: `group_id` and `public_group_id` of the relay's groups, prefix compared in Haskell,
  as `getRelayPublishableGroups` (Store/Groups.hs:2089-2105) loads them;
- check of a post: `idx_chat_items_group_id_shared_msg_id`;
- status on `SENT` and `RCVD`: `msg_deliveries`, `messages`, `public_group_reports` joined
  by `connection_id`, `agent_msg_id`, then `group_id` and `shared_msg_id`;
  only for a subscriber's relay connections in a group with relays.

## 6. Changes by module

Core:

| Module | Change |
|---|---|
| `src/Simplex/Chat/Protocol.hs` | version 24, `relayReportsVersion`; `reports` of `RelayCapabilities`; `ChatRelayNotice`; the three messages with tags, strings and JSON |
| `src/Simplex/Chat/Types/Shared.hs` | `RSStopped` |
| `src/Simplex/Chat/Types.hs` | `relayServesGroup`: `RSStopped`; `presetRelay` of `GroupMember`; `PublicGroupReport`, `PublicGroupReportRelay`, `ReportRelayStatus`, `PublicGroupShortId` |
| `src/Simplex/Chat/Delivery.hs` | `DJRelayDeleted`, `DJRelayEvent`, their tags |
| `src/Simplex/Chat/Messages/CIContent/Events.hs`, `CIContent.hs` | `RGERelayNotice`, its text; `ciRequiresAttention`: Q9 |
| `src/Simplex/Chat/Controller.hs` | relay command types, config, controller fields, commands, responses, the event |
| `src/Simplex/Chat.hs` | config values in `defaultChatConfig`; the queue and the thread variable in `newChatController` |
| `src/Simplex/Chat/Options.hs` | `operatorsGroup` |
| `src/Simplex/Chat/Core.hs` | the option in `runSimplexChat` |
| `src/Simplex/Chat/Library/Commands.hs` | handlers and parsers of section 4; `relayCommandP`, replies; `runRelayOperators`, started for the relay user with the link checks, stopped in `stopChatController`; link check writes `relay_link_position`; `leaveChannelRelay` replaced by `sendRelayGroupEvent`; the check of Q8 sets `relay_preset` |
| `src/Simplex/Chat/Library/Subscriber.hs` | `x.grp.relay.report`, `x.grp.relay.report.ok`, `x.grp.relay.notice`; `reports` of `x.grp.relay.cap` from relay members; `checkSendRcpt`; report statuses on `SENT` and `RCVD`; `ROECommand` and `ROEFirstOwner` to `relayOperatorsQ`; `DJRelayEvent` and `DJRelayDeleted` in the job worker; the group read for each operation of the delivery workers; the delayed `postPublicGroupReport` |
| `src/Simplex/Chat/Library/Internal.hs` | `sendRelayGroupEvent`: `leaveChannelRelay` of `APILeaveGroup` (Commands.hs:3372-3381) with the event, the job spec and the deletion of pending delivery as parameters, used by `/leave`, `/delete`, `/stop`; `relayTakesReports`; `reportPost`, `reportPostSharedMsgId`, `postPublicGroupReport`; the shared msg ID of `createSndMessages` and `sendGroupSignedMessages_` |
| `src/Simplex/Chat/Store/Messages.hs` | the parameter `Maybe SharedMsgId` of `createNewSndMessage`; Nothing: a random ID, as now |
| `src/Simplex/Chat/Store/Groups.hs` | the operators' group ID; the link position; `relay_reports` and `relay_preset` of relay members; acceptance of a member's report; the check of a shared msg ID in a group; relay groups by short ID; the stored report and its statuses |
| `src/Simplex/Chat/Store/Delivery.hs` | the tags of `DJRelayRemoved` and `DJRelayEvent` |
| `src/Simplex/Chat/Store/{SQLite,Postgres}/Migrations*` | the migrations of section 5 |
| `src/Simplex/Chat/View.hs` | the responses, the event, ` [stopped]` in `viewGroupsList` as ` [rejected]` (View.hs:1523-1525) |
| `src/Simplex/Chat/Web.hs` | the web preview of a stopped group: Q3 |
| `simplex-chat.cabal` | the new migration modules |
| `bots/src/API/Docs/*` | the commands, responses, event and types, or their entries in the undocumented lists; generated files |

Documents: `docs/protocol/simplex-chat.md` (messages, version 24), `docs/protocol/simplex-chat.schema.json`,
`docs/protocol/channels-protocol.md` (the report, the notice), `docs/CHAT-RELAY.md`
(options, the operators' group, the commands), `docs/guide/channels.md` (a channel report),
`scripts/ci/README.md` (the new fixture tests).

Android and desktop, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common`:

| File | Change |
|---|---|
| `model/SimpleXAPI.kt` | `RELAY_REPORTS_VERSION`; `ApiGetPublicGroupReport`, `ApiReportPublicGroup`, `CR.PublicGroupReport`, the event `publicGroupReportUpdated` |
| `model/ChatModel.kt` | `GroupMember.presetRelay`, `GroupMember.canReceiveReports`; `RcvGroupEvent.RelayNotice`, `ChatRelayNotice` with `Stopped` and `Unknown`; `PublicGroupReport`, `PublicGroupReportRelay`, `ReportRelayStatus` |
| `views/chat/group/GroupChatInfoView.kt` | the row after `ChannelRelaysButton`, from `apiGetPublicGroupReport` and `canReceiveReports` |
| `views/chat/group/ReportChannelView.kt`, new | the report screen |
| `views/chat/group/ChannelReportView.kt`, new | the report view, with "Report again" |
| `commonMain/moko-resources/base/strings.xml` | the strings of part 1 |
| `desktopTest`: `PublicGroupReportTest.kt`, new; `SnapshotTest.kt` | fixture replay; previews of the row states and the two views |
| `apps/multiplatform/spec`, `product` | the views, the API and the impact map |

iOS, `apps/ios`:

| File | Change |
|---|---|
| `SimpleXChat/ChatTypes.swift` | `RELAY_REPORTS_VERSION`; `GroupMember.presetRelay`, `GroupMember.canReceiveReports`; `RcvGroupEvent.relayNotice`, `ChatRelayNotice`; the report types |
| `Shared/Model/AppAPITypes.swift`, `Shared/Model/SimpleXAPI.swift` | the commands, the response, the event |
| `Shared/Views/Chat/Group/GroupChatInfoView.swift` | the row after `channelRelaysButton()`, a `NavigationLink` |
| `Shared/Views/Chat/Group/ReportChannelView.swift`, `ChannelReportView.swift`, new | the two views; `project.pbxproj` |
| `SimpleX Localizations`, `en.lproj` | the strings of part 1 |
| `SimpleX Unit Tests/PublicGroupReportTests.swift`, new; `SimpleX Snapshots` | fixture replay; previews |
| `SimpleX Unit Tests/RecordedCore.swift` | `singleFieldJSON` keeps the value of the field `notice` of an object with the tag `relayNotice` unconverted, with its `type` (RecordedCore.swift:84-97 exempts by tag value; this rule exempts by field) |
| `spec`, `product`, `CODE.md` document map | the views, the API and the impact map |

## 7. Tests

Core chat tests in `tests/ChatTests/ChatRelays.hs`, `describe "public group reports"` and `describe "relay operators"`,
with short `relayReportDelay`, `relayReportInterval`, `reportAgainInterval`, `operatorsLinkTTL`
and `relayChecksInterval`; unit tests in `tests/ProtocolTests.hs`.

| Rule | Test |
|---|---|
| R1 | Kotlin and iOS: the row with a preset relay of version 24; none with relays of version 23, with non-preset relays, for an owner |
| R2 | Kotlin and iOS: "Send" disabled without a reason, enabled with one and an empty text |
| R3 | the report is delivered once to each report relay; a relay of version 23 and a non-preset relay receive nothing (Q8); a subscriber who joined while the relay had version 23 gets `presetRelay` after the relay's upgrade, a post from it and an opening of the channel (`APIGetUpdatedGroupLinkData`), and reports to it; an opening before the relay rewrites its link data keeps `relay_preset` NULL, and the next opening after the rewrite sets 1; a signature by a key outside the preset list sets 0 |
| R4, R5 | statuses new, sent, received, posted, with `CEvtPublicGroupReportUpdated`; a relay user with default receipt settings in a group above 20 members sends the receipt for a report and none for a post |
| R6 | a second `APIReportPublicGroup` is refused before `reportAgainInterval`, and after it while a relay has the status received; after it without a receipt, the report is sent and the stored report replaced |
| R7 | a relay without the operators' group sends a receipt, no post and no `x.grp.relay.report.ok`; with the group, it posts |
| R8 | for a second report within `relayReportInterval`, the relay sends a receipt, no post and no `x.grp.relay.report.ok`; after the interval, a report with another reason is posted, and a report with the same reason is not |
| R9 | relays 1 and 2 of operator A and relay 3 of operator B: one post in each group; the post is by the relay at place 0; the relay at place 1 sends `x.grp.relay.report.ok` without posting |
| R10 | the exact post text with and without each optional field |
| R11 | `/stop` and `/resume` from an operator: the two relays of the group reply, a relay without the group stays silent; `/stop` of a relay in `accepted` and `/resume` restore `accepted`; an owner's roster received while stopped from `accepted` is acknowledged, and `/resume` restores `acknowledged_roster` |
| R12 | for a command with an old name, the relays send the rename reply and change nothing; with `confirm`, they run it |
| R13 | owner and subscriber get the notice item; an owner's post is not delivered by the stopped relay; after `/resume` the next post is; the same with a restart of the relay between the last post and `/stop` |
| R14 | `/leave`: the reply, a new invitation is refused; `/allow`: the next invitation is accepted; `/delete`: subscribers see the relay leave, the relay has no group record, the owner adds it again |
| R15 | the options: create prints a link; the link is deleted after `operatorsLinkTTL`; create with a group prints a new link; join; delete as owner and as member |
| R16 | the command menu is in the group profile; the first member via the link gets the owner role, and the link is deleted |
| | `x.grp.relay.cap` with `reports` from a relay member: stored by a subscriber, no warning |
| | an unknown notice: item with `CRNUnknown`; the same item read as `CRNStopped` by a version with that tag |
| | `ProtocolTests`: encodings of the three messages, `ChatRelayNotice` with a known and an unknown type, `relayCap` with and without `reports`, `relayCommandP` with names containing `'` and with `confirm` |
| | Q1: for a command from a member without the right, the relays send no reply and change nothing |

App fixtures: a core test `/public group report recorded for the apps/` writes `tests/fixtures/api/public-group-reports`
with the responses to `/_get public group report` and `/_report public group`, the events `publicGroupReportUpdated`
and the item of `RGERelayNotice`; `PublicGroupReportTest.kt` and `PublicGroupReportTests.swift` replay them.

## 8. Order of work

Each pull request is testable alone and is stacked on the previous one; the core ones go into one release.

| # | Pull request | Rules |
|---|---|---|
| 1 | `core: operators' group of a chat relay`: the first migration, the options, the three commands, `runRelayOperators` with `ROEFirstOwner`, `docs/CHAT-RELAY.md` | R15, R16 |
| 2 | `core: channel reports to chat relay operators`: version 24, the second migration, `presetRelay` and the check of Q8, `reports` of `RelayCapabilities` stored by subscribers, the report messages, the receipts, the subscriber's commands and event, the post, the fixtures, protocol documents | R3 to R10 |
| 3 | `core: operator commands for chat relays`: `RSStopped`, `x.grp.relay.notice`, `RGERelayNotice`, `sendRelayGroupEvent` with `DJRelayEvent`, `DJRelayDeleted`, the third migration, the delivery workers, `APIDeleteChat` of a relay's group, the commands, the replies | R11 to R14 |
| 4 | `android, desktop: report channel to operators`, with the user guide | R1, R2, R4 to R6, R13 |
| 5 | `ios: report channel to operators` | R1, R2, R4 to R6, R13 |
| 6 | `scripts/relay: operators' group options`, after the release with pull request 1 moves `CHAT_REF` | R15 |

Later step: relays send `reports` of `x.grp.relay.cap` to all members, and the apps send reports to relay members
with `relay_reports` in place of `presetRelay`.
