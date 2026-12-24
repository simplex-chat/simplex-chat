# Channel reports to chat relay operators: specification

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Open questions: [questions.md](questions.md); a point marked with a question is built after its answer.

Base: origin/master d7fcafd7a, chat protocol version 23.

## 1. Types

`src/Simplex/Chat/Protocol.hs`:

```haskell
-- 24 - channel reports to relay operators (2026-12-24)
currentChatVersion :: VersionChat
currentChatVersion = VersionChat 24

channelReportsVersion :: VersionChat
channelReportsVersion = VersionChat 24

data RelayCapabilities = RelayCapabilities
  { webDomain :: Maybe Text,
    reports :: BoolDef
  }

defaultRelayCapabilities :: RelayCapabilities
defaultRelayCapabilities = RelayCapabilities {webDomain = Nothing, reports = BoolDef False}

data ChatMsgEvent (e :: MsgEncoding) where
  XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
  XGrpRelayReportOk :: SharedMsgId -> ChatMsgEvent 'Json
  XGrpRelayStop :: ChatMsgEvent 'Json

data CMEventTag (e :: MsgEncoding) where
  XGrpRelayReport_ :: CMEventTag 'Json
  XGrpRelayReportOk_ :: CMEventTag 'Json
  XGrpRelayStop_ :: CMEventTag 'Json
```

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
  | DJRelayRemoved {deleteGroup :: Bool}
  | DJRelayEvent
  | DJModerators

data DeliveryJobSpecTag
  = DJSTDeliveryJob -- "delivery_job"
  | DJSTRelayRemoved -- "relay_removed", deleteGroup = False
  | DJSTRelayDeleted -- "relay_deleted", deleteGroup = True
  | DJSTRelayEvent -- "relay_event"
  | DJSTModerators -- "moderators"
```

`DJRelayEvent` is a job of one message of the relay itself, sent to all members whatever the relay's own status.
`jobSpecImpliedPending DJRelayEvent = True`.

`src/Simplex/Chat/Messages/CIContent/Events.hs`:

```haskell
data RcvGroupEvent
  = ...
  | RGERelayStopped -- "stopped delivering this channel."
```

`src/Simplex/Chat/ChannelReports.hs`, a new module of the area:

```haskell
data ChannelReportInfo
  = CRIAvailable
  | CRIReported {report :: ChannelReport}

data ChannelReport = ChannelReport
  { reason :: ReportReason,
    text :: Text,
    sentAt :: UTCTime,
    relays :: [ChannelReportRelay],
    reportAgain :: Bool
  }

data ChannelReportRelay = ChannelReportRelay
  { relayMember :: GroupMember,
    status :: ReportRelayStatus
  }

data ReportRelayStatus = RRSNew | RRSSent | RRSReceived | RRSPosted
  deriving (Eq, Ord, Show)

-- the first 9 bytes of a public group ID; StrEncoding: 12 base64url characters
newtype ChannelShortId = ChannelShortId ByteString
  deriving (Eq, Show)

data RelayCommand = RelayCommand
  { action :: RelayCommandAction,
    channelId :: ChannelShortId,
    channelName :: Text,
    confirmed :: Bool
  }

data RelayCommandAction = RCAStop | RCAResume | RCALeave | RCAAllow | RCADelete

data RelayOperatorsEvent
  = ROECommand RelayCommand
  | ROEFirstOwner GroupMemberId

channelShortId :: B64UrlByteString -> ChannelShortId
relayCommandP :: Parser RelayCommand
reportPost :: GroupInfo -> GroupMember -> ReportReason -> Text -> Text
reportPostSharedMsgId :: B64UrlByteString -> MemberId -> ReportReason -> SharedMsgId
relayCommandReply :: RelayCommandAction -> ChannelShortId -> GroupName -> Text
renamedChannelReply :: RelayCommandAction -> ChannelShortId -> GroupName -> Text
operatorsGroupProfile :: GroupProfile
```

JSON: `ChannelReportInfo` with `taggedObjectJSON $ dropPrefix "CRI"`, `ChannelReport` and `ChannelReportRelay`
with `defaultJSON`, `ReportRelayStatus` with `enumJSON $ dropPrefix "RRS"`;
the database form of `ReportRelayStatus` is its JSON text: `new`, `sent`, `received`, `posted`.

`relayCommandP` is the parser of a whole message text: `/`, the keyword (`stop`, `resume`, `leave`, `allow`, `delete`),
a space, 12 base64url characters, `:'`, then the rest of the line; the end of the rest is either `' confirm` (confirmed)
or `'`, and the name is the text before that end, so a name may contain `'`.

The text of R10 is the result of `reportPost`:
the full names are shown when they are not empty and differ from the names, the reason is `Spam`, `Content` or `Other`,
`: ‹text›` is added when the text is not empty, the reporter's address is `contactLink` of the member profile,
the channel link is `groupLink` of `PublicGroupProfile`.
The cut of long fields is Q7; the command line in the post or in a message after it is Q5.

`reportPostSharedMsgId` has the form of the random IDs of `encodedRandomBytes`:

```haskell
reportPostSharedMsgId publicGroupId memberId reason =
  SharedMsgId $ B64.encode $ B.take 12 $ C.sha256Hash $ smpEncode (publicGroupId, memberId, strEncode reason)
```

`src/Simplex/Chat/Options.hs`:

```haskell
data OperatorsGroupOption = OGOCreate | OGOJoin ShortLinkContact | OGODelete

data CoreChatOpts = CoreChatOpts
  { ...,
    operatorsGroup :: Maybe OperatorsGroupOption
  }
```

`src/Simplex/Chat/Controller.hs`:

```haskell
data ChatConfig = ChatConfig
  { ...,
    relayReportDelay :: NominalDiffTime, -- 10 s
    relayReportInterval :: NominalDiffTime, -- 12 h
    channelReportAgainAfter :: NominalDiffTime, -- 24 h
    operatorsLinkTTL :: NominalDiffTime -- 10 min
  }

data ChatController = ChatController
  { ...,
    relayOperatorsQ :: TBQueue RelayOperatorsEvent,
    relayOperatorsAsync :: TVar (Maybe (Async ()))
  }

data ChatCommand
  = ...
  | APIGetChannelReport {groupId :: GroupId}
  | APIReportChannel {groupId :: GroupId, reason :: ReportReason, text :: Text}
  | APICreateOperatorsGroup
  | APIJoinOperatorsGroup {groupLink :: ShortLinkContact}
  | APIDeleteOperatorsGroup
  | APIStopRelayGroup {groupId :: GroupId}
  | StopRelayGroup {groupName :: GroupName}
  | APIResumeRelayGroup {groupId :: GroupId}
  | ResumeRelayGroup {groupName :: GroupName}

data ChatResponse
  = ...
  | CRChannelReport {user :: User, groupInfo :: GroupInfo, channelReport :: Maybe ChannelReportInfo}
  | CROperatorsGroupLink {user :: User, groupInfo :: GroupInfo, groupLink :: GroupLink}
  | CROperatorsGroupJoining {user :: User, groupInfo :: GroupInfo}
  | CROperatorsGroupDeleted {user :: User}
  | CRRelayGroupStopped {user :: User, groupInfo :: GroupInfo}
  | CRRelayGroupResumed {user :: User, groupInfo :: GroupInfo}

data ChatEvent
  = ...
  | CEvtChannelReportUpdated {user :: User, groupInfo :: GroupInfo, channelReport :: ChannelReport}
```

## 2. State machines

### The relay's own status in a channel

Rows of this plan; the other transitions are unchanged.

| Event | From | To | Effect |
|---|---|---|---|
| `APIStopRelayGroup` | active | stopped | `sendRelayChannelEvent`: delivery tasks and jobs of the channel deleted, `x.grp.relay.stop` in a relay event job, as for `x.grp.leave`; web preview: Q3 |
| `APIStopRelayGroup` | stopped | stopped | |
| `APIResumeRelayGroup` | stopped | active | web preview: Q3; an event: Q4 |
| `APIResumeRelayGroup` | active | active | |
| relay link check | stopped | stopped | stopped channels are not read by `getRelayServedGroups` |
| the owner removes the relay, `xGrpMemDel` | stopped | inactive | as before for every status except rejected |
| `APILeaveGroup` | stopped | rejected | as for the other statuses |
| `APIDeleteChat` full, membership current | any | inactive, then the row deleted | items and files deleted; in the job `DJRelayRemoved {deleteGroup = True}`, the relay sends `x.grp.leave`, then deletes the connections and the group with its jobs |
| `APIDeleteChat` full, membership not current | rejected, inactive | row deleted | unchanged |

```
relayServesGroup status:
  Nothing, invited, accepted, acknowledged_roster, active -> True
  inactive, rejected, link_blocked, link_auth, stopped    -> False
```

A stopped channel: owners' messages are received and stored; delivery tasks are created only for relay removal
(Subscriber, `MSG`), so messages received while stopped are not delivered after `/resume`.
A new subscriber of a stopped channel: Q3.

### A report on the subscriber, per relay

`channel_report_relays.report_status`:

| Event | To |
|---|---|
| the report is sent to the relay by `APIReportChannel` | new |
| `SENT` of the report's agent message on the relay's connection | sent |
| `RCVD` of the report's agent message on the relay's connection | received |
| `x.grp.relay.report.ok` from the relay with the report's `msgId` | posted |

The status is set by an event only when the new status is above the stored one: new < sent < received < posted.
The core emits `CEvtChannelReportUpdated` on each change.

```
APIGetChannelReport g:
  not useRelays, membership not current or outside Q2     -> Nothing
  a stored report r                                       -> CRIReported r
  report relays (below) not empty                         -> CRIAvailable
  otherwise                                               -> Nothing
  where r.reportAgain = now >= r.sentAt + channelReportAgainAfter && all (< RRSReceived) r.relays

report relays g = relay members of g:
  current, with a ready connection, supporting channelReportsVersion, relay_reports = 1

APIReportChannel g reason text:
  reason not spam, content, other                         -> error
  a stored report without reportAgain                     -> error "channel already reported"
  report relays empty                                     -> error "no relays take reports"
  otherwise -> sendGroupMessage' to report relays: XGrpRelayReport reason text
               replace the stored report: shared msg id, reason, text, now, relays with status new
               -> CRChannelReport (Just (CRIReported r))
```

The app shows the latest report; on "Report again", the stored report is replaced.

### A report on the relay

```
on XGrpRelayReport reason text from member m of channel g, message with shared msg id s:
  the agent message is acknowledged with a receipt (checkSendRcpt)
  g without relays, the user not its relay, m a relay -> messageError
  reason not spam, content, other                     -> messageError
  the relay takes no reports                          -> ignored
  m.report_received_at > now - relayReportInterval    -> ignored
  otherwise:
    m.report_received_at = now
    k = g.relay_link_position, 0 when absent
    after relayReportDelay * k: postChannelReport g m reason text s

postChannelReport g m reason text s:
  og = the operators' group, members = its current members
  p = reportPostSharedMsgId g.publicGroupId m.memberId reason
  og has a chat item with shared msg id p             -> no post
  otherwise -> send XMsgNew (MCText (reportPost g m reason text)) with shared msg id p to members,
               save the sent chat item
  send XGrpRelayReportOk s to m

the relay takes reports = users.operators_group_id is set,
                          the relay's membership in that group is current, with the role member or above
```

The relay waits in a thread: a report accepted less than 10 s × k before a restart is not posted.

### The operators' group on the relay

| Event | From | To | Effect |
|---|---|---|---|
| `APICreateOperatorsGroup` | none | owner | `APINewGroup` with `operatorsGroupProfile`, `users.operators_group_id` set, `APICreateGroupLink` with the role member, its deletion after `operatorsLinkTTL` |
| `APICreateOperatorsGroup` | owner | owner | `APIDeleteGroupLink` when a link remains, then `APICreateGroupLink` and its deletion after `operatorsLinkTTL` |
| `APICreateOperatorsGroup` | member | member | error "the relay is not an owner of the operators' group" |
| start of the relay | owner, link | owner, no link | `APIDeleteGroupLink`, before the options run |
| a member connects via the relay's group link | owner, link | owner, no link | `ROEFirstOwner`: `APIMembersRole` owner, then `APIDeleteGroupLink` |
| a member connects via the relay's group link | owner, no link | owner, no link | none: a member of a later join by the same link has the role member |
| `operatorsLinkTTL` after the link was created | owner, the same link | owner, no link | `APIDeleteGroupLink` |
| `APIJoinOperatorsGroup` | none | member | `APIConnectPlan`, `APIPrepareGroup`, `users.operators_group_id` set, `APIConnectPreparedGroup` |
| `APIJoinOperatorsGroup` | owner or member | unchanged | error "the relay has an operators' group" |
| `APIDeleteOperatorsGroup` | owner or member | none | Q6 |
| removal of the relay, or deletion of the group by an owner | owner or member | membership not current | the relay takes no reports |

`users.operators_group_id` references `groups` with `ON DELETE SET NULL`.
The options create, join and delete call these commands at the start of a relay (section 4).
The command menu is in `groupPreferences.commands` of `operatorsGroupProfile`:
one `CBCCommand` per action, with the parameter `ID:'Name'` and the labels of Q7.

### Commands in the operators' group

```
on XMsgNew from member m in group og of the relay user, og without relays:
  the chat item is created as for any message
  og is the operators' group, m may give commands (Q1), the text is parsed by relayCommandP
    -> write ROECommand to relayOperatorsQ

on CON of member m that joined og via the relay's group link (Connection viaUserContactLink):
  og is the operators' group -> write ROEFirstOwner m.groupMemberId to relayOperatorsQ

runRelayOperators, a thread of the relay, for each ROECommand c:
  rows    = channels of the relay whose public group ID starts with c.channelId
  targets = rows that the action fits:
    stop: active, stopped; resume: stopped, active; leave: membership current, or rejected;
    allow: rejected; delete: every row
  targets empty                                        -> no reply (Q7)
  c.channelName /= name of the first target, not confirmed -> reply renamedChannelReply
  otherwise -> for each target: APIStopRelayGroup | APIResumeRelayGroup
               | APILeaveGroup, none for a rejected row | APIAllowRelayGroup | APIDeleteChat full;
               then reply relayCommandReply
replies are APISendMessages to og; a command line in a reply or in a message after it: Q5
```

## 3. Flows

The report, with relays 1 and 2 of one operator at places 0 and 1:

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

The capability:

```mermaid
sequenceDiagram
  participant R as Relay
  participant O as Owner
  participant S as Subscriber
  Note over R: link check: (webDomain, reports) differs from the values sent
  R->>O: x.grp.relay.cap {relayCap}, relay event job
  R->>S: x.grp.relay.cap {relayCap}, relay event job
  Note over O: webDomain stored as now
  Note over S: group_members.relay_reports of the relay member
  S->>R: x.member, a new subscriber
  R->>S: introductions, then x.grp.relay.cap when reports is true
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
  R1->>M: x.grp.relay.stop, relay event job
  R1->>P: Delivery stopped: Name
  R2->>R2: relayOperatorsQ, APIStopRelayGroup
  R2->>M: x.grp.relay.stop, relay event job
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

Chat version 24, `channelReportsVersion`.
The new messages are in neither `isForwardedGroupMsg`, `requiresSignature` nor `hasNotification`.

| Message | From, to | `params` |
|---|---|---|
| `x.grp.relay.report` | a subscriber, to each relay of R3 | `reason`: `"spam"`, `"content"` or `"other"`; `text`: string, possibly empty |
| `x.grp.relay.report.ok` | a relay, to the reporter | `msgId`: the `msgId` of the report |
| `x.grp.relay.stop` | a relay, to all members, in a relay event job; to a new subscriber: Q3 | none |
| `x.grp.relay.cap` | a relay, to all members, in a relay event job; to a new subscriber after its introductions | `relayCap` with `reports`: boolean, false when absent |
| `x.grp.relay.acpt` | a relay, to the owner | `relayCap` with `reports`, which owners do not store |

```json
{"v":"9-24","msgId":"V2luZG93czEyMzQ=","event":"x.grp.relay.report","params":{"reason":"spam","text":"..."}}
{"v":"9-24","msgId":"MTIzNDU2Nzg5MDEy","event":"x.grp.relay.report.ok","params":{"msgId":"V2luZG93czEyMzQ="}}
{"v":"9-24","msgId":"QUJDREVGR0hJSktM","event":"x.grp.relay.stop","params":{}}
{"v":"9-24","msgId":"TU5PUFFSU1RVVldY","event":"x.grp.relay.cap","params":{"relayCap":{"webDomain":"relay.example.com","reports":true}}}
```

Receipts: the result of `checkSendRcpt` is True for a batch with `x.grp.relay.report`, whatever the member count
and the receipt settings; for other messages, the current rule is kept.

In `sendRelayCapIfNeeded`, the send to owners only is replaced by `x.grp.relay.cap` to all members:
the relay creates one relay event job when `(webDomain, reports)` differs from the stored sent values,
at the link checks, every `relayChecksInterval`, and on `x.grp.info` of an owner, as now.
Owners process the message as now; a member other than an owner stores `reports` on the relay's member record.
Members below version 18, and members of versions 18 to 23 other than owners, emit `CEvtMessageError` for the message.

The post in the operators' group is `x.msg.new` with `MCText`, and its `msgId` is `reportPostSharedMsgId`.

### Commands

| Command | Syntax | Response |
|---|---|---|
| `APIGetChannelReport` | `/_get channel report #<groupId>` | `CRChannelReport` |
| `APIReportChannel` | `/_report channel #<groupId> <reason> <text>` | `CRChannelReport` |
| `APICreateOperatorsGroup` | `/_operators group create` | `CROperatorsGroupLink` |
| `APIJoinOperatorsGroup` | `/_operators group join <link>` | `CROperatorsGroupJoining` |
| `APIDeleteOperatorsGroup` | `/_operators group delete` | `CROperatorsGroupDeleted` |
| `APIStopRelayGroup` | `/_relay stop #<groupId>` | `CRRelayGroupStopped` |
| `StopRelayGroup` | `/group stop #<name>` | `CRRelayGroupStopped` |
| `APIResumeRelayGroup` | `/_relay resume #<groupId>` | `CRRelayGroupResumed` |
| `ResumeRelayGroup` | `/group resume #<name>` | `CRRelayGroupResumed` |
| `APIDeleteChat` of a relay's channel with current membership | `/_delete #<groupId> full` | `CRGroupDeletedUser` |

The operators' group commands and the relay stop and resume commands are valid only for the relay user.
`APIDeleteChat` of a relay's channel with current membership no longer fails with the role error.

Event: `CEvtChannelReportUpdated`, on each status change of a report on the subscriber.

### Relay options

| Option | Effect at the start |
|---|---|
| `--operators-group-create` | `APICreateOperatorsGroup`; the link is printed |
| `--operators-group-join LINK` | `APIJoinOperatorsGroup LINK` |
| `--operators-group-delete` | `APIDeleteOperatorsGroup` |

The options are mutually exclusive and valid only with `--relay`.
The command of the option is run in `runSimplexChat` after `askCreateRelayAddress`, and its response is printed.
The printed texts are Q7.

## 5. Database

Two migrations, SQLite and PostgreSQL, dated at implementation; the SQLite form:

`M2026xxxx_relay_operators_group`:

```sql
ALTER TABLE users ADD COLUMN operators_group_id INTEGER REFERENCES groups ON DELETE SET NULL;
CREATE INDEX idx_users_operators_group_id ON users(operators_group_id);
```

`M2026xxxx_channel_reports`:

```sql
ALTER TABLE groups ADD COLUMN relay_link_position INTEGER;
ALTER TABLE groups ADD COLUMN relay_sent_reports INTEGER NOT NULL DEFAULT 0;
ALTER TABLE group_members ADD COLUMN relay_reports INTEGER NOT NULL DEFAULT 0;
ALTER TABLE group_members ADD COLUMN report_received_at TEXT;

CREATE TABLE channel_reports(
  group_id INTEGER PRIMARY KEY REFERENCES groups ON DELETE CASCADE,
  shared_msg_id BLOB NOT NULL,
  reason TEXT NOT NULL,
  report_text TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL
) STRICT;

CREATE TABLE channel_report_relays(
  group_id INTEGER NOT NULL REFERENCES channel_reports ON DELETE CASCADE,
  group_member_id INTEGER NOT NULL REFERENCES group_members ON DELETE CASCADE,
  report_status TEXT NOT NULL,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  PRIMARY KEY(group_id, group_member_id)
) STRICT;

CREATE INDEX idx_channel_report_relays_group_member_id ON channel_report_relays(group_member_id);
```

| Column | Side | Holds |
|---|---|---|
| `users.operators_group_id` | relay | the operators' group |
| `groups.relay_link_position` | relay | the relay's place in the sorted relay link keys, written at each link check |
| `groups.relay_sent_reports` | relay | `reports` last sent in `x.grp.relay.cap`, with `relay_sent_web_domain` |
| `group_members.relay_reports` | subscriber | the relay member takes reports |
| `group_members.report_received_at` | relay | the time of the member's last accepted report |
| `channel_reports` | subscriber | the report of the channel |
| `channel_report_relays` | subscriber | the status of the report per relay member |

In the PostgreSQL form, the types are `BIGINT`, `SMALLINT` for booleans, `BYTEA` and `TIMESTAMPTZ`, without `STRICT`.
Down migrations drop the indexes, the tables and the columns in reverse order.

The relay reads the channels of a command by loading `group_id` and `public_group_id` of its channels
and comparing the first 9 bytes in Haskell, as `getRelayPublishableGroups` loads them.
The query of the check of a post is served by `idx_chat_items_group_id_shared_msg_id`.
In the status update on `SENT` and `RCVD`, `msg_deliveries`, `messages` and `channel_reports` are joined
by `connection_id`, `agent_msg_id`, then `group_id` and `shared_msg_id`;
the update is made only for a subscriber's relay connections in a channel.

## 6. Changes by module

Core:

| Module | Change |
|---|---|
| `src/Simplex/Chat/Protocol.hs` | version 24 and `channelReportsVersion`; `reports` of `RelayCapabilities`; the three messages with tags, strings and JSON |
| `src/Simplex/Chat/Types/Shared.hs` | `RSStopped` |
| `src/Simplex/Chat/Types.hs` | `relayServesGroup`: `RSStopped` |
| `src/Simplex/Chat/Delivery.hs` | `DJRelayRemoved {deleteGroup}`, `DJRelayEvent`, their tags |
| `src/Simplex/Chat/ChannelReports.hs`, new | the types and functions of section 1 |
| `src/Simplex/Chat/Messages/CIContent/Events.hs`, `CIContent.hs` | `RGERelayStopped`, its text; `ciRequiresAttention` True |
| `src/Simplex/Chat/Controller.hs` | config, controller fields, commands, responses, the event |
| `src/Simplex/Chat.hs` | the config values of section 1 in `defaultChatConfig`; the queue and the thread variable in `newChatController` |
| `src/Simplex/Chat/Options.hs` | `operatorsGroup` |
| `src/Simplex/Chat/Core.hs` | the option in `runSimplexChat` |
| `src/Simplex/Chat/Library/Commands.hs` | handlers and parsers of section 4; `runRelayOperators`, started for the relay user with the link checks and stopped in `stopChatController`; relay link check writes `relay_link_position`; `leaveChannelRelay` replaced by `sendRelayChannelEvent` |
| `src/Simplex/Chat/Library/Subscriber.hs` | the three messages and `reports` of `x.grp.relay.cap`; `checkSendRcpt`; report statuses on `SENT` and `RCVD`; `ROECommand` and `ROEFirstOwner` written to `relayOperatorsQ`; `DJRelayEvent` and the completion of `DJRelayRemoved {deleteGroup = True}` in the job worker; the delayed `postChannelReport` |
| `src/Simplex/Chat/Library/Internal.hs` | `sendRelayChannelEvent`, which is `leaveChannelRelay` of `APILeaveGroup` with the event, the job spec and the deletion of pending delivery as parameters, used by `/leave`, `/delete`, `/stop` and `sendRelayCapIfNeeded`; `x.grp.relay.cap` in `introduceInChannel` and `reports` in `acceptRelayJoinRequestAsync`; `relayTakesReports`; `postChannelReport`; the shared msg ID of `createSndMessages` and `sendGroupSignedMessages_` |
| `src/Simplex/Chat/Store/Messages.hs` | the parameter `Maybe SharedMsgId` of `createNewSndMessage`; with Nothing, the ID is random, as now |
| `src/Simplex/Chat/Store/Groups.hs` | the operators' group ID; the link position; the sent capabilities in place of the sent web domain; `relay_reports` of relay members; acceptance of a member's report; the check of a shared msg ID in a group; relay channels by short ID; the stored report and its statuses |
| `src/Simplex/Chat/Store/Delivery.hs` | the tags of `DJRelayRemoved` and `DJRelayEvent` |
| `src/Simplex/Chat/Store/{SQLite,Postgres}/Migrations*` | the migrations of section 5 |
| `src/Simplex/Chat/View.hs` | the responses, the event, ` [stopped]` in `viewGroupsList`, as ` [rejected]` |
| `src/Simplex/Chat/Web.hs` | the web preview of a stopped channel: Q3 |
| `simplex-chat.cabal` | the new modules |
| `bots/src/API/Docs/*` | the commands, responses, event and types, or their entries in the undocumented lists; generated files |

Documents: `docs/protocol/simplex-chat.md` (messages, version 24), `docs/protocol/simplex-chat.schema.json`,
`docs/protocol/channels-protocol.md` (the report, the capability, the stop), `docs/CHAT-RELAY.md`
(options, the operators' group, the commands), `docs/guide/channels.md` (a channel report),
`scripts/ci/README.md` (the new fixture tests).

Android and desktop, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common`:

| File | Change |
|---|---|
| `model/ChatModel.kt` | `RcvGroupEvent.RelayStopped` and its text; `ChannelReportInfo`, `ChannelReport`, `ChannelReportRelay`, `ReportRelayStatus` |
| `model/SimpleXAPI.kt` | `ApiGetChannelReport`, `ApiReportChannel`, `CR.ChannelReport`, the event `channelReportUpdated` |
| `views/chat/group/GroupChatInfoView.kt` | the row after `ChannelRelaysButton`, for subscribers, from `apiGetChannelReport` |
| `views/chat/group/ReportChannelView.kt`, new | the report screen |
| `views/chat/group/ChannelReportView.kt`, new | the report view, with "Report again" |
| `commonMain/moko-resources/base/strings.xml` | the strings of part 1 |
| `desktopTest`: `ChannelReportTest.kt`, new; `SnapshotTest.kt` | fixture replay; previews of the row states and the two views |
| `apps/multiplatform/spec`, `product` | the views, the API and the impact map |

iOS, `apps/ios`:

| File | Change |
|---|---|
| `SimpleXChat/ChatTypes.swift` | `RcvGroupEvent.relayStopped` and its text; the report types |
| `Shared/Model/AppAPITypes.swift`, `Shared/Model/SimpleXAPI.swift` | the commands, the response, the event |
| `Shared/Views/Chat/Group/GroupChatInfoView.swift` | the row after `channelRelaysButton()`, a `NavigationLink` |
| `Shared/Views/Chat/Group/ReportChannelView.swift`, `ChannelReportView.swift`, new | the two views; `project.pbxproj` |
| `SimpleX Localizations`, `en.lproj` | the strings of part 1 |
| `SimpleX Unit Tests/ChannelReportTests.swift`, new; `SimpleX Snapshots` | fixture replay; previews |
| `spec`, `product`, `CODE.md` document map | the views, the API and the impact map |

## 7. Tests

Core chat tests in `tests/ChatTests/ChatRelays.hs`, `describe "channel reports"` and `describe "relay operators"`,
with short `relayReportDelay`, `relayReportInterval`, `channelReportAgainAfter`, `operatorsLinkTTL`
and `relayChecksInterval`; unit tests in `tests/ProtocolTests.hs`.

| Rule | Test |
|---|---|
| R1 | `/_get channel report`: none for a relay without the group, for an owner and for a relay of version 23; available once the relay takes reports |
| R2 | Kotlin and iOS: "Send" disabled without a reason, enabled with one and an empty text |
| R3 | the report is delivered once to each relay that takes reports; a relay without the group and a relay of version 23 receive nothing |
| R4, R5 | statuses new, sent, received, posted, with `CEvtChannelReportUpdated`; a relay user with default receipt settings in a channel above 20 members sends the receipt for a report and none for a post |
| R6 | a second `APIReportChannel` is refused before `channelReportAgainAfter`, and after it while a relay has the status received; after it without a receipt, the report is sent and the stored report replaced |
| R7 | the capability is delivered to owners and subscribers after create and join, and withdrawn after delete; a new subscriber receives it after its introductions |
| R8 | for a second report within `relayReportInterval`, the relay sends a receipt, no post and no `x.grp.relay.report.ok`; after the interval, a report with another reason is posted, and a report with the same reason is not |
| R9 | relays 1 and 2 of operator A and relay 3 of operator B: one post in each group; the post is by the relay at place 0; the relay at place 1 sends `x.grp.relay.report.ok` without posting |
| R10 | the exact post text with and without each optional field |
| R11 | `/stop` and `/resume` from an operator: the two relays of the channel reply, a relay without the channel stays silent |
| R12 | for a command with an old name, the relays send the rename reply and change nothing; with `confirm`, they run it |
| R13 | owner and subscriber get the event item; an owner's post is not delivered by the stopped relay; after `/resume` the next post is |
| R14 | `/leave`: the reply, a new invitation is refused; `/allow`: the next invitation is accepted; `/delete`: subscribers see the relay leave, the relay has no group record, the owner adds it again |
| R15 | the options: create prints a link; the link is deleted after `operatorsLinkTTL`; create with a group prints a new link; join; delete as owner and as member |
| R16 | the command menu is in the group profile; the first member via the link gets the owner role, and the link is deleted |
| | `ProtocolTests`: encodings of the three messages, `relayCap` with and without `reports`, `relayCommandP` with names containing `'` and with `confirm` |
| | Q1: for a command from a member without the right, the relays send no reply and change nothing |

App fixtures: a core test `/channel report recorded for the apps/` writes `tests/fixtures/api/channel-reports`
with the responses to `/_get channel report` and `/_report channel` and the events `channelReportUpdated`
and the item of `RGERelayStopped`; `ChannelReportTest.kt` and `ChannelReportTests.swift` replay them.

## 8. Order of work

Each pull request is testable alone and is stacked on the previous one; the core ones go into one release.

| # | Pull request | Rules |
|---|---|---|
| 1 | `core: operators' group of a chat relay`: the first migration, the options, the three commands, `runRelayOperators` with `ROEFirstOwner`, `docs/CHAT-RELAY.md` | R15, R16 |
| 2 | `core: channel reports to chat relay operators`: version 24, the second migration, `sendRelayChannelEvent` with `DJRelayEvent`, the capability, the report messages, the receipts, the subscriber's commands and event, the post, the fixtures, protocol documents | R1, R3 to R10 |
| 3 | `core: operator commands for chat relays`: `RSStopped`, `x.grp.relay.stop`, `RGERelayStopped`, `DJRelayRemoved {deleteGroup}`, `APIDeleteChat` of a relay's channel, the commands, the replies | R11 to R14 |
| 4 | `android, desktop: report channel to operators`, with the user guide | R1, R2, R4 to R6, R13 |
| 5 | `ios: report channel to operators` | R1, R2, R4 to R6, R13 |
| 6 | `scripts/relay: operators' group options`, after the release with pull request 1 moves `CHAT_REF` | R15 |
