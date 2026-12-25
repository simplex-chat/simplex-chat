# In-band reports to relay operators and notices to owners: specification

Part 3 of the plan. People: [1-people.md](1-people.md).

Base: origin/master d7fcafd7a, chat protocol version 23.
Names: core and protocol use the term public group, and app model types keep the core names;
app view files follow the app's views (`ChannelRelaysView`, `ChannelMembersView`);
UI strings and user documents say channel.

## 1. Types

Each module lists only the types it changes; `...` stands for the existing fields and constructors.

`src/Simplex/Chat/Protocol.hs`:
- `currentChatVersion`: changed from 23 (Protocol.hs:94-100) to 24;
- `relayReportsVersion`: new;
- `ChatRelayNotice`: new;
- `ChatMsgEvent`: two constructors added;
- `CMEventTag`: two tags added.

```haskell
-- 24 - reports of public groups to relay operators, relay notices (2026-12-24)
currentChatVersion :: VersionChat
currentChatVersion = VersionChat 24

relayReportsVersion :: VersionChat
relayReportsVersion = VersionChat 24

data ChatRelayNotice
  = CRNSuspended
  | CRNResumed
  | CRNText {text :: Text}
  | CRNUnknown {tag :: Text, json :: J.Object}

data ChatMsgEvent (e :: MsgEncoding) where
  ...
  XGrpRelayReport :: ReportReason -> Text -> ChatMsgEvent 'Json
  XGrpRelayNotice :: ChatRelayNotice -> ChatMsgEvent 'Json

data CMEventTag (e :: MsgEncoding) where
  ...
  XGrpRelayReport_ :: CMEventTag 'Json
  XGrpRelayNotice_ :: CMEventTag 'Json
```

`ChatRelayNotice` JSON: as `LinkContent` (Protocol.hs:270-282):
`taggedObjectJSON $ dropPrefix "CRN"` for known tags, `CRNUnknown` with the `type` field and the whole object otherwise;
`CRNUnknown` is encoded as its stored object.

`ReportReason` is the type of message reports.
A relay accepts `RRSpam`, `RRContent` and `RROther` in `x.grp.relay.report`; the apps offer these three.
Report text: at most 300 characters.
A relay of an earlier version parses `x.grp.relay.report` as an unknown message (Protocol.hs:1353),
sends no receipt for it (`hasDeliveryReceipt`, Protocol.hs:1458-1463; `checkSendRcpt`, Subscriber.hs:1157-1167)
and does not process it (Subscriber.hs:1144).

`src/Simplex/Chat/Messages/CIContent/Events.hs`:
- `RcvGroupEvent`: one constructor added.

```haskell
data RcvGroupEvent
  = ...
  | RGERelayNotice {notice :: ChatRelayNotice}
```

The item content is stored as JSON in `chat_items.item_content` (`DBRcvGroupEvent`);
`CRNUnknown` keeps the received object, so an item of an unknown notice is parsed as the known notice after an upgrade.
Item text: `CRNSuspended` "Delivery of this channel is suspended."; `CRNResumed` "Delivery of this channel is resumed.";
`CRNText` its text; `CRNUnknown` "Relay notice".
The item is a received group event item of the relay's message, saved by `saveRcvChatItem` (Internal.hs:3108)
with the content and texts of `ciContentTexts` (Internal.hs:371-372), so its text has markdown at once;
`saveRcvChatItemNoParse`, which `RGEMemberLeft` uses (Subscriber.hs:3947), saves no markdown
(Internal.hs:3105-3106, :3112-3113);
items read from the database get it from `parsedCIContent` (Messages.hs:671-672).
`ciRequiresAttention` of `RGERelayNotice`: True, as `RGEUserRole` (CIContent.hs:238), for every notice:
the item is created unread (`ciCreateStatus`, Messages.hs:1146-1152),
and `chat_ts` of the group is updated (`saveRcvChatItem'`, Internal.hs:3129-3130).

`src/Simplex/Chat/Types.hs`:
- `GroupInfo`: one field added.

```haskell
data GroupInfo = GroupInfo
  { ...,
    relayDeliverySuspended :: BoolDef -- groups.relay_delivery_suspended; the relay's own flag
  }
```

`src/Simplex/Chat/Messages.hs`:
- `PublicGroupReport`: new.

```haskell
data PublicGroupReport = PublicGroupReport
  { reason :: ReportReason,
    text :: Text,
    sentAt :: UTCTime,
    relays :: [MemberDeliveryStatus],
    reportAgain :: Bool
  }
```

`PublicGroupReport` is beside `MemberDeliveryStatus` (Messages.hs:1447-1452), as `ReportReason` is in Protocol.hs,
which Types.hs does not import.
The status of the report for each relay is a `MemberDeliveryStatus` with a `GroupSndStatus` (Messages.hs:1184-1192),
the type of the delivery statuses of a sent group item, shown by the delivery rows of the apps
(`MemberDeliveryStatusView`, ChatItemInfoView.kt:395).

`src/Simplex/Chat/Operators.hs`:
- `GroupRelay`: one field added.

```haskell
data GroupRelay = GroupRelay
  { ...,
    deliverySuspended :: BoolDef -- group_relays.delivery_suspended; owner side
  }
```

The new fields are optional in JSON, False when absent, for the compatibility of remote desktop sessions.
JSON: `PublicGroupReport` with `defaultJSON`;
the database form of `GroupSndStatus` is its existing text, as in `group_snd_item_statuses` (Messages.hs:1507-1509).

`src/Simplex/Chat/Controller.hs`:
- `RelayCommand`: new;
- `RelayCommandAction`: new;
- `ChatConfig`: four fields added;
- `ChatCommand`: eight constructors added;
- `ChatResponse`: seven constructors added;
- `ChatEvent`: one constructor added.

```haskell
data RelayCommand = RelayCommand
  { action :: RelayCommandAction,
    groupLink :: ShortLinkContact
  }

data RelayCommandAction = RCASuspend | RCAResume | RCALeave | RCAAllow | RCADelete | RCANotice Text

data ChatConfig = ChatConfig
  { ...,
    relayReportDelay :: NominalDiffTime, -- 10 s
    relayReportInterval :: NominalDiffTime, -- 12 h
    reportAgainInterval :: NominalDiffTime, -- 24 h
    adminGroupLinkTTL :: NominalDiffTime -- 10 min
  }

data ChatCommand
  = ...
  | APIGetPublicGroupReport {groupId :: GroupId}
  | APIReportPublicGroup {groupId :: GroupId, reason :: ReportReason, text :: Text}

data ChatResponse
  = ...
  | CRPublicGroupReport {user :: User, groupInfo :: GroupInfo, report :: Maybe PublicGroupReport}

data ChatEvent
  = ...
  | CEvtPublicGroupReportUpdated {user :: User, groupInfo :: GroupInfo, report :: PublicGroupReport}
```

`src/Simplex/Chat/Library/Internal.hs`, new functions:

```haskell
reportPost :: GroupInfo -> GroupMember -> ReportReason -> Text -> Text
reportLine :: GroupInfo -> GroupMember -> ReportReason -> Text -> Text
reportPostSharedMsgId :: B64UrlByteString -> MemberId -> ReportReason -> SharedMsgId
reportPostSharedMsgId publicGroupId memberId reason =
  SharedMsgId $ B64.encode $ B.take 12 $ C.sha256Hash $ smpEncode (publicGroupId, memberId, strEncode reason)
recordPublicGroupReport :: User -> GroupInfo -> GroupMember -> ReportReason -> Text -> CM ()
postPublicGroupReport :: User -> GroupInfo -> GroupMember -> ReportReason -> Text -> CM ()
sendAdminGroupMessage :: User -> GroupInfo -> Maybe SharedMsgId -> Text -> CM ()
getRelayAdminGroup :: User -> CM (Maybe GroupInfo)
deleteRelayAdminGroupLink :: User -> GroupInfo -> CM ()
sendRelayNotice :: User -> GroupInfoKeys -> Maybe GroupMemberId -> ChatRelayNotice -> CM ()
adminGroupProfile :: GroupProfile
```

`reportPost`: the text of R10, every field in full.
The group name is `displayName` of the group profile, not `localDisplayName`, in the post and the replies;
full names are shown when not empty and different from the names;
the reason is `Spam`, `Content` or `Other`;
`: ‹text›` is added for a text that is not empty, its first 300 characters;
the reporter's address is `contactLink` of the member profile; the link is `groupLink` of `PublicGroupProfile`;
the last line is `/'suspend ‹link›'edit`.
`reportLine`: the one line of part 1, "Relay command line output", with the fields of `reportPost`.
`reportPostSharedMsgId` has the form of the IDs of `encodedRandomBytes` (Store/Shared.hs:667-668).

`recordPublicGroupReport`: one item in the notes chat of the relay, with `MCText (reportLine ...)`:
the notes chat of `getUserNoteFolderId` (Store/NoteFolders.hs:34-37), which every user has
(`createNoteFolder`, Commands.hs:497); the item is created by `createLocalChatItems` (Internal.hs:3491-3510)
with `CDLocalSnd`, as `APICreateChatItems` creates note items (Commands.hs:813-815, :5317-5325),
and shown with `CEvtNewChatItems`.

`sendRelayNotice`: `sendGroupMessage'` of `XGrpRelayNotice` to the current owners of the group
whose version supports `relayReportsVersion`, as `sendRelayCapIfNeeded` sends to owners (Internal.hs:2756-2767);
with a member ID, only to that owner. The owners are read from the database at the call.

`src/Simplex/Chat/Library/Commands.hs`, new functions:

```haskell
relayCommandP :: Parser RelayCommand
relayCommandReply :: RelayCommandAction -> ShortLinkContact -> GroupName -> Text
relayChatHooks :: TMVar ChatController -> TQueue ChatEvent -> ChatHooks -> ChatHooks
runRelayAdminCommands :: TMVar ChatController -> TQueue ChatEvent -> IO ()
createRelayAdminGroup :: User -> CM GroupLink
joinRelayAdminGroup :: User -> ShortLinkContact -> CM GroupInfo
deleteRelayAdminGroup :: User -> CM ()
setRelayDeliverySuspended :: User -> GroupInfoKeys -> Bool -> CM ()
```

The relay calls core functions, not chat commands.
The functions that exist only inside the handlers of chat commands become top-level functions of Commands.hs,
called by the handlers and by the relay:

```haskell
createGroup :: User -> IncognitoEnabled -> GroupProfile -> CM GroupInfo
createGroupLink' :: NetworkRequestMode -> User -> GroupInfo -> GroupMemberRole -> CM GroupLink
leaveGroup :: User -> GroupId -> CM GroupInfo
deleteGroupChat :: User -> GroupInfoKeys -> [CIFileInfo] -> Bool -> CM Bool
sendGroupDelDeleteConns :: User -> GroupInfoKeys -> Bool -> CM Bool
getMembersAndRecipients :: User -> GroupInfo -> CM ([GroupMember], [GroupMember])
```

| Function | Handler | Its body |
|---|---|---|
| `createGroup` | `APINewGroup` (Commands.hs:2810-2816) | the handler's body, without the response |
| `createGroupLink'` | `APICreateGroupLink` (Commands.hs:3465-3478) | the handler's body after reading the group, without the response |
| `leaveGroup` | `APILeaveGroup` (Commands.hs:3349-3393) | the handler's body, without the response |
| `deleteGroupChat` | `APIDeleteChat` of a group (Commands.hs:1441-1494) | the full deletion under the group lock; the files read by the handler |
| `sendGroupDelDeleteConns` | `APIDeleteChat` of a group | `sendDelDeleteConns` of `CDMFull` and `CDMEntity` |
| `getMembersAndRecipients` | `APIDeleteChat` of a group, `APILeaveGroup` | `getRecipients`, the same in both handlers |

These local functions of `processChatCommand` become top-level, unchanged except for the store context,
read with `chatStoreCxt`, and the network request mode, a new first parameter of `connectViaContact` and `joinContact`:
- `newGroup`, `checkValidName`, `createNewGroupItems`, `assertUserGroupRole`, `updateCIGroupInvitationStatus`;
- `connectViaContact`, `prepareContact`, `mkXContactId`, `joinContact`, `checkLinkNotice`,
  `contactCReqSchemas`, `contactCReqHashes`, `serverShortLink`, `preparedGroupFromLink`.

`createRelayAdminGroup` and `joinRelayAdminGroup` connect in the interactive network request mode, as chat commands
(`execChatCommand'`, Commands.hs:455-458).

`relayCommandP` has the shape of `directoryCmdP` (Directory/Events.hs:201-243): `/`, the keyword up to a space
(`A.takeTill isSpace`): `suspend`, `resume`, `leave`, `allow`, `delete` or `notice`;
then the parameters of the keyword: a space and the channel link in either scheme; for `notice`, a space and the text.
It parses the whole text with its trailing spaces dropped, followed by `A.endOfInput`, as `crDirectoryEvent_` does
(Directory/Events.hs:108).
`relayChatHooks` and `runRelayAdminCommands`: section 2, "Commands in the admin group".
A command line in a post or a reply is written `/'‹keyword› ‹link›'edit`:
a quoted command (Markdown.hs:453, :1045-1052) with the flag `edit` (section 8).

`src/Simplex/Chat/Options.hs`:
- `RelayAdminGroupOption`: new;
- `CoreChatOpts`: one field added.

```haskell
data RelayAdminGroupOption = RAGCreate | RAGJoin ShortLinkContact | RAGDelete

data CoreChatOpts = CoreChatOpts
  { ...,
    relayAdminGroup :: Maybe RelayAdminGroupOption
  }
```

Without `--relay`, the admin group options are an error, as `--relay-address-server` (Options.hs:379-381).

Apps, Kotlin `model/ChatModel.kt` and iOS `SimpleXChat/ChatTypes.swift`:
- `GroupRelay`: one field added, `deliverySuspended`;
- `RcvGroupEvent`: one case added, `RelayNotice`;
- `ChatRelayNotice`: new;
- `PublicGroupReport`: new, with the existing `MemberDeliveryStatus` and `GroupSndStatus`
  (ChatModel.kt:4488, :6191; ChatTypes.swift:4832, :6875).

A relay member that can receive a report: `memberRole == Relay && sendMsgEnabled`, with the existing
`GroupMember.sendMsgEnabled` (ChatModel.kt:3165-3169; ChatTypes.swift:3503-3508).
iOS `GroupMember.canReceiveReports` (ChatTypes.swift:3647-3649) is of message reports to moderators and is unchanged.

## 2. State machines

### Delivery of a public group by the relay

`groups.relay_delivery_suspended`; the relay's own status is unchanged.

| Event | From | To | Effect |
|---|---|---|---|
| `/suspend`: `setRelayDeliverySuspended` True | delivering | suspended | one transaction: the flag set, delivery tasks and jobs of the group deleted; then `sendRelayNotice` `CRNSuspended` |
| `/suspend` | suspended | suspended | |
| `/resume`: `setRelayDeliverySuspended` False | suspended | delivering | the flag cleared; `sendRelayNotice` `CRNResumed` |
| `/resume` | delivering | delivering | |

`setRelayDeliverySuspended` runs under `withGroupLock`, as `APILeaveGroup` (Commands.hs:3352);
the messages of member connections are processed under the same lock (Subscriber.hs:147-149; Store/Connections.hs:68),
so delivery tasks are not created from a group read before the flag was set.

While suspended:
- owners' posts are received and stored; delivery tasks are created only for relay removal,
  as for a relay that does not serve the group (`MSG` in Subscriber.hs:1036-1040: the flag added to that condition);
  posts received while suspended are not delivered after `/resume`;
- a message of an owner that gives delivery tasks, before that filter, is answered with `sendRelayNotice`
  `CRNSuspended` to that owner; its version is recorded from the message before (`updateMemberChatVRange`
  in `saveGroupRcvMsg`, Internal.hs:1909-1919, :3001), so an owner who updated the app or became an owner
  during the suspension gets the notice at its next post;
- a new subscriber's join completes without the history (`sendHistory`, Subscriber.hs:985: the flag added);
- the relay status, link checks, roster acknowledgement and the web page of the group are unchanged.

Delivery workers keep the group they read at their start (Subscriber.hs:4335-4347, :4429-4440);
the flag changes no field that they check, and the tasks of a group with suspended delivery are not created.

### The relay's own status: `/leave` and `/delete`

The commands call the functions of section 1, unchanged:

| Command | From | To | Effect |
|---|---|---|---|
| `/leave` | membership current | rejected | `leaveGroup`, the body of `APILeaveGroup`: membership left; `leaveChannelRelay` creates the job `DJRelayRemoved`, which sends `x.grp.leave` to the members, then deletes the group's connections (Commands.hs:3349-3381; Subscriber.hs:4457-4463) |
| `/allow` | rejected | inactive | `allowRelayGroup`, the store function of `APIAllowRelayGroup`: the rows of the channel link set from rejected to inactive (Commands.hs:1831-1833; Store/Groups.hs:2044-2058) |
| `/delete` | membership current | unchanged | the reply "Leave the channel first" of part 1 |
| `/delete` | membership not current, a pending `DJRelayRemoved` job of the group | unchanged | the reply "Still leaving" of part 1 |
| `/delete` | membership not current, no pending `DJRelayRemoved` job | the row deleted | `deleteGroupChat`, the full deletion of `APIDeleteChat`, allowed for a membership that is not current (Commands.hs:1443-1446): files, items, members, then the group deleted (Commands.hs:1459-1470) |
| `x.grp.relay.inv` with the channel link | rejected | rejected | the invitation refused (`isRelayGroupRejected`, Subscriber.hs:1689-1693; Store/Groups.hs:2060-2075) |
| `x.grp.relay.inv` with the channel link | no row rejected | a new row, invited | `createRelayRequestGroup` (Subscriber.hs:1694-1697) |

A pending job: a row of `delivery_jobs` of the group with `job_scope_spec_tag` `relay_removed` (Delivery.hs:80, :85),
`job_status` pending and `failed` 0, as `getPendingDeliveryJobScopes` reads pending jobs (Store/Delivery.hs:276-285);
the worker sets a finished job complete (Subscriber.hs:4463), and complete jobs are deleted later
(`deleteDoneDeliveryJobs`, Store/Delivery.hs:404-413).
`/delete` is run only for an owner of the admin group.

### Relay notices, on the owner

| Event | Effect |
|---|---|
| `x.grp.relay.notice` `suspended` from a relay member, `group_relays.delivery_suspended` = 0 | `delivery_suspended` = 1; `RGERelayNotice` item; `CEvtGroupRelayUpdated` (Controller.hs:1060) |
| `x.grp.relay.notice` `suspended`, `delivery_suspended` = 1 | none |
| `x.grp.relay.notice` `resumed`, `delivery_suspended` = 1 | `delivery_suspended` = 0; item; `CEvtGroupRelayUpdated` |
| `x.grp.relay.notice` `resumed`, `delivery_suspended` = 0 | none |
| `x.grp.relay.notice` with a text, or unknown | item |

Apps, the notice item, a received message of the relay member:
- `RcvGroupEvent.RelayNotice` is shown by `framedItemView()`, as `MemberCreatedContact` has its own view
  (ChatItemView.kt:757-762); on iOS, `ChatItemView.body` sends it to `framedItemView()` (ChatItemView.swift:82-98);
  the text is `ci.text`, as for an item without a message content
  (FramedItemView.kt:480, :563; FramedItemView.swift:262);
- `FramedItemView` shows the header ⚠ "Only owners see it" for it, beside the report header
  (FramedItemView.kt:306-314; FramedItemView.swift:69-78);
- `mergeCategory` null and `showNotification` true, as `UserRole` (ChatModel.kt:3810-3818, :3889-3906;
  ChatTypes.swift:4102, :4134);
- menu: copy, delete and select (ChatItemView.kt:563-571; ChatView.swift:2578-2586);
  no reply, as `canReply` requires a message content (ChatItemView.kt:311-312; ChatView.swift:2498-2505).

Apps, the relay bar (ComposeView.kt:1965-2060, :2227-2251; ComposeView.swift:794-810, :834-914):
- `ownerRelayState` counts `suspendedCount`: relays not removed, without a failed connection, with `deliverySuspended`;
  `activeCount` leaves them out;
  `noActiveRelays = activeCount == 0 && failedCount + removedCount + suspendedCount == relays.size`;
- `OwnerChannelRelayBar` adds `suspendedCount` to `failedCount + removedCount` in its sums;
  every relay suspended: the header "All relays suspended" with ⚠, the expanded text
  "Delivery suspended. Please add other relays."; some relays suspended and the others active:
  "‹n› relays not active" (`relay_bar_relays_not_active`) with failed, removed and suspended relays;
- `userCantSendReason(allRelaysBroken = noActiveRelays)` returns "can't broadcast", as now
  (ComposeView.kt:1304; ChatModel.kt:1870-1871);
- a relay with `deliverySuspended` is "suspended", in red, in the bar
  (`RelayStatusIndicator`, AddChannelView.kt:601-631; AddChannelView.swift:487-510)
  and in "Chat relays" (`ownerRelayStatusText`, ChannelRelaysView.kt:178-193; ChannelRelaysView.swift:112).

### A report on the subscriber, per relay

`public_group_report_relays.report_status`, a `GroupSndStatus`, and `via_proxy`:

| Event | To |
|---|---|
| the report is sent to the relay by `APIReportPublicGroup` | `GSSNew` |
| `SENT` of the report's agent message on the relay's connection (Subscriber.hs:1210) | `GSSSent`, `via_proxy` |
| `RCVD` of the report's agent message on the relay's connection | `GSSRcvd` |

A status is set as the statuses of a sent group item are set (`updateGroupMemSndStatus'`, Subscriber.hs:4263-4270):
`GSSRcvd` is kept, and an equal status is not written.
The relay acknowledges the message with its receipt after processing it (`withAckMessage`, Subscriber.hs:1027-1044),
so `GSSRcvd` means that the relay has recorded the report (section 2, "A report on the relay").
`CEvtPublicGroupReportUpdated` on each change.

```
APIGetPublicGroupReport g -> CRPublicGroupReport (the stored report of g, or Nothing)
  reportAgain = now >= sentAt + reportAgainInterval && no relay with GSSRcvd

report relays g = relay members of g: current, sndReady

APIReportPublicGroup g reason text:
  not useRelays, membership owner or not current       -> error
  reason not spam, content, other                      -> error
  text longer than 300 characters                      -> error
  a stored report without reportAgain                  -> error "already reported"
  report relays empty                                  -> error "no relays to report to"
  otherwise -> sendGroupMessage' to report relays: XGrpRelayReport reason text
               replace the stored report: shared msg id, reason, text, now, relays with GSSNew
               -> CRPublicGroupReport (Just r)
```

Apps: the row "Report channel to operators" when `useRelays`, the membership is current and not an owner's,
no stored report, and one or more members of `ChatModel.groupMembers` that can receive a report (section 1);
"You reported this channel" when a report is stored.

### A report on the relay

```
on XGrpRelayReport reason text from member m of group g:
  the agent message is acknowledged with a receipt after this processing (checkSendRcpt)
  g without relays, the user not its relay, m a relay -> messageError
  reason not spam, content, other                     -> messageError
  m.report_received_at > now - relayReportInterval    -> ignored
  otherwise:
    m.report_received_at = now
    recordPublicGroupReport user g m reason text
    getRelayAdminGroup user = Just ag, the relay's membership in ag current, with the role member or above:
      k = g.relay_link_position, 0 when absent
      after relayReportDelay * k: postPublicGroupReport user g m reason text

postPublicGroupReport user g m reason text:
  ag = getRelayAdminGroup user, members = its current members
  p = reportPostSharedMsgId g.publicGroupId m.memberId reason
  ag has a chat item with shared msg id p             -> no post
  otherwise -> sendAdminGroupMessage user ag (Just p) (reportPost g m reason text)

sendAdminGroupMessage user ag smId_ text:
  XMsgNew (MCText text) with shared msg id smId_, a random one when absent, to the current members of ag,
  the sent chat item saved

getRelayAdminGroup user = the group of users.relay_admin_group_id
                          unless the relay's membership in it ended ("The admin group on the relay")
```

Every relay starts as now; the relay without an admin group records and prints each report.
The relay prints `reportLine` (part 1, "Relay command line output") when the item is created:
the relay's event hook passes `CEvtNewChatItems` of its notes chat to `runRelayAdminCommands`,
which prints the item's text with `putStrLn` (section 2, "Commands in the admin group");
a relay run with `--headless` prints only errors from the output queue (Terminal/Main.hs:49-53).
`sendAdminGroupMessage` sends by `sendGroupSignedMessages_` with the shared msg ID, the function that
`sendGroupMessage'` calls (Internal.hs:2683-2690).
The wait is in a thread of the relay: a report accepted less than 10 s × k before a restart is not posted.
A post longer than `maxEncodedMsgLength`, 15602 bytes (Protocol.hs:1024-1025), is not created (`SELargeMsg`,
Store/Messages.hs:248), and the report stays in the notes chat.

### The admin group on the relay

| Event | From | To | Effect |
|---|---|---|---|
| `createRelayAdminGroup` | none, or membership ended | owner | `createGroup` with `adminGroupProfile`, `users.relay_admin_group_id` set, `createGroupLink'` with the role member, its deletion after `adminGroupLinkTTL` |
| `createRelayAdminGroup` | owner | owner | `deleteRelayAdminGroupLink` when a link remains, `createGroupLink'`, its deletion after `adminGroupLinkTTL` |
| `createRelayAdminGroup` | member | member | error of `createGroupLink'`, which requires the role admin, as `APICreateGroupLink` (Commands.hs:3467) |
| start of the relay | owner, link | owner, no link | `deleteRelayAdminGroupLink` in `startChatController`, before the subscriptions and the options |
| a join request via the relay's group link | owner, link | owner, link | the `acceptMember` hook: the joiner's role owner when nobody has joined by this link before, otherwise the link's role |
| `CEvtJoinedGroupMember` of an owner of the group | owner, link | owner, no link | `deleteRelayAdminGroupLink`, by `runRelayAdminCommands` |
| `adminGroupLinkTTL` after the link was created | owner, the link with the same `groupLinkId` | owner, no link | `deleteRelayAdminGroupLink` |
| `joinRelayAdminGroup` with a group link | none, or membership ended | member | the link data of `getShortLinkConnReq` (Internal.hs:1756), `preparedGroupFromLink`, `users.relay_admin_group_id` set, `connectViaContact` with the prepared group and `setPreparedGroupStartedConnection`, as `APIConnectPreparedGroup` (Commands.hs:2463-2487) |
| `joinRelayAdminGroup` with another link | none, or membership ended | unchanged | error "not a group link" |
| `connectViaContact` fails | member | none | `deleteInProgressGroup` of the prepared group (Commands.hs:6766-6770), as `joinChannelViaRelays` deletes its prepared group (Commands.hs:4868-4882) |
| `joinRelayAdminGroup` | owner or member | unchanged | error "the relay has an admin group" |
| `deleteRelayAdminGroup` | owner or member | none | `leaveGroup`, then `deleteGroupChat`; the group stays for its other members |
| `deleteRelayAdminGroup` | membership ended | none | `leaveGroup` when the membership is current, then `deleteGroupChat`, allowed for a membership that is not current (Commands.hs:1443-1446) |
| `deleteRelayAdminGroup` | none | none | error "the relay has no admin group" |
| removal of the relay (Subscriber.hs:3863), removal with a notice (Subscriber.hs:3855-3858), deletion of the group by an owner (Subscriber.hs:3956), rejection of the join (Store/Groups.hs:818), `APILeaveGroup` (Commands.hs:3366) | owner or member | membership ended | `getRelayAdminGroup` = Nothing; the group stays as a chat of the relay user |

`users.relay_admin_group_id` references `groups` with `ON DELETE SET NULL`.
Membership ended, in the group of `users.relay_admin_group_id`:
- the membership is `memberRemoved` (Types.hs:1534-1550): a rejected join, a removal, a leave or a deleted group;
- or `getGroupSilentlyRemoved` (Store/Groups.hs:1390-1392) is True.
  A removal with a notice (`XGrpMemDel` with `silent`, Commands.hs:3312) of a relay below the role admin
  (`isUserGrpFwdRelay`, Subscriber.hs:3924-3927) sets `groups.silently_removed`
  and deletes the member connections; the membership status is unchanged (Subscriber.hs:3855-3858).
`deleteRelayAdminGroupLink`: `deleteGroupLinkIfExists` (Internal.hs:1800-1804) under the group lock
of `APIDeleteGroupLink` (Commands.hs:3497-3500).
The deletion after `adminGroupLinkTTL` is a thread forked by `createRelayAdminGroup`;
it compares `groupLinkId`, as `user_contact_links` reuses the IDs of deleted rows (chat_schema.sql:405-406).
`adminGroupProfile`: the name `Relay admins`; `groupPreferences.commands`, one `CBCCommand` per action,
with the labels and the parameters of part 1 (`CBCCommand {keyword, label, params}`, Types/Preferences.hs:438-443).

### Commands in the admin group

The structure of the directory (Directory/Service.hs:155-179): an event hook writes events to a queue,
and a thread processes them; the relay's thread calls core functions where the directory sends chat commands.
The hooks are fields of `ChatConfig` (`ChatHooks`, Controller.hs:255-272), read from the controller's config:
`eventHook` in `toView_` (Controller.hs:1829-1834), `acceptMember` for a join request via a group link
of a group without relays where the user is an admin or owner (Subscriber.hs:1657-1673).
A join via a relay link is processed by `memberJoinRequestViaRelay` (Subscriber.hs:1438), without the hook.

```
relayChatHooks ccVar q hooks = hooks with:
  postStartHook: ccVar filled with the controller, then the given postStartHook,
                 as directoryPostStartHook fills serviceCC (Directory/Service.hs:222)
  eventHook:     the event returned unchanged; written to q when it is
                   CEvtNewChatItems of a received group item outside a scope, MCText starting with "/",
                     from an owner or admin
                   CEvtNewChatItems of the notes chat
                   CEvtJoinedGroupMember (Subscriber.hs:976)
  acceptMember:  read with the controller of ccVar:
                 the group of users.relay_admin_group_id, nobody joined by its link before
                                                       -> Right (GAAccepted, GROwner)
                 otherwise                             -> Right (GAAccepted, the link's role),
                                                          as without the hook (Subscriber.hs:1670)

runRelayAdminCommands ccVar q, a thread:
  cc = readTMVar ccVar
  CEvtNewChatItems of the notes chat                   -> the item's text printed with putStrLn
  ag = the group of users.relay_admin_group_id, read for each other event of q
  an event of another group                            -> skipped
  CEvtJoinedGroupMember of an owner                    -> the link of ag deleted when it remains
  CEvtNewChatItems: c = relayCommandP of the text
  relayCommandP fails                                  -> no reply
  rows    = the relay's groups with relay_request_group_link = the link as given, or converted (section 5)
  targets = rows that the action fits:
    suspend, resume, notice: relayServesGroup; leave: membership current, or rejected;
    allow: rejected; delete: every row
  targets empty                                        -> no reply
  delete from an admin that is not an owner            -> reply "Only owners of the admin group can delete a channel."
  otherwise -> for each target: setRelayDeliverySuspended True | setRelayDeliverySuspended False
               | sendRelayNotice with CRNText | leaveGroup, none for a rejected row | allowRelayGroup
               | the row of "/leave and /delete" that fits it;
               then reply relayCommandReply, or the reply of that row
functions run in the controller of ccVar; replies: sendAdminGroupMessage to ag, without a shared msg ID
```

Nobody joined by the link before: no row of `connections` whose `via_user_contact_link` is the link of the group,
on `idx_user_contact_links_group_id` and `idx_connections_via_user_contact_link` (chat_schema.sql:1053-1055,
:1075-1077); the connection of a joining member keeps the link it came by
(`createJoiningMemberConnection`, Store/Groups.hs:2201-2212; Internal.hs:1094).
The hook gives the role owner only to the first join request of a link:
- one thread processes the agent's events in order (`agentSubscriber`, Commands.hs:6648-6663),
  each under the lock of its connection's entity (Subscriber.hs:147-149; Store/Connections.hs:70);
- the join requests of a link arrive on its one connection, and the first request's connection is saved
  before the next event is read (`acceptGroupJoinRequestAsync`, Subscriber.hs:1673; Internal.hs:1073-1074, :1094);
- a new link has a new row in `user_contact_links`, so its first joiner gets the role owner.

The thread deletes the link at `CEvtJoinedGroupMember` of the owner (Subscriber.hs:976).
The relay sends `x.grp.link.mem` after that event, by the link of the connection read before it
(Subscriber.hs:977-978); the link's deletion sets that link of the connection in the database to NULL
(`via_user_contact_link`, chat_schema.sql:375-376).
The role of the hook is used as it is, while `APICreateGroupLink` limits the role of a link to member
(Commands.hs:3468): the joining member is created with it (`acceptGroupJoinRequestAsync`, Internal.hs:1073-1074)
and told it in `x.grp.link.inv` (Internal.hs:1084); the joiner takes it as the role of its membership
(`updatePreparedUserAndHostMembersInvited`, Store/Groups.hs:807-811, :845-857);
other members accept an announced owner from a host with the role owner
(`checkHostRole`, Subscriber.hs:3335, :3799-3801).

The hooks and the thread are set where the relay starts:
- the CLI: `simplexChatCLI` (Terminal/Main.hs:24-28), with `--relay`, creates `ccVar` and `q`,
  runs `simplexChatCLI'` with `cfg {chatHooks = relayChatHooks ccVar q (chatHooks cfg)}`,
  and races `runRelayAdminCommands ccVar q` with it, as `directoryServiceCLI` races `processEvents`
  (Directory/Service.hs:155-171); the directory and the store service call `simplexChatCLI'` with their own hooks;
  the CLI's `ChatConfig` is `terminalChatConfig` (Terminal.hs:36-38), with `defaultChatHooks` (Chat.hs:147);
  a start with `-e` goes through `simplexChatCLI'` (Terminal/Main.hs:43) and ends the race when its command ends;
- core tests: a relay test client is started with the same `relayChatHooks` in its `ChatConfig`
  (`startTestChat_` passes it to `newChatController` and `runSimplexChat`, tests/ChatClient.hs:444-454),
  and `runRelayAdminCommands` runs in `async` and is cancelled after the test, as `runDirectory`
  (tests/Bots/DirectoryTests.hs:1837-1842).

A post and a reply have several lines, so no relay message is a whole command.

## 3. Flows

The report, relays 1 and 2 of one admin group at places 0 and 1:

```mermaid
sequenceDiagram
  participant A as Subscriber's app
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant G as Admin group
  A->>R1: x.grp.relay.report {reason, text}
  A->>R2: x.grp.relay.report {reason, text}
  Note over A: SENT on each connection: ✓
  R1->>R1: notes chat item, the line printed
  R2->>R2: notes chat item, the line printed
  R1-->>A: receipt: ✓✓
  R2-->>A: receipt: ✓✓
  R1->>G: post with shared msg id p
  Note over R2: 10 s after the report
  R2->>R2: G has an item with shared msg id p
```

The suspension:

```mermaid
sequenceDiagram
  participant P as Admin
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant O as Owners
  P->>R1: /suspend ‹link›, from the post's last line
  P->>R2: the same message
  R1->>R1: eventHook, queue, runRelayAdminCommands: setRelayDeliverySuspended
  R1->>O: x.grp.relay.notice suspended
  R1->>P: Delivery suspended: Name
  R2->>R2: eventHook, queue, runRelayAdminCommands: setRelayDeliverySuspended
  R2->>O: x.grp.relay.notice suspended
  R2->>P: Delivery suspended: Name
  Note over O: every relay suspended: posting blocked
```

The admin group:

```mermaid
sequenceDiagram
  participant C as Relay start
  participant R as Relay core
  participant P as First admin
  participant T as Team
  participant R2 as Another relay
  C->>R: --relay-admin-group-create: createRelayAdminGroup
  R-->>C: group link, printed
  P->>R: joins by the link
  R->>R: acceptMember: the role owner
  R->>R: the owner connected: runRelayAdminCommands: deleteRelayAdminGroupLink
  P->>T: invites from the app
  P->>R2: a group link, created in the app
  R2->>P: --relay-admin-group-join LINK: joinRelayAdminGroup, joins as a member
  Note over R: adminGroupLinkTTL after the link was created, or at the next start: the link is deleted when it remains
```

## 4. Protocol and API

### Messages

Chat version 24, `relayReportsVersion`.
The new messages are in neither `isForwardedGroupMsg`, `requiresSignature` nor `hasNotification`.

| Message | From, to | `params` |
|---|---|---|
| `x.grp.relay.report` | a subscriber, to each report relay | `reason`: `"spam"`, `"content"` or `"other"`; `text`: string of at most 300 characters, possibly empty |
| `x.grp.relay.notice` | a relay, to the current owners of version 24 | `notice`: object with `type` `"suspended"`, `"resumed"` or `"text"` with `text` |

```json
{"v":"9-24","msgId":"V2luZG93czEyMzQ1","event":"x.grp.relay.report","params":{"reason":"spam","text":"..."}}
{"v":"9-24","msgId":"QUJDREVGR0hJSktM","event":"x.grp.relay.notice","params":{"notice":{"type":"suspended"}}}
{"v":"9-24","msgId":"TU5PUFFSU1RVVldY","event":"x.grp.relay.notice","params":{"notice":{"type":"text","text":"..."}}}
```

Receiving:

| Message | Receiver | Processing |
|---|---|---|
| `x.grp.relay.notice` | an owner, from a relay member | section 2, "Relay notices, on the owner" |
| `x.grp.relay.notice` | another member, or from a member that is not a relay | `messageError` |

Receipts: the result of `checkSendRcpt` (Subscriber.hs:1157-1167) is True for a batch with `x.grp.relay.report`,
whatever the member count and the receipt settings; for other messages, the current rule is kept.

The post in the admin group: `x.msg.new` with `MCText`, `msgId` = `reportPostSharedMsgId`.

### Commands

| Command | Syntax | Response |
|---|---|---|
| `APIGetPublicGroupReport` | `/_get public group report #<groupId>` | `CRPublicGroupReport` |
| `APIReportPublicGroup` | `/_report public group #<groupId> <reason> <text>` | `CRPublicGroupReport` |

The commands follow `/_relay allow #` (Commands.hs:7056); the apps send them.

Event: `CEvtPublicGroupReportUpdated`, on each status change of a stored report.

The relay has no commands of its own: its options, its thread and its processing of reports call core functions.

### Relay options

| Option | At the start |
|---|---|
| `--relay-admin-group-create` | `createRelayAdminGroup`; the link printed |
| `--relay-admin-group-join LINK` | `joinRelayAdminGroup` with LINK; "Joining the admin group" printed |
| `--relay-admin-group-delete` | `deleteRelayAdminGroup`; "Admin group deleted" printed |

All are valid only with `--relay`, and mutually exclusive.
They run in `runSimplexChat` after `askCreateRelayAddress` (Core.hs:99-101);
the texts of part 1 are printed with `putStrLn`, as the relay address is printed (Core.hs:196-197),
and an error with `printChatError` (Core.hs:212-213).
Core tests of R15 call the three functions in the relay's controller.

## 5. Database

One migration, SQLite and PostgreSQL, `M20261225_relay_reports`; the SQLite form:

```sql
ALTER TABLE users ADD COLUMN relay_admin_group_id INTEGER REFERENCES groups ON DELETE SET NULL;

CREATE INDEX idx_users_relay_admin_group_id ON users(relay_admin_group_id);

ALTER TABLE groups ADD COLUMN relay_link_position INTEGER;
ALTER TABLE groups ADD COLUMN relay_delivery_suspended INTEGER NOT NULL DEFAULT 0;

ALTER TABLE group_members ADD COLUMN report_received_at TEXT;

ALTER TABLE group_relays ADD COLUMN delivery_suspended INTEGER NOT NULL DEFAULT 0;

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
  via_proxy INTEGER,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  PRIMARY KEY(group_id, group_member_id)
) STRICT;

CREATE INDEX idx_public_group_report_relays_group_member_id ON public_group_report_relays(group_member_id);
```

| Column | Side | Holds |
|---|---|---|
| `users.relay_admin_group_id` | relay | the admin group |
| `groups.relay_link_position` | relay | the relay's place in the sorted relay link keys, written at each link check |
| `groups.relay_delivery_suspended` | relay | the delivery of the group is suspended |
| `group_members.report_received_at` | relay | the time of the member's last accepted report |
| `group_relays.delivery_suspended` | owner | the relay suspended delivery of the group |
| `public_group_reports` | subscriber | the report of the group |
| `public_group_report_relays` | subscriber | the `GroupSndStatus` of the report per relay member, and its `via_proxy`, as `group_snd_item_statuses` |

PostgreSQL: `BIGINT`, `SMALLINT` for booleans, `BYTEA`, `TIMESTAMPTZ`, without `STRICT`.
Down migrations: indexes, tables, columns, in reverse order.

Queries:
- groups of a command: `groups.relay_request_group_link = ?`, on the index `idx_groups_relay_request_group_link`
  (chat_schema.sql:1516-1521), as `isRelayGroupRejected` and `allowRelayGroup` query it (Store/Groups.hs:2044-2075);
  - the column holds `Binary (strEncode link)` (simplexmq 2e8255ea, Agent/Protocol.hs:1665) of the link
    in `x.grp.relay.inv` (Store/Groups.hs:1984-1998);
  - that link is the channel link as its owner created it, the same value as `groupLink` of the channel's
    `PublicGroupProfile` (Commands.hs:2855-2863, :2874, :2894-2899): the scheme `SLSServer`
    (simplexmq Agent.hs:1077), the type channel (`setShortLinkType`, Commands.hs:2855; Types.hs:593-594),
    and a server of `shortLinkPresetServers` (Controller.hs:167; Chat.hs:111) shortened to its first host
    (`shortenCreatedLink`, Internal.hs:1788-1792; `shortenShortLink`, Agent/Protocol.hs:1835-1841);
  - a command link is parsed in either scheme, with the server as written (Agent/Protocol.hs:1757-1790);
  - the query takes two values, the link as given, which is the form of the post's last line,
    and the link converted to the owner's form: `CSLContact SLSServer`, its server shortened
    by `shortenShortLink'` with the relay's `shortLinkPresetServers`;
- check of a post: `idx_chat_items_group_id_shared_msg_id`;
- status on `SENT` and `RCVD`: `msg_deliveries`, `messages`, `public_group_reports` joined
  by `connection_id`, `agent_msg_id`, then `group_id` and `shared_msg_id`;
  only for a subscriber's relay connections in a group with relays.

## 6. Changes by module

Core:

| Module | Change |
|---|---|
| `src/Simplex/Chat/Protocol.hs` | the types of section 1; tags, strings and JSON of the two messages added |
| `src/Simplex/Chat/Types.hs` | the field of section 1 |
| `src/Simplex/Chat/Messages.hs` | `PublicGroupReport` |
| `src/Simplex/Chat/Operators.hs` | the field of section 1 |
| `src/Simplex/Chat/Messages/CIContent/Events.hs`, `CIContent.hs` | `RGERelayNotice` added, with its text; `ciRequiresAttention` True for it |
| `src/Simplex/Chat/Controller.hs` | the types of section 1 |
| `src/Simplex/Chat.hs` | config values in `defaultChatConfig` |
| `src/Simplex/Chat/Options.hs` | `relayAdminGroup` |
| `src/Simplex/Chat/Core.hs` | the admin group option in `runSimplexChat` |
| `src/Simplex/Chat/Terminal/Main.hs` | `simplexChatCLI` with `--relay`: `relayChatHooks` in the config, `runRelayAdminCommands` raced with the CLI |
| `src/Simplex/Chat/Library/Commands.hs` | handlers and parsers of section 4; the functions of section 1 taken out of `processChatCommand`; `createRelayAdminGroup`, `joinRelayAdminGroup`, `deleteRelayAdminGroup`, `setRelayDeliverySuspended`; `relayCommandP`, replies; `relayChatHooks`, `runRelayAdminCommands`; the admin group link deleted at start; link check writes `relay_link_position` |
| `src/Simplex/Chat/Library/Subscriber.hs` | `x.grp.relay.report`, `x.grp.relay.notice`; the notice to an owner's post while suspended; `checkSendRcpt`; report statuses on `SENT` and `RCVD`; the suspension flag in `MSG` and in `sendHistory`; the delayed `postPublicGroupReport` |
| `src/Simplex/Chat/Library/Internal.hs` | `sendRelayNotice` with its member parameter; `getRelayAdminGroup`, `deleteRelayAdminGroupLink`, `adminGroupProfile`; `reportPost`, `reportLine`, `reportPostSharedMsgId`, `recordPublicGroupReport`, `postPublicGroupReport`, `sendAdminGroupMessage`; the shared msg ID of `createSndMessages` and `sendGroupSignedMessages_` |
| `src/Simplex/Chat/Store/Messages.hs` | the parameter `Maybe SharedMsgId` of `createNewSndMessage`; Nothing: a random ID, as now |
| `src/Simplex/Chat/Store/Shared.hs`, `Store/Connections.hs` | `groups.relay_delivery_suspended` in the queries of `GroupInfo` |
| `src/Simplex/Chat/Store/Groups.hs` | the admin group ID; the joiners by the group's link; the link position; the suspension flag; `delivery_suspended` of group relays; acceptance of a member's report; the check of a shared msg ID in a group; relay groups by `relay_request_group_link`; the stored report and its statuses |
| `src/Simplex/Chat/Store/Delivery.hs` | the pending `relay_removed` job of a group |
| `src/Simplex/Chat/Store/{SQLite,Postgres}/Migrations*` | the migrations of section 5 |
| `src/Simplex/Chat/View.hs` | the response, the event, ` [delivery suspended]` in `viewGroupsList`, as ` [rejected]` (View.hs:1523-1525) |
| `simplex-chat.cabal` | the new migration modules |
| `bots/src/API/Docs/*` | the commands, responses, event and types, or their entries in the undocumented lists; generated files |

Documents: `docs/protocol/simplex-chat.md` (messages, version 24), `docs/protocol/simplex-chat.schema.json`,
`docs/protocol/channels-protocol.md` (the report, the notice), `docs/CHAT-RELAY.md`
(options, the admin group, the reports in the notes chat and the output, the commands),
`docs/guide/channels.md` (a channel report, suspended delivery for owners),
`scripts/ci/README.md` (the new fixture tests).

Android and desktop, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common`:

| File | Change |
|---|---|
| `model/SimpleXAPI.kt` | `ApiGetPublicGroupReport`, `ApiReportPublicGroup`, `CR.PublicGroupReport`, the event `publicGroupReportUpdated` |
| `model/ChatModel.kt` | the types of section 1, `ChatRelayNotice` with `Suspended`, `Resumed`, `Text` and `Unknown`; the text of `RcvGroupEvent.RelayNotice`; `ChatItem.isRelayNotice` added; `mergeCategory` and `showNotification` with a case added |
| `views/chat/ComposeView.kt` | `ownerRelayState` with `suspendedCount`; `OwnerChannelRelayBar` |
| `views/chat/item/ChatItemView.kt`, `FramedItemView.kt` | the notice item in a frame, its header and menu |
| `views/newchat/AddChannelView.kt`, `views/chat/group/ChannelRelaysView.kt` | "suspended" of a relay with `deliverySuspended` |
| `views/chat/group/GroupChatInfoView.kt` | the row after `ChannelRelaysButton`, from `apiGetPublicGroupReport` and the members that can receive a report |
| `views/chat/group/ReportChannelView.kt`, new | the report screen, the text limited to 300 characters |
| `views/chat/group/ChannelReportView.kt`, new | the report view, with "Report again" |
| `commonMain/moko-resources/base/strings.xml` | the strings of part 1 |
| `desktopTest`: `PublicGroupReportTest.kt`, new; `SnapshotTest.kt` | fixture replay; previews of the row states, the two views, the notice items and the relay bar with suspended relays |
| `apps/multiplatform/spec`, `product` | the views, the API and the impact map |

iOS, `apps/ios`:

| File | Change |
|---|---|
| `SimpleXChat/ChatTypes.swift` | the types of section 1; the text of `RcvGroupEvent.relayNotice`; `ChatItem.isRelayNotice` added; `mergeCategory` and `showNotification` with a case added |
| `Shared/Model/AppAPITypes.swift`, `Shared/Model/SimpleXAPI.swift` | the commands, the response, the event |
| `Shared/Views/Chat/ComposeMessage/ComposeView.swift` | `ownerRelayState` with `suspendedCount`; `ownerChannelRelayBar` |
| `Shared/Views/Chat/ChatItemView.swift`, `ChatItem/FramedItemView.swift`, `ChatView.swift` | the notice item in a frame, its header and menu |
| `Shared/Views/NewChat/AddChannelView.swift`, `Shared/Views/Chat/Group/ChannelRelaysView.swift` | "suspended" of a relay with `deliverySuspended` |
| `Shared/Views/Chat/Group/GroupChatInfoView.swift` | the row after `channelRelaysButton()`, a `NavigationLink` |
| `Shared/Views/Chat/Group/ReportChannelView.swift`, `ChannelReportView.swift`, new | the two views; `project.pbxproj` |
| `SimpleX Localizations`, `en.lproj` | the strings of part 1 |
| `SimpleX Unit Tests/PublicGroupReportTests.swift`, new; `SimpleX Snapshots` | fixture replay; previews, as on Kotlin |
| `SimpleX Unit Tests/RecordedCore.swift` | `singleFieldJSON` keeps the value of the field `notice` of an object with the tag `relayNotice` unconverted, with its `type` (RecordedCore.swift:84-97 exempts by tag value; this rule exempts by field) |
| `spec`, `product`, `CODE.md` document map | the views, the API and the impact map |

## 7. Tests

Core chat tests in `tests/ChatTests/ChatRelays.hs`, `describe "public group reports"`
and `describe "relay admin group"`, with short `relayReportDelay`, `relayReportInterval`, `reportAgainInterval`,
`adminGroupLinkTTL` and `relayChecksInterval`; unit tests in `tests/ProtocolTests.hs`.
Relay clients of these tests run with `relayChatHooks` and `runRelayAdminCommands`
(section 2, "Commands in the admin group").

| Rule | Test |
|---|---|
| R1 | Kotlin and iOS: the row in a channel with a current relay member; none without one, and none for an owner |
| R2 | Kotlin and iOS: "Send" disabled without a reason, enabled with one and an empty text; the text limited to 300 characters |
| R3 | the report is delivered once to each current relay; a relay of version 23 (`testCfgVPrev`) sends no receipt, and its status stays sent; `APIReportPublicGroup` refuses a text of 301 characters |
| R4, R5 | statuses new, sent, received, with `CEvtPublicGroupReportUpdated`; a relay user with default receipt settings in a group above 20 members sends the receipt for a report and none for a post |
| R6 | a second `APIReportPublicGroup` is refused before `reportAgainInterval`, and after it while a relay has the status received; after it without a receipt, the report is sent and the stored report replaced |
| R7 | a relay without an admin group: one item in its notes chat with the line of part 1, and the receipt; with a group: the item, the receipt, then the post; after the relay's removal from its group, also with a notice: the item and no post; the admin group options without `--relay` are refused |
| R8 | for a second report within `relayReportInterval`, the relay sends a receipt, and creates no item and no post; after the interval, a report with another reason is posted, and a report with the same reason is not |
| R9 | relays 1 and 2 of admin group A and relay 3 of admin group B: one post in each group, and one item in the notes chat of each relay; the post in A is by the relay at place 0 |
| R10 | the exact post text with and without each optional field; an `x.grp.relay.report` with a text of 400 characters, sent to the relays by `sendRelaysEvent` (tests/ChatTests/Groups.hs:14255-14263), is posted with its first 300 |
| R11 | `/suspend ‹link›` with the link of the post, in the other scheme, and with the full address of a server of `shortLinkPresetServers`: the two relays of the group reply, a relay without the group stays silent; a command from a member, from a relay member, and a command quoted in a post: no reply and no change |
| R13 | owners get the notice items, unread, with `chat_ts` of the group updated; subscribers get none; an owner's post is not delivered by the relay with suspended delivery, also after `/resume`; after `/resume` the next post is; a subscriber who joins while delivery is suspended gets no history; the relay's status and its web page are unchanged; an owner of version 23 who updates during the suspension, and a member made owner during it, get the notice item after their next post; an owner with the item gets no second one after a post |
| R14 | `/leave`: the reply, subscribers see the relay leave, a new invitation is refused; `/allow`: the next invitation is accepted; `/delete` of a current row: the reply "Leave the channel first"; of a left row with a pending `relay_removed` job: "Still leaving"; after the job: the group is deleted, and the owner adds the relay again; `/delete` from an admin that is not an owner: the reply "Only owners of the admin group can delete a channel." and no change |
| R15 | the functions of the options: create gives a link; the link is deleted after `adminGroupLinkTTL` and at the next start; create with a group gives a new link; join; join with an admin group, and with a link that is not a group link: the errors; delete as owner and as member: the group stays for the other members; after the relay's removal from its group: join of another group, and delete |
| R16 | the command menu is in the group profile; the first member via the link gets the owner role and the relay's full profile, and the link is deleted after it connects; with `relayChatHooks` and without `runRelayAdminCommands`, so that the link stays, the second member via the link gets the role member; the first member via a new link gets the role owner; a member who joins via a link of another group of the relay user gets the role of that link |
| R17 | Kotlin and iOS: with every relay `deliverySuspended`, the bar "All relays suspended", its expanded text and "can't broadcast"; with one of two, "1 relays not active", the row "suspended" and posting allowed; with one suspended and one removed, "No active relays" and "can't broadcast" |
| R18 | `/notice ‹link› ‹text›`: owners get the item with the text, its markdown parsed; Kotlin and iOS: the item in a frame with the header "Only owners see it", copy in its menu and no reply |
| | an unknown notice: item with `CRNUnknown`; the same item read as the known notice by a version with that tag |
| | `ProtocolTests`: encodings of the two messages, `ChatRelayNotice` with each type and an unknown one, `relayCommandP` with both link schemes and with a notice text |

App fixtures: a core test `/public group report recorded for the apps/` writes `tests/fixtures/api/public-group-reports`
with the responses to `/_get public group report` and `/_report public group`, the events `publicGroupReportUpdated`
and `groupRelayUpdated`, and the items of `RGERelayNotice`; `PublicGroupReportTest.kt` and
`PublicGroupReportTests.swift` replay them.

## 8. Order of work

Each pull request is testable alone and is stacked on the previous one; the core ones go into one release.

The pull request of this plan also has the types and the schema:
- the two messages, `ChatRelayNotice`, `RGERelayNotice` with its texts;
- the fields of `GroupInfo` and `GroupRelay`, read from the database;
- `PublicGroupReport`;
- the two commands of the apps, refused with "not supported" until their pull request;
- their response and the event, without CLI output until their pull request,
  in the undocumented lists of the API docs;
- the migration of section 5.

| # | Pull request | Rules |
|---|---|---|
| 1 | `core: admin group of a chat relay`: `adminGroupLinkTTL`, the options, the functions of section 1 taken out of `processChatCommand`, `createRelayAdminGroup`, `joinRelayAdminGroup`, `deleteRelayAdminGroup`, `relayChatHooks` with `acceptMember`, `runRelayAdminCommands`, `docs/CHAT-RELAY.md` | R15, R16 |
| 2 | `core: channel reports to chat relay operators`: version 24, the other config fields, the report message, the receipts, the subscriber's commands and event, the notes chat item and the printed line, the post, the fixtures, protocol documents | R3 to R10 |
| 3 | `core: admin commands for chat relays`: `RelayCommand`, the suspension flag, `setRelayDeliverySuspended`, `x.grp.relay.notice`, the commands in the admin group, the replies | R11, R13, R14, R18 |
| 4 | `android, desktop: report channel to operators`, with the user guide | R1, R2, R4 to R6, R13, R17 |
| 5 | `ios: report channel to operators` | R1, R2, R4 to R6, R13, R17 |

Pull request 3 is merged after `core, ui: edit flag of commands in markdown`, a separate pull request.
