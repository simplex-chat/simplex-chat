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
Report text: at most 300 characters and 8 lines.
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
Item text: `CRNSuspended` "Delivery suspended"; `CRNResumed` "Delivery resumed";
`CRNText` "Notice: ‹text›"; `CRNUnknown` "Relay notice".
The item is a received group event item of the relay's message, saved by `saveRcvChatItem` (Internal.hs:3108)
with the content and texts of `ciContentTexts` (Internal.hs:371-372), so its text has markdown at once;
`saveRcvChatItemNoParse`, which `RGEMemberLeft` uses (Subscriber.hs:3947), saves no markdown
(Internal.hs:3105-3106, :3112-3113);
items read from the database get it from `parsedCIContent` (Messages.hs:671-672).
`ciRequiresAttention` of `RGERelayNotice`: True, as `RGEUserRole` (CIContent.hs:238), for every notice:
the item is created unread (`ciCreateStatus`, Messages.hs:1146-1152),
and `chat_ts` of the group is updated (`saveRcvChatItem'`, Internal.hs:3129-3130).

`src/Simplex/Chat/Types.hs`:
- `GroupInfo`: two fields added.

```haskell
data GroupInfo = GroupInfo
  { ...,
    relayDeliverySuspended :: BoolDef, -- groups.relay_delivery_suspended; the relay's own flag
    publicGroupReportedAt :: Maybe UTCTime -- groups.public_group_reported_at; the subscriber's last report
  }
```

`publicGroupReportedAt` is set in the transaction that stores the report.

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
- `ChatConfig`: three fields added;
- `ChatCommand`: two constructors added;
- `ChatResponse`: one constructor added;
- `ChatEvent`: one constructor added.

```haskell
data RelayCommand = RelayCommand
  { action :: RelayCommandAction,
    groupLink :: ShortLinkContact
  }

data RelayCommandAction = RCASuspend | RCAResume | RCALeave | RCAAllow | RCADelete | RCANotice Text

data ChatConfig = ChatConfig
  { ...,
    reportSendDelay :: NominalDiffTime, -- 10 s
    relayReportInterval :: NominalDiffTime, -- 12 h
    reportAgainInterval :: NominalDiffTime -- 24 h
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
removeCommands :: Text -> Text
withCommandLine :: Text -> Text -> Text
mergeReportLines :: Text -> Text
reportLine :: GroupInfo -> GroupMember -> ReportReason -> Text -> Text
reportPostSharedMsgId :: B64UrlByteString -> MemberId -> ReportReason -> SharedMsgId
reportPostSharedMsgId publicGroupId memberId reason =
  SharedMsgId $ B64.encode $ B.take 12 $ C.sha256Hash $ smpEncode (publicGroupId, memberId, strEncode reason)
recordPublicGroupReport :: User -> GroupInfo -> GroupMember -> ReportReason -> Text -> CM ()
getPublicGroupReport :: User -> GroupInfo -> CM (Maybe PublicGroupReport)
postPublicGroupReport :: User -> GroupInfo -> GroupMember -> ReportReason -> Text -> CM ()
getRelayOperatorsGroup :: User -> CM (Maybe GroupInfo)
sendRelayNotice :: User -> GroupInfoKeys -> Maybe GroupMemberId -> ChatRelayNotice -> CM ()
operatorsGroupProfile :: GroupProfile
```

`reportPost`: the text of R10, every field in full.
The group name is `displayName` of the group profile, not `localDisplayName`, in the post and the replies;
full names are shown when not empty and different from the names;
the reason is `Spam`, `Content` or `Other`;
`: ‹text›` is added for a text that is not empty: the text with its lines from the 8th on joined into the 8th
with spaces (`mergeReportLines`), then its first 300 characters;
the reporter's address is `contactLink` of the member profile; the link is `groupLink` of `PublicGroupProfile`;
the last line is `/'suspend ‹link›'edit`.
`removeCommands`, on the lines above the last one: the text is parsed by `parseMaybeMarkdownList` (Markdown.hs:192-193),
each `Command` part is replaced with `<user command removed>` and the other parts are written by `markdownText`
(Markdown.hs:998-1020), until the parsed text has no `Command` part; line breaks are kept.
`withCommandLine`: these lines, then a line that closes a code block they leave open, a blank line and the last line;
the closing line is `missingClosingFence :: Text -> Maybe Text` (Markdown.hs): when `documentP` (Markdown.hs:603-608)
of the whole text has an odd number of `FenceMark` parts, the fence characters of the last one, by `fenceLine`.
`reportLine`: the one line of part 1, "Relay command line output", with the fields of `reportPost`,
line breaks replaced with spaces.
`reportPostSharedMsgId` has the form of the IDs of `encodedRandomBytes` (Store/Shared.hs:667-668).

`recordPublicGroupReport`: one item in the notes chat of the relay, with `MCText (reportPost ...)`,
then `CEvtCustomChatEvent` (Controller.hs:1104) with `reportLine`:
the notes chat of `getUserNoteFolderId` (Store/NoteFolders.hs:34-37), which every user has
(`createNoteFolder`, Commands.hs:497); the item is created by `createLocalChatItems` (Internal.hs:3491-3510)
with `CDLocalSnd`, as `APICreateChatItems` creates note items (Commands.hs:813-815, :5317-5325),
and shown with `CEvtNewChatItems`.
The item is forwarded from the channel: `createLocalChatItems` takes a `Maybe CIForwardedFrom` per item
(Internal.hs:3494), unchanged, with
`CIFFGroup {chatName = displayName of the channel, msgDir = MDRcv, groupId = Just its group ID, chatItemId = Nothing,
memberId = Nothing, sharedMsgId_ = Nothing, groupType = the channel's groupType}` (Messages.hs:1388);
the apps show the channel's name, and "go to" opens the channel.
With `sharedMsgId_ = Nothing`, a forward of the item carries no link to the channel
(`ciffForwardLink`, Internal.hs:245-254).

`sendRelayNotice`: `sendGroupMessage'` of `XGrpRelayNotice` to the current owners of the group
whose version supports `relayReportsVersion`, as `sendRelayCapIfNeeded` sends to owners (Internal.hs:2756-2767);
with a member ID, only to that owner. The owners are read from the database at the call.

`src/Simplex/Chat/Library/Commands.hs`, new functions:

```haskell
relayCommandP :: Parser RelayCommand
relayCommandReply :: RelayCommandAction -> ShortLinkContact -> GroupName -> Text
setRelayDeliverySuspended :: User -> GroupInfoKeys -> Bool -> CM ()
sendPublicGroupReport :: User -> GroupInfoKeys -> ReportReason -> Text -> CM PublicGroupReport
```

`sendPublicGroupReport` and `getPublicGroupReport` of Internal.hs: the subscriber's `APIReportPublicGroup`
and `APIGetPublicGroupReport` (section 2, "A report on the subscriber, per relay").

`src/Simplex/Chat/Core.hs`, new functions:

```haskell
runRelayOperatorsGroupOption :: ChatController -> User -> RelayOperatorsGroupOption -> IO ()
relayChatHooks :: TMVar ChatController -> TQueue (ManagedGroupEvent Void) -> ChatHooks -> ChatHooks
runRelayOperatorsCommands :: TMVar ChatController -> TQueue (ManagedGroupEvent Void) -> IO ()
```

The relay adds no commands.
Its options and its thread call existing commands, as `askCreateRelayAddress` calls `APICreateMyAddress`
(Core.hs:194): `runRelayOperatorsGroupOption` with `execChatCommand'` (Commands.hs:455-458),
the thread with `processChatCommand` in the relay's controller and with the functions of this section.
No code moves out of `processChatCommand`.

`src/Simplex/Chat/Bot/ManagedGroup.hs`, new module:

```haskell
data ManagedGroup = ManagedGroup
  { groupId :: GroupId,
    ownerSetUp :: Bool
  }

data ManagedGroupStore = ManagedGroupStore
  { getManagedGroup :: DB.Connection -> IO (Maybe ManagedGroup),
    setManagedGroup :: DB.Connection -> GroupId -> CreatedLinkContact -> IO (),
    setOwnerSetUp :: DB.Connection -> GroupId -> IO Bool
  }

data ManagedGroupConfig e = ManagedGroupConfig
  { store :: ManagedGroupStore,
    commands :: [ChatBotCommand],
    onStart :: GroupId -> IO (),
    onCommand :: GroupId -> GroupMemberRole -> Text -> IO (),
    onEvent :: GroupId -> e -> IO (),
    dropSuperseded :: [ManagedGroupEvent e] -> [ManagedGroupEvent e]
  }

data ManagedGroupEvent e
  = MGEJoined GroupId
  | MGEProfileUpdated GroupId
  | MGECommand GroupId GroupMemberRole Text
  | MGEOther e

createManagedGroup :: ChatController -> ManagedGroupStore -> User -> GroupProfile -> IO (Either Text (GroupInfo, CreatedLinkContact))
managedGroupAcceptance :: TMVar ChatController -> ManagedGroupStore -> GroupInfo -> GroupLinkInfo -> Profile -> IO (Either GroupRejectionReason (GroupAcceptance, GroupMemberRole))
managedGroupEvent :: ChatEvent -> Maybe (ManagedGroupEvent e)
runManagedGroup :: ChatController -> ManagedGroupConfig e -> TQueue (ManagedGroupEvent e) -> IO ()
```

The functions are those of the store service's group, made generic (StoreService/Group.hs);
the store service and the relay call them, each with its own `ManagedGroupStore`.
- `createManagedGroup`: `APINewGroup` with the profile, `APICreateGroupLink` with the role member,
  then `setManagedGroup` (StoreService/Group.hs:121-135).
- `managedGroupAcceptance`, the `acceptMember` hook: a join request to the managed group after its owner is set up
  is held for the owners' review (`GAPendingReview`), as on a failed read; other requests are accepted;
  the role is the link's (StoreService/Group.hs:169-178).
- `managedGroupEvent`: `CEvtJoinedGroupMember` is `MGEJoined`, `CEvtGroupUpdated` is `MGEProfileUpdated`,
  a received `MCText` item outside a scope, not deleted and not live, is `MGECommand` with the sender's role
  (StoreService/Group.hs:215-221).
- `runManagedGroup`, one thread: the group is read with `getManagedGroup` at the start, and kept for the run,
  as `runGroupLane` keeps it (StoreService/Group.hs:268-277); without it, the events are drained,
  and the group is read again for each batch until it is read. At the start: the profile restored with the stored flag,
  as `ensureManagedGroup` restores it (StoreService/Group.hs:104), the owner set up, then `onStart`.
  Each batch, after `dropSuperseded`: events of other groups skipped; `MGEJoined`: the owner set up;
  `MGEProfileUpdated`: `commands` and `memberAdmission.review` of the profile restored; `MGECommand`: `onCommand`;
  `MGEOther`: `onEvent` (StoreService/Group.hs:236-298).
- The owner set up: with a current member owner, the flag set by `setOwnerSetUp` when it is not;
  without one and with the flag not set, the flag set, then the earliest member that joined (connected or complete)
  gets the role owner by `APIMembersRole`; without one and with the flag set, an error is logged.
  With the flag set, the profile gets `memberAdmission.review` all (StoreService/Group.hs:255-298).
- The owner set up needs the membership current; the restored profile needs it current with the role owner.
- The link stays: it is not deleted after the first owner joins.
- Commands run with `execChatCommand'` in the given controller, as `sendChatCmd` runs them (Core.hs);
  Core.hs imports the module.
- The module's log lines name the group "managed group" for both services,
  such as "managed group profile update failed: ‹response›" (ManagedGroup.hs:137-185).

The module is in the library without the flag `client_library`, with `Simplex.Chat.Bot` (simplex-chat.cabal:109-113);
`relayChatHooks` and `runRelayOperatorsCommands` are in Core.hs.
The store service keeps its table `sx_badge_service_group` (StoreService/Store.hs:152-192) as its `ManagedGroupStore`;
its trackers and reports are `MGEOther` events; `onStart` reconciles the trackers,
and `dropSuperseded` is `coalesceTrackerRefreshes` (StoreService/Group.hs:223-231, :268-277).
`ensureManagedGroup` stays in the store service (StoreService/Group.hs:92-119): the read of its row,
the check of the membership, `inertGroupConfig`, and `createManagedGroup` of the module when the row is absent.

`relayCommandP` has the shape of `directoryCmdP` (Directory/Events.hs:201-243): `/`, the keyword up to a space
(`A.takeTill isSpace`): `suspend`, `resume`, `leave`, `allow`, `delete` or `notice`;
then the parameters of the keyword: a space and the channel link in either scheme; for `notice`, a space and the text.
It parses the whole text with its trailing spaces dropped, followed by `A.endOfInput`, as `crDirectoryEvent_` does
(Directory/Events.hs:108).
`relayChatHooks` and `runRelayOperatorsCommands`: section 2, "Commands in the operators' group".
A command line in a post or a reply is written `/'‹keyword› ‹link›'edit`:
a quoted command (Markdown.hs:453, :1045-1052) with the flag `edit` (section 8).

`src/Simplex/Chat/Options.hs`:
- `RelayOperatorsGroupOption`: new;
- `CoreChatOpts`: one field added.

```haskell
data RelayOperatorsGroupOption = ROGCreate | ROGJoin ShortLinkContact | ROGDelete

data CoreChatOpts = CoreChatOpts
  { ...,
    relayOperatorsGroup :: Maybe RelayOperatorsGroupOption
  }
```

Without `--relay`, the operators' group options are an error, as `--relay-address-server` (Options.hs:379-381).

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
- the messages of the group are received and stored; delivery tasks are created only for relay removal,
  as for a relay that does not serve the group, and for the `x.msg.del` of an owner
  (`MSG` in Subscriber.hs:1036-1040: the flag added; `processAChatMsg` pairs each task with whether its message
  is `x.msg.del`, :1057-1072); messages received while suspended are not delivered after `/resume`;
- the items of the posts are saved with `include_in_history` 0 (`createNewChatItem_`, Store/Messages.hs:652-655:
  the flag of the group in the chat direction added), so the history after `/resume`
  (`getGroupHistoryItems`, :3821-3848) and the web page of the group (`getGroupWebPreviewItems`, :3850-3866)
  leave them out;
- an edit or a deletion of such a post is not delivered, also after `/resume`, so subscribers do not create
  the post from its edit and get no deletion of a post they lack (`updateCI` in `groupMessageUpdate`,
  Subscriber.hs:2452-2485, and `delete` in `groupMessageDelete`, :2594-2605: `itemSavedWhileSuspended`, new,
  is True on a channel relay for a main-scope item with message content other than a report
  whose `include_in_history`, read by `getChatItemInHistory`, new in Store/Messages.hs, is 0);
  in a channel's main scope, `include_in_history` 0 marks these posts, the items without message content and reports
  (`createNewChatItem_`; migration M20250122 set 1 for the earlier content items other than reports);
- `itemSavedWhileSuspended` is False in a member support scope, whose items all have `include_in_history` 0,
  so a message of that scope received while suspended is delivered when its sender edits it
  after `/resume`: the recipients create it from the edit
  (`catchCINotFound` in `groupMessageUpdate`, Subscriber.hs:2384);
- an `x.msg.update` of a main-scope item is not applied to the relay's copy (`updateCI`, Subscriber.hs:2452-2485:
  the flag added); `updateCI` returns the delivery context, which the suspension holds, so the owner gets the notice,
  and the web page and the later history keep the text that subscribers have;
- a message of an owner that gives delivery tasks that the suspension holds is answered with `sendRelayNotice`
  `CRNSuspended` to that owner; its version is recorded from the message before (`updateMemberChatVRange`
  in `saveGroupRcvMsg`, Internal.hs:1909-1919, :3001); an owner who updated the app during the suspension
  gets the notice at its next post;
- a new subscriber's join completes without the history (`sendHistory`, Subscriber.hs:985: the flag added);
- the relay status, link checks and roster acknowledgement are unchanged.

Delivery workers keep the group they read at their start (Subscriber.hs:4335-4347, :4429-4440);
the flag changes no field that they check, and while delivery is suspended only the tasks of relay removal
and of the owners' `x.msg.del` of items other than the posts received while suspended are created.

### The relay's own status: `/leave` and `/delete`

The commands use existing API commands, unchanged:

| Command | From | To | Effect |
|---|---|---|---|
| `/leave` | membership current | rejected | `APILeaveGroup`, as now: membership left; `leaveChannelRelay` creates the job `DJRelayRemoved`, which sends `x.grp.leave` to the members, then deletes the group's connections (Commands.hs:3349-3381; Subscriber.hs:4457-4463) |
| `/allow` | rejected | inactive | `APIAllowRelayGroup`, as now: the rows of the channel link set from rejected to inactive (Commands.hs:1831-1833; Store/Groups.hs:2044-2058) |
| `/delete` | membership current | unchanged | the reply "Leave the channel first" of part 1 |
| `/delete` | membership not current, a pending `DJRelayRemoved` job of the group | unchanged | the reply "Still leaving" of part 1 |
| `/delete` | membership not current, no pending `DJRelayRemoved` job | the row deleted | `APIDeleteChat` full, allowed for a membership that is not current (Commands.hs:1443-1446): files, items, members, then the group deleted (Commands.hs:1459-1470) |
| `x.grp.relay.inv` with the channel link | rejected | rejected | the invitation refused (`isRelayGroupRejected`, Subscriber.hs:1689-1693; Store/Groups.hs:2060-2075) |
| `x.grp.relay.inv` with the channel link | no row rejected | a new row, invited | `createRelayRequestGroup` (Subscriber.hs:1694-1697) |

A pending job: a row of `delivery_jobs` of the group with `job_scope_spec_tag` `relay_removed` (Delivery.hs:80, :85),
`job_status` pending and `failed` 0, as `getPendingDeliveryJobScopes` reads pending jobs (Store/Delivery.hs:276-285);
the worker sets a finished job complete (Subscriber.hs:4463), and complete jobs are deleted later
(`deleteDoneDeliveryJobs`, Store/Delivery.hs:404-413).
`/delete` is run only for an owner of the operators' group.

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
- a relay with `deliverySuspended` is "suspended" with a red dot in the bar
  (`RelayStatusIndicator`, AddChannelView.kt:601-632; AddChannelView.swift:487-510),
  and "suspended" in "Chat relays", in the colour of the other statuses
  (`ownerRelayStatusText`, ChannelRelaysView.kt:178-193; ChannelRelaysView.swift:112).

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
  text with more than 8 lines                          -> error "report text has more than 8 lines"
  a stored report without reportAgain                  -> error "already reported"
  report relays empty                                  -> error "no relays to report to"
  otherwise -> sendGroupMessage' to report relays: XGrpRelayReport reason text
               one transaction: groups.report_shared_msg_id, report_reason, report_text set,
                                groups.public_group_reported_at = now,
                                the rows of g in public_group_report_relays replaced, with GSSNew
               -> CRPublicGroupReport (Just r)
```

Apps, channel info, without a command: the row "Report channel to operators" when `useRelays`,
the membership is current and not an owner's, `publicGroupReportedAt` is Nothing, and one or more members
of `ChatModel.groupMembers` that can receive a report (section 1);
"You reported this channel" when `publicGroupReportedAt` is set.
`APIGetPublicGroupReport` is sent only when the report screen or the report view opens.

### A report on the relay

```
on XGrpRelayReport reason text from member m of group g:
  the agent message is acknowledged with a receipt after this processing (checkSendRcpt)
  g without relays, the user not its relay, m a relay -> messageError
  reason not spam, content, other                     -> messageError
  m.report_accepted_at > now - relayReportInterval    -> ignored
  otherwise:
    m.report_accepted_at = now
    recordPublicGroupReport user g m reason text
    getRelayOperatorsGroup user = Just og, the relay's membership in og current, with the role member or above:
      k = g.relay_report_send_order, 0 when absent
      after reportSendDelay * k: postPublicGroupReport user g m reason text

postPublicGroupReport user g m reason text:
  og = getRelayOperatorsGroup user, members = its current members
  p = reportPostSharedMsgId g.publicGroupId m.memberId reason
  og has a chat item with shared msg id p             -> no post
  otherwise -> XMsgNew (MCText (reportPost g m reason text)) with shared msg id p to members,
               the sent chat item saved

getRelayOperatorsGroup user = the group of users.relay_operators_group_id
                              unless the relay's membership in it ended ("The operators' group on the relay")
```

Every relay starts as now; the relay without an operators' group records and prints each report.
The relay prints `reportLine` (part 1, "Relay command line output") after the item is created:
the CLI shows `CEvtCustomChatEvent` (View.hs:596); `runHeadless`, which prints only errors from the output queue,
also prints `CEvtCustomChatEvent` (Terminal/Main.hs:49-53).
The post is sent by `sendGroupSignedMessages_` with the shared msg ID p, the function that `sendGroupMessage'`
calls (Internal.hs:2683-2690), not by `APISendMessages`, which takes no shared msg ID
(`ComposedMessage`, Controller.hs:1386-1392).
The wait is in a thread of the relay: a report accepted less than 10 s × k before a restart is not posted.
A post longer than `maxEncodedMsgLength`, 15602 bytes (Protocol.hs:1024-1025), is not created (`SELargeMsg`,
Store/Messages.hs:248), and the report stays in the notes chat.

### The operators' group on the relay

| Event | From | To | Effect |
|---|---|---|---|
| `--relay-operators-group-create` | none, or membership ended | owner, no owner set up | `createManagedGroup` with `operatorsGroupProfile`: `APINewGroup`, `APICreateGroupLink` with the role member, `users.relay_operators_group_id` set and `users.relay_owner_set` 0; the link printed |
| `--relay-operators-group-create` | owner or member | unchanged | "the relay has an operators' group" printed |
| a join request via the group's link | owner, no owner set up | unchanged | `managedGroupAcceptance`: accepted with the link's role |
| `MGEJoined`, or the start of `runRelayOperatorsCommands` with a joined member | owner, no owner set up | owner, owner set up | `runManagedGroup`: the flag set, the earliest joined member made owner, the review of members on |
| a join request via the group's link | owner, owner set up | unchanged | `managedGroupAcceptance`: held for the owners' review |
| `--relay-operators-group-join` with a group link | none, or membership ended | member, pending review | `APIConnectPlan`, `APIPrepareGroup`, `users.relay_operators_group_id` set and `users.relay_owner_set` 1, `APIConnectPreparedGroup` |
| an owner accepts the relay in the app | member, pending review | member | `APIAcceptMember` of the owner, as for the other members after the first owner |
| `--relay-operators-group-join` with a channel link (`GLPOk` with `direct` False) | none, or membership ended | unchanged | the response of `APIConnectPlan` printed, then "not a group link: the operators' group needs a group link" |
| `--relay-operators-group-join` with another link | none, or membership ended | unchanged | the response of `APIConnectPlan` printed |
| `APIConnectPreparedGroup` fails | member, pending review | none | `APIDeleteChat` full of the prepared group, as `joinChannelViaRelays` deletes its prepared group (Commands.hs:4868-4882) |
| `--relay-operators-group-join` | owner or member | unchanged | "the relay has an operators' group" printed |
| `--relay-operators-group-delete` | owner or member | none | `APILeaveGroup`, then `APIDeleteChat` full; the group stays for its other members |
| `--relay-operators-group-delete` | member, pending review | none | `APIDeleteChat` full |
| `--relay-operators-group-delete` | membership ended | none | `APILeaveGroup` when the membership is current, then `APIDeleteChat` full, allowed for a membership that is not current (Commands.hs:1443-1446) |
| `--relay-operators-group-delete` | none | none | "the relay has no operators' group" printed |
| removal of the relay (Subscriber.hs:3863), removal with a notice (Subscriber.hs:3855-3858), deletion of the group by an owner (Subscriber.hs:3956), rejection of the join (Store/Groups.hs:818), `APILeaveGroup` (Commands.hs:3366) | owner or member | membership ended | `getRelayOperatorsGroup` = Nothing; the group stays as a chat of the relay user |

`users.relay_operators_group_id` references `groups` with `ON DELETE SET NULL`.
Membership ended, in the group of `users.relay_operators_group_id`:
- the membership is `memberRemoved` (Types.hs:1534-1550): a rejected join, a removal, a leave or a deleted group;
- or `getGroupSilentlyRemoved` (Store/Groups.hs:1390-1392) is True.
  A removal with a notice (`XGrpMemDel` with `silent`, Commands.hs:3312) of a relay below the role admin
  (`isUserGrpFwdRelay`, Subscriber.hs:3924-3927) sets `groups.silently_removed`
  and deletes the member connections; the membership status is unchanged (Subscriber.hs:3855-3858).
Each option is used once: a relay with an operators' group leaves it with `--relay-operators-group-delete`
before it creates or joins another.
The link of the group stays; joiners after the first owner wait for the owners' review.
`operatorsGroupProfile`: the name `Relay operators`; `groupPreferences.commands`, one `CBCCommand` per action,
with the labels and the parameters of part 1 (`CBCCommand {keyword, label, params}`, Types/Preferences.hs:438-443).

### Commands in the operators' group

The directory's pattern (Directory/Service.hs:155-179): an event hook writes events to a queue,
and a thread runs chat commands for them.
The hooks are fields of `ChatConfig` (`ChatHooks`, Controller.hs:255-272), read from the controller's config:
`eventHook` in `toView_` (Controller.hs:1829-1834), `acceptMember` for a join request via a group link
of a group without relays where the user is an admin or owner (Subscriber.hs:1657-1673).
A join via a relay link is processed by `memberJoinRequestViaRelay` (Subscriber.hs:1438), without the hook.

```
relayOperatorsGroupStore = ManagedGroupStore of users.relay_operators_group_id
                           and users.relay_owner_set,
                           in the row of the active user (users.active_user = 1)

relayChatHooks ccVar q hooks = hooks with:
  postStartHook: ccVar filled with the controller, then the given postStartHook,
                 as directoryPostStartHook fills serviceCC (Directory/Service.hs:222)
  eventHook:     the event returned unchanged; managedGroupEvent of it written to q
  acceptMember:  managedGroupAcceptance ccVar relayOperatorsGroupStore

runRelayOperatorsCommands ccVar q = runManagedGroup cc config q, cc = readTMVar ccVar:
  store = relayOperatorsGroupStore, commands = the command menu of part 1,
  onStart and onEvent: none, dropSuperseded: unchanged,
  onCommand og role text:
    role below admin                                     -> no reply
    c = relayCommandP of the text
    relayCommandP fails                                  -> no reply
    rows    = the relay's groups with relay_request_group_link = the link as given, or converted (section 5)
    targets = rows that the action fits:
      suspend, resume, notice: relayServesGroup; leave: membership current, or rejected;
      allow: rejected; delete: every row
    targets empty                                        -> no reply
    delete from an admin that is not an owner            -> reply "Only owners of the operators' group can delete a channel."
    otherwise -> for each target: setRelayDeliverySuspended True | setRelayDeliverySuspended False
                 | sendRelayNotice with CRNText | APILeaveGroup, none for a rejected row | APIAllowRelayGroup
                 | the row of "/leave and /delete" that fits it;
                 then reply relayCommandReply, or the reply of that row
functions and commands run in the controller of ccVar; replies: APISendMessages to og
the reply text with the channel name, without its command line: removeCommands
the reply text and its command line: withCommandLine
```

The hooks and the thread are set where the relay starts:
- the CLI: `simplexChatCLI` (Terminal/Main.hs:24-28), with `--relay`, creates `ccVar` and `q`,
  runs `simplexChatCLI'` with `cfg {chatHooks = relayChatHooks ccVar q (chatHooks cfg)}`,
  and races `runRelayOperatorsCommands ccVar q` (Core.hs) with it, as `directoryServiceCLI` races `processEvents`
  (Directory/Service.hs:155-171); the directory and the store service call `simplexChatCLI'` with their own hooks;
  the CLI's `ChatConfig` is `terminalChatConfig` (Terminal.hs:36-38), with `defaultChatHooks` (Chat.hs:147);
  a start with `-e` goes through `simplexChatCLI'` (Terminal/Main.hs:43) and ends the race when its command ends;
- core tests: a relay test client is started with the same `relayChatHooks` in its `ChatConfig`
  (`startTestChat_` passes it to `newChatController` and `runSimplexChat`, tests/ChatClient.hs:444-454),
  and `runRelayOperatorsCommands` runs in `async` and is cancelled after the test, as `runDirectory`
  (tests/Bots/DirectoryTests.hs:1837-1842).

A post and a reply have several lines, so no relay message is a whole command.

## 3. Flows

The report, relays 1 and 2 of one operators' group at places 0 and 1:

```mermaid
sequenceDiagram
  participant A as Subscriber's app
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant G as Operators' group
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
  participant P as Operator
  participant R1 as Relay 1
  participant R2 as Relay 2
  participant O as Owners
  P->>R1: /suspend ‹link›, from the post's last line
  P->>R2: the same message
  R1->>R1: eventHook, queue, runRelayOperatorsCommands: setRelayDeliverySuspended
  R1->>O: x.grp.relay.notice suspended
  R1->>P: Delivery suspended: Name
  R2->>R2: eventHook, queue, runRelayOperatorsCommands: setRelayDeliverySuspended
  R2->>O: x.grp.relay.notice suspended
  R2->>P: Delivery suspended: Name
  Note over O: every relay suspended: posting blocked
```

The operators' group:

```mermaid
sequenceDiagram
  participant C as Relay start
  participant R as Relay core
  participant P as First operator
  participant T as Team
  participant R2 as Another relay
  C->>R: --relay-operators-group-create: createManagedGroup: APINewGroup, APICreateGroupLink
  R-->>C: group link, printed
  P->>R: joins by the link
  R->>R: acceptMember: managedGroupAcceptance: accepted
  R->>R: joined: runManagedGroup: APIMembersRole owner, review on
  P->>T: invites from the app
  T->>R: joins by the link: held for the owners' review
  P->>R2: a group link, created in the app
  R2->>P: --relay-operators-group-join LINK: joins as a member
```

## 4. Protocol and API

### Messages

Chat version 24, `relayReportsVersion`.
The new messages are in neither `isForwardedGroupMsg`, `requiresSignature` nor `hasNotification`.

| Message | From, to | `params` |
|---|---|---|
| `x.grp.relay.report` | a subscriber, to each report relay | `reason`: `"spam"`, `"content"` or `"other"`; `text`: string of at most 300 characters and 8 lines, possibly empty |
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

The post in the operators' group: `x.msg.new` with `MCText`, `msgId` = `reportPostSharedMsgId`.

### Commands

| Command | Syntax | Response |
|---|---|---|
| `APIGetPublicGroupReport` | `/_get public group report #<groupId>` | `CRPublicGroupReport` |
| `APIReportPublicGroup` | `/_report public group #<groupId> <reason> <text>` | `CRPublicGroupReport` |

The commands follow `/_relay allow #` (Commands.hs:7056); the apps send them.

Event: `CEvtPublicGroupReportUpdated`, on each status change of a stored report.

The relay adds no commands (section 1).

### Relay options

| Option | At the start |
|---|---|
| `--relay-operators-group-create` | `createManagedGroup`: `APINewGroup`, `APICreateGroupLink`; the link printed |
| `--relay-operators-group-join LINK` | `APIConnectPlan`, `APIPrepareGroup`, `APIConnectPreparedGroup`; "Joining the operators' group" printed |
| `--relay-operators-group-delete` | `APILeaveGroup`, `APIDeleteChat`; "Operators' group deleted" printed |

All are valid only with `--relay`, and mutually exclusive.
Help texts (Options.hs:334-336):
- `--relay-operators-group-create`:
  "Create the relay operators' group and print its link for the first owner (requires --relay)";
- `--relay-operators-group-join LINK`: "Join the relay operators' group via LINK (requires --relay)";
- `--relay-operators-group-delete`: "Leave and delete the relay operators' group (requires --relay)".

Without `--relay`, the error is "--relay-operators-group-create, --relay-operators-group-join
and --relay-operators-group-delete options require --relay option" (Options.hs:393).

`runRelayOperatorsGroupOption` runs them in `runSimplexChat` after `askCreateRelayAddress` (Core.hs:99-101);
the texts of part 1 are printed with `putStrLn` unless `testView`, as the relay address is printed (Core.hs:196-197),
and another response with `printResponseEvent` (Core.hs:198).
Core tests of R15 call `runRelayOperatorsGroupOption` in the relay's controller and read the state with commands.

## 5. Database

One migration, SQLite and PostgreSQL, `M20261225_relay_reports`; the SQLite form:

```sql
ALTER TABLE users ADD COLUMN relay_operators_group_id INTEGER REFERENCES groups ON DELETE SET NULL;
ALTER TABLE users ADD COLUMN relay_owner_set INTEGER NOT NULL DEFAULT 0;

CREATE INDEX idx_users_relay_operators_group_id ON users(relay_operators_group_id);

ALTER TABLE groups ADD COLUMN relay_report_send_order INTEGER;
ALTER TABLE groups ADD COLUMN relay_delivery_suspended INTEGER NOT NULL DEFAULT 0;
ALTER TABLE groups ADD COLUMN public_group_reported_at TEXT;
ALTER TABLE groups ADD COLUMN report_shared_msg_id BLOB;
ALTER TABLE groups ADD COLUMN report_reason TEXT;
ALTER TABLE groups ADD COLUMN report_text TEXT;

ALTER TABLE group_members ADD COLUMN report_accepted_at TEXT;

ALTER TABLE group_relays ADD COLUMN delivery_suspended INTEGER NOT NULL DEFAULT 0;

CREATE TABLE public_group_report_relays(
  group_id INTEGER NOT NULL REFERENCES groups ON DELETE CASCADE,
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
| `users.relay_operators_group_id` | relay | the operators' group |
| `users.relay_owner_set` | relay | `ownerSetUp` of the operators' group (section 1, `ManagedGroup`) |
| `groups.relay_report_send_order` | relay | the relay's place in the order in which the channel's relays send a report to their operators' group: its place in the sorted relay link keys, written at each link check |
| `groups.relay_delivery_suspended` | relay | the delivery of the group is suspended |
| `groups.public_group_reported_at` | subscriber | the time of the stored report, read into `GroupInfo` for channel info |
| `groups.report_shared_msg_id` | subscriber | the shared msg ID of the stored report, matched by the report's delivery statuses |
| `groups.report_reason`, `groups.report_text` | subscriber | the reason and the text of the stored report |
| `group_members.report_accepted_at` | relay | the time of the member's last accepted report |
| `group_relays.delivery_suspended` | owner | the relay suspended delivery of the group |
| `public_group_report_relays` | subscriber | the `GroupSndStatus` of the report per relay member, and its `via_proxy`, as `group_snd_item_statuses` |

The stored report is in its four columns of `groups`; `GroupInfo` reads only `public_group_reported_at`,
and `APIGetPublicGroupReport` reads the four with the rows of `public_group_report_relays`.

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
- status on `SENT` and `RCVD`: `msg_deliveries`, `messages`, `groups` joined
  by `connection_id`, `agent_msg_id`, then `group_id` and `report_shared_msg_id`;
  only for a subscriber's relay connections in a group with relays.

## 6. Changes by module

Core:

| Module | Change |
|---|---|
| `src/Simplex/Chat/Protocol.hs` | the types of section 1; tags, strings and JSON of the two messages added |
| `src/Simplex/Chat/Types.hs` | the fields of section 1 |
| `src/Simplex/Chat/Messages.hs` | `PublicGroupReport` |
| `src/Simplex/Chat/Operators.hs` | the field of section 1 |
| `src/Simplex/Chat/Messages/CIContent/Events.hs`, `CIContent.hs` | `RGERelayNotice` added, with its text; `ciRequiresAttention` True for it |
| `src/Simplex/Chat/Controller.hs` | the types of section 1 |
| `src/Simplex/Chat.hs` | config values in `defaultChatConfig` |
| `src/Simplex/Chat/Options.hs` | `relayOperatorsGroup` |
| `src/Simplex/Chat/Bot/ManagedGroup.hs`, new | the module of section 1 |
| `src/Simplex/Chat/Core.hs` | `runRelayOperatorsGroupOption` in `runSimplexChat`; `relayChatHooks`, `runRelayOperatorsCommands` |
| `src/Simplex/Chat/Terminal/Main.hs` | `simplexChatCLI` with `--relay`: `relayChatHooks` in the config, `runRelayOperatorsCommands` raced with the CLI; `runHeadless` prints `CEvtCustomChatEvent` |
| `src/Simplex/Chat/Library/Commands.hs` | handlers and parsers of section 4; `setRelayDeliverySuspended`; `relayCommandP`, replies; link check writes `relay_report_send_order` |
| `src/Simplex/Chat/Library/Subscriber.hs` | `x.grp.relay.report`, `x.grp.relay.notice`; the notice to an owner's post while suspended; `checkSendRcpt`; report statuses on `SENT` and `RCVD`; the suspension flag in `MSG`, with the `x.msg.del` of an owner delivered, and in `sendHistory`; no delivery of an edit or a deletion of a post saved while suspended (`itemSavedWhileSuspended`); no edit of a main-scope item applied while suspended; the delayed `postPublicGroupReport` |
| `src/Simplex/Chat/Library/Internal.hs` | `sendRelayNotice` with its member parameter; `getRelayOperatorsGroup`, `operatorsGroupProfile`; `reportPost`, `removeCommands`, `mergeReportLines`, `reportLine`, `reportPostSharedMsgId`, `recordPublicGroupReport`, `getPublicGroupReport`, `postPublicGroupReport`; the shared msg ID of `createSndMessages` and `sendGroupSignedMessages_` |
| `src/Simplex/Chat/Store/Messages.hs` | the parameter `Maybe SharedMsgId` of `createNewSndMessage`; Nothing: a random ID, as now; `include_in_history` 0 for an item of a group with suspended delivery; `getChatItemInHistory` |
| `src/Simplex/Chat/Store/Shared.hs`, `Store/Connections.hs` | `groups.relay_delivery_suspended` and `groups.public_group_reported_at` in the queries of `GroupInfo` |
| `src/Simplex/Chat/Store/Groups.hs` | the operators' group ID and its owner flag; the report send order; the suspension flag; `delivery_suspended` of group relays; acceptance of a member's report; the check of a shared msg ID in a group; relay groups by `relay_request_group_link`; the stored report and its statuses |
| `src/Simplex/Chat/Store/Delivery.hs` | the pending `relay_removed` job of a group |
| `src/Simplex/Chat/Store/{SQLite,Postgres}/Migrations*` | the migrations of section 5 |
| `src/Simplex/Chat/View.hs` | the response, with the statuses of part 1, section 2; the event; ` [delivery suspended]` in `viewGroupsList`, as ` [rejected]` (View.hs:1523-1525) |
| `simplex-chat.cabal` | the new migration modules; `Simplex.Chat.Bot.ManagedGroup` |
| `apps/simplex-store-service/src/StoreService/Group.hs`, `Service.hs` | the group of the service on `Simplex.Chat.Bot.ManagedGroup` |
| `bots/src/API/Docs/*` | the commands, responses, event and types, or their entries in the undocumented lists; generated files |

Documents: `docs/protocol/simplex-chat.md` (messages, version 24), `docs/protocol/simplex-chat.schema.json`,
`docs/protocol/channels-protocol.md` (the notice), `docs/CHAT-RELAY.md`
(options, the operators' group, the reports in the notes chat and the output, the commands),
`docs/guide/channels.md` (a channel report, suspended delivery for owners),
`scripts/ci/README.md` (the new fixture tests).

Android and desktop, `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common`:

| File | Change |
|---|---|
| `model/SimpleXAPI.kt` | `ApiGetPublicGroupReport`, `ApiReportPublicGroup`, `CR.PublicGroupReport`, the event `publicGroupReportUpdated` |
| `model/ChatModel.kt` | the types of section 1, `ChatRelayNotice` with `Suspended`, `Resumed`, `Text` and `Unknown`; the text of `RcvGroupEvent.RelayNotice`; `ChatItem.isRelayNotice` added; `mergeCategory` and `showNotification` with a case added |
| `views/chat/ComposeView.kt` | `ownerRelayState` with `suspendedCount`; `OwnerChannelRelayBar` |
| `views/chat/ChatView.kt` | previews of the notice items and of the relay bar with suspended relays |
| `views/chat/ChatItemInfoView.kt` | `MemberDeliveryStatusView` at file scope, with the status icon and its alert text as parameters, for the relay rows of the report view |
| `views/chat/item/ChatItemView.kt`, `FramedItemView.kt` | the notice item in a frame, its header and menu |
| `views/newchat/AddChannelView.kt`, `views/chat/group/ChannelRelaysView.kt` | "suspended" of a relay with `deliverySuspended` |
| `views/chat/group/GroupChatInfoView.kt` | the row after `ChannelRelaysButton`, from `apiGetPublicGroupReport` and the members that can receive a report |
| `views/chat/group/ReportChannelView.kt`, new | the report screen, the text limited to 300 characters and 8 lines |
| `views/chat/group/ChannelReportView.kt`, new | the report view, with "Report again" |
| `commonMain/moko-resources/base/strings.xml` | the strings of part 1 |
| `desktopTest`: `PublicGroupReportTest.kt`, new; `SnapshotTest.kt` | fixture replay; previews of the row states, the two views, the notice items and the relay bar with suspended relays |
| `desktopTest`: `LinkAlertsTest.kt`, `ModerationTest.kt` | the parameter `openChannelReport` of `GroupChatInfoLayout`; in `ModerationTest.kt`, the report row, "Send" of the report screen, the relay bar with relays suspended and removed, the menu of the notice item |
| `apps/multiplatform/spec`, `product` | the views, the API and the impact map |

iOS, `apps/ios`:

| File | Change |
|---|---|
| `SimpleXChat/ChatTypes.swift` | the types of section 1; the text of `RcvGroupEvent.relayNotice`; `ChatItem.isRelayNotice` added; `mergeCategory` and `showNotification` with a case added |
| `Shared/Model/AppAPITypes.swift`, `Shared/Model/SimpleXAPI.swift` | the commands, the response, the event |
| `Shared/Model/ChatModel.swift` | `PublicGroupReportModel`: the report of the channel whose report screen or report view is open, updated by the event |
| `Shared/Views/Chat/ChatItemInfoView.swift` | `MemberDeliveryStatusView`, a view at file scope with the status icon and its alert text as parameters, for the relay rows of the report view |
| `Shared/Views/Chat/ComposeMessage/ComposeView.swift` | `ownerRelayState` with `suspendedCount`; `ownerChannelRelayBar` |
| `Shared/Views/Chat/ChatItemView.swift`, `ChatItem/FramedItemView.swift`, `ChatView.swift` | the notice item in a frame, its header and menu |
| `Shared/Views/NewChat/AddChannelView.swift`, `Shared/Views/Chat/Group/ChannelRelaysView.swift` | "suspended" of a relay with `deliverySuspended` |
| `Shared/Views/Chat/Group/GroupChatInfoView.swift` | the row after `channelRelaysButton()`, a `NavigationLink` |
| `Shared/Views/Chat/Group/ReportChannelView.swift`, `ChannelReportView.swift`, new | the two views; `project.pbxproj` |
| `SimpleX Unit Tests/PublicGroupReportTests.swift`, new; `SimpleX Snapshots` | fixture replay, with the properties of the notice items that select their menu; previews, as on Kotlin |
| `SimpleX Unit Tests/ModerationTests.swift` | the report row, "Send" of the report screen, the relay bar with relays suspended and removed |
| `SimpleX Unit Tests/RecordedCore.swift` | `singleFieldJSON` keeps the value of the field `notice` of an object with the tag `relayNotice` unconverted, with its `type` (RecordedCore.swift:84-97 exempts by tag value; this rule exempts by field) |
| `spec`, `product`, `CODE.md` document map | the views, the API and the impact map |

## 7. Tests

Core chat tests in `tests/ChatTests/ChatRelays.hs`, `describe "public group reports"`
and `describe "relay operators group"`, with short `reportSendDelay`, `relayReportInterval`, `reportAgainInterval`
and `relayChecksInterval`; unit tests in `tests/ProtocolTests.hs`.
The store service's suites `/SimpleX store service/` and `/SimpleX store service e2e/` test it on the managed group.
Relay clients of these tests run with `relayChatHooks` and `runRelayOperatorsCommands`
(section 2, "Commands in the operators' group").

| Rule | Test |
|---|---|
| R1 | Kotlin and iOS: the row in a channel with a current relay member; none without one, and none for an owner |
| R2 | Kotlin and iOS: "Send" disabled without a reason, enabled with one and an empty text; with a text of 301 characters or of 9 lines, "Send" disabled and "Message too large" shown |
| R3 | the report is delivered once to each current relay; the status of a relay that sends no receipt stays sent, with the relay offline in place of a relay of version 23; `APIReportPublicGroup` refuses a text of 301 characters and a text of 9 lines |
| R4, R5 | statuses new, sent, received, with `CEvtPublicGroupReportUpdated`, and as words in the CLI response; a relay user with group receipts off sends the receipt for a report and none for a post |
| R6 | a second `APIReportPublicGroup` is refused before `reportAgainInterval`, and after it while a relay has the status received; after it without a receipt, the report is sent and the stored report replaced |
| R7 | a relay without an operators' group: one item in its notes chat with the text of the post, the line of part 1 in its output, and the receipt; with a group: the item, the receipt, then the post; after the relay's removal from its group, also with a notice, and while the relay waits for the owners' review: the item and no post; the operators' group options without `--relay` are refused |
| R8 | for a second report within `relayReportInterval`, the relay sends a receipt, and creates no item and no post; after the interval, a report with another reason is posted, and a report with the same reason is not |
| R9 | relays 1 and 2 of operators' group A and relay 3 of operators' group B: one post in each group, and one item in the notes chat of each relay; the post in A is by the relay at place 0 |
| R10 | the exact post text with and without each optional field; an `x.grp.relay.report` with a text of 400 characters, sent to the relays by `sendRelaysEvent` (tests/ChatTests/Groups.hs:14255-14263), is posted with its first 300; a text of 10 lines is recorded with the lines from the 8th on joined into the 8th; a command in each of the channel's name, full name, short description and welcome message, the text, and the reporter's name and full name, and a command after a code span opened in another field, is replaced with `<user command removed>`, the last line kept as the only command; the printed line has no line breaks; a code block left open in the welcome message, and in lines 2 to 8 of the text, is closed before the blank line, and the last line is the only command |
| R11 | `/suspend ‹link›` with the link of the post, in the other scheme, and with the full address of a server of `shortLinkPresetServers`: the two relays of the group reply, a relay without the group stays silent; a command from a member, from a relay member, and a command quoted in a post: no reply and no change; a channel name with a command and a `#`: the reply has `<user command removed>`, and its command line, after a blank line, is its only command |
| R13 | owners get the notice items, unread, with `chat_ts` of the group updated; subscribers get none; an owner's post is not delivered by the relay with suspended delivery, also after `/resume`; after `/resume` the next post is; a subscriber who joins while delivery is suspended gets no history; the relay's status is unchanged; a subscriber who joins after `/resume` gets the history without the posts received while suspended, nor such a post when the owner edits it after `/resume`, and the web page lacks them; while suspended, an owner's deletions of posts delivered before are delivered, without a notice to the owner, and the owner's edit and profile change are not; the owner's deletion of a post received while suspended is not delivered, during the suspension or after `/resume`; the owner's edit while suspended of a post delivered before is not applied on the relay: a subscriber who joins after `/resume` gets the earlier text in history, and the web page shows it; an owner of version 23 who updates during the suspension gets the notice item after the next post; an owner with the item gets no second one after a post |
| R14 | `/leave`: the reply, subscribers see the relay leave, a new invitation is refused; `/allow`: the next invitation is accepted; `/delete` of a current row: the reply "Leave the channel first"; of a left row with a pending `relay_removed` job: "Still leaving"; after the job: the group is deleted, and the owner adds the relay again; `/delete` from an admin that is not an owner: the reply "Only owners of the operators' group can delete a channel." and no change |
| R15 | `runRelayOperatorsGroupOption`: create makes the group and a link; the link stays after the first owner joins and after a restart; create and join with an operators' group: no change; join; join with a channel link: no group; delete as owner and as member: the group stays for the other members; delete, then join of another group; after the relay's removal from its group: join of another group, and delete |
| R16 | the command menu is in the group profile; the first member via the link becomes owner; the second member via the link is held for review, and an owner accepts it; after a restart with the owner gone, a member via the link is still held for review; an owner's change of the command menu is restored; a member who joins via a link of another group of the relay user gets the role of that link |
| R17 | Kotlin and iOS: with every relay `deliverySuspended`, the bar "All relays suspended", its expanded text and "can't broadcast"; with one of two, "1 relays not active", the row "suspended" and posting allowed; with one suspended and one removed, "No active relays" and "can't broadcast" |
| R18 | `/notice ‹link› ‹text›`: owners get the item with the text, its markdown parsed; Kotlin and iOS: the item in a frame with the header "Only owners see it", copy in its menu and no reply; Kotlin opens the menu; iOS checks the item's properties that select the menu with copy and delete (`menu` in ChatView.swift) |
| | an unknown notice: item with `CRNUnknown`; the same item read as the known notice by a version with that tag |
| | `ProtocolTests`: encodings of the two messages, `ChatRelayNotice` with each type and an unknown one, `relayCommandP` with both link schemes and with a notice text |

App fixtures: a core test `/public group report recorded for the apps/` writes `tests/fixtures/api/public-group-reports`
with the responses to `/_get public group report` and `/_report public group`, the events `publicGroupReportUpdated`
and `groupRelayUpdated`, and the items of `RGERelayNotice`; `PublicGroupReportTest.kt` and
`PublicGroupReportTests.swift` replay them.

## 8. Order of work

The work is one pull request, with this plan; each commit after the first is testable alone.

Commit 0 has the types, the schema and the stubs:
- the two messages, `ChatRelayNotice`, `RGERelayNotice` with its texts;
- the fields of `GroupInfo` and `GroupRelay`, read from the database;
- `PublicGroupReport`;
- the two commands of the apps, refused with "not supported" until their commit;
- their response and the event, without CLI output until their commit, in the undocumented lists of the API docs;
- the migration of section 5;
- the type `RelayOperatorsGroupOption`;
- the types of `Simplex.Chat.Bot.ManagedGroup`;
- these functions of section 1 with their signatures, refused with "not supported" or doing nothing until their commit:
  - `runRelayOperatorsGroupOption`;
  - `relayChatHooks`, `runRelayOperatorsCommands`;
  - `setRelayDeliverySuspended`, `sendRelayNotice`;
  - `sendPublicGroupReport`, `getPublicGroupReport`;
  - `recordPublicGroupReport`, `postPublicGroupReport`, `getRelayOperatorsGroup`;
  - `createManagedGroup`, `managedGroupEvent`, `runManagedGroup`;
  - `managedGroupAcceptance`, accepting with the link's role, as without the hook.

The store service is unchanged until commit 2.

| # | Commit | Rules |
|---|---|---|
| 1 | `core: reports to chat relays`: version 24, the config fields of reports, the report message, the receipts, the subscriber's commands and event, the writing of `public_group_reported_at`, the notes chat item and the printed line, protocol documents | R3 to R8 |
| 2 | `core: managed group of bots`: `Simplex.Chat.Bot.ManagedGroup`, the store service's group on it | the store service's suites |
| 3 | `core: operators' group of a chat relay`: the options, `relayChatHooks`, `runRelayOperatorsCommands` on the managed group, `docs/CHAT-RELAY.md` | R15, R16 |
| 4 | `core: reports posted to the operators' group`: the post, its order across relays | R9, R10 |
| 5 | `core: commands of chat relay operators`: `RelayCommand`, the suspension flag, `setRelayDeliverySuspended`, `x.grp.relay.notice`, the commands in the operators' group, the replies | R11, R13, R14, R18 |
| 6 | `android, desktop: report channel to operators`, with the user guide | R1, R2, R4 to R6, R13, R17 |
| 7 | `ios: report channel to operators` | R1, R2, R4 to R6, R13, R17 |

What ships first:
- the core commits go into one release;
- this pull request is merged after #8669,
  "core, android, desktop, ios: bot commands that a tap puts in the message box",
  which adds the flag `edit` of commands in markdown.
