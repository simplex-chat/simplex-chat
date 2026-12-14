# API Types

This file is generated automatically.

- [ACIReaction](#acireaction)
- [AChat](#achat)
- [AChatItem](#achatitem)
- [AChatItemUpdate](#achatitemupdate)
- [AddRelayResult](#addrelayresult)
- [AddressSettings](#addresssettings)
- [AgentCryptoError](#agentcryptoerror)
- [AgentErrorType](#agenterrortype)
- [AgentServiceError](#agentserviceerror)
- [AppVersionRange](#appversionrange)
- [AutoAccept](#autoaccept)
- [BadgeInfo](#badgeinfo)
- [BadgeProof](#badgeproof)
- [BadgeRedeemError](#badgeredeemerror)
- [BadgeStatus](#badgestatus)
- [BadgeType](#badgetype)
- [BlockToken](#blocktoken)
- [BlockingInfo](#blockinginfo)
- [BlockingReason](#blockingreason)
- [BrokerErrorType](#brokererrortype)
- [BusinessChatInfo](#businesschatinfo)
- [BusinessChatType](#businesschattype)
- [CICallStatus](#cicallstatus)
- [CIContent](#cicontent)
- [CIDeleteMode](#cideletemode)
- [CIDeleted](#cideleted)
- [CIDirection](#cidirection)
- [CIFile](#cifile)
- [CIFileStatus](#cifilestatus)
- [CIForwardedFrom](#ciforwardedfrom)
- [CIGroupInvitation](#cigroupinvitation)
- [CIGroupInvitationStatus](#cigroupinvitationstatus)
- [CIMention](#cimention)
- [CIMentionMember](#cimentionmember)
- [CIMeta](#cimeta)
- [CIQuote](#ciquote)
- [CIReaction](#cireaction)
- [CIReactionCount](#cireactioncount)
- [CIStatus](#cistatus)
- [CITimed](#citimed)
- [ChainAddress](#chainaddress)
- [ChatBotCommand](#chatbotcommand)
- [ChatDeleteMode](#chatdeletemode)
- [ChatError](#chaterror)
- [ChatErrorType](#chaterrortype)
- [ChatFeature](#chatfeature)
- [ChatInfo](#chatinfo)
- [ChatItem](#chatitem)
- [ChatItemDeletion](#chatitemdeletion)
- [ChatItemInfo](#chatiteminfo)
- [ChatItemVersion](#chatitemversion)
- [ChatLayout](#chatlayout)
- [ChatListQuery](#chatlistquery)
- [ChatPagination](#chatpagination)
- [ChatPeerType](#chatpeertype)
- [ChatRef](#chatref)
- [ChatSettings](#chatsettings)
- [ChatStats](#chatstats)
- [ChatType](#chattype)
- [ChatWallpaper](#chatwallpaper)
- [ChatWallpaperScale](#chatwallpaperscale)
- [ClientNotice](#clientnotice)
- [CodeState](#codestate)
- [Color](#color)
- [CommandError](#commanderror)
- [CommandErrorType](#commanderrortype)
- [CommentsGroupPreference](#commentsgrouppreference)
- [ComposedMessage](#composedmessage)
- [ConditionsAcceptance](#conditionsacceptance)
- [ConnStatus](#connstatus)
- [ConnType](#conntype)
- [Connection](#connection)
- [ConnectionEntity](#connectionentity)
- [ConnectionErrorType](#connectionerrortype)
- [ConnectionMode](#connectionmode)
- [ConnectionPlan](#connectionplan)
- [ConnectionStats](#connectionstats)
- [Contact](#contact)
- [ContactAddressPlan](#contactaddressplan)
- [ContactShortLinkData](#contactshortlinkdata)
- [ContactStatus](#contactstatus)
- [ContactUserPref](#contactuserpref)
- [ContactUserPreference](#contactuserpreference)
- [ContactUserPreferences](#contactuserpreferences)
- [CreatedConnLink](#createdconnlink)
- [CryptoFile](#cryptofile)
- [CryptoFileArgs](#cryptofileargs)
- [CtrlAppInfo](#ctrlappinfo)
- [DomainVerification](#domainverification)
- [DroppedMsg](#droppedmsg)
- [E2EInfo](#e2einfo)
- [ErrorType](#errortype)
- [FeatureAllowed](#featureallowed)
- [FileDescr](#filedescr)
- [FileError](#fileerror)
- [FileErrorType](#fileerrortype)
- [FileInvitation](#fileinvitation)
- [FileProhibited](#fileprohibited)
- [FileProtocol](#fileprotocol)
- [FileStatus](#filestatus)
- [FileTransferMeta](#filetransfermeta)
- [FileType](#filetype)
- [Format](#format)
- [FormattedText](#formattedtext)
- [FullGroupPreferences](#fullgrouppreferences)
- [FullPreferences](#fullpreferences)
- [Group](#group)
- [GroupChatScope](#groupchatscope)
- [GroupChatScopeInfo](#groupchatscopeinfo)
- [GroupDirectInvitation](#groupdirectinvitation)
- [GroupFeature](#groupfeature)
- [GroupFeatureEnabled](#groupfeatureenabled)
- [GroupInfo](#groupinfo)
- [GroupLink](#grouplink)
- [GroupLinkOwner](#grouplinkowner)
- [GroupLinkPlan](#grouplinkplan)
- [GroupMember](#groupmember)
- [GroupMemberAdmission](#groupmemberadmission)
- [GroupMemberCategory](#groupmembercategory)
- [GroupMemberRef](#groupmemberref)
- [GroupMemberRole](#groupmemberrole)
- [GroupMemberSettings](#groupmembersettings)
- [GroupMemberStatus](#groupmemberstatus)
- [GroupOwnerContact](#groupownercontact)
- [GroupPreference](#grouppreference)
- [GroupPreferences](#grouppreferences)
- [GroupProfile](#groupprofile)
- [GroupRelay](#grouprelay)
- [GroupShortLinkData](#groupshortlinkdata)
- [GroupShortLinkInfo](#groupshortlinkinfo)
- [GroupSndStatus](#groupsndstatus)
- [GroupSummary](#groupsummary)
- [GroupSupportChat](#groupsupportchat)
- [GroupType](#grouptype)
- [HandshakeError](#handshakeerror)
- [HostMode](#hostmode)
- [InlineFileMode](#inlinefilemode)
- [InvitationLinkPlan](#invitationlinkplan)
- [InvitedBy](#invitedby)
- [KeepAliveOpts](#keepaliveopts)
- [LinkContent](#linkcontent)
- [LinkNotice](#linknotice)
- [LinkOwnerSig](#linkownersig)
- [LinkPreview](#linkpreview)
- [ListEntry](#listentry)
- [LocalBadge](#localbadge)
- [LocalProfile](#localprofile)
- [MarkdownBlock](#markdownblock)
- [MemberCriteria](#membercriteria)
- [MemberDeliveryStatus](#memberdeliverystatus)
- [MsgChatLink](#msgchatlink)
- [MsgContent](#msgcontent)
- [MsgContentTag](#msgcontenttag)
- [MsgDecryptError](#msgdecrypterror)
- [MsgDirection](#msgdirection)
- [MsgErrorType](#msgerrortype)
- [MsgFilter](#msgfilter)
- [MsgReaction](#msgreaction)
- [MsgReceiptStatus](#msgreceiptstatus)
- [MsgSigStatus](#msgsigstatus)
- [MsgVerified](#msgverified)
- [NameChange](#namechange)
- [NameErrorType](#nameerrortype)
- [NameOrderError](#nameordererror)
- [NamePrice](#nameprice)
- [NameWarning](#namewarning)
- [NavigationInfo](#navigationinfo)
- [NetworkConfig](#networkconfig)
- [NetworkError](#networkerror)
- [NetworkTimeout](#networktimeout)
- [NewUser](#newuser)
- [NoteFolder](#notefolder)
- [OperatorTag](#operatortag)
- [OwnerVerification](#ownerverification)
- [PaginationByTime](#paginationbytime)
- [PendingContactConnection](#pendingcontactconnection)
- [PlanResolveMode](#planresolvemode)
- [PrefEnabled](#prefenabled)
- [Preferences](#preferences)
- [PreparedContact](#preparedcontact)
- [PreparedGroup](#preparedgroup)
- [Profile](#profile)
- [ProxyClientError](#proxyclienterror)
- [ProxyError](#proxyerror)
- [PublicGroupAccess](#publicgroupaccess)
- [PublicGroupData](#publicgroupdata)
- [PublicGroupProfile](#publicgroupprofile)
- [QueueStatus](#queuestatus)
- [RCErrorType](#rcerrortype)
- [RatchetSyncState](#ratchetsyncstate)
- [RcvConnEvent](#rcvconnevent)
- [RcvDirectEvent](#rcvdirectevent)
- [RcvFileDescr](#rcvfiledescr)
- [RcvFileStatus](#rcvfilestatus)
- [RcvFileTransfer](#rcvfiletransfer)
- [RcvGroupEvent](#rcvgroupevent)
- [RcvMsgError](#rcvmsgerror)
- [RcvQueueInfo](#rcvqueueinfo)
- [RcvSwitchStatus](#rcvswitchstatus)
- [RelayCapabilities](#relaycapabilities)
- [RelayConnectionResult](#relayconnectionresult)
- [RelayProfile](#relayprofile)
- [RelayStatus](#relaystatus)
- [RemoteCtrlInfo](#remotectrlinfo)
- [RemoteCtrlSessionState](#remotectrlsessionstate)
- [RemoteCtrlStopReason](#remotectrlstopreason)
- [ReportReason](#reportreason)
- [RoleGroupPreference](#rolegrouppreference)
- [SMPAgentError](#smpagenterror)
- [SMPProxyFallback](#smpproxyfallback)
- [SMPProxyMode](#smpproxymode)
- [SMPWebPortServers](#smpwebportservers)
- [SecurityCode](#securitycode)
- [SegmentRange](#segmentrange)
- [ServerOperator](#serveroperator)
- [ServerRoles](#serverroles)
- [ServerRolesOverride](#serverrolesoverride)
- [SimplePreference](#simplepreference)
- [SimplexDomain](#simplexdomain)
- [SimplexDomainClaim](#simplexdomainclaim)
- [SimplexDomainError](#simplexdomainerror)
- [SimplexDomainProof](#simplexdomainproof)
- [SimplexLinkType](#simplexlinktype)
- [SimplexNameInfo](#simplexnameinfo)
- [SimplexNameType](#simplexnametype)
- [SimplexTLD](#simplextld)
- [SndCIStatusProgress](#sndcistatusprogress)
- [SndConnEvent](#sndconnevent)
- [SndError](#snderror)
- [SndFileTransfer](#sndfiletransfer)
- [SndGroupEvent](#sndgroupevent)
- [SndQueueInfo](#sndqueueinfo)
- [SndSwitchStatus](#sndswitchstatus)
- [SocksMode](#socksmode)
- [SrvError](#srverror)
- [StoreError](#storeerror)
- [StoreServiceErrorCode](#storeserviceerrorcode)
- [SubscriptionStatus](#subscriptionstatus)
- [SupportGroupPreference](#supportgrouppreference)
- [SwitchPhase](#switchphase)
- [TableAlign](#tablealign)
- [TimedMessagesGroupPreference](#timedmessagesgrouppreference)
- [TimedMessagesPreference](#timedmessagespreference)
- [TokenChain](#tokenchain)
- [TransportError](#transporterror)
- [TransportSessionMode](#transportsessionmode)
- [UIColorMode](#uicolormode)
- [UIColors](#uicolors)
- [UIThemeEntityOverride](#uithemeentityoverride)
- [UIThemeEntityOverrides](#uithemeentityoverrides)
- [UpdatedMessage](#updatedmessage)
- [User](#user)
- [UserChatRelay](#userchatrelay)
- [UserContact](#usercontact)
- [UserContactLink](#usercontactlink)
- [UserContactRequest](#usercontactrequest)
- [UserContactRequestRef](#usercontactrequestref)
- [UserInfo](#userinfo)
- [UserOperatorServers](#useroperatorservers)
- [UserProfileUpdateSummary](#userprofileupdatesummary)
- [UserPwdHash](#userpwdhash)
- [UserServer](#userserver)
- [VersionRange](#versionrange)
- [XFTPErrorType](#xftperrortype)
- [XFTPRcvFile](#xftprcvfile)
- [XFTPSndFile](#xftpsndfile)


---

## ACIReaction

**Record type**:
- chatInfo: [ChatInfo](#chatinfo)
- chatReaction: [CIReaction](#cireaction)


---

## AChat

**Record type**:
- chatInfo: [ChatInfo](#chatinfo)
- chatItems: [[ChatItem](#chatitem)]
- chatStats: [ChatStats](#chatstats)


---

## AChatItem

**Record type**:
- chatInfo: [ChatInfo](#chatinfo)
- chatItem: [ChatItem](#chatitem)


---

## AChatItemUpdate

Updated message, with the message before the update.

**Record type**:
- chatInfo: [ChatInfo](#chatinfo)
- chatItem: [ChatItem](#chatitem)
- prevChatItem: [ChatItem](#chatitem)


---

## AddRelayResult

**Record type**:
- relay: [UserChatRelay](#userchatrelay)
- relayError: [ChatError](#chaterror)?


---

## AddressSettings

**Record type**:
- businessAddress: bool
- autoAccept: [AutoAccept](#autoaccept)?
- chatLayout: [ChatLayout](#chatlayout)?
- autoReply: [MsgContent](#msgcontent)?


---

## AgentCryptoError

**Discriminated union type**:

DECRYPT_AES:
- type: "DECRYPT_AES"

DECRYPT_CB:
- type: "DECRYPT_CB"

RATCHET_HEADER:
- type: "RATCHET_HEADER"

RATCHET_SYNC:
- type: "RATCHET_SYNC"


---

## AgentErrorType

**Discriminated union type**:

CMD:
- type: "CMD"
- cmdErr: [CommandErrorType](#commanderrortype)
- errContext: string

CONN:
- type: "CONN"
- connErr: [ConnectionErrorType](#connectionerrortype)
- errContext: string

NO_USER:
- type: "NO_USER"

SMP:
- type: "SMP"
- serverAddress: string
- smpErr: [ErrorType](#errortype)

NTF:
- type: "NTF"
- serverAddress: string
- ntfErr: [ErrorType](#errortype)

XFTP:
- type: "XFTP"
- serverAddress: string
- xftpErr: [XFTPErrorType](#xftperrortype)

FILE:
- type: "FILE"
- fileErr: [FileErrorType](#fileerrortype)

NO_NAME_SERVERS:
- type: "NO_NAME_SERVERS"

PROXY:
- type: "PROXY"
- proxyServer: string
- relayServer: string
- proxyErr: [ProxyClientError](#proxyclienterror)

RCP:
- type: "RCP"
- rcpErr: [RCErrorType](#rcerrortype)

BROKER:
- type: "BROKER"
- brokerAddress: string
- brokerErr: [BrokerErrorType](#brokererrortype)

AGENT:
- type: "AGENT"
- agentErr: [SMPAgentError](#smpagenterror)

NOTICE:
- type: "NOTICE"
- server: string
- preset: bool
- expiresAt: UTCTime?

INTERNAL:
- type: "INTERNAL"
- internalErr: string

CRITICAL:
- type: "CRITICAL"
- offerRestart: bool
- criticalErr: string

INACTIVE:
- type: "INACTIVE"


---

## AgentServiceError

**Discriminated union type**:

Rejected:
- type: "rejected"
- rejectReason: string

Timeout:
- type: "timeout"

NoPendingRequest:
- type: "noPendingRequest"

NotDRAddress:
- type: "notDRAddress"

BadSignature:
- type: "badSignature"


---

## AppVersionRange

Remote controller app version range (min and max as version strings).

**Record type**:
- minVersion: string
- maxVersion: string


---

## AutoAccept

**Record type**:
- acceptIncognito: bool


---

## BadgeInfo

**Record type**:
- badgeType: [BadgeType](#badgetype)
- badgeExpiry: UTCTime
- badgeExtra: string


---

## BadgeProof

**Record type**:
- badgeKeyIdx: int
- presHeader: string
- proof: string
- badgeInfo: [BadgeInfo](#badgeinfo)


---

## BadgeRedeemError

**Discriminated union type**:

InvalidCode:
- type: "invalidCode"

InvalidReceipt:
- type: "invalidReceipt"

ServiceNotConfigured:
- type: "serviceNotConfigured"

BadgeActive:
- type: "badgeActive"

StorePurchaseOpen:
- type: "storePurchaseOpen"

ServiceError:
- type: "serviceError"
- serviceError: [StoreServiceErrorCode](#storeserviceerrorcode)

InvalidResponse:
- type: "invalidResponse"
- message: string

UnknownKeyIndex:
- type: "unknownKeyIndex"

CredentialNotVerified:
- type: "credentialNotVerified"


---

## BadgeStatus

**Enum type**:
- "active"
- "expired"
- "expiredOld"
- "failed"
- "unknownKey"


---

## BadgeType

**Enum type**:
- "supporter"
- "legend"
- "investor"


---

## BlockToken

**Discriminated union type**:

LineBreak:
- type: "lineBreak"

SoftBreak:
- type: "softBreak"

HardBreak:
- type: "hardBreak"

ParagraphBreak:
- type: "paragraphBreak"
- lineBreaks: int

Indent:
- type: "indent"

HeadingMark:
- type: "headingMark"
- level: int

HeadingClose:
- type: "headingClose"

HeadingUnderline:
- type: "headingUnderline"
- level: int

ListMark:
- type: "listMark"
- number: string?

QuoteMark:
- type: "quoteMark"

FenceMark:
- type: "fenceMark"
- language: string?

RowMark:
- type: "rowMark"

CellMark:
- type: "cellMark"

DelimiterRow:
- type: "delimiterRow"
- columns: [[TableAlign](#tablealign)]

RuleMark:
- type: "ruleMark"


---

## BlockingInfo

**Record type**:
- reason: [BlockingReason](#blockingreason)
- notice: [ClientNotice](#clientnotice)?


---

## BlockingReason

**Enum type**:
- "spam"
- "content"


---

## BrokerErrorType

**Discriminated union type**:

RESPONSE:
- type: "RESPONSE"
- respErr: string

UNEXPECTED:
- type: "UNEXPECTED"
- respErr: string

NETWORK:
- type: "NETWORK"
- networkError: [NetworkError](#networkerror)

HOST:
- type: "HOST"

NO_SERVICE:
- type: "NO_SERVICE"

TRANSPORT:
- type: "TRANSPORT"
- transportErr: [TransportError](#transporterror)

TIMEOUT:
- type: "TIMEOUT"


---

## BusinessChatInfo

**Record type**:
- chatType: [BusinessChatType](#businesschattype)
- businessId: string
- customerId: string
- businessDomain: [SimplexDomainClaim](#simplexdomainclaim)?


---

## BusinessChatType

**Enum type**:
- "business"
- "customer"


---

## CICallStatus

**Enum type**:
- "pending"
- "missed"
- "rejected"
- "accepted"
- "negotiated"
- "progress"
- "ended"
- "error"


---

## CIContent

**Discriminated union type**:

SndMsgContent:
- type: "sndMsgContent"
- msgContent: [MsgContent](#msgcontent)

RcvMsgContent:
- type: "rcvMsgContent"
- msgContent: [MsgContent](#msgcontent)

SndDeleted:
- type: "sndDeleted"
- deleteMode: [CIDeleteMode](#cideletemode)

RcvDeleted:
- type: "rcvDeleted"
- deleteMode: [CIDeleteMode](#cideletemode)

SndCall:
- type: "sndCall"
- status: [CICallStatus](#cicallstatus)
- duration: int

RcvCall:
- type: "rcvCall"
- status: [CICallStatus](#cicallstatus)
- duration: int

RcvIntegrityError:
- type: "rcvIntegrityError"
- msgError: [MsgErrorType](#msgerrortype)

RcvDecryptionError:
- type: "rcvDecryptionError"
- msgDecryptError: [MsgDecryptError](#msgdecrypterror)
- msgCount: word32

RcvMsgError:
- type: "rcvMsgError"
- rcvMsgError: [RcvMsgError](#rcvmsgerror)

RcvGroupInvitation:
- type: "rcvGroupInvitation"
- groupInvitation: [CIGroupInvitation](#cigroupinvitation)
- memberRole: [GroupMemberRole](#groupmemberrole)

SndGroupInvitation:
- type: "sndGroupInvitation"
- groupInvitation: [CIGroupInvitation](#cigroupinvitation)
- memberRole: [GroupMemberRole](#groupmemberrole)

RcvDirectEvent:
- type: "rcvDirectEvent"
- rcvDirectEvent: [RcvDirectEvent](#rcvdirectevent)

RcvGroupEvent:
- type: "rcvGroupEvent"
- rcvGroupEvent: [RcvGroupEvent](#rcvgroupevent)

SndGroupEvent:
- type: "sndGroupEvent"
- sndGroupEvent: [SndGroupEvent](#sndgroupevent)

RcvConnEvent:
- type: "rcvConnEvent"
- rcvConnEvent: [RcvConnEvent](#rcvconnevent)

SndConnEvent:
- type: "sndConnEvent"
- sndConnEvent: [SndConnEvent](#sndconnevent)

RcvChatFeature:
- type: "rcvChatFeature"
- feature: [ChatFeature](#chatfeature)
- enabled: [PrefEnabled](#prefenabled)
- param: int?

SndChatFeature:
- type: "sndChatFeature"
- feature: [ChatFeature](#chatfeature)
- enabled: [PrefEnabled](#prefenabled)
- param: int?

RcvChatPreference:
- type: "rcvChatPreference"
- feature: [ChatFeature](#chatfeature)
- allowed: [FeatureAllowed](#featureallowed)
- param: int?

SndChatPreference:
- type: "sndChatPreference"
- feature: [ChatFeature](#chatfeature)
- allowed: [FeatureAllowed](#featureallowed)
- param: int?

RcvGroupFeature:
- type: "rcvGroupFeature"
- groupFeature: [GroupFeature](#groupfeature)
- preference: [GroupPreference](#grouppreference)
- param: int?
- memberRole_: [GroupMemberRole](#groupmemberrole)?

SndGroupFeature:
- type: "sndGroupFeature"
- groupFeature: [GroupFeature](#groupfeature)
- preference: [GroupPreference](#grouppreference)
- param: int?
- memberRole_: [GroupMemberRole](#groupmemberrole)?

RcvChatFeatureRejected:
- type: "rcvChatFeatureRejected"
- feature: [ChatFeature](#chatfeature)

RcvGroupFeatureRejected:
- type: "rcvGroupFeatureRejected"
- groupFeature: [GroupFeature](#groupfeature)

SndModerated:
- type: "sndModerated"

RcvModerated:
- type: "rcvModerated"

RcvBlocked:
- type: "rcvBlocked"

SndDirectE2EEInfo:
- type: "sndDirectE2EEInfo"
- e2eeInfo: [E2EInfo](#e2einfo)

RcvDirectE2EEInfo:
- type: "rcvDirectE2EEInfo"
- e2eeInfo: [E2EInfo](#e2einfo)

SndGroupE2EEInfo:
- type: "sndGroupE2EEInfo"
- e2eeInfo: [E2EInfo](#e2einfo)

RcvGroupE2EEInfo:
- type: "rcvGroupE2EEInfo"
- e2eeInfo: [E2EInfo](#e2einfo)

ChatBanner:
- type: "chatBanner"


---

## CIDeleteMode

**Enum type**:
- "broadcast"
- "internal"
- "internalMark"
- "history"


---

## CIDeleted

**Discriminated union type**:

Deleted:
- type: "deleted"
- deletedTs: UTCTime?
- chatType: [ChatType](#chattype)

Blocked:
- type: "blocked"
- deletedTs: UTCTime?

BlockedByAdmin:
- type: "blockedByAdmin"
- deletedTs: UTCTime?

Moderated:
- type: "moderated"
- deletedTs: UTCTime?
- byGroupMember: [GroupMember](#groupmember)


---

## CIDirection

**Discriminated union type**:

DirectSnd:
- type: "directSnd"

DirectRcv:
- type: "directRcv"

GroupSnd:
- type: "groupSnd"

GroupRcv:
- type: "groupRcv"
- groupMember: [GroupMember](#groupmember)

ChannelRcv:
- type: "channelRcv"

LocalSnd:
- type: "localSnd"

LocalRcv:
- type: "localRcv"


---

## CIFile

**Record type**:
- fileId: int64
- fileName: string
- fileSize: int64
- fileSource: [CryptoFile](#cryptofile)?
- fileStatus: [CIFileStatus](#cifilestatus)
- fileProtocol: [FileProtocol](#fileprotocol)
- fileExpires: UTCTime?
- fileProhibited: [FileProhibited](#fileprohibited)?


---

## CIFileStatus

**Discriminated union type**:

SndStored:
- type: "sndStored"

SndTransfer:
- type: "sndTransfer"
- sndProgress: int64
- sndTotal: int64

SndCancelled:
- type: "sndCancelled"

SndComplete:
- type: "sndComplete"

SndError:
- type: "sndError"
- sndFileError: [FileError](#fileerror)

SndWarning:
- type: "sndWarning"
- sndFileError: [FileError](#fileerror)

RcvInvitation:
- type: "rcvInvitation"

RcvAccepted:
- type: "rcvAccepted"

RcvTransfer:
- type: "rcvTransfer"
- rcvProgress: int64
- rcvTotal: int64

RcvAborted:
- type: "rcvAborted"

RcvComplete:
- type: "rcvComplete"

RcvCancelled:
- type: "rcvCancelled"

RcvError:
- type: "rcvError"
- rcvFileError: [FileError](#fileerror)

RcvWarning:
- type: "rcvWarning"
- rcvFileError: [FileError](#fileerror)

Invalid:
- type: "invalid"
- text: string


---

## CIForwardedFrom

**Discriminated union type**:

Unknown:
- type: "unknown"

Contact:
- type: "contact"
- chatName: string
- msgDir: [MsgDirection](#msgdirection)
- contactId: int64?
- chatItemId: int64?

Group:
- type: "group"
- chatName: string
- msgDir: [MsgDirection](#msgdirection)
- groupId: int64?
- chatItemId: int64?
- memberId: string?
- sharedMsgId_: string?
- groupType: [GroupType](#grouptype)?

GroupLink:
- type: "groupLink"
- chatName: string
- msgDir: [MsgDirection](#msgdirection)
- groupLink: string
- publicGroupId: string
- memberId: string?
- sharedMsgId: string
- groupType: [GroupType](#grouptype)?


---

## CIGroupInvitation

**Record type**:
- groupId: int64
- groupMemberId: int64
- localDisplayName: string
- groupProfile: [GroupProfile](#groupprofile)
- status: [CIGroupInvitationStatus](#cigroupinvitationstatus)


---

## CIGroupInvitationStatus

**Enum type**:
- "pending"
- "accepted"
- "rejected"
- "expired"


---

## CIMention

**Record type**:
- memberId: string
- memberRef: [CIMentionMember](#cimentionmember)?


---

## CIMentionMember

**Record type**:
- groupMemberId: int64
- displayName: string
- localAlias: string?
- memberRole: [GroupMemberRole](#groupmemberrole)


---

## CIMeta

**Record type**:
- itemId: int64
- itemTs: UTCTime
- itemText: string
- itemStatus: [CIStatus](#cistatus)
- sentViaProxy: bool?
- itemSharedMsgId: string?
- itemForwarded: [CIForwardedFrom](#ciforwardedfrom)?
- itemDeleted: [CIDeleted](#cideleted)?
- itemEdited: bool
- itemTimed: [CITimed](#citimed)?
- itemLive: bool?
- userMention: bool
- hasLink: bool
- deletable: bool
- editable: bool
- forwardedByMember: int64?
- showGroupAsSender: bool
- msgVerified: [MsgVerified](#msgverified)?
- createdAt: UTCTime
- updatedAt: UTCTime


---

## CIQuote

**Record type**:
- chatDir: [CIDirection](#cidirection)?
- itemId: int64?
- sharedMsgId: string?
- sentAt: UTCTime
- content: [MsgContent](#msgcontent)
- formattedText: [[FormattedText](#formattedtext)]?
- markdownBlocks: [[MarkdownBlock](#markdownblock)]?


---

## CIReaction

**Record type**:
- chatDir: [CIDirection](#cidirection)
- chatItem: [ChatItem](#chatitem)
- sentAt: UTCTime
- reaction: [MsgReaction](#msgreaction)


---

## CIReactionCount

**Record type**:
- reaction: [MsgReaction](#msgreaction)
- userReacted: bool
- totalReacted: int


---

## CIStatus

**Discriminated union type**:

SndNew:
- type: "sndNew"

SndSent:
- type: "sndSent"
- sndProgress: [SndCIStatusProgress](#sndcistatusprogress)

SndRcvd:
- type: "sndRcvd"
- msgRcptStatus: [MsgReceiptStatus](#msgreceiptstatus)
- sndProgress: [SndCIStatusProgress](#sndcistatusprogress)

SndErrorAuth:
- type: "sndErrorAuth"

SndError:
- type: "sndError"
- agentError: [SndError](#snderror)

SndWarning:
- type: "sndWarning"
- agentError: [SndError](#snderror)

RcvNew:
- type: "rcvNew"

RcvRead:
- type: "rcvRead"

Invalid:
- type: "invalid"
- text: string


---

## CITimed

**Record type**:
- ttl: int
- deleteAt: UTCTime?


---

## ChainAddress

**Discriminated union type**:

Symbol:
- type: "symbol"
- symbol: string

Ticker:
- type: "ticker"
- ticker: string
- chainName: string?

UnknownChain:
- type: "unknownChain"
- chainId: int64

UnknownToken:
- type: "unknownToken"
- tokenChain: [TokenChain](#tokenchain)


---

## ChatBotCommand

**Discriminated union type**:

Command:
- type: "command"
- keyword: string
- label: string
- params: string?

Menu:
- type: "menu"
- label: string
- commands: [[ChatBotCommand](#chatbotcommand)]


---

## ChatDeleteMode

**Discriminated union type**:

Full:
- type: "full"
- notify: bool

Entity:
- type: "entity"
- notify: bool

Messages:
- type: "messages"

Archive:
- type: "archive"

**Syntax**:

```
full|entity|messages|archive[ notify=off]
```

```javascript
type + (type == 'messages' ? '' : type == 'archive' ? '' : (!notify ? ' notify=off' : '')) // JavaScript
```

```python
str(type) + ('' if str(type) == 'messages' else '' if str(type) == 'archive' else (' notify=off' if not notify else '')) # Python
```


---

## ChatError

**Discriminated union type**:

Error:
- type: "error"
- errorType: [ChatErrorType](#chaterrortype)

ErrorAgent:
- type: "errorAgent"
- agentError: [AgentErrorType](#agenterrortype)
- agentConnId: string
- connectionEntity_: [ConnectionEntity](#connectionentity)?

ErrorStore:
- type: "errorStore"
- storeError: [StoreError](#storeerror)


---

## ChatErrorType

**Discriminated union type**:

NoActiveUser:
- type: "noActiveUser"

NoConnectionUser:
- type: "noConnectionUser"
- agentConnId: string

NoSndFileUser:
- type: "noSndFileUser"
- agentSndFileId: string

NoRcvFileUser:
- type: "noRcvFileUser"
- agentRcvFileId: string

UserUnknown:
- type: "userUnknown"

UserExists:
- type: "userExists"
- contactName: string

ChatRelayExists:
- type: "chatRelayExists"

DifferentActiveUser:
- type: "differentActiveUser"
- commandUserId: int64
- activeUserId: int64

CantDeleteActiveUser:
- type: "cantDeleteActiveUser"
- userId: int64

CantDeleteLastUser:
- type: "cantDeleteLastUser"
- userId: int64

CantHideLastUser:
- type: "cantHideLastUser"
- userId: int64

HiddenUserAlwaysMuted:
- type: "hiddenUserAlwaysMuted"
- userId: int64

EmptyUserPassword:
- type: "emptyUserPassword"
- userId: int64

UserAlreadyHidden:
- type: "userAlreadyHidden"
- userId: int64

UserNotHidden:
- type: "userNotHidden"
- userId: int64

InvalidDisplayName:
- type: "invalidDisplayName"
- displayName: string
- validName: string

ChatNotStarted:
- type: "chatNotStarted"

ChatNotStopped:
- type: "chatNotStopped"

ChatStoreChanged:
- type: "chatStoreChanged"

InvalidConnReq:
- type: "invalidConnReq"

SimplexDomainNotReady:
- type: "simplexDomainNotReady"
- simplexDomain: [SimplexDomain](#simplexdomain)
- simplexDomainError: [SimplexDomainError](#simplexdomainerror)

NotResolvedLocally:
- type: "notResolvedLocally"

UnsupportedConnReq:
- type: "unsupportedConnReq"

ConnReqMessageProhibited:
- type: "connReqMessageProhibited"

LinkNotice:
- type: "linkNotice"
- expiresAt: UTCTime?

ContactNotReady:
- type: "contactNotReady"
- contact: [Contact](#contact)

ContactNotActive:
- type: "contactNotActive"
- contact: [Contact](#contact)

ContactDisabled:
- type: "contactDisabled"
- contact: [Contact](#contact)

ConnectionDisabled:
- type: "connectionDisabled"
- connection: [Connection](#connection)

GroupUserRole:
- type: "groupUserRole"
- groupInfo: [GroupInfo](#groupinfo)
- requiredRole: [GroupMemberRole](#groupmemberrole)

GroupMemberInitialRole:
- type: "groupMemberInitialRole"
- groupInfo: [GroupInfo](#groupinfo)
- initialRole: [GroupMemberRole](#groupmemberrole)

ContactIncognitoCantInvite:
- type: "contactIncognitoCantInvite"

GroupIncognitoCantInvite:
- type: "groupIncognitoCantInvite"

GroupContactRole:
- type: "groupContactRole"
- contactName: string

GroupDuplicateMember:
- type: "groupDuplicateMember"
- contactName: string

GroupDuplicateMemberId:
- type: "groupDuplicateMemberId"

GroupNotJoined:
- type: "groupNotJoined"
- groupInfo: [GroupInfo](#groupinfo)

GroupMemberNotActive:
- type: "groupMemberNotActive"

CantBlockMemberForSelf:
- type: "cantBlockMemberForSelf"
- groupInfo: [GroupInfo](#groupinfo)
- member: [GroupMember](#groupmember)
- setShowMessages: bool

GroupMemberUserRemoved:
- type: "groupMemberUserRemoved"

GroupMemberNotFound:
- type: "groupMemberNotFound"

GroupCantResendInvitation:
- type: "groupCantResendInvitation"
- groupInfo: [GroupInfo](#groupinfo)
- contactName: string

GroupInternal:
- type: "groupInternal"
- message: string

FileNotFound:
- type: "fileNotFound"
- message: string

FileSize:
- type: "fileSize"
- filePath: string

FileAlreadyReceiving:
- type: "fileAlreadyReceiving"
- message: string

FileCancelled:
- type: "fileCancelled"
- message: string

FileCancel:
- type: "fileCancel"
- fileId: int64
- message: string

FileAlreadyExists:
- type: "fileAlreadyExists"
- filePath: string

FileWrite:
- type: "fileWrite"
- filePath: string
- message: string

FileSend:
- type: "fileSend"
- fileId: int64
- agentError: [AgentErrorType](#agenterrortype)

FileRcvChunk:
- type: "fileRcvChunk"
- message: string

FileInternal:
- type: "fileInternal"
- message: string

FileImageType:
- type: "fileImageType"
- filePath: string

FileImageSize:
- type: "fileImageSize"
- filePath: string

FileNotReceived:
- type: "fileNotReceived"
- fileId: int64

FileNotApproved:
- type: "fileNotApproved"
- fileId: int64
- unknownServers: [string]

FallbackToSMPProhibited:
- type: "fallbackToSMPProhibited"
- fileId: int64

InlineFileProhibited:
- type: "inlineFileProhibited"
- fileId: int64

InvalidForward:
- type: "invalidForward"

InvalidChatItemUpdate:
- type: "invalidChatItemUpdate"

InvalidChatItemDelete:
- type: "invalidChatItemDelete"

HasCurrentCall:
- type: "hasCurrentCall"

NoCurrentCall:
- type: "noCurrentCall"

CallContact:
- type: "callContact"
- contactId: int64

DirectMessagesProhibited:
- type: "directMessagesProhibited"
- direction: [MsgDirection](#msgdirection)
- contact: [Contact](#contact)

AgentVersion:
- type: "agentVersion"

AgentNoSubResult:
- type: "agentNoSubResult"
- agentConnId: string

CommandError:
- type: "commandError"
- message: string

BadgeRedeemError:
- type: "badgeRedeemError"
- badgeRedeemError: [BadgeRedeemError](#badgeredeemerror)

NameOrderError:
- type: "nameOrderError"
- nameOrderError: [NameOrderError](#nameordererror)

AgentCommandError:
- type: "agentCommandError"
- message: string

InvalidFileDescription:
- type: "invalidFileDescription"
- message: string

ConnectionIncognitoChangeProhibited:
- type: "connectionIncognitoChangeProhibited"

ConnectionUserChangeProhibited:
- type: "connectionUserChangeProhibited"

PeerChatVRangeIncompatible:
- type: "peerChatVRangeIncompatible"

RelayTestError:
- type: "relayTestError"
- message: string

InternalError:
- type: "internalError"
- message: string

Exception:
- type: "exception"
- message: string


---

## ChatFeature

**Enum type**:
- "timedMessages"
- "fullDelete"
- "reactions"
- "voice"
- "files"
- "calls"
- "sessions"


---

## ChatInfo

**Discriminated union type**:

Direct:
- type: "direct"
- contact: [Contact](#contact)

Group:
- type: "group"
- groupInfo: [GroupInfo](#groupinfo)
- groupChatScope: [GroupChatScopeInfo](#groupchatscopeinfo)?

Local:
- type: "local"
- noteFolder: [NoteFolder](#notefolder)

ContactRequest:
- type: "contactRequest"
- contactRequest: [UserContactRequest](#usercontactrequest)

ContactConnection:
- type: "contactConnection"
- contactConnection: [PendingContactConnection](#pendingcontactconnection)


---

## ChatItem

**Record type**:
- chatDir: [CIDirection](#cidirection)
- meta: [CIMeta](#cimeta)
- content: [CIContent](#cicontent)
- mentions: {string : [CIMention](#cimention)}
- formattedText: [[FormattedText](#formattedtext)]?
- markdownBlocks: [[MarkdownBlock](#markdownblock)]?
- quotedItem: [CIQuote](#ciquote)?
- reactions: [[CIReactionCount](#cireactioncount)]
- file: [CIFile](#cifile)?


---

## ChatItemDeletion

Message deletion result.

**Record type**:
- deletedChatItem: [AChatItem](#achatitem)
- toChatItem: [AChatItem](#achatitem)?


---

## ChatItemInfo

**Record type**:
- itemVersions: [[ChatItemVersion](#chatitemversion)]
- memberDeliveryStatuses: [[MemberDeliveryStatus](#memberdeliverystatus)]?
- forwardedFromChatItem: [AChatItem](#achatitem)?
- fileXftpServers: [string]


---

## ChatItemVersion

**Record type**:
- chatItemVersionId: int64
- msgContent: [MsgContent](#msgcontent)
- formattedText: [[FormattedText](#formattedtext)]?
- markdownBlocks: [[MarkdownBlock](#markdownblock)]?
- itemVersionTs: UTCTime
- createdAt: UTCTime


---

## ChatLayout

**Enum type**:
- "classic"
- "terminal"


---

## ChatListQuery

**Discriminated union type**:

Filters:
- type: "filters"
- favorite: bool
- unread: bool

Search:
- type: "search"
- search: string


---

## ChatPagination

**Discriminated union type**:

Last:
- type: "last"
- count: int

After:
- type: "after"
- chatItemId: int64
- count: int

Before:
- type: "before"
- chatItemId: int64
- count: int

Around:
- type: "around"
- chatItemId: int64
- count: int

Initial:
- type: "initial"
- count: int

**Syntax**:

```
count=<count>|after=<chatItemId> count=<count>|before=<chatItemId> count=<count>|around=<chatItemId> count=<count>|initial=<count>
```

```javascript
type == 'last' ? 'count=' + count : type == 'after' ? 'after=' + chatItemId + ' count=' + count : type == 'before' ? 'before=' + chatItemId + ' count=' + count : type == 'around' ? 'around=' + chatItemId + ' count=' + count : 'initial=' + count // JavaScript
```

```python
'count=' + str(count) if str(type) == 'last' else 'after=' + str(chatItemId) + ' count=' + str(count) if str(type) == 'after' else 'before=' + str(chatItemId) + ' count=' + str(count) if str(type) == 'before' else 'around=' + str(chatItemId) + ' count=' + str(count) if str(type) == 'around' else 'initial=' + str(count) # Python
```


---

## ChatPeerType

**Enum type**:
- "human"
- "bot"
- "business"
- "agent"


---

## ChatRef

Used in API commands. Chat scope can only be passed with groups.

**Record type**:
- chatType: [ChatType](#chattype)
- chatId: int64
- chatScope: [GroupChatScope](#groupchatscope)?

**Syntax**:

```
<str(chatType)><chatId>[<str(chatScope)>]
```

```javascript
ChatType.cmdString(chatType) + chatId + (chatScope ? GroupChatScope.cmdString(chatScope) : '') // JavaScript
```

```python
ChatType_cmd_string(chatType) + str(chatId) + ((GroupChatScope_cmd_string(chatScope)) if chatScope is not None else '') # Python
```


---

## ChatSettings

**Record type**:
- enableNtfs: [MsgFilter](#msgfilter)
- sendRcpts: bool?
- favorite: bool


---

## ChatStats

**Record type**:
- unreadCount: int
- unreadMentions: int
- reportsCount: int
- minUnreadItemId: int64
- unreadChat: bool


---

## ChatType

**Enum type**:
- "direct"
- "group"
- "local"

**Syntax**:

```
@|#|*|
```

```javascript
self == 'direct' ? '@' : self == 'group' ? '#' : self == 'local' ? '*' : '' // JavaScript
```

```python
'@' if str(self) == 'direct' else '#' if str(self) == 'group' else '*' if str(self) == 'local' else '' # Python
```


---

## ChatWallpaper

**Record type**:
- preset: string?
- imageFile: string?
- background: string?
- tint: string?
- scaleType: [ChatWallpaperScale](#chatwallpaperscale)?
- scale: double?


---

## ChatWallpaperScale

**Enum type**:
- "fill"
- "fit"
- "repeat"


---

## ClientNotice

**Record type**:
- ttl: int64?


---

## CodeState

**Enum type**:
- "unused"
- "reserved"
- "used"
- "revoked"
- "expired"
- "unpaid"


---

## Color

**Enum type**:
- "black"
- "red"
- "green"
- "yellow"
- "blue"
- "magenta"
- "cyan"
- "white"


---

## CommandError

**Discriminated union type**:

UNKNOWN:
- type: "UNKNOWN"

SYNTAX:
- type: "SYNTAX"

PROHIBITED:
- type: "PROHIBITED"

NO_AUTH:
- type: "NO_AUTH"

HAS_AUTH:
- type: "HAS_AUTH"

NO_ENTITY:
- type: "NO_ENTITY"


---

## CommandErrorType

**Discriminated union type**:

PROHIBITED:
- type: "PROHIBITED"

SYNTAX:
- type: "SYNTAX"

NO_CONN:
- type: "NO_CONN"

SIZE:
- type: "SIZE"

LARGE:
- type: "LARGE"


---

## CommentsGroupPreference

**Record type**:
- enable: [GroupFeatureEnabled](#groupfeatureenabled)
- duration: int?


---

## ComposedMessage

**Record type**:
- fileSource: [CryptoFile](#cryptofile)?
- quotedItemId: int64?
- msgContent: [MsgContent](#msgcontent)
- mentions: {string : int64}


---

## ConditionsAcceptance

**Discriminated union type**:

Accepted:
- type: "accepted"
- acceptedAt: UTCTime?
- autoAccepted: bool

Required:
- type: "required"
- deadline: UTCTime?


---

## ConnStatus

**Discriminated union type**:

New:
- type: "new"

Prepared:
- type: "prepared"

Joined:
- type: "joined"

Requested:
- type: "requested"

Accepted:
- type: "accepted"

SndReady:
- type: "sndReady"

Ready:
- type: "ready"

Deleted:
- type: "deleted"

Failed:
- type: "failed"
- connError: string


---

## ConnType

**Enum type**:
- "contact"
- "member"
- "user_contact"


---

## Connection

**Record type**:
- connId: int64
- agentConnId: string
- connChatVersion: int
- peerChatVRange: [VersionRange](#versionrange)
- connLevel: int
- viaContact: int64?
- viaUserContactLink: int64?
- viaGroupLink: bool
- groupLinkId: string?
- xContactId: string?
- customUserProfileId: int64?
- connType: [ConnType](#conntype)
- connStatus: [ConnStatus](#connstatus)
- contactConnInitiated: bool
- localAlias: string
- entityId: int64?
- connectionCode: [SecurityCode](#securitycode)?
- pqSupport: bool
- pqEncryption: bool
- pqSndEnabled: bool?
- pqRcvEnabled: bool?
- authErrCounter: int
- quotaErrCounter: int
- createdAt: UTCTime


---

## ConnectionEntity

**Discriminated union type**:

RcvDirectMsgConnection:
- type: "rcvDirectMsgConnection"
- entityConnection: [Connection](#connection)
- contact: [Contact](#contact)?

RcvGroupMsgConnection:
- type: "rcvGroupMsgConnection"
- entityConnection: [Connection](#connection)
- groupInfo: [GroupInfo](#groupinfo)
- groupMember: [GroupMember](#groupmember)

UserContactConnection:
- type: "userContactConnection"
- entityConnection: [Connection](#connection)
- userContact: [UserContact](#usercontact)


---

## ConnectionErrorType

**Discriminated union type**:

NOT_FOUND:
- type: "NOT_FOUND"

DUPLICATE:
- type: "DUPLICATE"

SIMPLEX:
- type: "SIMPLEX"

NOT_ACCEPTED:
- type: "NOT_ACCEPTED"

NOT_AVAILABLE:
- type: "NOT_AVAILABLE"


---

## ConnectionMode

**Enum type**:
- "inv"
- "con"


---

## ConnectionPlan

**Discriminated union type**:

InvitationLink:
- type: "invitationLink"
- invitationLinkPlan: [InvitationLinkPlan](#invitationlinkplan)

ContactAddress:
- type: "contactAddress"
- contactAddressPlan: [ContactAddressPlan](#contactaddressplan)
- nameChange: [NameChange](#namechange)?

GroupLink:
- type: "groupLink"
- groupLinkPlan: [GroupLinkPlan](#grouplinkplan)
- nameChange: [NameChange](#namechange)?

Error:
- type: "error"
- chatError: [ChatError](#chaterror)


---

## ConnectionStats

**Record type**:
- connAgentVersion: int
- rcvQueuesInfo: [[RcvQueueInfo](#rcvqueueinfo)]
- sndQueuesInfo: [[SndQueueInfo](#sndqueueinfo)]
- ratchetSyncState: [RatchetSyncState](#ratchetsyncstate)
- ratchetSyncSupported: bool
- subStatus: [SubscriptionStatus](#subscriptionstatus)?


---

## Contact

**Record type**:
- contactId: int64
- localDisplayName: string
- profile: [LocalProfile](#localprofile)
- activeConn: [Connection](#connection)?
- contactUsed: bool
- contactStatus: [ContactStatus](#contactstatus)
- chatSettings: [ChatSettings](#chatsettings)
- userPreferences: [Preferences](#preferences)
- mergedPreferences: [ContactUserPreferences](#contactuserpreferences)
- createdAt: UTCTime
- updatedAt: UTCTime
- chatTs: UTCTime?
- preparedContact: [PreparedContact](#preparedcontact)?
- contactRequestId: int64?
- contactRequest: [UserContactRequestRef](#usercontactrequestref)?
- contactGroupMemberId: int64?
- contactGrpInvSent: bool
- groupDirectInv: [GroupDirectInvitation](#groupdirectinvitation)?
- chatTags: [int64]
- chatItemTTL: int64?
- uiThemes: [UIThemeEntityOverrides](#uithemeentityoverrides)?
- chatLayout: [ChatLayout](#chatlayout)?
- chatDeleted: bool
- customData: JSONObject?


---

## ContactAddressPlan

**Discriminated union type**:

Ok:
- type: "ok"
- contactSLinkData_: [ContactShortLinkData](#contactshortlinkdata)?
- ownerVerification: [OwnerVerification](#ownerverification)?

OwnLink:
- type: "ownLink"

ConnectingConfirmReconnect:
- type: "connectingConfirmReconnect"

ConnectingProhibit:
- type: "connectingProhibit"
- contact: [Contact](#contact)

Known:
- type: "known"
- contact: [Contact](#contact)

ContactViaAddress:
- type: "contactViaAddress"
- contact: [Contact](#contact)

LinkNotice:
- type: "linkNotice"
- expiresAt: UTCTime?
- contactSLinkData_: [ContactShortLinkData](#contactshortlinkdata)?


---

## ContactShortLinkData

**Record type**:
- profile: [Profile](#profile)
- message: [MsgContent](#msgcontent)?
- business: bool
- chatLayout: [ChatLayout](#chatlayout)?
- localBadge: [LocalBadge](#localbadge)?


---

## ContactStatus

**Enum type**:
- "active"
- "deleted"
- "deletedByUser"
- "rejected"


---

## ContactUserPref

**Discriminated union type**:

Contact:
- type: "contact"
- preference: [SimplePreference](#simplepreference)

User:
- type: "user"
- preference: [SimplePreference](#simplepreference)


---

## ContactUserPreference

**Record type**:
- enabled: [PrefEnabled](#prefenabled)
- userPreference: [ContactUserPref](#contactuserpref)
- contactPreference: [SimplePreference](#simplepreference)


---

## ContactUserPreferences

**Record type**:
- timedMessages: [ContactUserPreference](#contactuserpreference)
- fullDelete: [ContactUserPreference](#contactuserpreference)
- reactions: [ContactUserPreference](#contactuserpreference)
- voice: [ContactUserPreference](#contactuserpreference)
- files: [ContactUserPreference](#contactuserpreference)
- calls: [ContactUserPreference](#contactuserpreference)
- sessions: [ContactUserPreference](#contactuserpreference)
- commands: [[ChatBotCommand](#chatbotcommand)]?


---

## CreatedConnLink

**Record type**:
- connFullLink: string
- connShortLink: string?

**Syntax**:

```
<connFullLink>[ <connShortLink>]
```

```javascript
connFullLink + (connShortLink ? ' ' + connShortLink : '') // JavaScript
```

```python
connFullLink + ((' ' + connShortLink) if connShortLink is not None else '') # Python
```


---

## CryptoFile

**Record type**:
- filePath: string
- cryptoArgs: [CryptoFileArgs](#cryptofileargs)?


---

## CryptoFileArgs

**Record type**:
- fileKey: string
- fileNonce: string


---

## CtrlAppInfo

Remote controller application info.

**Record type**:
- appVersionRange: [AppVersionRange](#appversionrange)
- deviceName: string
- compression: bool


---

## DomainVerification

**Enum type**:
- "failed"
- "verified"
- "moved"


---

## DroppedMsg

**Record type**:
- brokerTs: UTCTime
- attempts: int


---

## E2EInfo

**Record type**:
- public: bool?
- pqEnabled: bool?


---

## ErrorType

**Discriminated union type**:

BLOCK:
- type: "BLOCK"

SESSION:
- type: "SESSION"

CMD:
- type: "CMD"
- cmdErr: [CommandError](#commanderror)

PROXY:
- type: "PROXY"
- proxyErr: [ProxyError](#proxyerror)

AUTH:
- type: "AUTH"

BLOCKED:
- type: "BLOCKED"
- blockInfo: [BlockingInfo](#blockinginfo)

SERVICE:
- type: "SERVICE"

CRYPTO:
- type: "CRYPTO"

QUOTA:
- type: "QUOTA"

STORE:
- type: "STORE"
- storeErr: string

NO_MSG:
- type: "NO_MSG"

LARGE_MSG:
- type: "LARGE_MSG"

EXPIRED:
- type: "EXPIRED"

INTERNAL:
- type: "INTERNAL"

NAME:
- type: "NAME"
- nameErr: [NameErrorType](#nameerrortype)

DUPLICATE_:
- type: "DUPLICATE_"


---

## FeatureAllowed

**Enum type**:
- "always"
- "yes"
- "no"


---

## FileDescr

**Record type**:
- fileDescrText: string
- fileDescrPartNo: int
- fileDescrComplete: bool


---

## FileError

**Discriminated union type**:

Auth:
- type: "auth"

Blocked:
- type: "blocked"
- server: string
- blockInfo: [BlockingInfo](#blockinginfo)

NoFile:
- type: "noFile"

Relay:
- type: "relay"
- srvError: [SrvError](#srverror)

Other:
- type: "other"
- fileError: string


---

## FileErrorType

**Discriminated union type**:

NOT_APPROVED:
- type: "NOT_APPROVED"

SIZE:
- type: "SIZE"

REDIRECT:
- type: "REDIRECT"
- redirectError: string

FILE_IO:
- type: "FILE_IO"
- fileIOError: string

NO_FILE:
- type: "NO_FILE"


---

## FileInvitation

**Record type**:
- fileName: string
- fileSize: int64
- fileDigest: string?
- fileConnReq: string?
- fileInline: [InlineFileMode](#inlinefilemode)?
- fileDescr: [FileDescr](#filedescr)?
- fileBadge: [BadgeProof](#badgeproof)?


---

## FileProhibited

**Record type**:
- maxSize: int64
- badgeStatus: [BadgeStatus](#badgestatus)?


---

## FileProtocol

**Enum type**:
- "smp"
- "xftp"
- "local"


---

## FileStatus

**Enum type**:
- "new"
- "accepted"
- "connected"
- "complete"
- "cancelled"


---

## FileTransferMeta

**Record type**:
- fileId: int64
- xftpSndFile: [XFTPSndFile](#xftpsndfile)?
- xftpRedirectFor: int64?
- fileName: string
- filePath: string
- fileSize: int64
- fileInline: [InlineFileMode](#inlinefilemode)?
- chunkSize: int64
- cancelled: bool


---

## FileType

**Enum type**:
- "normal"
- "roster"


---

## Format

The format markup is a token of block Markdown syntax; its text is the syntax. The format escape is the backslash of a backslash escape. Bold singleStar: written with single stars.

**Discriminated union type**:

Bold:
- type: "bold"
- singleStar: bool

Italic:
- type: "italic"

StrikeThrough:
- type: "strikeThrough"

Snippet:
- type: "snippet"

Secret:
- type: "secret"

Small:
- type: "small"

Colored:
- type: "colored"
- color: [Color](#color)

Uri:
- type: "uri"

HyperLink:
- type: "hyperLink"
- showText: string?
- linkUri: string

SimplexLink:
- type: "simplexLink"
- showText: string?
- linkType: [SimplexLinkType](#simplexlinktype)
- simplexUri: string
- smpHosts: [string]

SimplexName:
- type: "simplexName"
- nameInfo: [SimplexNameInfo](#simplexnameinfo)

ChainAddressLink:
- type: "chainAddressLink"
- showText: string?
- chainAddress: [ChainAddress](#chainaddress)
- shortAddress: string
- amount: string?
- walletUri: string

Command:
- type: "command"
- commandStr: string

Mention:
- type: "mention"
- memberName: string

Email:
- type: "email"

Phone:
- type: "phone"

Escape:
- type: "escape"

Markup:
- type: "markup"
- token: [BlockToken](#blocktoken)


---

## FormattedText

**Record type**:
- format: [Format](#format)?
- text: string


---

## FullGroupPreferences

**Record type**:
- timedMessages: [TimedMessagesGroupPreference](#timedmessagesgrouppreference)
- directMessages: [RoleGroupPreference](#rolegrouppreference)
- fullDelete: [GroupPreference](#grouppreference)
- reactions: [GroupPreference](#grouppreference)
- voice: [RoleGroupPreference](#rolegrouppreference)
- files: [RoleGroupPreference](#rolegrouppreference)
- simplexLinks: [RoleGroupPreference](#rolegrouppreference)
- reports: [GroupPreference](#grouppreference)
- history: [GroupPreference](#grouppreference)
- support: [SupportGroupPreference](#supportgrouppreference)
- sessions: [RoleGroupPreference](#rolegrouppreference)
- comments: [CommentsGroupPreference](#commentsgrouppreference)
- signMessages: [GroupPreference](#grouppreference)
- commands: [[ChatBotCommand](#chatbotcommand)]


---

## FullPreferences

**Record type**:
- timedMessages: [TimedMessagesPreference](#timedmessagespreference)
- fullDelete: [SimplePreference](#simplepreference)
- reactions: [SimplePreference](#simplepreference)
- voice: [SimplePreference](#simplepreference)
- files: [SimplePreference](#simplepreference)
- calls: [SimplePreference](#simplepreference)
- sessions: [SimplePreference](#simplepreference)
- commands: [[ChatBotCommand](#chatbotcommand)]


---

## Group

**Record type**:
- groupInfo: [GroupInfo](#groupinfo)
- members: [[GroupMember](#groupmember)]


---

## GroupChatScope

**Discriminated union type**:

MemberSupport:
- type: "memberSupport"
- groupMemberId_: int64?

**Syntax**:

```
(_support[:<groupMemberId_>])
```

```javascript
'(_support' + (groupMemberId_ ? ':' + groupMemberId_ : '') + ')' // JavaScript
```

```python
'(_support' + ((':' + str(groupMemberId_)) if groupMemberId_ is not None else '') + ')' # Python
```


---

## GroupChatScopeInfo

**Discriminated union type**:

MemberSupport:
- type: "memberSupport"
- groupMember_: [GroupMember](#groupmember)?


---

## GroupDirectInvitation

**Record type**:
- groupDirectInvLink: string
- fromGroupId_: int64?
- fromGroupMemberId_: int64?
- fromGroupMemberConnId_: int64?
- groupDirectInvStartedConnection: bool


---

## GroupFeature

**Enum type**:
- "timedMessages"
- "directMessages"
- "fullDelete"
- "reactions"
- "voice"
- "files"
- "simplexLinks"
- "reports"
- "history"
- "support"
- "sessions"
- "comments"
- "signMessages"


---

## GroupFeatureEnabled

**Enum type**:
- "on"
- "off"


---

## GroupInfo

**Record type**:
- groupId: int64
- useRelays: bool
- relayOwnStatus: [RelayStatus](#relaystatus)?
- localDisplayName: string
- groupProfile: [GroupProfile](#groupprofile)
- localAlias: string
- businessChat: [BusinessChatInfo](#businesschatinfo)?
- fullGroupPreferences: [FullGroupPreferences](#fullgrouppreferences)
- membership: [GroupMember](#groupmember)
- chatSettings: [ChatSettings](#chatsettings)
- createdAt: UTCTime
- updatedAt: UTCTime
- chatTs: UTCTime?
- userMemberProfileSentAt: UTCTime?
- preparedGroup: [PreparedGroup](#preparedgroup)?
- chatTags: [int64]
- chatItemTTL: int64?
- uiThemes: [UIThemeEntityOverrides](#uithemeentityoverrides)?
- customData: JSONObject?
- groupSummary: [GroupSummary](#groupsummary)
- rosterVersion: int64?
- membersRequireAttention: int
- viaGroupLinkUri: string?
- groupDomainVerified: [DomainVerification](#domainverification)?


---

## GroupLink

**Record type**:
- userContactLinkId: int64
- connLinkContact: [CreatedConnLink](#createdconnlink)
- shortLinkDataSet: bool
- shortLinkLargeDataSet: bool
- groupLinkId: string
- acceptMemberRole: [GroupMemberRole](#groupmemberrole)


---

## GroupLinkOwner

**Record type**:
- memberId: string
- memberKey: string


---

## GroupLinkPlan

**Discriminated union type**:

Ok:
- type: "ok"
- groupSLinkInfo_: [GroupShortLinkInfo](#groupshortlinkinfo)?
- groupSLinkData_: [GroupShortLinkData](#groupshortlinkdata)?
- ownerVerification: [OwnerVerification](#ownerverification)?

OwnLink:
- type: "ownLink"
- groupInfo: [GroupInfo](#groupinfo)

ConnectingConfirmReconnect:
- type: "connectingConfirmReconnect"

ConnectingProhibit:
- type: "connectingProhibit"
- groupInfo_: [GroupInfo](#groupinfo)?

Known:
- type: "known"
- groupInfo: [GroupInfo](#groupinfo)
- groupUpdated: bool
- ownerVerification: [OwnerVerification](#ownerverification)?
- linkOwners: [[GroupLinkOwner](#grouplinkowner)]

NoRelays:
- type: "noRelays"
- groupSLinkData_: [GroupShortLinkData](#groupshortlinkdata)?

UpdateRequired:
- type: "updateRequired"
- groupSLinkData_: [GroupShortLinkData](#groupshortlinkdata)?

LinkNotice:
- type: "linkNotice"
- expiresAt: UTCTime?


---

## GroupMember

**Record type**:
- groupMemberId: int64
- groupId: int64
- indexInGroup: int64
- memberId: string
- memberRole: [GroupMemberRole](#groupmemberrole)
- memberCategory: [GroupMemberCategory](#groupmembercategory)
- memberStatus: [GroupMemberStatus](#groupmemberstatus)
- memberSettings: [GroupMemberSettings](#groupmembersettings)
- blockedByAdmin: bool
- invitedBy: [InvitedBy](#invitedby)
- invitedByGroupMemberId: int64?
- localDisplayName: string
- memberProfile: [LocalProfile](#localprofile)
- memberContactId: int64?
- memberContactProfileId: int64
- activeConn: [Connection](#connection)?
- memberChatVRange: [VersionRange](#versionrange)
- createdAt: UTCTime
- updatedAt: UTCTime
- supportChat: [GroupSupportChat](#groupsupportchat)?
- memberPubKey: string?
- relayLink: string?
- memberVerifiedCode: [SecurityCode](#securitycode)?


---

## GroupMemberAdmission

**Record type**:
- review: [MemberCriteria](#membercriteria)?


---

## GroupMemberCategory

**Enum type**:
- "user"
- "invitee"
- "host"
- "pre"
- "post"


---

## GroupMemberRef

**Record type**:
- groupMemberId: int64
- profile: [Profile](#profile)


---

## GroupMemberRole

**Enum type**:
- "relay"
- "observer"
- "author"
- "member"
- "moderator"
- "admin"
- "owner"


---

## GroupMemberSettings

**Record type**:
- showMessages: bool


---

## GroupMemberStatus

**Enum type**:
- "rejected"
- "removed"
- "left"
- "deleted"
- "unknown"
- "invited"
- "pending_approval"
- "pending_review"
- "introduced"
- "intro-inv"
- "accepted"
- "announced"
- "connected"
- "complete"
- "creator"


---

## GroupOwnerContact

**Record type**:
- contactId: int64
- memberId: string

**Syntax**:

```
contact=<contactId> owner=<memberId>
```

```javascript
'contact=' + contactId + ' owner=' + memberId // JavaScript
```

```python
'contact=' + str(contactId) + ' owner=' + memberId # Python
```


---

## GroupPreference

**Record type**:
- enable: [GroupFeatureEnabled](#groupfeatureenabled)


---

## GroupPreferences

**Record type**:
- timedMessages: [TimedMessagesGroupPreference](#timedmessagesgrouppreference)?
- directMessages: [RoleGroupPreference](#rolegrouppreference)?
- fullDelete: [GroupPreference](#grouppreference)?
- reactions: [GroupPreference](#grouppreference)?
- voice: [RoleGroupPreference](#rolegrouppreference)?
- files: [RoleGroupPreference](#rolegrouppreference)?
- simplexLinks: [RoleGroupPreference](#rolegrouppreference)?
- reports: [GroupPreference](#grouppreference)?
- history: [GroupPreference](#grouppreference)?
- support: [SupportGroupPreference](#supportgrouppreference)?
- sessions: [RoleGroupPreference](#rolegrouppreference)?
- comments: [CommentsGroupPreference](#commentsgrouppreference)?
- signMessages: [GroupPreference](#grouppreference)?
- commands: [[ChatBotCommand](#chatbotcommand)]?


---

## GroupProfile

**Record type**:
- displayName: string
- fullName: string
- shortDescr: string?
- description: string?
- image: string?
- publicGroup: [PublicGroupProfile](#publicgroupprofile)?
- groupPreferences: [GroupPreferences](#grouppreferences)?
- memberAdmission: [GroupMemberAdmission](#groupmemberadmission)?
- chatLayout: [ChatLayout](#chatlayout)?


---

## GroupRelay

**Record type**:
- groupRelayId: int64
- groupMemberId: int64
- userChatRelay: [UserChatRelay](#userchatrelay)
- relayStatus: [RelayStatus](#relaystatus)
- relayLink: string?
- relayCap: [RelayCapabilities](#relaycapabilities)


---

## GroupShortLinkData

**Record type**:
- groupProfile: [GroupProfile](#groupprofile)
- publicGroupData: [PublicGroupData](#publicgroupdata)?


---

## GroupShortLinkInfo

**Record type**:
- direct: bool
- groupRelays: [string]
- publicGroupId: string?


---

## GroupSndStatus

**Discriminated union type**:

New:
- type: "new"

Forwarded:
- type: "forwarded"

Inactive:
- type: "inactive"

Sent:
- type: "sent"

Rcvd:
- type: "rcvd"
- msgRcptStatus: [MsgReceiptStatus](#msgreceiptstatus)

Error:
- type: "error"
- agentError: [SndError](#snderror)

Warning:
- type: "warning"
- agentError: [SndError](#snderror)

Invalid:
- type: "invalid"
- text: string


---

## GroupSummary

**Record type**:
- currentMembers: int64
- publicMemberCount: int64?


---

## GroupSupportChat

**Record type**:
- chatTs: UTCTime
- unread: int64
- memberAttention: int64
- mentions: int64
- lastMsgFromMemberTs: UTCTime?


---

## GroupType

**Enum type**:
- "channel"
- "group"


---

## HandshakeError

**Enum type**:
- "PARSE"
- "IDENTITY"
- "BAD_AUTH"
- "BAD_SERVICE"


---

## HostMode

**Enum type**:
- "onionViaSocks"
- "onion"
- "public"


---

## InlineFileMode

**Enum type**:
- "offer"
- "sent"


---

## InvitationLinkPlan

**Discriminated union type**:

Ok:
- type: "ok"
- contactSLinkData_: [ContactShortLinkData](#contactshortlinkdata)?
- ownerVerification: [OwnerVerification](#ownerverification)?

OwnLink:
- type: "ownLink"

Connecting:
- type: "connecting"
- contact_: [Contact](#contact)?

Known:
- type: "known"
- contact: [Contact](#contact)


---

## InvitedBy

**Discriminated union type**:

Contact:
- type: "contact"
- byContactId: int64

User:
- type: "user"

Unknown:
- type: "unknown"


---

## KeepAliveOpts

**Record type**:
- keepIdle: int
- keepIntvl: int
- keepCnt: int


---

## LinkContent

**Discriminated union type**:

Page:
- type: "page"

Image:
- type: "image"

Video:
- type: "video"
- duration: int?

Unknown:
- type: "unknown"
- tag: string
- json: JSONObject


---

## LinkNotice

The app of the removed member or deleted contact does not join or connect via the link for `ttl` seconds, rounded up to a whole hour; a notice without `ttl` does not expire. `ttl` must be positive.

**Record type**:
- ttl: int64?


---

## LinkOwnerSig

**Record type**:
- ownerId: string?
- chatBinding: string
- ownerSig: string


---

## LinkPreview

**Record type**:
- uri: string
- title: string
- description: string
- image: string
- content: [LinkContent](#linkcontent)?


---

## ListEntry

**Record type**:
- number: string?
- content: [SegmentRange](#segmentrange)
- items: [[ListEntry](#listentry)]


---

## LocalBadge

**Record type**:
- badge: [BadgeInfo](#badgeinfo)
- status: [BadgeStatus](#badgestatus)


---

## LocalProfile

**Record type**:
- profileId: int64
- displayName: string
- fullName: string
- shortDescr: string?
- description: string?
- image: string?
- contactLink: string?
- preferences: [Preferences](#preferences)?
- peerType: [ChatPeerType](#chatpeertype)?
- localBadge: [LocalBadge](#localbadge)?
- localAlias: string
- contactDomain: [SimplexDomainClaim](#simplexdomainclaim)?
- contactDomainVerified: [DomainVerification](#domainverification)?


---

## MarkdownBlock

**Discriminated union type**:

Paragraph:
- type: "paragraph"
- content: [SegmentRange](#segmentrange)

Heading:
- type: "heading"
- level: int
- content: [SegmentRange](#segmentrange)

CodeBlock:
- type: "codeBlock"
- language: string?
- content: [SegmentRange](#segmentrange)

Quote:
- type: "quote"
- content: [SegmentRange](#segmentrange)

List:
- type: "list"
- items: [[ListEntry](#listentry)]

Table:
- type: "table"
- columns: [[TableAlign](#tablealign)]
- header: [[SegmentRange](#segmentrange)]
- rows: [[[SegmentRange](#segmentrange)]]

Rule:
- type: "rule"
- mark: [SegmentRange](#segmentrange)


---

## MemberCriteria

**Enum type**:
- "all"


---

## MemberDeliveryStatus

**Record type**:
- groupMemberId: int64
- memberDeliveryStatus: [GroupSndStatus](#groupsndstatus)
- sentViaProxy: bool?


---

## MsgChatLink

Connection link sent in a message - only short links are allowed.

**Discriminated union type**:

Contact:
- type: "contact"
- connLink: string
- profile: [Profile](#profile)
- business: bool

Invitation:
- type: "invitation"
- invLink: string
- profile: [Profile](#profile)

Group:
- type: "group"
- connLink: string
- groupProfile: [GroupProfile](#groupprofile)


---

## MsgContent

**Discriminated union type**:

Text:
- type: "text"
- text: string

Link:
- type: "link"
- text: string
- preview: [LinkPreview](#linkpreview)

Image:
- type: "image"
- text: string
- image: string

Video:
- type: "video"
- text: string
- image: string
- duration: int

Voice:
- type: "voice"
- text: string
- duration: int

File:
- type: "file"
- text: string

Report:
- type: "report"
- text: string
- reason: [ReportReason](#reportreason)

Chat:
- type: "chat"
- text: string
- chatLink: [MsgChatLink](#msgchatlink)
- ownerSig: [LinkOwnerSig](#linkownersig)?

Unknown:
- type: "unknown"
- tag: string
- text: string
- json: JSONObject


---

## MsgContentTag

**Enum type**:
- "text"
- "link"
- "image"
- "video"
- "voice"
- "file"
- "report"
- "chat"


---

## MsgDecryptError

**Enum type**:
- "ratchetHeader"
- "tooManySkipped"
- "ratchetEarlier"
- "other"
- "ratchetSync"


---

## MsgDirection

**Enum type**:
- "rcv"
- "snd"


---

## MsgErrorType

**Discriminated union type**:

MsgSkipped:
- type: "msgSkipped"
- fromMsgId: int64
- toMsgId: int64

MsgBadId:
- type: "msgBadId"
- msgId: int64

MsgBadHash:
- type: "msgBadHash"

MsgDuplicate:
- type: "msgDuplicate"


---

## MsgFilter

**Enum type**:
- "none"
- "all"
- "mentions"


---

## MsgReaction

**Discriminated union type**:

Emoji:
- type: "emoji"
- emoji: string

Unknown:
- type: "unknown"
- tag: string
- json: JSONObject


---

## MsgReceiptStatus

**Enum type**:
- "ok"
- "badMsgHash"


---

## MsgSigStatus

**Enum type**:
- "verified"
- "signedNoKey"


---

## MsgVerified

**Discriminated union type**:

Signed:
- type: "signed"
- sigStatus: [MsgSigStatus](#msgsigstatus)

SigMissing:
- type: "sigMissing"


---

## NameChange

**Discriminated union type**:

Lapsed:
- type: "lapsed"
- nameWarning: [NameWarning](#namewarning)

Moved:
- type: "moved"
- knownChat: [ChatInfo](#chatinfo)


---

## NameErrorType

**Discriminated union type**:

NO_RESOLVER:
- type: "NO_RESOLVER"

NOT_FOUND:
- type: "NOT_FOUND"

RESOLVER:
- type: "RESOLVER"
- resolverErr: string


---

## NameOrderError

**Discriminated union type**:

ServiceNotConfigured:
- type: "serviceNotConfigured"

HiddenProfile:
- type: "hiddenProfile"

NameNotOrderable:
- type: "nameNotOrderable"

NoAddressLink:
- type: "noAddressLink"

InvalidCode:
- type: "invalidCode"

CodeNotUsable:
- type: "codeNotUsable"
- state: [CodeState](#codestate)

CodeNotCovering:
- type: "codeNotCovering"
- minLength: int

TermsNotCurrent:
- type: "termsNotCurrent"

DeploymentNotPinned:
- type: "deploymentNotPinned"

OrderNotDraft:
- type: "orderNotDraft"

OrderNotTaken:
- type: "orderNotTaken"

NameNotShown:
- type: "nameNotShown"

OrderNotPaidInBrowser:
- type: "orderNotPaidInBrowser"

OrderPaid:
- type: "orderPaid"

SignatureNotAsked:
- type: "signatureNotAsked"

NameCodeHoldsNoName:
- type: "nameCodeHoldsNoName"

NameOpensAnotherAddress:
- type: "nameOpensAnotherAddress"

NotPublicChannel:
- type: "notPublicChannel"

ServiceRefused:
- type: "serviceRefused"
- refusal: string
- retryAfter: int?

InvalidResponse:
- type: "invalidResponse"
- message: string


---

## NamePrice

**Record type**:
- amount: int64
- years: int


---

## NameWarning

**Discriminated union type**:

Expired:
- type: "expired"
- expiredAt: UTCTime
- graceUntil: UTCTime?

Available:
- type: "available"
- price: [NamePrice](#nameprice)

ReservedForCommunity:
- type: "reservedForCommunity"

NotRegistered:
- type: "notRegistered"


---

## NavigationInfo

**Record type**:
- afterUnread: int
- afterTotal: int


---

## NetworkConfig

**Record type**:
- socksProxy: string?
- socksMode: [SocksMode](#socksmode)
- hostMode: [HostMode](#hostmode)
- requiredHostMode: bool
- sessionMode: [TransportSessionMode](#transportsessionmode)
- smpProxyMode: [SMPProxyMode](#smpproxymode)
- smpProxyFallback: [SMPProxyFallback](#smpproxyfallback)
- smpWebPortServers: [SMPWebPortServers](#smpwebportservers)
- tcpConnectTimeout: [NetworkTimeout](#networktimeout)
- tcpTimeout: [NetworkTimeout](#networktimeout)
- tcpTimeoutPerKb: int64
- rcvConcurrency: int
- tcpKeepAlive: [KeepAliveOpts](#keepaliveopts)?
- smpPingInterval: int64
- smpPingCount: int
- logTLSErrors: bool


---

## NetworkError

**Discriminated union type**:

ConnectError:
- type: "connectError"
- connectError: string

TLSError:
- type: "tLSError"
- tlsError: string

UnknownCAError:
- type: "unknownCAError"

FailedError:
- type: "failedError"

TimeoutError:
- type: "timeoutError"

SubscribeError:
- type: "subscribeError"
- subscribeError: string


---

## NetworkTimeout

**Record type**:
- backgroundTimeout: int
- interactiveTimeout: int


---

## NewUser

**Record type**:
- profile: [Profile](#profile)?
- pastTimestamp: bool
- userChatRelay: bool
- clientService: bool


---

## NoteFolder

**Record type**:
- noteFolderId: int64
- userId: int64
- createdAt: UTCTime
- updatedAt: UTCTime
- chatTs: UTCTime
- favorite: bool
- unread: bool


---

## OperatorTag

**Enum type**:
- "simplex"
- "flux"


---

## OwnerVerification

**Discriminated union type**:

Verified:
- type: "verified"

Failed:
- type: "failed"
- reason: string


---

## PaginationByTime

**Discriminated union type**:

Last:
- type: "last"
- count: int

**Syntax**:

```
count=<count>
```

```javascript
'count=' + count // JavaScript
```

```python
'count=' + str(count) # Python
```


---

## PendingContactConnection

**Record type**:
- pccConnId: int64
- pccAgentConnId: string
- pccConnStatus: [ConnStatus](#connstatus)
- viaContactUri: bool
- viaUserContactLink: int64?
- groupLinkId: string?
- customUserProfileId: int64?
- connLinkInv: [CreatedConnLink](#createdconnlink)?
- localAlias: string
- createdAt: UTCTime
- updatedAt: UTCTime


---

## PlanResolveMode

**Enum type**:
- "allGroups"
- "unknown"
- "never"

**Syntax**:

```
 resolve=allGroups| resolve=never|
```

```javascript
self == 'allGroups' ? ' resolve=allGroups' : self == 'never' ? ' resolve=never' : '' // JavaScript
```

```python
' resolve=allGroups' if str(self) == 'allGroups' else ' resolve=never' if str(self) == 'never' else '' # Python
```


---

## PrefEnabled

**Record type**:
- forUser: bool
- forContact: bool


---

## Preferences

**Record type**:
- timedMessages: [TimedMessagesPreference](#timedmessagespreference)?
- fullDelete: [SimplePreference](#simplepreference)?
- reactions: [SimplePreference](#simplepreference)?
- voice: [SimplePreference](#simplepreference)?
- files: [SimplePreference](#simplepreference)?
- calls: [SimplePreference](#simplepreference)?
- sessions: [SimplePreference](#simplepreference)?
- commands: [[ChatBotCommand](#chatbotcommand)]?


---

## PreparedContact

**Record type**:
- connLinkToConnect: [CreatedConnLink](#createdconnlink)
- uiConnLinkType: [ConnectionMode](#connectionmode)
- welcomeSharedMsgId: string?
- requestSharedMsgId: string?


---

## PreparedGroup

**Record type**:
- connLinkToConnect: [CreatedConnLink](#createdconnlink)
- connLinkPreparedConnection: bool
- connLinkStartedConnection: bool
- welcomeSharedMsgId: string?
- requestSharedMsgId: string?


---

## Profile

**Record type**:
- displayName: string
- fullName: string
- shortDescr: string?
- description: string?
- image: string?
- contactLink: string?
- preferences: [Preferences](#preferences)?
- peerType: [ChatPeerType](#chatpeertype)?
- badge: [BadgeProof](#badgeproof)?
- contactDomain: [SimplexDomainClaim](#simplexdomainclaim)?


---

## ProxyClientError

**Discriminated union type**:

ProtocolError:
- type: "protocolError"
- protocolErr: [ErrorType](#errortype)

UnexpectedResponse:
- type: "unexpectedResponse"
- responseStr: string

ResponseError:
- type: "responseError"
- responseErr: [ErrorType](#errortype)


---

## ProxyError

**Discriminated union type**:

PROTOCOL:
- type: "PROTOCOL"
- protocolErr: [ErrorType](#errortype)

BROKER:
- type: "BROKER"
- brokerErr: [BrokerErrorType](#brokererrortype)

BASIC_AUTH:
- type: "BASIC_AUTH"

NO_SESSION:
- type: "NO_SESSION"


---

## PublicGroupAccess

**Record type**:
- groupWebPage: string?
- groupDomainClaim: [SimplexDomainClaim](#simplexdomainclaim)?
- domainWebPage: bool
- allowEmbedding: bool


---

## PublicGroupData

**Record type**:
- publicMemberCount: int64


---

## PublicGroupProfile

**Record type**:
- groupType: [GroupType](#grouptype)
- groupLink: string
- publicGroupId: string
- publicGroupAccess: [PublicGroupAccess](#publicgroupaccess)?


---

## QueueStatus

**Enum type**:
- "new"
- "confirmed"
- "secured"
- "active"
- "disabled"


---

## RCErrorType

**Discriminated union type**:

Internal:
- type: "internal"
- internalErr: string

Identity:
- type: "identity"

NoLocalAddress:
- type: "noLocalAddress"

NewController:
- type: "newController"

NotDiscovered:
- type: "notDiscovered"

TLSStartFailed:
- type: "tLSStartFailed"

Exception:
- type: "exception"
- exception: string

CtrlAuth:
- type: "ctrlAuth"

CtrlNotFound:
- type: "ctrlNotFound"

CtrlError:
- type: "ctrlError"
- ctrlErr: string

Invitation:
- type: "invitation"

Version:
- type: "version"

Encrypt:
- type: "encrypt"

Decrypt:
- type: "decrypt"

BlockSize:
- type: "blockSize"

Syntax:
- type: "syntax"
- syntaxErr: string


---

## RatchetSyncState

**Enum type**:
- "ok"
- "allowed"
- "required"
- "started"
- "agreed"


---

## RcvConnEvent

**Discriminated union type**:

SwitchQueue:
- type: "switchQueue"
- phase: [SwitchPhase](#switchphase)

RatchetSync:
- type: "ratchetSync"
- syncStatus: [RatchetSyncState](#ratchetsyncstate)

VerificationCodeReset:
- type: "verificationCodeReset"

PqEnabled:
- type: "pqEnabled"
- enabled: bool


---

## RcvDirectEvent

**Discriminated union type**:

ContactDeleted:
- type: "contactDeleted"

ProfileUpdated:
- type: "profileUpdated"
- fromProfile: [Profile](#profile)
- toProfile: [Profile](#profile)

GroupInvLinkReceived:
- type: "groupInvLinkReceived"
- groupProfile: [GroupProfile](#groupprofile)


---

## RcvFileDescr

**Record type**:
- fileDescrId: int64
- fileDescrText: string
- fileDescrPartNo: int
- fileDescrComplete: bool


---

## RcvFileStatus

**Discriminated union type**:

New:
- type: "new"

Accepted:
- type: "accepted"
- filePath: string

Connected:
- type: "connected"
- filePath: string

Complete:
- type: "complete"
- filePath: string

Cancelled:
- type: "cancelled"
- filePath_: string?


---

## RcvFileTransfer

**Record type**:
- fileId: int64
- xftpRcvFile: [XFTPRcvFile](#xftprcvfile)?
- fileInvitation: [FileInvitation](#fileinvitation)
- fileProhibited: [FileProhibited](#fileprohibited)?
- fileStatus: [RcvFileStatus](#rcvfilestatus)
- fileType: [FileType](#filetype)
- rcvFileInline: [InlineFileMode](#inlinefilemode)?
- senderDisplayName: string
- chunkSize: int64
- cancelled: bool
- grpMemberId: int64?
- cryptoArgs: [CryptoFileArgs](#cryptofileargs)?


---

## RcvGroupEvent

**Discriminated union type**:

MemberAdded:
- type: "memberAdded"
- groupMemberId: int64
- profile: [Profile](#profile)

MemberConnected:
- type: "memberConnected"

MemberAccepted:
- type: "memberAccepted"
- groupMemberId: int64
- profile: [Profile](#profile)

UserAccepted:
- type: "userAccepted"

MemberLeft:
- type: "memberLeft"

MemberRole:
- type: "memberRole"
- groupMemberId: int64
- profile: [Profile](#profile)
- role: [GroupMemberRole](#groupmemberrole)

MemberBlocked:
- type: "memberBlocked"
- groupMemberId: int64
- profile: [Profile](#profile)
- blocked: bool

UserRole:
- type: "userRole"
- role: [GroupMemberRole](#groupmemberrole)

MemberDeleted:
- type: "memberDeleted"
- groupMemberId: int64
- profile: [Profile](#profile)

UserDeleted:
- type: "userDeleted"

GroupDeleted:
- type: "groupDeleted"

GroupUpdated:
- type: "groupUpdated"
- groupProfile: [GroupProfile](#groupprofile)

InvitedViaGroupLink:
- type: "invitedViaGroupLink"

MemberCreatedContact:
- type: "memberCreatedContact"

MemberProfileUpdated:
- type: "memberProfileUpdated"
- fromProfile: [Profile](#profile)
- toProfile: [Profile](#profile)

NewMemberPendingReview:
- type: "newMemberPendingReview"

MsgBadSignature:
- type: "msgBadSignature"


---

## RcvMsgError

**Discriminated union type**:

Dropped:
- type: "dropped"
- attempts: int

ParseError:
- type: "parseError"
- parseError: string


---

## RcvQueueInfo

**Record type**:
- rcvServer: string
- status: [QueueStatus](#queuestatus)
- rcvSwitchStatus: [RcvSwitchStatus](#rcvswitchstatus)?
- canAbortSwitch: bool
- subStatus: [SubscriptionStatus](#subscriptionstatus)


---

## RcvSwitchStatus

**Enum type**:
- "switch_started"
- "sending_qadd"
- "sending_quse"
- "received_message"
- "received_qend"


---

## RelayCapabilities

**Record type**:
- webDomain: string?


---

## RelayConnectionResult

**Record type**:
- relayMember: [GroupMember](#groupmember)
- relayError: [ChatError](#chaterror)?


---

## RelayProfile

**Record type**:
- displayName: string
- fullName: string
- shortDescr: string?
- image: string?


---

## RelayStatus

**Enum type**:
- "new"
- "invited"
- "accepted"
- "acknowledgedRoster"
- "active"
- "inactive"
- "rejected"


---

## RemoteCtrlInfo

**Record type**:
- remoteCtrlId: int64
- ctrlDeviceName: string
- sessionState: [RemoteCtrlSessionState](#remotectrlsessionstate)?


---

## RemoteCtrlSessionState

**Discriminated union type**:

Starting:
- type: "starting"

Searching:
- type: "searching"

Connecting:
- type: "connecting"

PendingConfirmation:
- type: "pendingConfirmation"
- sessionCode: string

Connected:
- type: "connected"
- sessionCode: string


---

## RemoteCtrlStopReason

**Discriminated union type**:

DiscoveryFailed:
- type: "discoveryFailed"
- chatError: [ChatError](#chaterror)

ConnectionFailed:
- type: "connectionFailed"
- chatError: [ChatError](#chaterror)

SetupFailed:
- type: "setupFailed"
- chatError: [ChatError](#chaterror)

Disconnected:
- type: "disconnected"


---

## ReportReason

**Enum type**:
- "spam"
- "content"
- "community"
- "profile"
- "other"


---

## RoleGroupPreference

**Record type**:
- enable: [GroupFeatureEnabled](#groupfeatureenabled)
- role: [GroupMemberRole](#groupmemberrole)?


---

## SMPAgentError

**Discriminated union type**:

A_MESSAGE:
- type: "A_MESSAGE"
- messageErr: string

A_PROHIBITED:
- type: "A_PROHIBITED"
- prohibitedErr: string

A_VERSION:
- type: "A_VERSION"

A_LINK:
- type: "A_LINK"
- linkErr: string

A_CRYPTO:
- type: "A_CRYPTO"
- cryptoErr: [AgentCryptoError](#agentcryptoerror)

A_DUPLICATE:
- type: "A_DUPLICATE"
- droppedMsg_: [DroppedMsg](#droppedmsg)?

A_QUEUE:
- type: "A_QUEUE"
- queueErr: string

A_SERVICE:
- type: "A_SERVICE"
- serviceError: [AgentServiceError](#agentserviceerror)


---

## SMPProxyFallback

**Enum type**:
- "allow"
- "allowProtected"
- "prohibit"


---

## SMPProxyMode

**Enum type**:
- "always"
- "unknown"
- "unprotected"
- "never"


---

## SMPWebPortServers

**Enum type**:
- "all"
- "preset"
- "off"


---

## SecurityCode

**Record type**:
- securityCode: string
- verifiedAt: UTCTime


---

## SegmentRange

**Record type**:
- from: int
- to: int


---

## ServerOperator

**Record type**:
- operatorId: int64
- operatorTag: [OperatorTag](#operatortag)?
- tradeName: string
- legalName: string?
- serverDomains: [string]
- conditionsAcceptance: [ConditionsAcceptance](#conditionsacceptance)
- enabled: bool
- smpRoles: [ServerRoles](#serverroles)
- xftpRoles: [ServerRoles](#serverroles)


---

## ServerRoles

**Record type**:
- storage: bool
- proxy: bool
- names: bool


---

## ServerRolesOverride

**Record type**:
- storage: bool?
- proxy: bool?
- names: bool?


---

## SimplePreference

**Record type**:
- allow: [FeatureAllowed](#featureallowed)


---

## SimplexDomain

**Record type**:
- nameTLD: [SimplexTLD](#simplextld)
- domain: string
- subDomain: [string]


---

## SimplexDomainClaim

**Record type**:
- domain: string
- proof: [SimplexDomainProof](#simplexdomainproof)?


---

## SimplexDomainError

**Discriminated union type**:

NoValidLink:
- type: "noValidLink"

UnknownDomain:
- type: "unknownDomain"

NameWarning:
- type: "nameWarning"
- nameWarning: [NameWarning](#namewarning)


---

## SimplexDomainProof

**Record type**:
- linkOwnerId: string?
- presHeader: string
- signature: string


---

## SimplexLinkType

**Enum type**:
- "contact"
- "invitation"
- "group"
- "channel"
- "relay"


---

## SimplexNameInfo

**Record type**:
- nameType: [SimplexNameType](#simplexnametype)
- nameDomain: [SimplexDomain](#simplexdomain)


---

## SimplexNameType

**Enum type**:
- "publicGroup"
- "contact"


---

## SimplexTLD

**Enum type**:
- "simplex"
- "testing"
- "web"


---

## SndCIStatusProgress

**Enum type**:
- "partial"
- "complete"


---

## SndConnEvent

**Discriminated union type**:

SwitchQueue:
- type: "switchQueue"
- phase: [SwitchPhase](#switchphase)
- member: [GroupMemberRef](#groupmemberref)?

RatchetSync:
- type: "ratchetSync"
- syncStatus: [RatchetSyncState](#ratchetsyncstate)
- member: [GroupMemberRef](#groupmemberref)?

PqEnabled:
- type: "pqEnabled"
- enabled: bool


---

## SndError

**Discriminated union type**:

Auth:
- type: "auth"

Quota:
- type: "quota"

Expired:
- type: "expired"

Relay:
- type: "relay"
- srvError: [SrvError](#srverror)

Proxy:
- type: "proxy"
- proxyServer: string
- srvError: [SrvError](#srverror)

ProxyRelay:
- type: "proxyRelay"
- proxyServer: string
- srvError: [SrvError](#srverror)

Other:
- type: "other"
- sndError: string


---

## SndFileTransfer

**Record type**:
- fileId: int64
- fileName: string
- filePath: string
- fileSize: int64
- chunkSize: int64
- recipientDisplayName: string
- connId: int64
- agentConnId: string
- groupMemberId: int64?
- fileStatus: [FileStatus](#filestatus)
- fileDescrId: int64?
- fileInline: [InlineFileMode](#inlinefilemode)?


---

## SndGroupEvent

**Discriminated union type**:

MemberRole:
- type: "memberRole"
- groupMemberId: int64
- profile: [Profile](#profile)
- role: [GroupMemberRole](#groupmemberrole)

MemberBlocked:
- type: "memberBlocked"
- groupMemberId: int64
- profile: [Profile](#profile)
- blocked: bool

UserRole:
- type: "userRole"
- role: [GroupMemberRole](#groupmemberrole)

MemberDeleted:
- type: "memberDeleted"
- groupMemberId: int64
- profile: [Profile](#profile)

UserLeft:
- type: "userLeft"

GroupUpdated:
- type: "groupUpdated"
- groupProfile: [GroupProfile](#groupprofile)

MemberAccepted:
- type: "memberAccepted"
- groupMemberId: int64
- profile: [Profile](#profile)

UserPendingReview:
- type: "userPendingReview"


---

## SndQueueInfo

**Record type**:
- sndServer: string
- status: [QueueStatus](#queuestatus)
- sndSwitchStatus: [SndSwitchStatus](#sndswitchstatus)?


---

## SndSwitchStatus

**Enum type**:
- "sending_qkey"
- "sending_qtest"
- "securing_queue"
- "sending_qend"


---

## SocksMode

**Enum type**:
- "always"
- "onion"


---

## SrvError

**Discriminated union type**:

Host:
- type: "host"

Version:
- type: "version"

Other:
- type: "other"
- srvError: string


---

## StoreError

**Discriminated union type**:

DuplicateName:
- type: "duplicateName"

UserNotFound:
- type: "userNotFound"
- userId: int64

RelayUserNotFound:
- type: "relayUserNotFound"

UserNotFoundByName:
- type: "userNotFoundByName"
- contactName: string

UserNotFoundByContactId:
- type: "userNotFoundByContactId"
- contactId: int64

UserNotFoundByGroupId:
- type: "userNotFoundByGroupId"
- groupId: int64

UserNotFoundByFileId:
- type: "userNotFoundByFileId"
- fileId: int64

UserNotFoundByContactRequestId:
- type: "userNotFoundByContactRequestId"
- contactRequestId: int64

ContactNotFound:
- type: "contactNotFound"
- contactId: int64

ContactNotFoundByName:
- type: "contactNotFoundByName"
- contactName: string

ContactNotFoundByMemberId:
- type: "contactNotFoundByMemberId"
- groupMemberId: int64

ContactNotReady:
- type: "contactNotReady"
- contactName: string

DuplicateContactLink:
- type: "duplicateContactLink"

UserContactLinkNotFound:
- type: "userContactLinkNotFound"

ContactRequestNotFound:
- type: "contactRequestNotFound"
- contactRequestId: int64

ContactRequestNotFoundByName:
- type: "contactRequestNotFoundByName"
- contactName: string

InvalidContactRequestEntity:
- type: "invalidContactRequestEntity"
- contactRequestId: int64

InvalidBusinessChatContactRequest:
- type: "invalidBusinessChatContactRequest"

GroupNotFound:
- type: "groupNotFound"
- groupId: int64

GroupNotFoundByName:
- type: "groupNotFoundByName"
- groupName: string

GroupMemberNameNotFound:
- type: "groupMemberNameNotFound"
- groupId: int64
- groupMemberName: string

GroupMemberNotFound:
- type: "groupMemberNotFound"
- groupMemberId: int64

GroupMemberNotFoundByIndex:
- type: "groupMemberNotFoundByIndex"
- groupMemberIndex: int64

MemberRelationsVectorNotFound:
- type: "memberRelationsVectorNotFound"
- groupMemberId: int64

GroupHostMemberNotFound:
- type: "groupHostMemberNotFound"
- groupId: int64

GroupMemberNotFoundByMemberId:
- type: "groupMemberNotFoundByMemberId"
- memberId: string

MemberContactGroupMemberNotFound:
- type: "memberContactGroupMemberNotFound"
- contactId: int64

InvalidMemberRelationUpdate:
- type: "invalidMemberRelationUpdate"

GroupWithoutUser:
- type: "groupWithoutUser"

DuplicateGroupMember:
- type: "duplicateGroupMember"

DuplicateMemberId:
- type: "duplicateMemberId"

GroupAlreadyJoined:
- type: "groupAlreadyJoined"

GroupInvitationNotFound:
- type: "groupInvitationNotFound"

NoteFolderAlreadyExists:
- type: "noteFolderAlreadyExists"
- noteFolderId: int64

NoteFolderNotFound:
- type: "noteFolderNotFound"
- noteFolderId: int64

UserNoteFolderNotFound:
- type: "userNoteFolderNotFound"

SndFileNotFound:
- type: "sndFileNotFound"
- fileId: int64

SndFileInvalid:
- type: "sndFileInvalid"
- fileId: int64

RcvFileNotFound:
- type: "rcvFileNotFound"
- fileId: int64

RcvFileDescrNotFound:
- type: "rcvFileDescrNotFound"
- fileId: int64

FileNotFound:
- type: "fileNotFound"
- fileId: int64

RcvFileInvalid:
- type: "rcvFileInvalid"
- fileId: int64

RcvFileInvalidDescrPart:
- type: "rcvFileInvalidDescrPart"

LocalFileNoTransfer:
- type: "localFileNoTransfer"
- fileId: int64

SharedMsgIdNotFoundByFileId:
- type: "sharedMsgIdNotFoundByFileId"
- fileId: int64

FileIdNotFoundBySharedMsgId:
- type: "fileIdNotFoundBySharedMsgId"
- sharedMsgId: string

SndFileNotFoundXFTP:
- type: "sndFileNotFoundXFTP"
- agentSndFileId: string

RcvFileNotFoundXFTP:
- type: "rcvFileNotFoundXFTP"
- agentRcvFileId: string

ConnectionNotFound:
- type: "connectionNotFound"
- agentConnId: string

ConnectionNotFoundById:
- type: "connectionNotFoundById"
- connId: int64

ConnectionNotFoundByMemberId:
- type: "connectionNotFoundByMemberId"
- groupMemberId: int64

PendingConnectionNotFound:
- type: "pendingConnectionNotFound"
- connId: int64

UniqueID:
- type: "uniqueID"

LargeMsg:
- type: "largeMsg"

InternalError:
- type: "internalError"
- message: string

DBException:
- type: "dBException"
- message: string

DBBusyError:
- type: "dBBusyError"
- message: string

BadChatItem:
- type: "badChatItem"
- itemId: int64
- itemTs: UTCTime?

ChatItemNotFound:
- type: "chatItemNotFound"
- itemId: int64

ChatItemNotFoundByText:
- type: "chatItemNotFoundByText"
- text: string

ChatItemSharedMsgIdNotFound:
- type: "chatItemSharedMsgIdNotFound"
- sharedMsgId: string

ChatItemNotFoundByFileId:
- type: "chatItemNotFoundByFileId"
- fileId: int64

ChatItemNotFoundByContactId:
- type: "chatItemNotFoundByContactId"
- contactId: int64

ChatItemNotFoundByGroupId:
- type: "chatItemNotFoundByGroupId"
- groupId: int64

ProfileNotFound:
- type: "profileNotFound"
- profileId: int64

DuplicateGroupLink:
- type: "duplicateGroupLink"
- groupInfo: [GroupInfo](#groupinfo)

GroupLinkNotFound:
- type: "groupLinkNotFound"
- groupInfo: [GroupInfo](#groupinfo)

HostMemberIdNotFound:
- type: "hostMemberIdNotFound"
- groupId: int64

ContactNotFoundByFileId:
- type: "contactNotFoundByFileId"
- fileId: int64

NoGroupSndStatus:
- type: "noGroupSndStatus"
- itemId: int64
- groupMemberId: int64

DuplicateGroupMessage:
- type: "duplicateGroupMessage"
- groupId: int64
- sharedMsgId: string
- authorGroupMemberId: int64?
- forwardedByGroupMemberId: int64?

RemoteHostNotFound:
- type: "remoteHostNotFound"
- remoteHostId: int64

RemoteHostUnknown:
- type: "remoteHostUnknown"

RemoteHostDuplicateCA:
- type: "remoteHostDuplicateCA"

RemoteCtrlNotFound:
- type: "remoteCtrlNotFound"
- remoteCtrlId: int64

RemoteCtrlDuplicateCA:
- type: "remoteCtrlDuplicateCA"

ProhibitedDeleteUser:
- type: "prohibitedDeleteUser"
- userId: int64
- contactId: int64

OperatorNotFound:
- type: "operatorNotFound"
- serverOperatorId: int64

UsageConditionsNotFound:
- type: "usageConditionsNotFound"

UserChatRelayNotFound:
- type: "userChatRelayNotFound"
- chatRelayId: int64

GroupRelayNotFound:
- type: "groupRelayNotFound"
- groupRelayId: int64

GroupRelayNotFoundByMemberId:
- type: "groupRelayNotFoundByMemberId"
- groupMemberId: int64

InvalidQuote:
- type: "invalidQuote"

InvalidMention:
- type: "invalidMention"

InvalidDeliveryTask:
- type: "invalidDeliveryTask"
- taskId: int64

DeliveryTaskNotFound:
- type: "deliveryTaskNotFound"
- taskId: int64

InvalidDeliveryJob:
- type: "invalidDeliveryJob"
- jobId: int64

DeliveryJobNotFound:
- type: "deliveryJobNotFound"
- jobId: int64

WalletNotFound:
- type: "walletNotFound"

DuplicateWallet:
- type: "duplicateWallet"

NameOrderNotFound:
- type: "nameOrderNotFound"
- nameOrderId: int64

WorkItemError:
- type: "workItemError"
- errContext: string


---

## StoreServiceErrorCode

**Enum type**:
- "bad_request"
- "unsupported_version"
- "unknown_purchase_key"
- "unknown_offer_id"
- "offer_disabled"
- "offer_mismatch"
- "product_unavailable"
- "payment_not_entitled"
- "payment_pending"
- "provider_unavailable"
- "provider_not_configured"
- "rate_limited"
- "code_invalid"
- "code_used"
- "code_expired"
- "receipt_invalid"
- "receipt_used"
- "transfer_limited"
- "test_purchase"
- "internal"


---

## SubscriptionStatus

**Discriminated union type**:

Active:
- type: "active"

Pending:
- type: "pending"

Removed:
- type: "removed"
- subError: string

NoSub:
- type: "noSub"


---

## SupportGroupPreference

**Record type**:
- enable: [GroupFeatureEnabled](#groupfeatureenabled)


---

## SwitchPhase

**Enum type**:
- "started"
- "confirmed"
- "secured"
- "completed"


---

## TableAlign

**Enum type**:
- "none"
- "left"
- "center"
- "right"


---

## TimedMessagesGroupPreference

**Record type**:
- enable: [GroupFeatureEnabled](#groupfeatureenabled)
- ttl: int?


---

## TimedMessagesPreference

**Record type**:
- allow: [FeatureAllowed](#featureallowed)
- ttl: int?


---

## TokenChain

**Discriminated union type**:

Listed:
- type: "listed"
- chainName: string?

Unlisted:
- type: "unlisted"
- chainId: int64


---

## TransportError

**Discriminated union type**:

BadBlock:
- type: "badBlock"

Version:
- type: "version"

LargeMsg:
- type: "largeMsg"

BadSession:
- type: "badSession"

NoServerAuth:
- type: "noServerAuth"

Handshake:
- type: "handshake"
- handshakeErr: [HandshakeError](#handshakeerror)


---

## TransportSessionMode

**Enum type**:
- "user"
- "session"
- "server"
- "entity"


---

## UIColorMode

**Enum type**:
- "light"
- "dark"


---

## UIColors

**Record type**:
- accent: string?
- accentVariant: string?
- secondary: string?
- secondaryVariant: string?
- background: string?
- menus: string?
- title: string?
- accentVariant2: string?
- sentMessage: string?
- sentReply: string?
- receivedMessage: string?
- receivedReply: string?


---

## UIThemeEntityOverride

**Record type**:
- mode: [UIColorMode](#uicolormode)
- wallpaper: [ChatWallpaper](#chatwallpaper)?
- colors: [UIColors](#uicolors)


---

## UIThemeEntityOverrides

**Record type**:
- light: [UIThemeEntityOverride](#uithemeentityoverride)?
- dark: [UIThemeEntityOverride](#uithemeentityoverride)?
- chatLayout: [ChatLayout](#chatlayout)?


---

## UpdatedMessage

**Record type**:
- msgContent: [MsgContent](#msgcontent)
- mentions: {string : int64}


---

## User

**Record type**:
- userId: int64
- agentUserId: int64
- userContactId: int64
- localDisplayName: string
- profile: [LocalProfile](#localprofile)
- fullPreferences: [FullPreferences](#fullpreferences)
- activeUser: bool
- activeOrder: int64
- viewPwdHash: [UserPwdHash](#userpwdhash)?
- showNtfs: bool
- sendRcptsContacts: bool
- sendRcptsSmallGroups: bool
- autoAcceptMemberContacts: bool
- autoAcceptGroupInvitations: bool
- userMemberProfileUpdatedAt: UTCTime?
- userChatRelay: bool
- clientService: bool
- uiThemes: [UIThemeEntityOverrides](#uithemeentityoverrides)?


---

## UserChatRelay

**Record type**:
- chatRelayId: int64
- address: string
- relayProfile: [RelayProfile](#relayprofile)
- domains: [string]
- preset: bool
- tested: bool?
- enabled: bool
- deleted: bool


---

## UserContact

**Record type**:
- userContactLinkId: int64
- connReqContact: string
- groupId: int64?


---

## UserContactLink

**Record type**:
- userContactLinkId: int64
- connLinkContact: [CreatedConnLink](#createdconnlink)
- shortLinkDataSet: bool
- shortLinkLargeDataSet: bool
- addressSettings: [AddressSettings](#addresssettings)


---

## UserContactRequest

**Record type**:
- contactRequestId: int64
- agentInvitationId: string
- contactId_: int64?
- businessGroupId_: int64?
- userContactLinkId_: int64?
- cReqChatVRange: [VersionRange](#versionrange)
- localDisplayName: string
- profileId: int64
- profile: [LocalProfile](#localprofile)
- createdAt: UTCTime
- updatedAt: UTCTime
- xContactId: string?
- pqSupport: bool
- welcomeSharedMsgId: string?
- requestSharedMsgId: string?
- rejectionSupported: bool


---

## UserContactRequestRef

**Record type**:
- contactRequestId: int64
- rejectionSupported: bool


---

## UserInfo

**Record type**:
- user: [User](#user)
- unreadCount: int


---

## UserOperatorServers

**Record type**:
- operator: [ServerOperator](#serveroperator)?
- smpServers: [[UserServer](#userserver)]
- xftpServers: [[UserServer](#userserver)]
- chatRelays: [[UserChatRelay](#userchatrelay)]


---

## UserProfileUpdateSummary

**Record type**:
- updateSuccesses: int
- updateFailures: int
- changedContacts: [[Contact](#contact)]


---

## UserPwdHash

**Record type**:
- hash: string
- salt: string


---

## UserServer

**Record type**:
- serverId: int64
- server: string
- preset: bool
- tested: bool?
- enabled: bool
- roles: [ServerRolesOverride](#serverrolesoverride)
- deleted: bool


---

## VersionRange

**Record type**:
- minVersion: int
- maxVersion: int


---

## XFTPErrorType

**Discriminated union type**:

BLOCK:
- type: "BLOCK"

SESSION:
- type: "SESSION"

HANDSHAKE:
- type: "HANDSHAKE"

CMD:
- type: "CMD"
- cmdErr: [CommandError](#commanderror)

AUTH:
- type: "AUTH"

BLOCKED:
- type: "BLOCKED"
- blockInfo: [BlockingInfo](#blockinginfo)

SIZE:
- type: "SIZE"

QUOTA:
- type: "QUOTA"

DIGEST:
- type: "DIGEST"

CRYPTO:
- type: "CRYPTO"

NO_FILE:
- type: "NO_FILE"

HAS_FILE:
- type: "HAS_FILE"

FILE_IO:
- type: "FILE_IO"

TIMEOUT:
- type: "TIMEOUT"

INTERNAL:
- type: "INTERNAL"

DUPLICATE_:
- type: "DUPLICATE_"


---

## XFTPRcvFile

**Record type**:
- rcvFileDescription: [RcvFileDescr](#rcvfiledescr)
- agentRcvFileId: string?
- agentRcvFileDeleted: bool
- userApprovedRelays: bool


---

## XFTPSndFile

**Record type**:
- agentSndFileId: string
- privateSndFileDescr: string?
- agentSndFileDeleted: bool
- cryptoArgs: [CryptoFileArgs](#cryptofileargs)?
