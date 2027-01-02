# API Commands
# This file is generated automatically.
from __future__ import annotations
import json
from typing import NotRequired, TypedDict
from . import _types as T
from . import _responses as CR

# Address commands
# Bots can use these commands to automatically check and create address when initialized

# Create bot address.
# Network usage: interactive.
class APICreateMyAddress(TypedDict):
    userId: int  # int64
    pqRatchet: NotRequired[bool]


def APICreateMyAddress_cmd_string(self: APICreateMyAddress) -> str:
    return '/_address ' + str(self['userId']) + ((' pq_ratchet=' + ('on' if self.get('pqRatchet') else 'off')) if self.get('pqRatchet') is not None else '')

APICreateMyAddress_Response = CR.UserContactLinkCreated | CR.ChatCmdError


# Delete bot address.
# Network usage: background.
class APIDeleteMyAddress(TypedDict):
    userId: int  # int64


def APIDeleteMyAddress_cmd_string(self: APIDeleteMyAddress) -> str:
    return '/_delete_address ' + str(self['userId'])

APIDeleteMyAddress_Response = CR.UserContactLinkDeleted | CR.ChatCmdError


# Get bot address and settings.
# Network usage: no.
class APIShowMyAddress(TypedDict):
    userId: int  # int64


def APIShowMyAddress_cmd_string(self: APIShowMyAddress) -> str:
    return '/_show_address ' + str(self['userId'])

APIShowMyAddress_Response = CR.UserContactLink | CR.ChatCmdError


# Add address to bot profile.
# Network usage: interactive.
class APISetProfileAddress(TypedDict):
    userId: int  # int64
    enable: bool


def APISetProfileAddress_cmd_string(self: APISetProfileAddress) -> str:
    return '/_profile_address ' + str(self['userId']) + ' ' + ('on' if self['enable'] else 'off')

APISetProfileAddress_Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError


# Set or remove SimpleX name of bot address. The name must be registered with the address short link.
# Network usage: interactive.
class APISetUserDomain(TypedDict):
    userId: int  # int64
    simplexDomain: NotRequired[str]


def APISetUserDomain_cmd_string(self: APISetUserDomain) -> str:
    return '/_set domain ' + str(self['userId']) + ((' ' + self.get('simplexDomain')) if self.get('simplexDomain') is not None else '')

APISetUserDomain_Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError


# Set bot address settings.
# Network usage: interactive.
class APISetAddressSettings(TypedDict):
    userId: int  # int64
    pqRatchet: NotRequired[bool]
    settings: "T.AddressSettings"


def APISetAddressSettings_cmd_string(self: APISetAddressSettings) -> str:
    return '/_address_settings ' + str(self['userId']) + ((' pq_ratchet=' + ('on' if self.get('pqRatchet') else 'off')) if self.get('pqRatchet') is not None else '') + ' ' + json.dumps(self['settings'])

APISetAddressSettings_Response = CR.UserContactLinkUpdated | CR.ChatCmdError


# Message commands
# Commands to send, update, delete, moderate messages and set message reactions

# Send messages.
# Network usage: background.
class APISendMessages(TypedDict):
    sendRef: "T.ChatRef"
    liveMessage: bool
    ttl: NotRequired[int]  # int
    signMessages: bool
    composedMessages: list["T.ComposedMessage"]  # non-empty


def APISendMessages_cmd_string(self: APISendMessages) -> str:
    return '/_send ' + T.ChatRef_cmd_string(self['sendRef']) + (' live=on' if self['liveMessage'] else '') + ((' ttl=' + str(self.get('ttl'))) if self.get('ttl') is not None else '') + (' sign=on' if self['signMessages'] else '') + ' json ' + json.dumps(self['composedMessages'])

APISendMessages_Response = CR.NewChatItems | CR.ChatCmdError


# Update message. In groups, as_new=on moves it to the end of the chat.
# Network usage: background.
class APIUpdateChatItem(TypedDict):
    chatRef: "T.ChatRef"
    chatItemId: int  # int64
    liveMessage: bool
    asNew: bool
    updatedMessage: "T.UpdatedMessage"


def APIUpdateChatItem_cmd_string(self: APIUpdateChatItem) -> str:
    return '/_update item ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + str(self['chatItemId']) + (' live=on' if self['liveMessage'] else '') + (' as_new=on' if self['asNew'] else '') + ' json ' + json.dumps(self['updatedMessage'])

APIUpdateChatItem_Response = CR.ChatItemUpdated | CR.ChatItemNotChanged | CR.ChatCmdError


# Delete message.
# Network usage: background.
class APIDeleteChatItem(TypedDict):
    chatRef: "T.ChatRef"
    chatItemIds: list[int]  # int64, non-empty
    deleteMode: "T.CIDeleteMode"


def APIDeleteChatItem_cmd_string(self: APIDeleteChatItem) -> str:
    return '/_delete item ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + ','.join(map(str, self['chatItemIds'])) + ' ' + str(self['deleteMode'])

APIDeleteChatItem_Response = CR.ChatItemsDeleted | CR.ChatCmdError


# Moderate message. Requires Moderator role (and higher than message author's).
# Network usage: background.
class APIDeleteMemberChatItem(TypedDict):
    groupId: int  # int64
    chatItemIds: list[int]  # int64, non-empty


def APIDeleteMemberChatItem_cmd_string(self: APIDeleteMemberChatItem) -> str:
    return '/_delete member item #' + str(self['groupId']) + ' ' + ','.join(map(str, self['chatItemIds']))

APIDeleteMemberChatItem_Response = CR.ChatItemsDeleted | CR.ChatCmdError


# Add/remove message reaction.
# Network usage: background.
class APIChatItemReaction(TypedDict):
    chatRef: "T.ChatRef"
    chatItemId: int  # int64
    add: bool
    reaction: "T.MsgReaction"


def APIChatItemReaction_cmd_string(self: APIChatItemReaction) -> str:
    return '/_reaction ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + str(self['chatItemId']) + ' ' + ('on' if self['add'] else 'off') + ' ' + json.dumps(self['reaction'])

APIChatItemReaction_Response = CR.ChatItemReaction | CR.ChatCmdError


# Share user address card
# Network usage: no.
class APIShareMyAddress(TypedDict):
    toSendRef: "T.ChatRef"


def APIShareMyAddress_cmd_string(self: APIShareMyAddress) -> str:
    return '/_share address ' + T.ChatRef_cmd_string(self['toSendRef'])

APIShareMyAddress_Response = CR.ChatMsgContent


# Share channel address
# Network usage: no.
class APIShareChatMsgContent(TypedDict):
    shareChatRef: "T.ChatRef"
    toSendRef: "T.ChatRef"


def APIShareChatMsgContent_cmd_string(self: APIShareChatMsgContent) -> str:
    return '/_share chat content ' + T.ChatRef_cmd_string(self['shareChatRef']) + ' ' + T.ChatRef_cmd_string(self['toSendRef'])

APIShareChatMsgContent_Response = CR.ChatMsgContent


# File commands
# Commands to receive and to cancel files. Files are sent as part of the message, there are no separate commands to send files.

# Receive file.
# Network usage: no.
class ReceiveFile(TypedDict):
    fileId: int  # int64
    userApprovedRelays: bool
    storeEncrypted: NotRequired[bool]
    fileInline: NotRequired[bool]
    filePath: NotRequired[str]


def ReceiveFile_cmd_string(self: ReceiveFile) -> str:
    return '/freceive ' + str(self['fileId']) + (' approved_relays=on' if self['userApprovedRelays'] else '') + ((' encrypt=' + ('on' if self.get('storeEncrypted') else 'off')) if self.get('storeEncrypted') is not None else '') + ((' inline=' + ('on' if self.get('fileInline') else 'off')) if self.get('fileInline') is not None else '') + ((' ' + self.get('filePath')) if self.get('filePath') is not None else '')

ReceiveFile_Response = CR.RcvFileAccepted | CR.RcvFileAcceptedSndCancelled | CR.ChatCmdError


# Cancel file.
# Network usage: background.
class CancelFile(TypedDict):
    fileId: int  # int64


def CancelFile_cmd_string(self: CancelFile) -> str:
    return '/fcancel ' + str(self['fileId'])

CancelFile_Response = CR.SndFileCancelled | CR.RcvFileCancelled | CR.ChatCmdError


# Group commands
# Commands to manage and moderate groups. These commands can be used with business chats as well - they are groups. E.g., a common scenario would be to add human agents to business chat with the customer who connected via business address.

# Add contact to group. Requires bot to have Admin role.
# Network usage: interactive.
class APIAddMember(TypedDict):
    groupId: int  # int64
    contactId: int  # int64
    memberRole: "T.GroupMemberRole"


def APIAddMember_cmd_string(self: APIAddMember) -> str:
    return '/_add #' + str(self['groupId']) + ' ' + str(self['contactId']) + ' ' + str(self['memberRole'])

APIAddMember_Response = CR.SentGroupInvitation | CR.ChatCmdError


# Add member of another group to group. Requires bot to have Admin role in the group, and direct messages allowed for its role in another group.
# Network usage: interactive.
class APIAddMemberViaGroup(TypedDict):
    groupId: int  # int64
    viaGroupId: int  # int64
    groupMemberId: int  # int64
    memberRole: "T.GroupMemberRole"


def APIAddMemberViaGroup_cmd_string(self: APIAddMemberViaGroup) -> str:
    return '/_add #' + str(self['groupId']) + ' #' + str(self['viaGroupId']) + ' ' + str(self['groupMemberId']) + ' ' + str(self['memberRole'])

APIAddMemberViaGroup_Response = CR.SentGroupInvitationViaGroup | CR.ChatCmdError


# Join group.
# Network usage: interactive.
class APIJoinGroup(TypedDict):
    groupId: int  # int64


def APIJoinGroup_cmd_string(self: APIJoinGroup) -> str:
    return '/_join #' + str(self['groupId'])

APIJoinGroup_Response = CR.UserAcceptedGroupSent | CR.ChatCmdError


# Accept group member. Requires Admin role.
# Network usage: background.
class APIAcceptMember(TypedDict):
    groupId: int  # int64
    groupMemberId: int  # int64
    memberRole: "T.GroupMemberRole"


def APIAcceptMember_cmd_string(self: APIAcceptMember) -> str:
    return '/_accept member #' + str(self['groupId']) + ' ' + str(self['groupMemberId']) + ' ' + str(self['memberRole'])

APIAcceptMember_Response = CR.MemberAccepted | CR.ChatCmdError


# Set members role. Requires Admin role.
# Network usage: background.
class APIMembersRole(TypedDict):
    groupId: int  # int64
    groupMemberIds: list[int]  # int64, non-empty
    memberRole: "T.GroupMemberRole"


def APIMembersRole_cmd_string(self: APIMembersRole) -> str:
    return '/_member role #' + str(self['groupId']) + ' ' + ','.join(map(str, self['groupMemberIds'])) + ' ' + str(self['memberRole'])

APIMembersRole_Response = CR.MembersRoleUser | CR.ChatCmdError


# Block members. Requires Moderator role.
# Network usage: background.
class APIBlockMembersForAll(TypedDict):
    groupId: int  # int64
    groupMemberIds: list[int]  # int64, non-empty
    blocked: bool


def APIBlockMembersForAll_cmd_string(self: APIBlockMembersForAll) -> str:
    return '/_block #' + str(self['groupId']) + ' ' + ','.join(map(str, self['groupMemberIds'])) + ' blocked=' + ('on' if self['blocked'] else 'off')

APIBlockMembersForAll_Response = CR.MembersBlockedForAllUser | CR.ChatCmdError


# Remove members. Requires Admin role. With notice, the removal is silent, and the removed member's app does not rejoin via the group link while the notice lasts. A notice is refused for relays, members with Moderator role or above, members that are not current or pending, and members on versions before 23.
# Network usage: background.
class APIRemoveMembers(TypedDict):
    groupId: int  # int64
    groupMemberIds: list[int]  # int64, non-empty
    withMessages: bool
    notice: NotRequired["T.LinkNotice"]


def APIRemoveMembers_cmd_string(self: APIRemoveMembers) -> str:
    return '/_remove #' + str(self['groupId']) + ' ' + ','.join(map(str, self['groupMemberIds'])) + (' messages=on' if self['withMessages'] else '') + ((' notice=' + json.dumps(self.get('notice'))) if self.get('notice') is not None else '')

APIRemoveMembers_Response = CR.UserDeletedMembers | CR.ChatCmdError


# Leave group.
# Network usage: background.
class APILeaveGroup(TypedDict):
    groupId: int  # int64


def APILeaveGroup_cmd_string(self: APILeaveGroup) -> str:
    return '/_leave #' + str(self['groupId'])

APILeaveGroup_Response = CR.LeftMemberUser | CR.ChatCmdError


# Get group members.
# Network usage: no.
class APIListMembers(TypedDict):
    groupId: int  # int64


def APIListMembers_cmd_string(self: APIListMembers) -> str:
    return '/_members #' + str(self['groupId'])

APIListMembers_Response = CR.GroupMembers | CR.ChatCmdError


# Create a direct message contact with a group member.
# Network usage: interactive.
class APICreateMemberContact(TypedDict):
    groupId: int  # int64
    groupMemberId: int  # int64


def APICreateMemberContact_cmd_string(self: APICreateMemberContact) -> str:
    return '/_create member contact #' + str(self['groupId']) + ' ' + str(self['groupMemberId'])

APICreateMemberContact_Response = CR.NewMemberContact | CR.ChatCmdError


# Send a direct message invitation to a group member contact.
# Network usage: background.
class APISendMemberContactInvitation(TypedDict):
    contactId: int  # int64
    msgContent_: NotRequired["T.MsgContent"]


def APISendMemberContactInvitation_cmd_string(self: APISendMemberContactInvitation) -> str:
    return '/_invite member contact @' + str(self['contactId']) + ((' json ' + json.dumps(self.get('msgContent_'))) if self.get('msgContent_') is not None else '')

APISendMemberContactInvitation_Response = CR.NewMemberContactSentInv | CR.ChatCmdError


# Create group.
# Network usage: no.
class APINewGroup(TypedDict):
    userId: int  # int64
    incognito: bool
    groupProfile: "T.GroupProfile"


def APINewGroup_cmd_string(self: APINewGroup) -> str:
    return '/_group ' + str(self['userId']) + (' incognito=on' if self['incognito'] else '') + ' ' + json.dumps(self['groupProfile'])

APINewGroup_Response = CR.GroupCreated | CR.ChatCmdError


# Create public group.
# Network usage: interactive.
class APINewPublicGroup(TypedDict):
    userId: int  # int64
    incognito: bool
    relayIds: list[int]  # int64, non-empty
    groupProfile: "T.GroupProfile"


def APINewPublicGroup_cmd_string(self: APINewPublicGroup) -> str:
    return '/_public group ' + str(self['userId']) + (' incognito=on' if self['incognito'] else '') + ' ' + ','.join(map(str, self['relayIds'])) + ' ' + json.dumps(self['groupProfile'])

APINewPublicGroup_Response = CR.PublicGroupCreated | CR.PublicGroupCreationFailed | CR.ChatCmdError


# Get group relays.
# Network usage: no.
class APIGetGroupRelays(TypedDict):
    groupId: int  # int64


def APIGetGroupRelays_cmd_string(self: APIGetGroupRelays) -> str:
    return '/_get relays #' + str(self['groupId'])

APIGetGroupRelays_Response = CR.GroupRelays | CR.ChatCmdError


# Add relays to group.
# Network usage: interactive.
class APIAddGroupRelays(TypedDict):
    groupId: int  # int64
    relayIds: list[int]  # int64, non-empty


def APIAddGroupRelays_cmd_string(self: APIAddGroupRelays) -> str:
    return '/_add relays #' + str(self['groupId']) + ' ' + ','.join(map(str, self['relayIds']))

APIAddGroupRelays_Response = CR.GroupRelaysAdded | CR.GroupRelaysAddFailed | CR.ChatCmdError


# Clear relay rejection for a channel (relay operator).
# Network usage: background.
class APIAllowRelayGroup(TypedDict):
    groupId: int  # int64


def APIAllowRelayGroup_cmd_string(self: APIAllowRelayGroup) -> str:
    return '/_relay allow #' + str(self['groupId'])

APIAllowRelayGroup_Response = CR.RelayGroupAllowed | CR.ChatCmdError


# Update group profile.
# Network usage: background.
class APIUpdateGroupProfile(TypedDict):
    groupId: int  # int64
    groupProfile: "T.GroupProfile"


def APIUpdateGroupProfile_cmd_string(self: APIUpdateGroupProfile) -> str:
    return '/_group_profile #' + str(self['groupId']) + ' ' + json.dumps(self['groupProfile'])

APIUpdateGroupProfile_Response = CR.GroupUpdated | CR.ChatCmdError


# Verify group domain
# Network usage: interactive.
class APIVerifyGroupDomain(TypedDict):
    groupId: int  # int64


def APIVerifyGroupDomain_cmd_string(self: APIVerifyGroupDomain) -> str:
    return '/_verify domain #' + str(self['groupId'])

APIVerifyGroupDomain_Response = CR.GroupDomainVerified


# Group link commands
# These commands can be used by bots that manage multiple public groups

# Create group link.
# Network usage: interactive.
class APICreateGroupLink(TypedDict):
    groupId: int  # int64
    memberRole: "T.GroupMemberRole"


def APICreateGroupLink_cmd_string(self: APICreateGroupLink) -> str:
    return '/_create link #' + str(self['groupId']) + ' ' + str(self['memberRole'])

APICreateGroupLink_Response = CR.GroupLinkCreated | CR.ChatCmdError


# Set member role for group link.
# Network usage: no.
class APIGroupLinkMemberRole(TypedDict):
    groupId: int  # int64
    memberRole: "T.GroupMemberRole"


def APIGroupLinkMemberRole_cmd_string(self: APIGroupLinkMemberRole) -> str:
    return '/_set link role #' + str(self['groupId']) + ' ' + str(self['memberRole'])

APIGroupLinkMemberRole_Response = CR.GroupLink | CR.ChatCmdError


# Delete group link.
# Network usage: background.
class APIDeleteGroupLink(TypedDict):
    groupId: int  # int64


def APIDeleteGroupLink_cmd_string(self: APIDeleteGroupLink) -> str:
    return '/_delete link #' + str(self['groupId'])

APIDeleteGroupLink_Response = CR.GroupLinkDeleted | CR.ChatCmdError


# Get group link.
# Network usage: no.
class APIGetGroupLink(TypedDict):
    groupId: int  # int64


def APIGetGroupLink_cmd_string(self: APIGetGroupLink) -> str:
    return '/_get link #' + str(self['groupId'])

APIGetGroupLink_Response = CR.GroupLink | CR.ChatCmdError


# Create group member link: a 1-time invitation link to the group for one member. The member can send messages before the host is online.
# Network usage: interactive.
class APICreateMemberLink(TypedDict):
    groupId: int  # int64


def APICreateMemberLink_cmd_string(self: APICreateMemberLink) -> str:
    return '/_create member link #' + str(self['groupId'])

APICreateMemberLink_Response = CR.MemberLinkCreated | CR.ChatCmdError


# Connection commands
# These commands may be used to create connections. Most bots do not need to use them - bot users will connect via bot address with auto-accept enabled.

# Create 1-time invitation link.
# Network usage: interactive.
class APIAddContact(TypedDict):
    userId: int  # int64
    incognito: bool


def APIAddContact_cmd_string(self: APIAddContact) -> str:
    return '/_connect ' + str(self['userId']) + (' incognito=on' if self['incognito'] else '')

APIAddContact_Response = CR.Invitation | CR.ChatCmdError


# Determine SimpleX link type and if the bot is already connected via this link or name.
# Network usage: interactive.
class APIConnectPlan(TypedDict):
    userId: int  # int64
    connectTarget: NotRequired[str]
    resolveMode: "T.PlanResolveMode"
    linkOwnerSig: NotRequired["T.LinkOwnerSig"]


def APIConnectPlan_cmd_string(self: APIConnectPlan) -> str:
    return '/_connect plan ' + str(self['userId']) + ' ' + self.get('connectTarget') + T.PlanResolveMode_cmd_string(self['resolveMode']) + ((' sig=' + json.dumps(self.get('linkOwnerSig'))) if self.get('linkOwnerSig') is not None else '')

APIConnectPlan_Response = CR.ConnectionPlan | CR.ChatCmdError


# Connect via prepared SimpleX link. The link can be 1-time invitation link, contact address or group link.
# Network usage: interactive.
class APIConnect(TypedDict):
    userId: int  # int64
    incognito: bool
    preparedLink_: NotRequired["T.CreatedConnLink"]


def APIConnect_cmd_string(self: APIConnect) -> str:
    return '/_connect ' + str(self['userId']) + (' incognito=on' if self['incognito'] else '') + ((' ' + T.CreatedConnLink_cmd_string(self.get('preparedLink_'))) if self.get('preparedLink_') is not None else '')

APIConnect_Response = CR.SentConfirmation | CR.ContactAlreadyExists | CR.SentInvitation | CR.ChatCmdError


# Connect via SimpleX link or name as string in the active user profile.
# Network usage: interactive.
class Connect(TypedDict):
    incognito: bool
    connTarget_: NotRequired[str]


def Connect_cmd_string(self: Connect) -> str:
    return '/connect' + ((' ' + self.get('connTarget_')) if self.get('connTarget_') is not None else '')

Connect_Response = (
    CR.SentConfirmation
    | CR.ContactAlreadyExists
    | CR.SentInvitation
    | CR.ConnectionPlan
    | CR.SentInvitationToContact
    | CR.StartedConnectionToContact
    | CR.StartedConnectionToGroup
    | CR.ChatCmdError
)


# Prepare contact chat from link data before connecting.
# Network usage: no.
class APIPrepareContact(TypedDict):
    userId: int  # int64
    connLink: "T.CreatedConnLink"
    verifiedDomain: NotRequired[str]
    contactSLinkData: "T.ContactShortLinkData"


def APIPrepareContact_cmd_string(self: APIPrepareContact) -> str:
    return '/_prepare contact ' + str(self['userId']) + ' ' + T.CreatedConnLink_cmd_string(self['connLink']) + ((' domain=' + self.get('verifiedDomain')) if self.get('verifiedDomain') is not None else '') + ' ' + json.dumps(self['contactSLinkData'])

APIPrepareContact_Response = CR.NewPreparedChat | CR.ChatCmdError


# Prepare group chat from link data before connecting.
# Network usage: no.
class APIPrepareGroup(TypedDict):
    userId: int  # int64
    connLinkContact: "T.CreatedConnLink"
    direct: bool
    verifiedDomain: NotRequired[str]
    groupSLinkData: "T.GroupShortLinkData"


def APIPrepareGroup_cmd_string(self: APIPrepareGroup) -> str:
    return '/_prepare group ' + str(self['userId']) + ' ' + T.CreatedConnLink_cmd_string(self['connLinkContact']) + (' direct=off' if not self['direct'] else '') + ((' domain=' + self.get('verifiedDomain')) if self.get('verifiedDomain') is not None else '') + ' ' + json.dumps(self['groupSLinkData'])

APIPrepareGroup_Response = CR.NewPreparedChat | CR.ChatCmdError


# Prepare group chat from group member link data before connecting. Connect with APIConnectPreparedGroup.
# Network usage: no.
class APIPrepareMemberLinkGroup(TypedDict):
    userId: int  # int64
    connLinkInvitation: "T.CreatedConnLink"
    groupInvLinkData: "T.GroupInvLinkData"


def APIPrepareMemberLinkGroup_cmd_string(self: APIPrepareMemberLinkGroup) -> str:
    return '/_prepare member link ' + str(self['userId']) + ' ' + T.CreatedConnLink_cmd_string(self['connLinkInvitation']) + ' ' + json.dumps(self['groupInvLinkData'])

APIPrepareMemberLinkGroup_Response = CR.NewPreparedChat | CR.ChatCmdError


# Connect to prepared contact.
# Network usage: interactive.
class APIConnectPreparedContact(TypedDict):
    contactId: int  # int64
    incognito: bool
    msgContent_: NotRequired["T.MsgContent"]


def APIConnectPreparedContact_cmd_string(self: APIConnectPreparedContact) -> str:
    return '/_connect contact @' + str(self['contactId']) + (' incognito=on' if self['incognito'] else '') + ((' json ' + json.dumps(self.get('msgContent_'))) if self.get('msgContent_') is not None else '')

APIConnectPreparedContact_Response = CR.StartedConnectionToContact | CR.ContactAlreadyExists | CR.ChatCmdError


# Connect to prepared group.
# Network usage: interactive.
class APIConnectPreparedGroup(TypedDict):
    groupId: int  # int64
    incognito: bool
    ownerContact: NotRequired["T.GroupOwnerContact"]
    msgContent_: NotRequired["T.MsgContent"]


def APIConnectPreparedGroup_cmd_string(self: APIConnectPreparedGroup) -> str:
    return '/_connect group #' + str(self['groupId']) + (' incognito=on' if self['incognito'] else '') + ((' ' + T.GroupOwnerContact_cmd_string(self.get('ownerContact'))) if self.get('ownerContact') is not None else '') + ((' json ' + json.dumps(self.get('msgContent_'))) if self.get('msgContent_') is not None else '')

APIConnectPreparedGroup_Response = CR.StartedConnectionToGroup | CR.ChatCmdError


# Connect to existing contact via address in its profile.
# Network usage: interactive.
class APIConnectContactViaAddress(TypedDict):
    userId: int  # int64
    incognito: bool
    contactId: int  # int64


def APIConnectContactViaAddress_cmd_string(self: APIConnectContactViaAddress) -> str:
    return '/_connect contact ' + str(self['userId']) + (' incognito=on' if self['incognito'] else '') + ' ' + str(self['contactId'])

APIConnectContactViaAddress_Response = CR.SentInvitationToContact | CR.ChatCmdError


# Accept contact request.
# Network usage: interactive.
class APIAcceptContact(TypedDict):
    contactReqId: int  # int64


def APIAcceptContact_cmd_string(self: APIAcceptContact) -> str:
    return '/_accept ' + str(self['contactReqId'])

APIAcceptContact_Response = CR.AcceptingContactRequest | CR.ChatCmdError


# Reject contact request. The user who sent the request is **not notified**.
# Network usage: no.
class APIRejectContact(TypedDict):
    contactReqId: int  # int64
    notify: bool


def APIRejectContact_cmd_string(self: APIRejectContact) -> str:
    return '/_reject ' + str(self['contactReqId'])

APIRejectContact_Response = CR.ContactRequestRejected | CR.ChatCmdError


# Chat commands
# Commands to list and delete conversations.

# Get contacts.
# Network usage: no.
class APIListContacts(TypedDict):
    userId: int  # int64


def APIListContacts_cmd_string(self: APIListContacts) -> str:
    return '/_contacts ' + str(self['userId'])

APIListContacts_Response = CR.ContactsList | CR.ChatCmdError


# Get groups.
# Network usage: no.
class APIListGroups(TypedDict):
    userId: int  # int64
    contactId_: NotRequired[int]  # int64
    search: NotRequired[str]


def APIListGroups_cmd_string(self: APIListGroups) -> str:
    return '/_groups ' + str(self['userId']) + ((' @' + str(self.get('contactId_'))) if self.get('contactId_') is not None else '') + ((' ' + self.get('search')) if self.get('search') is not None else '')

APIListGroups_Response = CR.GroupsList | CR.ChatCmdError


# Get chat previews. Supports time-based pagination — use this instead of APIListContacts / APIListGroups when scanning at scale (those load every record into memory and fail on large databases).
# Network usage: no.
class APIGetChats(TypedDict):
    userId: int  # int64
    pendingConnections: bool
    pagination: NotRequired["T.PaginationByTime"]
    query: "T.ChatListQuery"


def APIGetChats_cmd_string(self: APIGetChats) -> str:
    return '/_get chats ' + str(self['userId']) + (' pcc=on' if self['pendingConnections'] else '') + ((' ' + T.PaginationByTime_cmd_string(self.get('pagination'))) if self.get('pagination') is not None else '') + ' ' + json.dumps(self['query'])

APIGetChats_Response = CR.ApiChats | CR.ChatCmdError


# Get chat messages.
# Network usage: no.
class APIGetChat(TypedDict):
    chatRef: "T.ChatRef"
    contentTag: NotRequired["T.MsgContentTag"]
    chatPagination: "T.ChatPagination"
    search: NotRequired[str]


def APIGetChat_cmd_string(self: APIGetChat) -> str:
    return '/_get chat ' + T.ChatRef_cmd_string(self['chatRef']) + ((' content=' + str(self.get('contentTag'))) if self.get('contentTag') is not None else '') + ' ' + T.ChatPagination_cmd_string(self['chatPagination']) + ((' search=' + self.get('search')) if self.get('search') is not None else '')

APIGetChat_Response = CR.ApiChat | CR.ChatCmdError


# Mark messages as read.
# Network usage: no.
class APIChatItemsRead(TypedDict):
    chatRef: "T.ChatRef"
    chatItemIds: list[int]  # int64, non-empty


def APIChatItemsRead_cmd_string(self: APIChatItemsRead) -> str:
    return '/_read chat items ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + ','.join(map(str, self['chatItemIds']))

APIChatItemsRead_Response = CR.ItemsReadForChat | CR.ChatCmdError


# Get contact information.
# Network usage: no.
class APIContactInfo(TypedDict):
    contactId: int  # int64


def APIContactInfo_cmd_string(self: APIContactInfo) -> str:
    return '/_info @' + str(self['contactId'])

APIContactInfo_Response = CR.ContactInfo | CR.ChatCmdError


# Get message information.
# Network usage: no.
class APIGetChatItemInfo(TypedDict):
    chatRef: "T.ChatRef"
    chatItemId: int  # int64


def APIGetChatItemInfo_cmd_string(self: APIGetChatItemInfo) -> str:
    return '/_get item info ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + str(self['chatItemId'])

APIGetChatItemInfo_Response = CR.ChatItemInfo | CR.ChatCmdError


# Delete chat. For groups, the full mode deletes the group, and the entity mode keeps the conversation and requires the active owner; other modes are refused. A notice is accepted for contacts on version 23 or later and for the customer of a business chat: the deletion is silent, and the peer's app does not connect via the user's address while the notice lasts.
# Network usage: background.
class APIDeleteChat(TypedDict):
    chatRef: "T.ChatRef"
    chatDeleteMode: "T.ChatDeleteMode"
    notice: NotRequired["T.LinkNotice"]


def APIDeleteChat_cmd_string(self: APIDeleteChat) -> str:
    return '/_delete ' + T.ChatRef_cmd_string(self['chatRef']) + ' ' + T.ChatDeleteMode_cmd_string(self['chatDeleteMode']) + ((' notice=' + json.dumps(self.get('notice'))) if self.get('notice') is not None else '')

APIDeleteChat_Response = CR.ContactDeleted | CR.ContactConnectionDeleted | CR.GroupDeletedUser | CR.ChatCmdError


# Set group custom data.
# Network usage: no.
class APISetGroupCustomData(TypedDict):
    groupId: int  # int64
    customData: NotRequired[dict[str, object]]


def APISetGroupCustomData_cmd_string(self: APISetGroupCustomData) -> str:
    return '/_set custom #' + str(self['groupId']) + ((' ' + json.dumps(self.get('customData'))) if self.get('customData') is not None else '')

APISetGroupCustomData_Response = CR.CmdOk | CR.ChatCmdError


# Set contact custom data.
# Network usage: no.
class APISetContactCustomData(TypedDict):
    contactId: int  # int64
    customData: NotRequired[dict[str, object]]


def APISetContactCustomData_cmd_string(self: APISetContactCustomData) -> str:
    return '/_set custom @' + str(self['contactId']) + ((' ' + json.dumps(self.get('customData'))) if self.get('customData') is not None else '')

APISetContactCustomData_Response = CR.CmdOk | CR.ChatCmdError


# Set auto-accept member contacts.
# Network usage: no.
class APISetUserAutoAcceptMemberContacts(TypedDict):
    userId: int  # int64
    onOff: bool


def APISetUserAutoAcceptMemberContacts_cmd_string(self: APISetUserAutoAcceptMemberContacts) -> str:
    return '/_set accept member contacts ' + str(self['userId']) + ' ' + ('on' if self['onOff'] else 'off')

APISetUserAutoAcceptMemberContacts_Response = CR.CmdOk | CR.ChatCmdError


# Set auto-accept group invitations.
# Network usage: no.
class APISetUserAutoAcceptGroupInvitations(TypedDict):
    userId: int  # int64
    onOff: bool


def APISetUserAutoAcceptGroupInvitations_cmd_string(self: APISetUserAutoAcceptGroupInvitations) -> str:
    return '/_set accept group invitations ' + str(self['userId']) + ' ' + ('on' if self['onOff'] else 'off')

APISetUserAutoAcceptGroupInvitations_Response = CR.CmdOk | CR.ChatCmdError


# User profile commands
# Most bots don't need to use these commands, as bot profile can be configured manually via CLI or desktop client. These commands can be used by bots that need to manage multiple user profiles (e.g., the profiles of support agents).

# Get active user profile.
# Network usage: no.
class ShowActiveUser(TypedDict):
    pass


def ShowActiveUser_cmd_string(self: ShowActiveUser) -> str:
    return '/user'

ShowActiveUser_Response = CR.ActiveUser | CR.ChatCmdError


# Create new user profile.
# Network usage: no.
class CreateActiveUser(TypedDict):
    newUser: "T.NewUser"


def CreateActiveUser_cmd_string(self: CreateActiveUser) -> str:
    return '/_create user ' + json.dumps(self['newUser'])

CreateActiveUser_Response = CR.ActiveUser | CR.ChatCmdError


# Get all user profiles.
# Network usage: no.
class ListUsers(TypedDict):
    pass


def ListUsers_cmd_string(self: ListUsers) -> str:
    return '/users'

ListUsers_Response = CR.UsersList | CR.ChatCmdError


# Set active user profile.
# Network usage: no.
class APISetActiveUser(TypedDict):
    userId: int  # int64
    viewPwd: NotRequired[str]


def APISetActiveUser_cmd_string(self: APISetActiveUser) -> str:
    return '/_user ' + str(self['userId']) + ((' ' + json.dumps(self.get('viewPwd'))) if self.get('viewPwd') is not None else '')

APISetActiveUser_Response = CR.ActiveUser | CR.ChatCmdError


# Delete user profile.
# Network usage: background.
class APIDeleteUser(TypedDict):
    userId: int  # int64
    delSMPQueues: bool
    viewPwd: NotRequired[str]


def APIDeleteUser_cmd_string(self: APIDeleteUser) -> str:
    return '/_delete user ' + str(self['userId']) + ' del_smp=' + ('on' if self['delSMPQueues'] else 'off') + ((' ' + json.dumps(self.get('viewPwd'))) if self.get('viewPwd') is not None else '')

APIDeleteUser_Response = CR.CmdOk | CR.ChatCmdError


# Update user profile.
# Network usage: background.
class APIUpdateProfile(TypedDict):
    userId: int  # int64
    profile: "T.Profile"


def APIUpdateProfile_cmd_string(self: APIUpdateProfile) -> str:
    return '/_profile ' + str(self['userId']) + ' ' + json.dumps(self['profile'])

APIUpdateProfile_Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError


# Configure chat preference overrides for the contact.
# Network usage: background.
class APISetContactPrefs(TypedDict):
    contactId: int  # int64
    preferences: "T.Preferences"


def APISetContactPrefs_cmd_string(self: APISetContactPrefs) -> str:
    return '/_set prefs @' + str(self['contactId']) + ' ' + json.dumps(self['preferences'])

APISetContactPrefs_Response = CR.ContactPrefsUpdated | CR.ChatCmdError


# Service commands
# Bots with a double ratchet address can answer service requests.

# Send a reply to a received service request. Returns the connection ID that correlates the reply delivery event.
# Network usage: background.
class APISendServiceResponse(TypedDict):
    userId: int  # int64
    requestId: str
    responseData: dict[str, object]


def APISendServiceResponse_cmd_string(self: APISendServiceResponse) -> str:
    return '/_service_response ' + str(self['userId']) + ' ' + self['requestId'] + ' ' + json.dumps(self['responseData'])

APISendServiceResponse_Response = CR.ServiceReplyAccepted | CR.ChatCmdError


# Chat management
# These commands should not be used with CLI-based bots

# Start chat controller.
# Network usage: no.
class StartChat(TypedDict):
    mainApp: bool
    enableSndFiles: bool
    serviceRequests: bool


def StartChat_cmd_string(self: StartChat) -> str:
    return '/_start' + ' main=' + ('on' if self['mainApp'] else 'off') + (' snd_files=off' if not self['enableSndFiles'] else '') + (' service_requests=on' if self['serviceRequests'] else '')

StartChat_Response = CR.ChatStarted | CR.ChatRunning


# Stop chat controller.
# Network usage: no.
class APIStopChat(TypedDict):
    pass


def APIStopChat_cmd_string(self: APIStopChat) -> str:
    return '/_stop'

APIStopChat_Response = CR.ChatStopped


# Get network configuration.
# Network usage: no.
class APIGetNetworkConfig(TypedDict):
    pass


def APIGetNetworkConfig_cmd_string(self: APIGetNetworkConfig) -> str:
    return '/network'

APIGetNetworkConfig_Response = CR.NetworkConfig | CR.ChatCmdError


# Set network configuration.
# Network usage: background.
class APISetNetworkConfig(TypedDict):
    networkConfig: "T.NetworkConfig"


def APISetNetworkConfig_cmd_string(self: APISetNetworkConfig) -> str:
    return '/_network ' + json.dumps(self['networkConfig'])

APISetNetworkConfig_Response = CR.CmdOk | CR.ChatCmdError


# Get user servers and chat relays, grouped by operator.
# Network usage: no.
class APIGetUserServers(TypedDict):
    userId: int  # int64


def APIGetUserServers_cmd_string(self: APIGetUserServers) -> str:
    return '/_servers ' + str(self['userId'])

APIGetUserServers_Response = CR.UserServers | CR.ChatCmdError


# Remote control commands
# Allows a bot to accept an incoming remote control session from a SimpleX Desktop client, giving the desktop live access to the bot's SimpleX instance.

# Connect to a remote controller using an OOB invitation link.
# Network usage: interactive.
class ConnectRemoteCtrl(TypedDict):
    remoteInvitation: str


def ConnectRemoteCtrl_cmd_string(self: ConnectRemoteCtrl) -> str:
    return '/crc ' + self['remoteInvitation']

ConnectRemoteCtrl_Response = CR.RemoteCtrlConnecting | CR.ChatCmdError


# Verify the remote controller session code to complete the connection.
# Network usage: no.
class VerifyRemoteCtrlSession(TypedDict):
    sessionCode: str


def VerifyRemoteCtrlSession_cmd_string(self: VerifyRemoteCtrlSession) -> str:
    return '/verify remote ctrl ' + self['sessionCode']

VerifyRemoteCtrlSession_Response = CR.RemoteCtrlConnected | CR.ChatCmdError

