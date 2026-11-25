// API Commands
// This file is generated automatically.

import * as T from "./types"

import {CR} from "./responses"

// Address commands
// Bots can use these commands to automatically check and create address when initialized

// Create bot address.
// Network usage: interactive.
export interface APICreateMyAddress {
  userId: number // int64
  pqRatchet?: boolean
}

export namespace APICreateMyAddress {
  export type Response = CR.UserContactLinkCreated | CR.ChatCmdError

  export function cmdString(self: APICreateMyAddress): string {
    return '/_address ' + self.userId + (typeof self.pqRatchet == 'boolean' ? ' pq_ratchet=' + (self.pqRatchet ? 'on' : 'off') : '')
  }
}

// Delete bot address.
// Network usage: background.
export interface APIDeleteMyAddress {
  userId: number // int64
}

export namespace APIDeleteMyAddress {
  export type Response = CR.UserContactLinkDeleted | CR.ChatCmdError

  export function cmdString(self: APIDeleteMyAddress): string {
    return '/_delete_address ' + self.userId
  }
}

// Get bot address and settings.
// Network usage: no.
export interface APIShowMyAddress {
  userId: number // int64
}

export namespace APIShowMyAddress {
  export type Response = CR.UserContactLink | CR.ChatCmdError

  export function cmdString(self: APIShowMyAddress): string {
    return '/_show_address ' + self.userId
  }
}

// Add address to bot profile.
// Network usage: interactive.
export interface APISetProfileAddress {
  userId: number // int64
  enable: boolean
}

export namespace APISetProfileAddress {
  export type Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError

  export function cmdString(self: APISetProfileAddress): string {
    return '/_profile_address ' + self.userId + ' ' + (self.enable ? 'on' : 'off')
  }
}

// Set or remove SimpleX name of bot address. The name must be registered with the address short link.
// Network usage: interactive.
export interface APISetUserDomain {
  userId: number // int64
  simplexDomain?: string
}

export namespace APISetUserDomain {
  export type Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError

  export function cmdString(self: APISetUserDomain): string {
    return '/_set domain ' + self.userId + (self.simplexDomain ? ' ' + self.simplexDomain : '')
  }
}

// Set bot address settings.
// Network usage: interactive.
export interface APISetAddressSettings {
  userId: number // int64
  pqRatchet?: boolean
  settings: T.AddressSettings
}

export namespace APISetAddressSettings {
  export type Response = CR.UserContactLinkUpdated | CR.ChatCmdError

  export function cmdString(self: APISetAddressSettings): string {
    return '/_address_settings ' + self.userId + (typeof self.pqRatchet == 'boolean' ? ' pq_ratchet=' + (self.pqRatchet ? 'on' : 'off') : '') + ' ' + JSON.stringify(self.settings)
  }
}

// Message commands
// Commands to send, update, delete, moderate messages and set message reactions

// Send messages.
// Network usage: background.
export interface APISendMessages {
  sendRef: T.ChatRef
  liveMessage: boolean
  ttl?: number // int
  signMessages: boolean
  composedMessages: T.ComposedMessage[] // non-empty
}

export namespace APISendMessages {
  export type Response = CR.NewChatItems | CR.ChatCmdError

  export function cmdString(self: APISendMessages): string {
    return '/_send ' + T.ChatRef.cmdString(self.sendRef) + (self.liveMessage ? ' live=on' : '') + (self.ttl ? ' ttl=' + self.ttl : '') + (self.signMessages ? ' sign=on' : '') + ' json ' + JSON.stringify(self.composedMessages)
  }
}

// Update message. In groups, as_new=on moves it to the end of the chat.
// Network usage: background.
export interface APIUpdateChatItem {
  chatRef: T.ChatRef
  chatItemId: number // int64
  liveMessage: boolean
  asNew: boolean
  updatedMessage: T.UpdatedMessage
}

export namespace APIUpdateChatItem {
  export type Response = CR.ChatItemUpdated | CR.ChatItemNotChanged | CR.ChatCmdError

  export function cmdString(self: APIUpdateChatItem): string {
    return '/_update item ' + T.ChatRef.cmdString(self.chatRef) + ' ' + self.chatItemId + (self.liveMessage ? ' live=on' : '') + (self.asNew ? ' as_new=on' : '') + ' json ' + JSON.stringify(self.updatedMessage)
  }
}

// Delete message.
// Network usage: background.
export interface APIDeleteChatItem {
  chatRef: T.ChatRef
  chatItemIds: number[] // int64, non-empty
  deleteMode: T.CIDeleteMode
}

export namespace APIDeleteChatItem {
  export type Response = CR.ChatItemsDeleted | CR.ChatCmdError

  export function cmdString(self: APIDeleteChatItem): string {
    return '/_delete item ' + T.ChatRef.cmdString(self.chatRef) + ' ' + self.chatItemIds.join(',') + ' ' + self.deleteMode
  }
}

// Moderate message. Requires Moderator role (and higher than message author's).
// Network usage: background.
export interface APIDeleteMemberChatItem {
  groupId: number // int64
  chatItemIds: number[] // int64, non-empty
}

export namespace APIDeleteMemberChatItem {
  export type Response = CR.ChatItemsDeleted | CR.ChatCmdError

  export function cmdString(self: APIDeleteMemberChatItem): string {
    return '/_delete member item #' + self.groupId + ' ' + self.chatItemIds.join(',')
  }
}

// Add/remove message reaction.
// Network usage: background.
export interface APIChatItemReaction {
  chatRef: T.ChatRef
  chatItemId: number // int64
  add: boolean
  reaction: T.MsgReaction
}

export namespace APIChatItemReaction {
  export type Response = CR.ChatItemReaction | CR.ChatCmdError

  export function cmdString(self: APIChatItemReaction): string {
    return '/_reaction ' + T.ChatRef.cmdString(self.chatRef) + ' ' + self.chatItemId + ' ' + (self.add ? 'on' : 'off') + ' ' + JSON.stringify(self.reaction)
  }
}

// Share user address card
// Network usage: no.
export interface APIShareMyAddress {
  toSendRef: T.ChatRef
}

export namespace APIShareMyAddress {
  export type Response = CR.ChatMsgContent

  export function cmdString(self: APIShareMyAddress): string {
    return '/_share address ' + T.ChatRef.cmdString(self.toSendRef)
  }
}

// Share channel address
// Network usage: no.
export interface APIShareChatMsgContent {
  shareChatRef: T.ChatRef
  toSendRef: T.ChatRef
}

export namespace APIShareChatMsgContent {
  export type Response = CR.ChatMsgContent

  export function cmdString(self: APIShareChatMsgContent): string {
    return '/_share chat content ' + T.ChatRef.cmdString(self.shareChatRef) + ' ' + T.ChatRef.cmdString(self.toSendRef)
  }
}

// File commands
// Commands to receive and to cancel files. Files are sent as part of the message, there are no separate commands to send files.

// Receive file.
// Network usage: no.
export interface ReceiveFile {
  fileId: number // int64
  userApprovedRelays: boolean
  storeEncrypted?: boolean
  fileInline?: boolean
  filePath?: string
}

export namespace ReceiveFile {
  export type Response = CR.RcvFileAccepted | CR.RcvFileAcceptedSndCancelled | CR.ChatCmdError

  export function cmdString(self: ReceiveFile): string {
    return '/freceive ' + self.fileId + (self.userApprovedRelays ? ' approved_relays=on' : '') + (typeof self.storeEncrypted == 'boolean' ? ' encrypt=' + (self.storeEncrypted ? 'on' : 'off') : '') + (typeof self.fileInline == 'boolean' ? ' inline=' + (self.fileInline ? 'on' : 'off') : '') + (self.filePath ? ' ' + self.filePath : '')
  }
}

// Cancel file.
// Network usage: background.
export interface CancelFile {
  fileId: number // int64
}

export namespace CancelFile {
  export type Response = CR.SndFileCancelled | CR.RcvFileCancelled | CR.ChatCmdError

  export function cmdString(self: CancelFile): string {
    return '/fcancel ' + self.fileId
  }
}

// Group commands
// Commands to manage and moderate groups. These commands can be used with business chats as well - they are groups. E.g., a common scenario would be to add human agents to business chat with the customer who connected via business address.

// Add contact to group. Requires bot to have Admin role.
// Network usage: interactive.
export interface APIAddMember {
  groupId: number // int64
  contactId: number // int64
  memberRole: T.GroupMemberRole
}

export namespace APIAddMember {
  export type Response = CR.SentGroupInvitation | CR.ChatCmdError

  export function cmdString(self: APIAddMember): string {
    return '/_add #' + self.groupId + ' ' + self.contactId + ' ' + self.memberRole
  }
}

// Add member of another group to group. Requires bot to have Admin role in the group, and direct messages allowed for its role in another group.
// Network usage: interactive.
export interface APIAddMemberViaGroup {
  groupId: number // int64
  viaGroupId: number // int64
  groupMemberId: number // int64
  memberRole: T.GroupMemberRole
}

export namespace APIAddMemberViaGroup {
  export type Response = CR.SentGroupInvitationViaGroup | CR.ChatCmdError

  export function cmdString(self: APIAddMemberViaGroup): string {
    return '/_add #' + self.groupId + ' #' + self.viaGroupId + ' ' + self.groupMemberId + ' ' + self.memberRole
  }
}

// Join group.
// Network usage: interactive.
export interface APIJoinGroup {
  groupId: number // int64
}

export namespace APIJoinGroup {
  export type Response = CR.UserAcceptedGroupSent | CR.ChatCmdError

  export function cmdString(self: APIJoinGroup): string {
    return '/_join #' + self.groupId
  }
}

// Accept group member. Requires Admin role.
// Network usage: background.
export interface APIAcceptMember {
  groupId: number // int64
  groupMemberId: number // int64
  memberRole: T.GroupMemberRole
}

export namespace APIAcceptMember {
  export type Response = CR.MemberAccepted | CR.ChatCmdError

  export function cmdString(self: APIAcceptMember): string {
    return '/_accept member #' + self.groupId + ' ' + self.groupMemberId + ' ' + self.memberRole
  }
}

// Set members role. Requires Admin role.
// Network usage: background.
export interface APIMembersRole {
  groupId: number // int64
  groupMemberIds: number[] // int64, non-empty
  memberRole: T.GroupMemberRole
}

export namespace APIMembersRole {
  export type Response = CR.MembersRoleUser | CR.ChatCmdError

  export function cmdString(self: APIMembersRole): string {
    return '/_member role #' + self.groupId + ' ' + self.groupMemberIds.join(',') + ' ' + self.memberRole
  }
}

// Block members. Requires Moderator role.
// Network usage: background.
export interface APIBlockMembersForAll {
  groupId: number // int64
  groupMemberIds: number[] // int64, non-empty
  blocked: boolean
}

export namespace APIBlockMembersForAll {
  export type Response = CR.MembersBlockedForAllUser | CR.ChatCmdError

  export function cmdString(self: APIBlockMembersForAll): string {
    return '/_block #' + self.groupId + ' ' + self.groupMemberIds.join(',') + ' blocked=' + (self.blocked ? 'on' : 'off')
  }
}

// Remove members. Requires Admin role. With notice, the removal is silent, and the removed member's app does not rejoin via the group link while the notice lasts. A notice is refused for relays, members with Moderator role or above, members that are not current or pending, and members on versions before 23.
// Network usage: background.
export interface APIRemoveMembers {
  groupId: number // int64
  groupMemberIds: number[] // int64, non-empty
  withMessages: boolean
  notice?: T.LinkNotice
}

export namespace APIRemoveMembers {
  export type Response = CR.UserDeletedMembers | CR.ChatCmdError

  export function cmdString(self: APIRemoveMembers): string {
    return '/_remove #' + self.groupId + ' ' + self.groupMemberIds.join(',') + (self.withMessages ? ' messages=on' : '') + (self.notice ? ' notice=' + JSON.stringify(self.notice) : '')
  }
}

// Leave group.
// Network usage: background.
export interface APILeaveGroup {
  groupId: number // int64
}

export namespace APILeaveGroup {
  export type Response = CR.LeftMemberUser | CR.ChatCmdError

  export function cmdString(self: APILeaveGroup): string {
    return '/_leave #' + self.groupId
  }
}

// Get group members.
// Network usage: no.
export interface APIListMembers {
  groupId: number // int64
}

export namespace APIListMembers {
  export type Response = CR.GroupMembers | CR.ChatCmdError

  export function cmdString(self: APIListMembers): string {
    return '/_members #' + self.groupId
  }
}

// Create a direct message contact with a group member.
// Network usage: interactive.
export interface APICreateMemberContact {
  groupId: number // int64
  groupMemberId: number // int64
}

export namespace APICreateMemberContact {
  export type Response = CR.NewMemberContact | CR.ChatCmdError

  export function cmdString(self: APICreateMemberContact): string {
    return '/_create member contact #' + self.groupId + ' ' + self.groupMemberId
  }
}

// Send a direct message invitation to a group member contact.
// Network usage: background.
export interface APISendMemberContactInvitation {
  contactId: number // int64
  msgContent_?: T.MsgContent
}

export namespace APISendMemberContactInvitation {
  export type Response = CR.NewMemberContactSentInv | CR.ChatCmdError

  export function cmdString(self: APISendMemberContactInvitation): string {
    return '/_invite member contact @' + self.contactId + (self.msgContent_ ? ' json ' + JSON.stringify(self.msgContent_) : '')
  }
}

// Create group.
// Network usage: no.
export interface APINewGroup {
  userId: number // int64
  incognito: boolean
  groupProfile: T.GroupProfile
}

export namespace APINewGroup {
  export type Response = CR.GroupCreated | CR.ChatCmdError

  export function cmdString(self: APINewGroup): string {
    return '/_group ' + self.userId + (self.incognito ? ' incognito=on' : '') + ' ' + JSON.stringify(self.groupProfile)
  }
}

// Create public group.
// Network usage: interactive.
export interface APINewPublicGroup {
  userId: number // int64
  incognito: boolean
  relayIds: number[] // int64, non-empty
  groupProfile: T.GroupProfile
}

export namespace APINewPublicGroup {
  export type Response = CR.PublicGroupCreated | CR.PublicGroupCreationFailed | CR.ChatCmdError

  export function cmdString(self: APINewPublicGroup): string {
    return '/_public group ' + self.userId + (self.incognito ? ' incognito=on' : '') + ' ' + self.relayIds.join(',') + ' ' + JSON.stringify(self.groupProfile)
  }
}

// Get group relays.
// Network usage: no.
export interface APIGetGroupRelays {
  groupId: number // int64
}

export namespace APIGetGroupRelays {
  export type Response = CR.GroupRelays | CR.ChatCmdError

  export function cmdString(self: APIGetGroupRelays): string {
    return '/_get relays #' + self.groupId
  }
}

// Add relays to group.
// Network usage: interactive.
export interface APIAddGroupRelays {
  groupId: number // int64
  relayIds: number[] // int64, non-empty
}

export namespace APIAddGroupRelays {
  export type Response = CR.GroupRelaysAdded | CR.GroupRelaysAddFailed | CR.ChatCmdError

  export function cmdString(self: APIAddGroupRelays): string {
    return '/_add relays #' + self.groupId + ' ' + self.relayIds.join(',')
  }
}

// Clear relay rejection for a channel (relay operator).
// Network usage: background.
export interface APIAllowRelayGroup {
  groupId: number // int64
}

export namespace APIAllowRelayGroup {
  export type Response = CR.RelayGroupAllowed | CR.ChatCmdError

  export function cmdString(self: APIAllowRelayGroup): string {
    return '/_relay allow #' + self.groupId
  }
}

// Update group profile.
// Network usage: background.
export interface APIUpdateGroupProfile {
  groupId: number // int64
  groupProfile: T.GroupProfile
}

export namespace APIUpdateGroupProfile {
  export type Response = CR.GroupUpdated | CR.ChatCmdError

  export function cmdString(self: APIUpdateGroupProfile): string {
    return '/_group_profile #' + self.groupId + ' ' + JSON.stringify(self.groupProfile)
  }
}

// Verify group domain
// Network usage: interactive.
export interface APIVerifyGroupDomain {
  groupId: number // int64
}

export namespace APIVerifyGroupDomain {
  export type Response = CR.GroupDomainVerified

  export function cmdString(self: APIVerifyGroupDomain): string {
    return '/_verify domain #' + self.groupId
  }
}

// Group link commands
// These commands can be used by bots that manage multiple public groups

// Create group link.
// Network usage: interactive.
export interface APICreateGroupLink {
  groupId: number // int64
  memberRole: T.GroupMemberRole
}

export namespace APICreateGroupLink {
  export type Response = CR.GroupLinkCreated | CR.ChatCmdError

  export function cmdString(self: APICreateGroupLink): string {
    return '/_create link #' + self.groupId + ' ' + self.memberRole
  }
}

// Set member role for group link.
// Network usage: no.
export interface APIGroupLinkMemberRole {
  groupId: number // int64
  memberRole: T.GroupMemberRole
}

export namespace APIGroupLinkMemberRole {
  export type Response = CR.GroupLink | CR.ChatCmdError

  export function cmdString(self: APIGroupLinkMemberRole): string {
    return '/_set link role #' + self.groupId + ' ' + self.memberRole
  }
}

// Delete group link.
// Network usage: background.
export interface APIDeleteGroupLink {
  groupId: number // int64
}

export namespace APIDeleteGroupLink {
  export type Response = CR.GroupLinkDeleted | CR.ChatCmdError

  export function cmdString(self: APIDeleteGroupLink): string {
    return '/_delete link #' + self.groupId
  }
}

// Get group link.
// Network usage: no.
export interface APIGetGroupLink {
  groupId: number // int64
}

export namespace APIGetGroupLink {
  export type Response = CR.GroupLink | CR.ChatCmdError

  export function cmdString(self: APIGetGroupLink): string {
    return '/_get link #' + self.groupId
  }
}

// Create group member link: a 1-time invitation link to the group for one member. The member can send messages before the host is online.
// Network usage: interactive.
export interface APICreateMemberLink {
  groupId: number // int64
}

export namespace APICreateMemberLink {
  export type Response = CR.MemberLinkCreated | CR.ChatCmdError

  export function cmdString(self: APICreateMemberLink): string {
    return '/_create member link #' + self.groupId
  }
}

// Connection commands
// These commands may be used to create connections. Most bots do not need to use them - bot users will connect via bot address with auto-accept enabled.

// Create 1-time invitation link.
// Network usage: interactive.
export interface APIAddContact {
  userId: number // int64
  incognito: boolean
}

export namespace APIAddContact {
  export type Response = CR.Invitation | CR.ChatCmdError

  export function cmdString(self: APIAddContact): string {
    return '/_connect ' + self.userId + (self.incognito ? ' incognito=on' : '')
  }
}

// Determine SimpleX link type and if the bot is already connected via this link or name.
// Network usage: interactive.
export interface APIConnectPlan {
  userId: number // int64
  connectTarget?: string
  resolveMode: T.PlanResolveMode
  linkOwnerSig?: T.LinkOwnerSig
}

export namespace APIConnectPlan {
  export type Response = CR.ConnectionPlan | CR.ChatCmdError

  export function cmdString(self: APIConnectPlan): string {
    return '/_connect plan ' + self.userId + ' ' + self.connectTarget + T.PlanResolveMode.cmdString(self.resolveMode) + (self.linkOwnerSig ? ' sig=' + JSON.stringify(self.linkOwnerSig) : '')
  }
}

// Connect via prepared SimpleX link. The link can be 1-time invitation link, contact address or group link.
// Network usage: interactive.
export interface APIConnect {
  userId: number // int64
  incognito: boolean
  preparedLink_?: T.CreatedConnLink
}

export namespace APIConnect {
  export type Response = CR.SentConfirmation | CR.ContactAlreadyExists | CR.SentInvitation | CR.ChatCmdError

  export function cmdString(self: APIConnect): string {
    return '/_connect ' + self.userId + (self.incognito ? ' incognito=on' : '') + (self.preparedLink_ ? ' ' + T.CreatedConnLink.cmdString(self.preparedLink_) : '')
  }
}

// Connect via SimpleX link or name as string in the active user profile.
// Network usage: interactive.
export interface Connect {
  incognito: boolean
  connTarget_?: string
}

export namespace Connect {
  export type Response = 
    | CR.SentConfirmation
    | CR.ContactAlreadyExists
    | CR.SentInvitation
    | CR.ConnectionPlan
    | CR.SentInvitationToContact
    | CR.StartedConnectionToContact
    | CR.StartedConnectionToGroup
    | CR.ChatCmdError

  export function cmdString(self: Connect): string {
    return '/connect' + (self.connTarget_ ? ' ' + self.connTarget_ : '')
  }
}

// Prepare contact chat from link data before connecting.
// Network usage: no.
export interface APIPrepareContact {
  userId: number // int64
  connLink: T.CreatedConnLink
  verifiedDomain?: string
  contactSLinkData: T.ContactShortLinkData
}

export namespace APIPrepareContact {
  export type Response = CR.NewPreparedChat | CR.ChatCmdError

  export function cmdString(self: APIPrepareContact): string {
    return '/_prepare contact ' + self.userId + ' ' + T.CreatedConnLink.cmdString(self.connLink) + (self.verifiedDomain ? ' domain=' + self.verifiedDomain : '') + ' ' + JSON.stringify(self.contactSLinkData)
  }
}

// Prepare group chat from link data before connecting.
// Network usage: no.
export interface APIPrepareGroup {
  userId: number // int64
  connLinkContact: T.CreatedConnLink
  direct: boolean
  verifiedDomain?: string
  groupSLinkData: T.GroupShortLinkData
}

export namespace APIPrepareGroup {
  export type Response = CR.NewPreparedChat | CR.ChatCmdError

  export function cmdString(self: APIPrepareGroup): string {
    return '/_prepare group ' + self.userId + ' ' + T.CreatedConnLink.cmdString(self.connLinkContact) + (!self.direct ? ' direct=off' : '') + (self.verifiedDomain ? ' domain=' + self.verifiedDomain : '') + ' ' + JSON.stringify(self.groupSLinkData)
  }
}

// Prepare group chat from group member link data before connecting. Connect with APIConnectPreparedGroup.
// Network usage: no.
export interface APIPrepareMemberLinkGroup {
  userId: number // int64
  connLinkInvitation: T.CreatedConnLink
  groupInvLinkData: T.GroupInvLinkData
}

export namespace APIPrepareMemberLinkGroup {
  export type Response = CR.NewPreparedChat | CR.ChatCmdError

  export function cmdString(self: APIPrepareMemberLinkGroup): string {
    return '/_prepare member link ' + self.userId + ' ' + T.CreatedConnLink.cmdString(self.connLinkInvitation) + ' ' + JSON.stringify(self.groupInvLinkData)
  }
}

// Connect to prepared contact.
// Network usage: interactive.
export interface APIConnectPreparedContact {
  contactId: number // int64
  incognito: boolean
  msgContent_?: T.MsgContent
}

export namespace APIConnectPreparedContact {
  export type Response = CR.StartedConnectionToContact | CR.ContactAlreadyExists | CR.ChatCmdError

  export function cmdString(self: APIConnectPreparedContact): string {
    return '/_connect contact @' + self.contactId + (self.incognito ? ' incognito=on' : '') + (self.msgContent_ ? ' json ' + JSON.stringify(self.msgContent_) : '')
  }
}

// Connect to prepared group.
// Network usage: interactive.
export interface APIConnectPreparedGroup {
  groupId: number // int64
  incognito: boolean
  ownerContact?: T.GroupOwnerContact
  msgContent_?: T.MsgContent
}

export namespace APIConnectPreparedGroup {
  export type Response = CR.StartedConnectionToGroup | CR.ChatCmdError

  export function cmdString(self: APIConnectPreparedGroup): string {
    return '/_connect group #' + self.groupId + (self.incognito ? ' incognito=on' : '') + (self.ownerContact ? ' ' + T.GroupOwnerContact.cmdString(self.ownerContact) : '') + (self.msgContent_ ? ' json ' + JSON.stringify(self.msgContent_) : '')
  }
}

// Connect to existing contact via address in its profile.
// Network usage: interactive.
export interface APIConnectContactViaAddress {
  userId: number // int64
  incognito: boolean
  contactId: number // int64
}

export namespace APIConnectContactViaAddress {
  export type Response = CR.SentInvitationToContact | CR.ChatCmdError

  export function cmdString(self: APIConnectContactViaAddress): string {
    return '/_connect contact ' + self.userId + (self.incognito ? ' incognito=on' : '') + ' ' + self.contactId
  }
}

// Accept contact request.
// Network usage: interactive.
export interface APIAcceptContact {
  contactReqId: number // int64
}

export namespace APIAcceptContact {
  export type Response = CR.AcceptingContactRequest | CR.ChatCmdError

  export function cmdString(self: APIAcceptContact): string {
    return '/_accept ' + self.contactReqId
  }
}

// Reject contact request. The user who sent the request is **not notified**.
// Network usage: no.
export interface APIRejectContact {
  contactReqId: number // int64
  notify: boolean
}

export namespace APIRejectContact {
  export type Response = CR.ContactRequestRejected | CR.ChatCmdError

  export function cmdString(self: APIRejectContact): string {
    return '/_reject ' + self.contactReqId
  }
}

// Chat commands
// Commands to list and delete conversations.

// Get contacts.
// Network usage: no.
export interface APIListContacts {
  userId: number // int64
}

export namespace APIListContacts {
  export type Response = CR.ContactsList | CR.ChatCmdError

  export function cmdString(self: APIListContacts): string {
    return '/_contacts ' + self.userId
  }
}

// Get groups.
// Network usage: no.
export interface APIListGroups {
  userId: number // int64
  contactId_?: number // int64
  search?: string
}

export namespace APIListGroups {
  export type Response = CR.GroupsList | CR.ChatCmdError

  export function cmdString(self: APIListGroups): string {
    return '/_groups ' + self.userId + (self.contactId_ ? ' @' + self.contactId_ : '') + (self.search ? ' ' + self.search : '')
  }
}

// Get chat previews. Supports time-based pagination — use this instead of APIListContacts / APIListGroups when scanning at scale (those load every record into memory and fail on large databases).
// Network usage: no.
export interface APIGetChats {
  userId: number // int64
  pendingConnections: boolean
  pagination?: T.PaginationByTime
  query: T.ChatListQuery
}

export namespace APIGetChats {
  export type Response = CR.ApiChats | CR.ChatCmdError

  export function cmdString(self: APIGetChats): string {
    return '/_get chats ' + self.userId + (self.pendingConnections ? ' pcc=on' : '') + (self.pagination ? ' ' + T.PaginationByTime.cmdString(self.pagination) : '') + ' ' + JSON.stringify(self.query)
  }
}

// Get chat messages.
// Network usage: no.
export interface APIGetChat {
  chatRef: T.ChatRef
  contentTag?: T.MsgContentTag
  chatPagination: T.ChatPagination
  search?: string
}

export namespace APIGetChat {
  export type Response = CR.ApiChat | CR.ChatCmdError

  export function cmdString(self: APIGetChat): string {
    return '/_get chat ' + T.ChatRef.cmdString(self.chatRef) + (self.contentTag ? ' content=' + self.contentTag : '') + ' ' + T.ChatPagination.cmdString(self.chatPagination) + (self.search ? ' search=' + self.search : '')
  }
}

// Mark messages as read.
// Network usage: no.
export interface APIChatItemsRead {
  chatRef: T.ChatRef
  chatItemIds: number[] // int64, non-empty
}

export namespace APIChatItemsRead {
  export type Response = CR.ItemsReadForChat | CR.ChatCmdError

  export function cmdString(self: APIChatItemsRead): string {
    return '/_read chat items ' + T.ChatRef.cmdString(self.chatRef) + ' ' + self.chatItemIds.join(',')
  }
}

// Get contact information.
// Network usage: no.
export interface APIContactInfo {
  contactId: number // int64
}

export namespace APIContactInfo {
  export type Response = CR.ContactInfo | CR.ChatCmdError

  export function cmdString(self: APIContactInfo): string {
    return '/_info @' + self.contactId
  }
}

// Get message information.
// Network usage: no.
export interface APIGetChatItemInfo {
  chatRef: T.ChatRef
  chatItemId: number // int64
}

export namespace APIGetChatItemInfo {
  export type Response = CR.ChatItemInfo | CR.ChatCmdError

  export function cmdString(self: APIGetChatItemInfo): string {
    return '/_get item info ' + T.ChatRef.cmdString(self.chatRef) + ' ' + self.chatItemId
  }
}

// Delete chat. For groups, the full mode deletes the group, and the entity mode keeps the conversation and requires the active owner; other modes are refused. A notice is accepted for contacts on version 23 or later and for the customer of a business chat: the deletion is silent, and the peer's app does not connect via the user's address while the notice lasts.
// Network usage: background.
export interface APIDeleteChat {
  chatRef: T.ChatRef
  chatDeleteMode: T.ChatDeleteMode
  notice?: T.LinkNotice
}

export namespace APIDeleteChat {
  export type Response = CR.ContactDeleted | CR.ContactConnectionDeleted | CR.GroupDeletedUser | CR.ChatCmdError

  export function cmdString(self: APIDeleteChat): string {
    return '/_delete ' + T.ChatRef.cmdString(self.chatRef) + ' ' + T.ChatDeleteMode.cmdString(self.chatDeleteMode) + (self.notice ? ' notice=' + JSON.stringify(self.notice) : '')
  }
}

// Set group custom data.
// Network usage: no.
export interface APISetGroupCustomData {
  groupId: number // int64
  customData?: object
}

export namespace APISetGroupCustomData {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APISetGroupCustomData): string {
    return '/_set custom #' + self.groupId + (self.customData ? ' ' + JSON.stringify(self.customData) : '')
  }
}

// Set contact custom data.
// Network usage: no.
export interface APISetContactCustomData {
  contactId: number // int64
  customData?: object
}

export namespace APISetContactCustomData {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APISetContactCustomData): string {
    return '/_set custom @' + self.contactId + (self.customData ? ' ' + JSON.stringify(self.customData) : '')
  }
}

// Set auto-accept member contacts.
// Network usage: no.
export interface APISetUserAutoAcceptMemberContacts {
  userId: number // int64
  onOff: boolean
}

export namespace APISetUserAutoAcceptMemberContacts {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APISetUserAutoAcceptMemberContacts): string {
    return '/_set accept member contacts ' + self.userId + ' ' + (self.onOff ? 'on' : 'off')
  }
}

// Set auto-accept group invitations.
// Network usage: no.
export interface APISetUserAutoAcceptGroupInvitations {
  userId: number // int64
  onOff: boolean
}

export namespace APISetUserAutoAcceptGroupInvitations {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APISetUserAutoAcceptGroupInvitations): string {
    return '/_set accept group invitations ' + self.userId + ' ' + (self.onOff ? 'on' : 'off')
  }
}

// User profile commands
// Most bots don't need to use these commands, as bot profile can be configured manually via CLI or desktop client. These commands can be used by bots that need to manage multiple user profiles (e.g., the profiles of support agents).

// Get active user profile.
// Network usage: no.
export interface ShowActiveUser {
}

export namespace ShowActiveUser {
  export type Response = CR.ActiveUser | CR.ChatCmdError

  export function cmdString(_self: ShowActiveUser): string {
    return '/user'
  }
}

// Create new user profile.
// Network usage: no.
export interface CreateActiveUser {
  newUser: T.NewUser
}

export namespace CreateActiveUser {
  export type Response = CR.ActiveUser | CR.ChatCmdError

  export function cmdString(self: CreateActiveUser): string {
    return '/_create user ' + JSON.stringify(self.newUser)
  }
}

// Get all user profiles.
// Network usage: no.
export interface ListUsers {
}

export namespace ListUsers {
  export type Response = CR.UsersList | CR.ChatCmdError

  export function cmdString(_self: ListUsers): string {
    return '/users'
  }
}

// Set active user profile.
// Network usage: no.
export interface APISetActiveUser {
  userId: number // int64
  viewPwd?: string
}

export namespace APISetActiveUser {
  export type Response = CR.ActiveUser | CR.ChatCmdError

  export function cmdString(self: APISetActiveUser): string {
    return '/_user ' + self.userId + (self.viewPwd ? ' ' + JSON.stringify(self.viewPwd) : '')
  }
}

// Delete user profile.
// Network usage: background.
export interface APIDeleteUser {
  userId: number // int64
  delSMPQueues: boolean
  viewPwd?: string
}

export namespace APIDeleteUser {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APIDeleteUser): string {
    return '/_delete user ' + self.userId + ' del_smp=' + (self.delSMPQueues ? 'on' : 'off') + (self.viewPwd ? ' ' + JSON.stringify(self.viewPwd) : '')
  }
}

// Update user profile.
// Network usage: background.
export interface APIUpdateProfile {
  userId: number // int64
  profile: T.Profile
}

export namespace APIUpdateProfile {
  export type Response = CR.UserProfileUpdated | CR.UserProfileNoChange | CR.ChatCmdError

  export function cmdString(self: APIUpdateProfile): string {
    return '/_profile ' + self.userId + ' ' + JSON.stringify(self.profile)
  }
}

// Configure chat preference overrides for the contact.
// Network usage: background.
export interface APISetContactPrefs {
  contactId: number // int64
  preferences: T.Preferences
}

export namespace APISetContactPrefs {
  export type Response = CR.ContactPrefsUpdated | CR.ChatCmdError

  export function cmdString(self: APISetContactPrefs): string {
    return '/_set prefs @' + self.contactId + ' ' + JSON.stringify(self.preferences)
  }
}

// Service commands
// Bots with a double ratchet address can answer service requests.

// Send a reply to a received service request. Returns the connection ID that correlates the reply delivery event.
// Network usage: background.
export interface APISendServiceResponse {
  userId: number // int64
  requestId: string
  responseData: object
}

export namespace APISendServiceResponse {
  export type Response = CR.ServiceReplyAccepted | CR.ChatCmdError

  export function cmdString(self: APISendServiceResponse): string {
    return '/_service_response ' + self.userId + ' ' + self.requestId + ' ' + JSON.stringify(self.responseData)
  }
}

// Chat management
// These commands should not be used with CLI-based bots

// Start chat controller.
// Network usage: no.
export interface StartChat {
  mainApp: boolean
  enableSndFiles: boolean
  serviceRequests: boolean
}

export namespace StartChat {
  export type Response = CR.ChatStarted | CR.ChatRunning

  export function cmdString(self: StartChat): string {
    return '/_start main=' + (self.mainApp ? 'on' : 'off') + (!self.enableSndFiles ? ' snd_files=off' : '') + (self.serviceRequests ? ' service_requests=on' : '')
  }
}

// Stop chat controller.
// Network usage: no.
export interface APIStopChat {
}

export namespace APIStopChat {
  export type Response = CR.ChatStopped

  export function cmdString(_self: APIStopChat): string {
    return '/_stop'
  }
}

// Get network configuration.
// Network usage: no.
export interface APIGetNetworkConfig {
}

export namespace APIGetNetworkConfig {
  export type Response = CR.NetworkConfig | CR.ChatCmdError

  export function cmdString(_self: APIGetNetworkConfig): string {
    return '/network'
  }
}

// Set network configuration.
// Network usage: background.
export interface APISetNetworkConfig {
  networkConfig: T.NetworkConfig
}

export namespace APISetNetworkConfig {
  export type Response = CR.CmdOk | CR.ChatCmdError

  export function cmdString(self: APISetNetworkConfig): string {
    return '/_network ' + JSON.stringify(self.networkConfig)
  }
}

// Get user servers and chat relays, grouped by operator.
// Network usage: no.
export interface APIGetUserServers {
  userId: number // int64
}

export namespace APIGetUserServers {
  export type Response = CR.UserServers | CR.ChatCmdError

  export function cmdString(self: APIGetUserServers): string {
    return '/_servers ' + self.userId
  }
}

// Remote control commands
// Allows a bot to accept an incoming remote control session from a SimpleX Desktop client, giving the desktop live access to the bot's SimpleX instance.

// Connect to a remote controller using an OOB invitation link.
// Network usage: interactive.
export interface ConnectRemoteCtrl {
  remoteInvitation: string
}

export namespace ConnectRemoteCtrl {
  export type Response = CR.RemoteCtrlConnecting | CR.ChatCmdError

  export function cmdString(self: ConnectRemoteCtrl): string {
    return '/crc ' + self.remoteInvitation
  }
}

// Verify the remote controller session code to complete the connection.
// Network usage: no.
export interface VerifyRemoteCtrlSession {
  sessionCode: string
}

export namespace VerifyRemoteCtrlSession {
  export type Response = CR.RemoteCtrlConnected | CR.ChatCmdError

  export function cmdString(self: VerifyRemoteCtrlSession): string {
    return '/verify remote ctrl ' + self.sessionCode
  }
}
