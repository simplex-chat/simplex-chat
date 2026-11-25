# API Commands and Responses

This file is generated automatically.

[Address commands](#address-commands)
- [APICreateMyAddress](#apicreatemyaddress)
- [APIDeleteMyAddress](#apideletemyaddress)
- [APIShowMyAddress](#apishowmyaddress)
- [APISetProfileAddress](#apisetprofileaddress)
- [APISetUserDomain](#apisetuserdomain)
- [APISetAddressSettings](#apisetaddresssettings)

[Message commands](#message-commands)
- [APISendMessages](#apisendmessages)
- [APIUpdateChatItem](#apiupdatechatitem)
- [APIDeleteChatItem](#apideletechatitem)
- [APIDeleteMemberChatItem](#apideletememberchatitem)
- [APIChatItemReaction](#apichatitemreaction)
- [APIShareMyAddress](#apisharemyaddress)
- [APIShareChatMsgContent](#apisharechatmsgcontent)

[File commands](#file-commands)
- [ReceiveFile](#receivefile)
- [CancelFile](#cancelfile)

[Group commands](#group-commands)
- [APIAddMember](#apiaddmember)
- [APIAddMemberViaGroup](#apiaddmemberviagroup)
- [APIJoinGroup](#apijoingroup)
- [APIAcceptMember](#apiacceptmember)
- [APIMembersRole](#apimembersrole)
- [APIBlockMembersForAll](#apiblockmembersforall)
- [APIRemoveMembers](#apiremovemembers)
- [APILeaveGroup](#apileavegroup)
- [APIListMembers](#apilistmembers)
- [APICreateMemberContact](#apicreatemembercontact)
- [APISendMemberContactInvitation](#apisendmembercontactinvitation)
- [APINewGroup](#apinewgroup)
- [APINewPublicGroup](#apinewpublicgroup)
- [APIGetGroupRelays](#apigetgrouprelays)
- [APIAddGroupRelays](#apiaddgrouprelays)
- [APIAllowRelayGroup](#apiallowrelaygroup)
- [APIUpdateGroupProfile](#apiupdategroupprofile)
- [APIVerifyGroupDomain](#apiverifygroupdomain)

[Group link commands](#group-link-commands)
- [APICreateGroupLink](#apicreategrouplink)
- [APIGroupLinkMemberRole](#apigrouplinkmemberrole)
- [APIDeleteGroupLink](#apideletegrouplink)
- [APIGetGroupLink](#apigetgrouplink)
- [APICreateMemberLink](#apicreatememberlink)

[Connection commands](#connection-commands)
- [APIAddContact](#apiaddcontact)
- [APIConnectPlan](#apiconnectplan)
- [APIConnect](#apiconnect)
- [Connect](#connect)
- [APIPrepareContact](#apipreparecontact)
- [APIPrepareGroup](#apipreparegroup)
- [APIPrepareMemberLinkGroup](#apipreparememberlinkgroup)
- [APIConnectPreparedContact](#apiconnectpreparedcontact)
- [APIConnectPreparedGroup](#apiconnectpreparedgroup)
- [APIConnectContactViaAddress](#apiconnectcontactviaaddress)
- [APIAcceptContact](#apiacceptcontact)
- [APIRejectContact](#apirejectcontact)

[Chat commands](#chat-commands)
- [APIListContacts](#apilistcontacts)
- [APIListGroups](#apilistgroups)
- [APIGetChats](#apigetchats)
- [APIGetChat](#apigetchat)
- [APIChatItemsRead](#apichatitemsread)
- [APIContactInfo](#apicontactinfo)
- [APIGetChatItemInfo](#apigetchatiteminfo)
- [APIDeleteChat](#apideletechat)
- [APISetGroupCustomData](#apisetgroupcustomdata)
- [APISetContactCustomData](#apisetcontactcustomdata)
- [APISetUserAutoAcceptMemberContacts](#apisetuserautoacceptmembercontacts)
- [APISetUserAutoAcceptGroupInvitations](#apisetuserautoacceptgroupinvitations)

[User profile commands](#user-profile-commands)
- [ShowActiveUser](#showactiveuser)
- [CreateActiveUser](#createactiveuser)
- [ListUsers](#listusers)
- [APISetActiveUser](#apisetactiveuser)
- [APIDeleteUser](#apideleteuser)
- [APIUpdateProfile](#apiupdateprofile)
- [APISetContactPrefs](#apisetcontactprefs)

[Service commands](#service-commands)
- [APISendServiceResponse](#apisendserviceresponse)

[Chat management](#chat-management)
- [StartChat](#startchat)
- [APIStopChat](#apistopchat)
- [APIGetNetworkConfig](#apigetnetworkconfig)
- [APISetNetworkConfig](#apisetnetworkconfig)
- [APIGetUserServers](#apigetuserservers)

[Remote control commands](#remote-control-commands)
- [ConnectRemoteCtrl](#connectremotectrl)
- [VerifyRemoteCtrlSession](#verifyremotectrlsession)

---


## Address commands

Bots can use these commands to automatically check and create address when initialized


### APICreateMyAddress

Create bot address.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- pqRatchet: bool?

**Syntax**:

```
/_address <userId>[ pq_ratchet=on|off]
```

```javascript
'/_address ' + userId + (typeof pqRatchet == 'boolean' ? ' pq_ratchet=' + (pqRatchet ? 'on' : 'off') : '') // JavaScript
```

```python
'/_address ' + str(userId) + ((' pq_ratchet=' + ('on' if pqRatchet else 'off')) if pqRatchet is not None else '') # Python
```

**Responses**:

UserContactLinkCreated: User contact address created.
- type: "userContactLinkCreated"
- user: [User](./TYPES.md#user)
- connLinkContact: [CreatedConnLink](./TYPES.md#createdconnlink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIDeleteMyAddress

Delete bot address.

*Network usage*: background.

**Parameters**:
- userId: int64

**Syntax**:

```
/_delete_address <userId>
```

```javascript
'/_delete_address ' + userId // JavaScript
```

```python
'/_delete_address ' + str(userId) # Python
```

**Responses**:

UserContactLinkDeleted: User contact address deleted.
- type: "userContactLinkDeleted"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIShowMyAddress

Get bot address and settings.

*Network usage*: no.

**Parameters**:
- userId: int64

**Syntax**:

```
/_show_address <userId>
```

```javascript
'/_show_address ' + userId // JavaScript
```

```python
'/_show_address ' + str(userId) # Python
```

**Responses**:

UserContactLink: User contact address.
- type: "userContactLink"
- user: [User](./TYPES.md#user)
- contactLink: [UserContactLink](./TYPES.md#usercontactlink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetProfileAddress

Add address to bot profile.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- enable: bool

**Syntax**:

```
/_profile_address <userId> on|off
```

```javascript
'/_profile_address ' + userId + ' ' + (enable ? 'on' : 'off') // JavaScript
```

```python
'/_profile_address ' + str(userId) + ' ' + ('on' if enable else 'off') # Python
```

**Responses**:

UserProfileUpdated: User profile updated.
- type: "userProfileUpdated"
- user: [User](./TYPES.md#user)
- fromProfile: [Profile](./TYPES.md#profile)
- toProfile: [Profile](./TYPES.md#profile)
- updateSummary: [UserProfileUpdateSummary](./TYPES.md#userprofileupdatesummary)

UserProfileNoChange: User profile was not changed.
- type: "userProfileNoChange"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetUserDomain

Set or remove SimpleX name of bot address. The name must be registered with the address short link.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- simplexDomain: string?

**Syntax**:

```
/_set domain <userId>[ <simplexDomain>]
```

```javascript
'/_set domain ' + userId + (simplexDomain ? ' ' + simplexDomain : '') // JavaScript
```

```python
'/_set domain ' + str(userId) + ((' ' + simplexDomain) if simplexDomain is not None else '') # Python
```

**Responses**:

UserProfileUpdated: User profile updated.
- type: "userProfileUpdated"
- user: [User](./TYPES.md#user)
- fromProfile: [Profile](./TYPES.md#profile)
- toProfile: [Profile](./TYPES.md#profile)
- updateSummary: [UserProfileUpdateSummary](./TYPES.md#userprofileupdatesummary)

UserProfileNoChange: User profile was not changed.
- type: "userProfileNoChange"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- SimplexDomainNotReady: The name does not resolve to the address short link.

---


### APISetAddressSettings

Set bot address settings.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- pqRatchet: bool?
- settings: [AddressSettings](./TYPES.md#addresssettings)

**Syntax**:

```
/_address_settings <userId>[ pq_ratchet=on|off] <json(settings)>
```

```javascript
'/_address_settings ' + userId + (typeof pqRatchet == 'boolean' ? ' pq_ratchet=' + (pqRatchet ? 'on' : 'off') : '') + ' ' + JSON.stringify(settings) // JavaScript
```

```python
'/_address_settings ' + str(userId) + ((' pq_ratchet=' + ('on' if pqRatchet else 'off')) if pqRatchet is not None else '') + ' ' + json.dumps(settings) # Python
```

**Responses**:

UserContactLinkUpdated: User contact address updated.
- type: "userContactLinkUpdated"
- user: [User](./TYPES.md#user)
- contactLink: [UserContactLink](./TYPES.md#usercontactlink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Message commands

Commands to send, update, delete, moderate messages and set message reactions


### APISendMessages

Send messages.

*Network usage*: background.

**Parameters**:
- sendRef: [ChatRef](./TYPES.md#chatref)
- liveMessage: bool
- ttl: int?
- signMessages: bool
- composedMessages: [[ComposedMessage](./TYPES.md#composedmessage)]

**Syntax**:

```
/_send <str(sendRef)>[ live=on][ ttl=<ttl>][ sign=on] json <json(composedMessages)>
```

```javascript
'/_send ' + ChatRef.cmdString(sendRef) + (liveMessage ? ' live=on' : '') + (ttl ? ' ttl=' + ttl : '') + (signMessages ? ' sign=on' : '') + ' json ' + JSON.stringify(composedMessages) // JavaScript
```

```python
'/_send ' + ChatRef_cmd_string(sendRef) + (' live=on' if liveMessage else '') + ((' ttl=' + str(ttl)) if ttl is not None else '') + (' sign=on' if signMessages else '') + ' json ' + json.dumps(composedMessages) # Python
```

**Responses**:

NewChatItems: New messages.
- type: "newChatItems"
- user: [User](./TYPES.md#user)
- chatItems: [[AChatItem](./TYPES.md#achatitem)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIUpdateChatItem

Update message. In groups, as_new=on moves it to the end of the chat.

*Network usage*: background.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatItemId: int64
- liveMessage: bool
- asNew: bool
- updatedMessage: [UpdatedMessage](./TYPES.md#updatedmessage)

**Syntax**:

```
/_update item <str(chatRef)> <chatItemId>[ live=on][ as_new=on] json <json(updatedMessage)>
```

```javascript
'/_update item ' + ChatRef.cmdString(chatRef) + ' ' + chatItemId + (liveMessage ? ' live=on' : '') + (asNew ? ' as_new=on' : '') + ' json ' + JSON.stringify(updatedMessage) // JavaScript
```

```python
'/_update item ' + ChatRef_cmd_string(chatRef) + ' ' + str(chatItemId) + (' live=on' if liveMessage else '') + (' as_new=on' if asNew else '') + ' json ' + json.dumps(updatedMessage) # Python
```

**Responses**:

ChatItemUpdated: Message updated.
- type: "chatItemUpdated"
- user: [User](./TYPES.md#user)
- chatItem: [AChatItem](./TYPES.md#achatitem)

ChatItemNotChanged: Message not changed.
- type: "chatItemNotChanged"
- user: [User](./TYPES.md#user)
- chatItem: [AChatItem](./TYPES.md#achatitem)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- InvalidChatItemUpdate: Not user's message or cannot be edited.

---


### APIDeleteChatItem

Delete message.

*Network usage*: background.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatItemIds: [int64]
- deleteMode: [CIDeleteMode](./TYPES.md#cideletemode)

**Syntax**:

```
/_delete item <str(chatRef)> <chatItemIds[0]>[,<chatItemIds[1]>...] broadcast|internal|internalMark|history
```

```javascript
'/_delete item ' + ChatRef.cmdString(chatRef) + ' ' + chatItemIds.join(',') + ' ' + deleteMode // JavaScript
```

```python
'/_delete item ' + ChatRef_cmd_string(chatRef) + ' ' + ','.join(map(str, chatItemIds)) + ' ' + str(deleteMode) # Python
```

**Responses**:

ChatItemsDeleted: Messages deleted.
- type: "chatItemsDeleted"
- user: [User](./TYPES.md#user)
- chatItemDeletions: [[ChatItemDeletion](./TYPES.md#chatitemdeletion)]
- byUser: bool
- timed: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIDeleteMemberChatItem

Moderate message. Requires Moderator role (and higher than message author's).

*Network usage*: background.

**Parameters**:
- groupId: int64
- chatItemIds: [int64]

**Syntax**:

```
/_delete member item #<groupId> <chatItemIds[0]>[,<chatItemIds[1]>...]
```

```javascript
'/_delete member item #' + groupId + ' ' + chatItemIds.join(',') // JavaScript
```

```python
'/_delete member item #' + str(groupId) + ' ' + ','.join(map(str, chatItemIds)) # Python
```

**Responses**:

ChatItemsDeleted: Messages deleted.
- type: "chatItemsDeleted"
- user: [User](./TYPES.md#user)
- chatItemDeletions: [[ChatItemDeletion](./TYPES.md#chatitemdeletion)]
- byUser: bool
- timed: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIChatItemReaction

Add/remove message reaction.

*Network usage*: background.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatItemId: int64
- add: bool
- reaction: [MsgReaction](./TYPES.md#msgreaction)

**Syntax**:

```
/_reaction <str(chatRef)> <chatItemId> on|off <json(reaction)>
```

```javascript
'/_reaction ' + ChatRef.cmdString(chatRef) + ' ' + chatItemId + ' ' + (add ? 'on' : 'off') + ' ' + JSON.stringify(reaction) // JavaScript
```

```python
'/_reaction ' + ChatRef_cmd_string(chatRef) + ' ' + str(chatItemId) + ' ' + ('on' if add else 'off') + ' ' + json.dumps(reaction) # Python
```

**Responses**:

ChatItemReaction: Message reaction.
- type: "chatItemReaction"
- user: [User](./TYPES.md#user)
- added: bool
- reaction: [ACIReaction](./TYPES.md#acireaction)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIShareMyAddress

Share user address card

*Network usage*: no.

**Parameters**:
- toSendRef: [ChatRef](./TYPES.md#chatref)

**Syntax**:

```
/_share address <str(toSendRef)>
```

```javascript
'/_share address ' + ChatRef.cmdString(toSendRef) // JavaScript
```

```python
'/_share address ' + ChatRef_cmd_string(toSendRef) # Python
```

**Response**:

ChatMsgContent: Chat card content that can be sent.
- type: "chatMsgContent"
- user: [User](./TYPES.md#user)
- msgContent: [MsgContent](./TYPES.md#msgcontent)

---


### APIShareChatMsgContent

Share channel address

*Network usage*: no.

**Parameters**:
- shareChatRef: [ChatRef](./TYPES.md#chatref)
- toSendRef: [ChatRef](./TYPES.md#chatref)

**Syntax**:

```
/_share chat content <str(shareChatRef)> <str(toSendRef)>
```

```javascript
'/_share chat content ' + ChatRef.cmdString(shareChatRef) + ' ' + ChatRef.cmdString(toSendRef) // JavaScript
```

```python
'/_share chat content ' + ChatRef_cmd_string(shareChatRef) + ' ' + ChatRef_cmd_string(toSendRef) # Python
```

**Response**:

ChatMsgContent: Chat card content that can be sent.
- type: "chatMsgContent"
- user: [User](./TYPES.md#user)
- msgContent: [MsgContent](./TYPES.md#msgcontent)

---


## File commands

Commands to receive and to cancel files. Files are sent as part of the message, there are no separate commands to send files.


### ReceiveFile

Receive file.

*Network usage*: no.

**Parameters**:
- fileId: int64
- userApprovedRelays: bool
- storeEncrypted: bool?
- fileInline: bool?
- filePath: string?

**Syntax**:

```
/freceive <fileId>[ approved_relays=on][ encrypt=on|off][ inline=on|off][ <filePath>]
```

```javascript
'/freceive ' + fileId + (userApprovedRelays ? ' approved_relays=on' : '') + (typeof storeEncrypted == 'boolean' ? ' encrypt=' + (storeEncrypted ? 'on' : 'off') : '') + (typeof fileInline == 'boolean' ? ' inline=' + (fileInline ? 'on' : 'off') : '') + (filePath ? ' ' + filePath : '') // JavaScript
```

```python
'/freceive ' + str(fileId) + (' approved_relays=on' if userApprovedRelays else '') + ((' encrypt=' + ('on' if storeEncrypted else 'off')) if storeEncrypted is not None else '') + ((' inline=' + ('on' if fileInline else 'off')) if fileInline is not None else '') + ((' ' + filePath) if filePath is not None else '') # Python
```

**Responses**:

RcvFileAccepted: File accepted to be received.
- type: "rcvFileAccepted"
- user: [User](./TYPES.md#user)
- chatItem: [AChatItem](./TYPES.md#achatitem)

RcvFileAcceptedSndCancelled: File accepted, but no longer sent.
- type: "rcvFileAcceptedSndCancelled"
- user: [User](./TYPES.md#user)
- rcvFileTransfer: [RcvFileTransfer](./TYPES.md#rcvfiletransfer)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### CancelFile

Cancel file.

*Network usage*: background.

**Parameters**:
- fileId: int64

**Syntax**:

```
/fcancel <fileId>
```

```javascript
'/fcancel ' + fileId // JavaScript
```

```python
'/fcancel ' + str(fileId) # Python
```

**Responses**:

SndFileCancelled: Cancelled sending file.
- type: "sndFileCancelled"
- user: [User](./TYPES.md#user)
- chatItem_: [AChatItem](./TYPES.md#achatitem)?
- fileTransferMeta: [FileTransferMeta](./TYPES.md#filetransfermeta)
- sndFileTransfers: [[SndFileTransfer](./TYPES.md#sndfiletransfer)]

RcvFileCancelled: Cancelled receiving file.
- type: "rcvFileCancelled"
- user: [User](./TYPES.md#user)
- chatItem_: [AChatItem](./TYPES.md#achatitem)?
- rcvFileTransfer: [RcvFileTransfer](./TYPES.md#rcvfiletransfer)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- FileCancel: Cannot cancel file.

---


## Group commands

Commands to manage and moderate groups. These commands can be used with business chats as well - they are groups. E.g., a common scenario would be to add human agents to business chat with the customer who connected via business address.


### APIAddMember

Add contact to group. Requires bot to have Admin role.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- contactId: int64
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_add #<groupId> <contactId> relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_add #' + groupId + ' ' + contactId + ' ' + memberRole // JavaScript
```

```python
'/_add #' + str(groupId) + ' ' + str(contactId) + ' ' + str(memberRole) # Python
```

**Responses**:

SentGroupInvitation: Group invitation sent.
- type: "sentGroupInvitation"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- contact: [Contact](./TYPES.md#contact)
- member: [GroupMember](./TYPES.md#groupmember)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIAddMemberViaGroup

Add member of another group to group. Requires bot to have Admin role in the group, and direct messages allowed for its role in another group.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- viaGroupId: int64
- groupMemberId: int64
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_add #<groupId> #<viaGroupId> <groupMemberId> relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_add #' + groupId + ' #' + viaGroupId + ' ' + groupMemberId + ' ' + memberRole // JavaScript
```

```python
'/_add #' + str(groupId) + ' #' + str(viaGroupId) + ' ' + str(groupMemberId) + ' ' + str(memberRole) # Python
```

**Responses**:

SentGroupInvitationViaGroup: Group invitation sent to member of another group.
- type: "sentGroupInvitationViaGroup"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- member: [GroupMember](./TYPES.md#groupmember)
- viaGroupInfo: [GroupInfo](./TYPES.md#groupinfo)
- viaMember: [GroupMember](./TYPES.md#groupmember)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- PeerChatVRangeIncompatible: Member's client version is older than required.

---


### APIJoinGroup

Join group.

*Network usage*: interactive.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_join #<groupId>
```

```javascript
'/_join #' + groupId // JavaScript
```

```python
'/_join #' + str(groupId) # Python
```

**Responses**:

UserAcceptedGroupSent: User accepted group invitation.
- type: "userAcceptedGroupSent"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- hostContact: [Contact](./TYPES.md#contact)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIAcceptMember

Accept group member. Requires Admin role.

*Network usage*: background.

**Parameters**:
- groupId: int64
- groupMemberId: int64
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_accept member #<groupId> <groupMemberId> relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_accept member #' + groupId + ' ' + groupMemberId + ' ' + memberRole // JavaScript
```

```python
'/_accept member #' + str(groupId) + ' ' + str(groupMemberId) + ' ' + str(memberRole) # Python
```

**Responses**:

MemberAccepted: Member accepted to group.
- type: "memberAccepted"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- member: [GroupMember](./TYPES.md#groupmember)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- GroupMemberNotActive: Member is not connected yet.

---


### APIMembersRole

Set members role. Requires Admin role.

*Network usage*: background.

**Parameters**:
- groupId: int64
- groupMemberIds: [int64]
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_member role #<groupId> <groupMemberIds[0]>[,<groupMemberIds[1]>...] relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_member role #' + groupId + ' ' + groupMemberIds.join(',') + ' ' + memberRole // JavaScript
```

```python
'/_member role #' + str(groupId) + ' ' + ','.join(map(str, groupMemberIds)) + ' ' + str(memberRole) # Python
```

**Responses**:

MembersRoleUser: Members role changed by user.
- type: "membersRoleUser"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- members: [[GroupMember](./TYPES.md#groupmember)]
- toRole: [GroupMemberRole](./TYPES.md#groupmemberrole)
- msgSigned: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIBlockMembersForAll

Block members. Requires Moderator role.

*Network usage*: background.

**Parameters**:
- groupId: int64
- groupMemberIds: [int64]
- blocked: bool

**Syntax**:

```
/_block #<groupId> <groupMemberIds[0]>[,<groupMemberIds[1]>...] blocked=on|off
```

```javascript
'/_block #' + groupId + ' ' + groupMemberIds.join(',') + ' blocked=' + (blocked ? 'on' : 'off') // JavaScript
```

```python
'/_block #' + str(groupId) + ' ' + ','.join(map(str, groupMemberIds)) + ' blocked=' + ('on' if blocked else 'off') # Python
```

**Responses**:

MembersBlockedForAllUser: Members blocked for all by admin.
- type: "membersBlockedForAllUser"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- members: [[GroupMember](./TYPES.md#groupmember)]
- blocked: bool
- msgSigned: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIRemoveMembers

Remove members. Requires Admin role. With notice, the removal is silent, and the removed member's app does not rejoin via the group link while the notice lasts. A notice is refused for relays, members with Moderator role or above, members that are not current or pending, and members on versions before 23.

*Network usage*: background.

**Parameters**:
- groupId: int64
- groupMemberIds: [int64]
- withMessages: bool
- notice: [LinkNotice](./TYPES.md#linknotice)?

**Syntax**:

```
/_remove #<groupId> <groupMemberIds[0]>[,<groupMemberIds[1]>...][ messages=on][ notice=<json(notice)>]
```

```javascript
'/_remove #' + groupId + ' ' + groupMemberIds.join(',') + (withMessages ? ' messages=on' : '') + (notice ? ' notice=' + JSON.stringify(notice) : '') // JavaScript
```

```python
'/_remove #' + str(groupId) + ' ' + ','.join(map(str, groupMemberIds)) + (' messages=on' if withMessages else '') + ((' notice=' + json.dumps(notice)) if notice is not None else '') # Python
```

**Responses**:

UserDeletedMembers: Members deleted.
- type: "userDeletedMembers"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- members: [[GroupMember](./TYPES.md#groupmember)]
- withMessages: bool
- msgSigned: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- GroupMemberNotFound: Group member not found.

---


### APILeaveGroup

Leave group.

*Network usage*: background.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_leave #<groupId>
```

```javascript
'/_leave #' + groupId // JavaScript
```

```python
'/_leave #' + str(groupId) # Python
```

**Responses**:

LeftMemberUser: User left group.
- type: "leftMemberUser"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIListMembers

Get group members.

*Network usage*: no.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_members #<groupId>
```

```javascript
'/_members #' + groupId // JavaScript
```

```python
'/_members #' + str(groupId) # Python
```

**Responses**:

GroupMembers: Group members.
- type: "groupMembers"
- user: [User](./TYPES.md#user)
- group: [Group](./TYPES.md#group)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APICreateMemberContact

Create a direct message contact with a group member.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- groupMemberId: int64

**Syntax**:

```
/_create member contact #<groupId> <groupMemberId>
```

```javascript
'/_create member contact #' + groupId + ' ' + groupMemberId // JavaScript
```

```python
'/_create member contact #' + str(groupId) + ' ' + str(groupMemberId) # Python
```

**Responses**:

NewMemberContact: Member contact created.
- type: "newMemberContact"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- member: [GroupMember](./TYPES.md#groupmember)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- GroupMemberNotActive: Member is not connected yet.
- PeerChatVRangeIncompatible: Member's client version is older than required.

---


### APISendMemberContactInvitation

Send a direct message invitation to a group member contact.

*Network usage*: background.

**Parameters**:
- contactId: int64
- msgContent_: [MsgContent](./TYPES.md#msgcontent)?

**Syntax**:

```
/_invite member contact @<contactId>[ json <json(msgContent_)>]
```

```javascript
'/_invite member contact @' + contactId + (msgContent_ ? ' json ' + JSON.stringify(msgContent_) : '') // JavaScript
```

```python
'/_invite member contact @' + str(contactId) + ((' json ' + json.dumps(msgContent_)) if msgContent_ is not None else '') # Python
```

**Responses**:

NewMemberContactSentInv: Member contact invitation sent.
- type: "newMemberContactSentInv"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- member: [GroupMember](./TYPES.md#groupmember)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- GroupMemberNotActive: Member is not connected yet.

---


### APINewGroup

Create group.

*Network usage*: no.

**Parameters**:
- userId: int64
- incognito: bool
- groupProfile: [GroupProfile](./TYPES.md#groupprofile)

**Syntax**:

```
/_group <userId>[ incognito=on] <json(groupProfile)>
```

```javascript
'/_group ' + userId + (incognito ? ' incognito=on' : '') + ' ' + JSON.stringify(groupProfile) // JavaScript
```

```python
'/_group ' + str(userId) + (' incognito=on' if incognito else '') + ' ' + json.dumps(groupProfile) # Python
```

**Responses**:

GroupCreated: Group created.
- type: "groupCreated"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APINewPublicGroup

Create public group.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- incognito: bool
- relayIds: [int64]
- groupProfile: [GroupProfile](./TYPES.md#groupprofile)

**Syntax**:

```
/_public group <userId>[ incognito=on] <relayIds[0]>[,<relayIds[1]>...] <json(groupProfile)>
```

```javascript
'/_public group ' + userId + (incognito ? ' incognito=on' : '') + ' ' + relayIds.join(',') + ' ' + JSON.stringify(groupProfile) // JavaScript
```

```python
'/_public group ' + str(userId) + (' incognito=on' if incognito else '') + ' ' + ','.join(map(str, relayIds)) + ' ' + json.dumps(groupProfile) # Python
```

**Responses**:

PublicGroupCreated: Public group created.
- type: "publicGroupCreated"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupLink: [GroupLink](./TYPES.md#grouplink)
- groupRelays: [[GroupRelay](./TYPES.md#grouprelay)]

PublicGroupCreationFailed: Public group creation failed.
- type: "publicGroupCreationFailed"
- user: [User](./TYPES.md#user)
- addRelayResults: [[AddRelayResult](./TYPES.md#addrelayresult)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetGroupRelays

Get group relays.

*Network usage*: no.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_get relays #<groupId>
```

```javascript
'/_get relays #' + groupId // JavaScript
```

```python
'/_get relays #' + str(groupId) # Python
```

**Responses**:

GroupRelays: Group relays.
- type: "groupRelays"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupRelays: [[GroupRelay](./TYPES.md#grouprelay)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIAddGroupRelays

Add relays to group.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- relayIds: [int64]

**Syntax**:

```
/_add relays #<groupId> <relayIds[0]>[,<relayIds[1]>...]
```

```javascript
'/_add relays #' + groupId + ' ' + relayIds.join(',') // JavaScript
```

```python
'/_add relays #' + str(groupId) + ' ' + ','.join(map(str, relayIds)) # Python
```

**Responses**:

GroupRelaysAdded: Group relays added.
- type: "groupRelaysAdded"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupLink: [GroupLink](./TYPES.md#grouplink)
- groupRelays: [[GroupRelay](./TYPES.md#grouprelay)]

GroupRelaysAddFailed: Group relays add failed.
- type: "groupRelaysAddFailed"
- user: [User](./TYPES.md#user)
- addRelayResults: [[AddRelayResult](./TYPES.md#addrelayresult)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIAllowRelayGroup

Clear relay rejection for a channel (relay operator).

*Network usage*: background.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_relay allow #<groupId>
```

```javascript
'/_relay allow #' + groupId // JavaScript
```

```python
'/_relay allow #' + str(groupId) # Python
```

**Responses**:

RelayGroupAllowed: Relay rejection cleared for a channel.
- type: "relayGroupAllowed"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIUpdateGroupProfile

Update group profile.

*Network usage*: background.

**Parameters**:
- groupId: int64
- groupProfile: [GroupProfile](./TYPES.md#groupprofile)

**Syntax**:

```
/_group_profile #<groupId> <json(groupProfile)>
```

```javascript
'/_group_profile #' + groupId + ' ' + JSON.stringify(groupProfile) // JavaScript
```

```python
'/_group_profile #' + str(groupId) + ' ' + json.dumps(groupProfile) # Python
```

**Responses**:

GroupUpdated: Group updated.
- type: "groupUpdated"
- user: [User](./TYPES.md#user)
- fromGroup: [GroupInfo](./TYPES.md#groupinfo)
- toGroup: [GroupInfo](./TYPES.md#groupinfo)
- member_: [GroupMember](./TYPES.md#groupmember)?
- msgSigned: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIVerifyGroupDomain

Verify group domain

*Network usage*: interactive.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_verify domain #<groupId>
```

```javascript
'/_verify domain #' + groupId // JavaScript
```

```python
'/_verify domain #' + str(groupId) # Python
```

**Response**:

GroupDomainVerified: Group domain verified.
- type: "groupDomainVerified"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- verificationFailure: string?

---


## Group link commands

These commands can be used by bots that manage multiple public groups


### APICreateGroupLink

Create group link.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_create link #<groupId> relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_create link #' + groupId + ' ' + memberRole // JavaScript
```

```python
'/_create link #' + str(groupId) + ' ' + str(memberRole) # Python
```

**Responses**:

GroupLinkCreated: Group link created.
- type: "groupLinkCreated"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupLink: [GroupLink](./TYPES.md#grouplink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGroupLinkMemberRole

Set member role for group link.

*Network usage*: no.

**Parameters**:
- groupId: int64
- memberRole: [GroupMemberRole](./TYPES.md#groupmemberrole)

**Syntax**:

```
/_set link role #<groupId> relay|observer|author|member|moderator|admin|owner
```

```javascript
'/_set link role #' + groupId + ' ' + memberRole // JavaScript
```

```python
'/_set link role #' + str(groupId) + ' ' + str(memberRole) # Python
```

**Responses**:

GroupLink: Group link.
- type: "groupLink"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupLink: [GroupLink](./TYPES.md#grouplink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIDeleteGroupLink

Delete group link.

*Network usage*: background.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_delete link #<groupId>
```

```javascript
'/_delete link #' + groupId // JavaScript
```

```python
'/_delete link #' + str(groupId) # Python
```

**Responses**:

GroupLinkDeleted: Group link deleted.
- type: "groupLinkDeleted"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetGroupLink

Get group link.

*Network usage*: no.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_get link #<groupId>
```

```javascript
'/_get link #' + groupId // JavaScript
```

```python
'/_get link #' + str(groupId) # Python
```

**Responses**:

GroupLink: Group link.
- type: "groupLink"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- groupLink: [GroupLink](./TYPES.md#grouplink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APICreateMemberLink

Create group member link: a 1-time invitation link to the group for one member. The member can send messages before the host is online.

*Network usage*: interactive.

**Parameters**:
- groupId: int64

**Syntax**:

```
/_create member link #<groupId>
```

```javascript
'/_create member link #' + groupId // JavaScript
```

```python
'/_create member link #' + str(groupId) # Python
```

**Responses**:

MemberLinkCreated: Group member link created..
- type: "memberLinkCreated"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- member: [GroupMember](./TYPES.md#groupmember)
- connLinkInvitation: [CreatedConnLink](./TYPES.md#createdconnlink)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Connection commands

These commands may be used to create connections. Most bots do not need to use them - bot users will connect via bot address with auto-accept enabled.


### APIAddContact

Create 1-time invitation link.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- incognito: bool

**Syntax**:

```
/_connect <userId>[ incognito=on]
```

```javascript
'/_connect ' + userId + (incognito ? ' incognito=on' : '') // JavaScript
```

```python
'/_connect ' + str(userId) + (' incognito=on' if incognito else '') # Python
```

**Responses**:

Invitation: One-time invitation.
- type: "invitation"
- user: [User](./TYPES.md#user)
- connLinkInvitation: [CreatedConnLink](./TYPES.md#createdconnlink)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIConnectPlan

Determine SimpleX link type and if the bot is already connected via this link or name.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- connectTarget: string?
- resolveMode: [PlanResolveMode](./TYPES.md#planresolvemode)
- linkOwnerSig: [LinkOwnerSig](./TYPES.md#linkownersig)?

**Syntax**:

```
/_connect plan <userId> <connectTarget><str(resolveMode)>[ sig=<json(linkOwnerSig)>]
```

```javascript
'/_connect plan ' + userId + ' ' + connectTarget + PlanResolveMode.cmdString(resolveMode) + (linkOwnerSig ? ' sig=' + JSON.stringify(linkOwnerSig) : '') // JavaScript
```

```python
'/_connect plan ' + str(userId) + ' ' + connectTarget + PlanResolveMode_cmd_string(resolveMode) + ((' sig=' + json.dumps(linkOwnerSig)) if linkOwnerSig is not None else '') # Python
```

**Responses**:

ConnectionPlan: Connection link information.
- type: "connectionPlan"
- user: [User](./TYPES.md#user)
- connLink: [CreatedConnLink](./TYPES.md#createdconnlink)
- planSimplexName: [SimplexNameInfo](./TYPES.md#simplexnameinfo)?
- otherSimplexName: [SimplexNameInfo](./TYPES.md#simplexnameinfo)?
- connectionPlan: [ConnectionPlan](./TYPES.md#connectionplan)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIConnect

Connect via prepared SimpleX link. The link can be 1-time invitation link, contact address or group link.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- incognito: bool
- preparedLink_: [CreatedConnLink](./TYPES.md#createdconnlink)?

**Syntax**:

```
/_connect <userId>[ incognito=on][ <str(preparedLink_)>]
```

```javascript
'/_connect ' + userId + (incognito ? ' incognito=on' : '') + (preparedLink_ ? ' ' + CreatedConnLink.cmdString(preparedLink_) : '') // JavaScript
```

```python
'/_connect ' + str(userId) + (' incognito=on' if incognito else '') + ((' ' + CreatedConnLink_cmd_string(preparedLink_)) if preparedLink_ is not None else '') # Python
```

**Responses**:

SentConfirmation: Confirmation sent to one-time invitation.
- type: "sentConfirmation"
- user: [User](./TYPES.md#user)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)
- customUserProfile: [Profile](./TYPES.md#profile)?

ContactAlreadyExists: Contact already exists.
- type: "contactAlreadyExists"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)

SentInvitation: Invitation sent to contact address.
- type: "sentInvitation"
- user: [User](./TYPES.md#user)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)
- customUserProfile: [Profile](./TYPES.md#profile)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### Connect

Connect via SimpleX link or name as string in the active user profile.

*Network usage*: interactive.

**Parameters**:
- incognito: bool
- connTarget_: string?

**Syntax**:

```
/connect[ <connTarget_>]
```

```javascript
'/connect' + (connTarget_ ? ' ' + connTarget_ : '') // JavaScript
```

```python
'/connect' + ((' ' + connTarget_) if connTarget_ is not None else '') # Python
```

**Responses**:

SentConfirmation: Confirmation sent to one-time invitation.
- type: "sentConfirmation"
- user: [User](./TYPES.md#user)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)
- customUserProfile: [Profile](./TYPES.md#profile)?

ContactAlreadyExists: Contact already exists.
- type: "contactAlreadyExists"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)

SentInvitation: Invitation sent to contact address.
- type: "sentInvitation"
- user: [User](./TYPES.md#user)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)
- customUserProfile: [Profile](./TYPES.md#profile)?

ConnectionPlan: Connection link information.
- type: "connectionPlan"
- user: [User](./TYPES.md#user)
- connLink: [CreatedConnLink](./TYPES.md#createdconnlink)
- planSimplexName: [SimplexNameInfo](./TYPES.md#simplexnameinfo)?
- otherSimplexName: [SimplexNameInfo](./TYPES.md#simplexnameinfo)?
- connectionPlan: [ConnectionPlan](./TYPES.md#connectionplan)

SentInvitationToContact: Invitation sent to contact (when connecting via SimpleX name to a known contact address)..
- type: "sentInvitationToContact"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- customUserProfile: [Profile](./TYPES.md#profile)?

StartedConnectionToContact: Connection to contact started (when connecting via prepared contact)..
- type: "startedConnectionToContact"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- customUserProfile: [Profile](./TYPES.md#profile)?

StartedConnectionToGroup: Connection to channel started (when connecting via channel link)..
- type: "startedConnectionToGroup"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- customUserProfile: [Profile](./TYPES.md#profile)?
- relayResults: [[RelayConnectionResult](./TYPES.md#relayconnectionresult)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIPrepareContact

Prepare contact chat from link data before connecting.

*Network usage*: no.

**Parameters**:
- userId: int64
- connLink: [CreatedConnLink](./TYPES.md#createdconnlink)
- verifiedDomain: string?
- contactSLinkData: [ContactShortLinkData](./TYPES.md#contactshortlinkdata)

**Syntax**:

```
/_prepare contact <userId> <str(connLink)>[ domain=<verifiedDomain>] <json(contactSLinkData)>
```

```javascript
'/_prepare contact ' + userId + ' ' + CreatedConnLink.cmdString(connLink) + (verifiedDomain ? ' domain=' + verifiedDomain : '') + ' ' + JSON.stringify(contactSLinkData) // JavaScript
```

```python
'/_prepare contact ' + str(userId) + ' ' + CreatedConnLink_cmd_string(connLink) + ((' domain=' + verifiedDomain) if verifiedDomain is not None else '') + ' ' + json.dumps(contactSLinkData) # Python
```

**Responses**:

NewPreparedChat: Prepared chat.
- type: "newPreparedChat"
- user: [User](./TYPES.md#user)
- chat: [AChat](./TYPES.md#achat)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIPrepareGroup

Prepare group chat from link data before connecting.

*Network usage*: no.

**Parameters**:
- userId: int64
- connLinkContact: [CreatedConnLink](./TYPES.md#createdconnlink)
- direct: bool
- verifiedDomain: string?
- groupSLinkData: [GroupShortLinkData](./TYPES.md#groupshortlinkdata)

**Syntax**:

```
/_prepare group <userId> <str(connLinkContact)>[ direct=off][ domain=<verifiedDomain>] <json(groupSLinkData)>
```

```javascript
'/_prepare group ' + userId + ' ' + CreatedConnLink.cmdString(connLinkContact) + (!direct ? ' direct=off' : '') + (verifiedDomain ? ' domain=' + verifiedDomain : '') + ' ' + JSON.stringify(groupSLinkData) // JavaScript
```

```python
'/_prepare group ' + str(userId) + ' ' + CreatedConnLink_cmd_string(connLinkContact) + (' direct=off' if not direct else '') + ((' domain=' + verifiedDomain) if verifiedDomain is not None else '') + ' ' + json.dumps(groupSLinkData) # Python
```

**Responses**:

NewPreparedChat: Prepared chat.
- type: "newPreparedChat"
- user: [User](./TYPES.md#user)
- chat: [AChat](./TYPES.md#achat)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIPrepareMemberLinkGroup

Prepare group chat from group member link data before connecting. Connect with APIConnectPreparedGroup.

*Network usage*: no.

**Parameters**:
- userId: int64
- connLinkInvitation: [CreatedConnLink](./TYPES.md#createdconnlink)
- groupInvLinkData: [GroupInvLinkData](./TYPES.md#groupinvlinkdata)

**Syntax**:

```
/_prepare member link <userId> <str(connLinkInvitation)> <json(groupInvLinkData)>
```

```javascript
'/_prepare member link ' + userId + ' ' + CreatedConnLink.cmdString(connLinkInvitation) + ' ' + JSON.stringify(groupInvLinkData) // JavaScript
```

```python
'/_prepare member link ' + str(userId) + ' ' + CreatedConnLink_cmd_string(connLinkInvitation) + ' ' + json.dumps(groupInvLinkData) # Python
```

**Responses**:

NewPreparedChat: Prepared chat.
- type: "newPreparedChat"
- user: [User](./TYPES.md#user)
- chat: [AChat](./TYPES.md#achat)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIConnectPreparedContact

Connect to prepared contact.

*Network usage*: interactive.

**Parameters**:
- contactId: int64
- incognito: bool
- msgContent_: [MsgContent](./TYPES.md#msgcontent)?

**Syntax**:

```
/_connect contact @<contactId>[ incognito=on][ json <json(msgContent_)>]
```

```javascript
'/_connect contact @' + contactId + (incognito ? ' incognito=on' : '') + (msgContent_ ? ' json ' + JSON.stringify(msgContent_) : '') // JavaScript
```

```python
'/_connect contact @' + str(contactId) + (' incognito=on' if incognito else '') + ((' json ' + json.dumps(msgContent_)) if msgContent_ is not None else '') # Python
```

**Responses**:

StartedConnectionToContact: Connection to contact started (when connecting via prepared contact)..
- type: "startedConnectionToContact"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- customUserProfile: [Profile](./TYPES.md#profile)?

ContactAlreadyExists: Contact already exists.
- type: "contactAlreadyExists"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIConnectPreparedGroup

Connect to prepared group.

*Network usage*: interactive.

**Parameters**:
- groupId: int64
- incognito: bool
- ownerContact: [GroupOwnerContact](./TYPES.md#groupownercontact)?
- msgContent_: [MsgContent](./TYPES.md#msgcontent)?

**Syntax**:

```
/_connect group #<groupId>[ incognito=on][ <str(ownerContact)>][ json <json(msgContent_)>]
```

```javascript
'/_connect group #' + groupId + (incognito ? ' incognito=on' : '') + (ownerContact ? ' ' + GroupOwnerContact.cmdString(ownerContact) : '') + (msgContent_ ? ' json ' + JSON.stringify(msgContent_) : '') // JavaScript
```

```python
'/_connect group #' + str(groupId) + (' incognito=on' if incognito else '') + ((' ' + GroupOwnerContact_cmd_string(ownerContact)) if ownerContact is not None else '') + ((' json ' + json.dumps(msgContent_)) if msgContent_ is not None else '') # Python
```

**Responses**:

StartedConnectionToGroup: Connection to channel started (when connecting via channel link)..
- type: "startedConnectionToGroup"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- customUserProfile: [Profile](./TYPES.md#profile)?
- relayResults: [[RelayConnectionResult](./TYPES.md#relayconnectionresult)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIConnectContactViaAddress

Connect to existing contact via address in its profile.

*Network usage*: interactive.

**Parameters**:
- userId: int64
- incognito: bool
- contactId: int64

**Syntax**:

```
/_connect contact <userId>[ incognito=on] <contactId>
```

```javascript
'/_connect contact ' + userId + (incognito ? ' incognito=on' : '') + ' ' + contactId // JavaScript
```

```python
'/_connect contact ' + str(userId) + (' incognito=on' if incognito else '') + ' ' + str(contactId) # Python
```

**Responses**:

SentInvitationToContact: Invitation sent to contact (when connecting via SimpleX name to a known contact address)..
- type: "sentInvitationToContact"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- customUserProfile: [Profile](./TYPES.md#profile)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIAcceptContact

Accept contact request.

*Network usage*: interactive.

**Parameters**:
- contactReqId: int64

**Syntax**:

```
/_accept <contactReqId>
```

```javascript
'/_accept ' + contactReqId // JavaScript
```

```python
'/_accept ' + str(contactReqId) # Python
```

**Responses**:

AcceptingContactRequest: Contact request accepted.
- type: "acceptingContactRequest"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIRejectContact

Reject contact request. The user who sent the request is **not notified**.

*Network usage*: no.

**Parameters**:
- contactReqId: int64
- notify: bool

**Syntax**:

```
/_reject <contactReqId>
```

```javascript
'/_reject ' + contactReqId // JavaScript
```

```python
'/_reject ' + str(contactReqId) # Python
```

**Responses**:

ContactRequestRejected: Contact request rejected.
- type: "contactRequestRejected"
- user: [User](./TYPES.md#user)
- contactRequest: [UserContactRequest](./TYPES.md#usercontactrequest)
- contact_: [Contact](./TYPES.md#contact)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Chat commands

Commands to list and delete conversations.


### APIListContacts

Get contacts.

*Network usage*: no.

**Parameters**:
- userId: int64

**Syntax**:

```
/_contacts <userId>
```

```javascript
'/_contacts ' + userId // JavaScript
```

```python
'/_contacts ' + str(userId) # Python
```

**Responses**:

ContactsList: Contacts.
- type: "contactsList"
- user: [User](./TYPES.md#user)
- contacts: [[Contact](./TYPES.md#contact)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIListGroups

Get groups.

*Network usage*: no.

**Parameters**:
- userId: int64
- contactId_: int64?
- search: string?

**Syntax**:

```
/_groups <userId>[ @<contactId_>][ <search>]
```

```javascript
'/_groups ' + userId + (contactId_ ? ' @' + contactId_ : '') + (search ? ' ' + search : '') // JavaScript
```

```python
'/_groups ' + str(userId) + ((' @' + str(contactId_)) if contactId_ is not None else '') + ((' ' + search) if search is not None else '') # Python
```

**Responses**:

GroupsList: Groups.
- type: "groupsList"
- user: [User](./TYPES.md#user)
- groups: [[GroupInfo](./TYPES.md#groupinfo)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetChats

Get chat previews. Supports time-based pagination — use this instead of APIListContacts / APIListGroups when scanning at scale (those load every record into memory and fail on large databases).

*Network usage*: no.

**Parameters**:
- userId: int64
- pendingConnections: bool
- pagination: [PaginationByTime](./TYPES.md#paginationbytime)?
- query: [ChatListQuery](./TYPES.md#chatlistquery)

**Syntax**:

```
/_get chats <userId>[ pcc=on][ <str(pagination)>] <json(query)>
```

```javascript
'/_get chats ' + userId + (pendingConnections ? ' pcc=on' : '') + (pagination ? ' ' + PaginationByTime.cmdString(pagination) : '') + ' ' + JSON.stringify(query) // JavaScript
```

```python
'/_get chats ' + str(userId) + (' pcc=on' if pendingConnections else '') + ((' ' + PaginationByTime_cmd_string(pagination)) if pagination is not None else '') + ' ' + json.dumps(query) # Python
```

**Responses**:

ApiChats: Chat previews (paginated). Use this instead of CRContactsList / CRGroupsList when scanning at scale..
- type: "apiChats"
- user: [User](./TYPES.md#user)
- chats: [[AChat](./TYPES.md#achat)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetChat

Get chat messages.

*Network usage*: no.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- contentTag: [MsgContentTag](./TYPES.md#msgcontenttag)?
- chatPagination: [ChatPagination](./TYPES.md#chatpagination)
- search: string?

**Syntax**:

```
/_get chat <str(chatRef)>[ content=text|link|image|video|voice|file|report|chat] <str(chatPagination)>[ search=<search>]
```

```javascript
'/_get chat ' + ChatRef.cmdString(chatRef) + (contentTag ? ' content=' + contentTag : '') + ' ' + ChatPagination.cmdString(chatPagination) + (search ? ' search=' + search : '') // JavaScript
```

```python
'/_get chat ' + ChatRef_cmd_string(chatRef) + ((' content=' + str(contentTag)) if contentTag is not None else '') + ' ' + ChatPagination_cmd_string(chatPagination) + ((' search=' + search) if search is not None else '') # Python
```

**Responses**:

ApiChat: Chat and messages.
- type: "apiChat"
- user: [User](./TYPES.md#user)
- chat: [AChat](./TYPES.md#achat)
- navInfo: [NavigationInfo](./TYPES.md#navigationinfo)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIChatItemsRead

Mark messages as read.

*Network usage*: no.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatItemIds: [int64]

**Syntax**:

```
/_read chat items <str(chatRef)> <chatItemIds[0]>[,<chatItemIds[1]>...]
```

```javascript
'/_read chat items ' + ChatRef.cmdString(chatRef) + ' ' + chatItemIds.join(',') // JavaScript
```

```python
'/_read chat items ' + ChatRef_cmd_string(chatRef) + ' ' + ','.join(map(str, chatItemIds)) # Python
```

**Responses**:

ItemsReadForChat: Messages marked as read.
- type: "itemsReadForChat"
- user: [User](./TYPES.md#user)
- chatInfo: [ChatInfo](./TYPES.md#chatinfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIContactInfo

Get contact information.

*Network usage*: no.

**Parameters**:
- contactId: int64

**Syntax**:

```
/_info @<contactId>
```

```javascript
'/_info @' + contactId // JavaScript
```

```python
'/_info @' + str(contactId) # Python
```

**Responses**:

ContactInfo: Contact information.
- type: "contactInfo"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)
- connectionStats_: [ConnectionStats](./TYPES.md#connectionstats)?
- customUserProfile: [Profile](./TYPES.md#profile)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetChatItemInfo

Get message information.

*Network usage*: no.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatItemId: int64

**Syntax**:

```
/_get item info <str(chatRef)> <chatItemId>
```

```javascript
'/_get item info ' + ChatRef.cmdString(chatRef) + ' ' + chatItemId // JavaScript
```

```python
'/_get item info ' + ChatRef_cmd_string(chatRef) + ' ' + str(chatItemId) # Python
```

**Responses**:

ChatItemInfo: Message information.
- type: "chatItemInfo"
- user: [User](./TYPES.md#user)
- chatItem: [AChatItem](./TYPES.md#achatitem)
- chatItemInfo: [ChatItemInfo](./TYPES.md#chatiteminfo)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIDeleteChat

Delete chat. For groups, the full mode deletes the group, and the entity mode keeps the conversation and requires the active owner; other modes are refused. A notice is accepted for contacts on version 23 or later and for the customer of a business chat: the deletion is silent, and the peer's app does not connect via the user's address while the notice lasts.

*Network usage*: background.

**Parameters**:
- chatRef: [ChatRef](./TYPES.md#chatref)
- chatDeleteMode: [ChatDeleteMode](./TYPES.md#chatdeletemode)
- notice: [LinkNotice](./TYPES.md#linknotice)?

**Syntax**:

```
/_delete <str(chatRef)> <str(chatDeleteMode)>[ notice=<json(notice)>]
```

```javascript
'/_delete ' + ChatRef.cmdString(chatRef) + ' ' + ChatDeleteMode.cmdString(chatDeleteMode) + (notice ? ' notice=' + JSON.stringify(notice) : '') // JavaScript
```

```python
'/_delete ' + ChatRef_cmd_string(chatRef) + ' ' + ChatDeleteMode_cmd_string(chatDeleteMode) + ((' notice=' + json.dumps(notice)) if notice is not None else '') # Python
```

**Responses**:

ContactDeleted: Contact deleted.
- type: "contactDeleted"
- user: [User](./TYPES.md#user)
- contact: [Contact](./TYPES.md#contact)

ContactConnectionDeleted: Connection deleted.
- type: "contactConnectionDeleted"
- user: [User](./TYPES.md#user)
- connection: [PendingContactConnection](./TYPES.md#pendingcontactconnection)

GroupDeletedUser: User deleted group.
- type: "groupDeletedUser"
- user: [User](./TYPES.md#user)
- groupInfo: [GroupInfo](./TYPES.md#groupinfo)
- msgSigned: bool
- localDeletion: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetGroupCustomData

Set group custom data.

*Network usage*: no.

**Parameters**:
- groupId: int64
- customData: JSONObject?

**Syntax**:

```
/_set custom #<groupId>[ <json(customData)>]
```

```javascript
'/_set custom #' + groupId + (customData ? ' ' + JSON.stringify(customData) : '') // JavaScript
```

```python
'/_set custom #' + str(groupId) + ((' ' + json.dumps(customData)) if customData is not None else '') # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetContactCustomData

Set contact custom data.

*Network usage*: no.

**Parameters**:
- contactId: int64
- customData: JSONObject?

**Syntax**:

```
/_set custom @<contactId>[ <json(customData)>]
```

```javascript
'/_set custom @' + contactId + (customData ? ' ' + JSON.stringify(customData) : '') // JavaScript
```

```python
'/_set custom @' + str(contactId) + ((' ' + json.dumps(customData)) if customData is not None else '') # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetUserAutoAcceptMemberContacts

Set auto-accept member contacts.

*Network usage*: no.

**Parameters**:
- userId: int64
- onOff: bool

**Syntax**:

```
/_set accept member contacts <userId> on|off
```

```javascript
'/_set accept member contacts ' + userId + ' ' + (onOff ? 'on' : 'off') // JavaScript
```

```python
'/_set accept member contacts ' + str(userId) + ' ' + ('on' if onOff else 'off') # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetUserAutoAcceptGroupInvitations

Set auto-accept group invitations.

*Network usage*: no.

**Parameters**:
- userId: int64
- onOff: bool

**Syntax**:

```
/_set accept group invitations <userId> on|off
```

```javascript
'/_set accept group invitations ' + userId + ' ' + (onOff ? 'on' : 'off') // JavaScript
```

```python
'/_set accept group invitations ' + str(userId) + ' ' + ('on' if onOff else 'off') # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## User profile commands

Most bots don't need to use these commands, as bot profile can be configured manually via CLI or desktop client. These commands can be used by bots that need to manage multiple user profiles (e.g., the profiles of support agents).


### ShowActiveUser

Get active user profile.

*Network usage*: no.

**Syntax**:

```
/user
```

**Responses**:

ActiveUser: Active user profile.
- type: "activeUser"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### CreateActiveUser

Create new user profile.

*Network usage*: no.

**Parameters**:
- newUser: [NewUser](./TYPES.md#newuser)

**Syntax**:

```
/_create user <json(newUser)>
```

```javascript
'/_create user ' + JSON.stringify(newUser) // JavaScript
```

```python
'/_create user ' + json.dumps(newUser) # Python
```

**Responses**:

ActiveUser: Active user profile.
- type: "activeUser"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- UserExists: User or contact with this name already exists.
- InvalidDisplayName: Invalid user display name.

---


### ListUsers

Get all user profiles.

*Network usage*: no.

**Syntax**:

```
/users
```

**Responses**:

UsersList: Users.
- type: "usersList"
- users: [[UserInfo](./TYPES.md#userinfo)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetActiveUser

Set active user profile.

*Network usage*: no.

**Parameters**:
- userId: int64
- viewPwd: string?

**Syntax**:

```
/_user <userId>[ <json(viewPwd)>]
```

```javascript
'/_user ' + userId + (viewPwd ? ' ' + JSON.stringify(viewPwd) : '') // JavaScript
```

```python
'/_user ' + str(userId) + ((' ' + json.dumps(viewPwd)) if viewPwd is not None else '') # Python
```

**Responses**:

ActiveUser: Active user profile.
- type: "activeUser"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

**Errors**:
- ChatNotStarted: Chat not started.

---


### APIDeleteUser

Delete user profile.

*Network usage*: background.

**Parameters**:
- userId: int64
- delSMPQueues: bool
- viewPwd: string?

**Syntax**:

```
/_delete user <userId> del_smp=on|off[ <json(viewPwd)>]
```

```javascript
'/_delete user ' + userId + ' del_smp=' + (delSMPQueues ? 'on' : 'off') + (viewPwd ? ' ' + JSON.stringify(viewPwd) : '') // JavaScript
```

```python
'/_delete user ' + str(userId) + ' del_smp=' + ('on' if delSMPQueues else 'off') + ((' ' + json.dumps(viewPwd)) if viewPwd is not None else '') # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIUpdateProfile

Update user profile.

*Network usage*: background.

**Parameters**:
- userId: int64
- profile: [Profile](./TYPES.md#profile)

**Syntax**:

```
/_profile <userId> <json(profile)>
```

```javascript
'/_profile ' + userId + ' ' + JSON.stringify(profile) // JavaScript
```

```python
'/_profile ' + str(userId) + ' ' + json.dumps(profile) # Python
```

**Responses**:

UserProfileUpdated: User profile updated.
- type: "userProfileUpdated"
- user: [User](./TYPES.md#user)
- fromProfile: [Profile](./TYPES.md#profile)
- toProfile: [Profile](./TYPES.md#profile)
- updateSummary: [UserProfileUpdateSummary](./TYPES.md#userprofileupdatesummary)

UserProfileNoChange: User profile was not changed.
- type: "userProfileNoChange"
- user: [User](./TYPES.md#user)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetContactPrefs

Configure chat preference overrides for the contact.

*Network usage*: background.

**Parameters**:
- contactId: int64
- preferences: [Preferences](./TYPES.md#preferences)

**Syntax**:

```
/_set prefs @<contactId> <json(preferences)>
```

```javascript
'/_set prefs @' + contactId + ' ' + JSON.stringify(preferences) // JavaScript
```

```python
'/_set prefs @' + str(contactId) + ' ' + json.dumps(preferences) # Python
```

**Responses**:

ContactPrefsUpdated: Contact preferences updated.
- type: "contactPrefsUpdated"
- user: [User](./TYPES.md#user)
- fromContact: [Contact](./TYPES.md#contact)
- toContact: [Contact](./TYPES.md#contact)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Service commands

Bots with a double ratchet address can answer service requests.


### APISendServiceResponse

Send a reply to a received service request. Returns the connection ID that correlates the reply delivery event.

*Network usage*: background.

**Parameters**:
- userId: int64
- requestId: string
- responseData: JSONObject

**Syntax**:

```
/_service_response <userId> <requestId> <json(responseData)>
```

```javascript
'/_service_response ' + userId + ' ' + requestId + ' ' + JSON.stringify(responseData) // JavaScript
```

```python
'/_service_response ' + str(userId) + ' ' + requestId + ' ' + json.dumps(responseData) # Python
```

**Responses**:

ServiceReplyAccepted: Service reply accepted for delivery. `connectionId` correlates the reply delivery event..
- type: "serviceReplyAccepted"
- user: [User](./TYPES.md#user)
- connectionId: string

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Chat management

These commands should not be used with CLI-based bots


### StartChat

Start chat controller.

*Network usage*: no.

**Parameters**:
- mainApp: bool
- enableSndFiles: bool
- serviceRequests: bool

**Syntax**:

```
/_start main=on|off[ snd_files=off][ service_requests=on]
```

```javascript
'/_start main=' + (mainApp ? 'on' : 'off') + (!enableSndFiles ? ' snd_files=off' : '') + (serviceRequests ? ' service_requests=on' : '') // JavaScript
```

```python
'/_start' + ' main=' + ('on' if mainApp else 'off') + (' snd_files=off' if not enableSndFiles else '') + (' service_requests=on' if serviceRequests else '') # Python
```

**Responses**:

ChatStarted: Chat started.
- type: "chatStarted"

ChatRunning: Chat running.
- type: "chatRunning"

---


### APIStopChat

Stop chat controller.

*Network usage*: no.

**Syntax**:

```
/_stop
```

**Response**:

ChatStopped: Chat stopped.
- type: "chatStopped"

---


### APIGetNetworkConfig

Get network configuration.

*Network usage*: no.

**Syntax**:

```
/network
```

**Responses**:

NetworkConfig: Network configuration.
- type: "networkConfig"
- networkConfig: [NetworkConfig](./TYPES.md#networkconfig)

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APISetNetworkConfig

Set network configuration.

*Network usage*: background.

**Parameters**:
- networkConfig: [NetworkConfig](./TYPES.md#networkconfig)

**Syntax**:

```
/_network <json(networkConfig)>
```

```javascript
'/_network ' + JSON.stringify(networkConfig) // JavaScript
```

```python
'/_network ' + json.dumps(networkConfig) # Python
```

**Responses**:

CmdOk: Ok.
- type: "cmdOk"
- user_: [User](./TYPES.md#user)?

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### APIGetUserServers

Get user servers and chat relays, grouped by operator.

*Network usage*: no.

**Parameters**:
- userId: int64

**Syntax**:

```
/_servers <userId>
```

```javascript
'/_servers ' + userId // JavaScript
```

```python
'/_servers ' + str(userId) # Python
```

**Responses**:

UserServers: User servers and chat relays, grouped by operator.
- type: "userServers"
- user: [User](./TYPES.md#user)
- userServers: [[UserOperatorServers](./TYPES.md#useroperatorservers)]

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


## Remote control commands

Allows a bot to accept an incoming remote control session from a SimpleX Desktop client, giving the desktop live access to the bot's SimpleX instance.


### ConnectRemoteCtrl

Connect to a remote controller using an OOB invitation link.

*Network usage*: interactive.

**Parameters**:
- remoteInvitation: string

**Syntax**:

```
/crc <remoteInvitation>
```

```javascript
'/crc ' + remoteInvitation // JavaScript
```

```python
'/crc ' + remoteInvitation # Python
```

**Responses**:

RemoteCtrlConnecting: Remote controller is connecting..
- type: "remoteCtrlConnecting"
- remoteCtrl_: [RemoteCtrlInfo](./TYPES.md#remotectrlinfo)?
- ctrlAppInfo: [CtrlAppInfo](./TYPES.md#ctrlappinfo)
- appVersion: string

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---


### VerifyRemoteCtrlSession

Verify the remote controller session code to complete the connection.

*Network usage*: no.

**Parameters**:
- sessionCode: string

**Syntax**:

```
/verify remote ctrl <sessionCode>
```

```javascript
'/verify remote ctrl ' + sessionCode // JavaScript
```

```python
'/verify remote ctrl ' + sessionCode # Python
```

**Responses**:

RemoteCtrlConnected: Remote controller session connected..
- type: "remoteCtrlConnected"
- remoteCtrl: [RemoteCtrlInfo](./TYPES.md#remotectrlinfo)
- compression: bool

ChatCmdError: Command error (only used in WebSockets API).
- type: "chatCmdError"
- chatError: [ChatError](./TYPES.md#chaterror)

---
