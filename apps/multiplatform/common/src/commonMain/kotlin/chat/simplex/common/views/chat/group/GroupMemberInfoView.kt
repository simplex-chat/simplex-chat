package chat.simplex.common.views.chat.group

import InfoRow
import SectionBottomSpacer
import SectionItemView
import SectionDividerSpaced
import SectionTextFooter
import SectionView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.background
import androidx.compose.foundation.combinedClickable
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.verticalScroll
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.text.InlineTextContent
import androidx.compose.foundation.text.appendInlineContent
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatModel.controller
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.item.previewClaude
import chat.simplex.common.views.chat.item.previewClaudeSubmember
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.*
import chat.simplex.common.views.usersettings.SettingsActionItem
import chat.simplex.common.model.GroupInfo
import chat.simplex.common.platform.*
import chat.simplex.common.views.chatlist.openDirectChat
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import kotlinx.datetime.Clock
import kotlinx.coroutines.*

@Composable
fun GroupMemberInfoView(
  rhId: Long?,
  groupInfo: GroupInfo,
  groupMember: GroupMember,
  scrollToItemId: MutableState<Long?>,
  connStats: MutableState<ConnectionStats?>,
  connectionCode: State<String?>,
  connectionLoaded: State<Boolean>,
  chatModel: ChatModel,
  openedFromSupportChat: Boolean,
  groupRelay: GroupRelay? = null,
  close: () -> Unit,
  closeAll: () -> Unit, // Close all open windows up to ChatView
) {
  KeyChangeEffect(chat.simplex.common.platform.chatModel.chatId.value) {
    ModalManager.end.closeModals()
  }
  BackHandler(onBack = close)
  val chat = chatModel.chats.value.firstOrNull { ch -> ch.id == chatModel.chatId.value && ch.remoteHostId == rhId }
  // the passed member is shown until the loaded one is added to the model, so that the profile opens without waiting for the core
  val member = remember(groupMember.groupMemberId) {
    derivedStateOf { chatModel.getGroupMember(groupMember.groupMemberId) ?: groupMember }
  }.value
  val developerTools = chatModel.controller.appPrefs.developerTools.get()
  var progressIndicator by remember { mutableStateOf(false) }
  val scope = rememberCoroutineScope()

  fun syncMemberConnection() {
    withBGApi {
      val r = chatModel.controller.apiSyncGroupMemberRatchet(rhId, groupInfo.apiId, member.groupMemberId, force = false)
      if (r != null) {
        connStats.value = r.second
        withContext(Dispatchers.Main) {
          chatModel.chatsContext.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
        }
        withContext(Dispatchers.Main) {
          chatModel.secondaryChatsContext.value?.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
        }
        close.invoke()
      }
    }
  }

  if (chat != null) {
    val newRole = remember { mutableStateOf(member.memberRole) }
    GroupMemberInfoLayout(
      rhId = rhId,
      groupInfo,
      member,
      scrollToItemId,
      connStats,
      newRole,
      developerTools,
      connectionCode.value,
      connectionLoaded.value,
      groupRelay = groupRelay,
      getContactChat = { chatModel.getContactChat(it) },
      openDirectChat = { contactId ->
        scope.launch {
          openDirectChat(rhId, contactId)
          closeAll()
        }
      },
      createMemberContact = {
        val connectionStats = connStats.value
        if (member.sendMsgEnabled) {
          withBGApi {
            progressIndicator = true
            val memberContact = chatModel.controller.apiCreateMemberContact(rhId, groupInfo.apiId, member.groupMemberId)
            if (memberContact != null) {
              val memberChat = Chat(remoteHostId = rhId, ChatInfo.Direct(memberContact), chatItems = arrayListOf())
              withContext(Dispatchers.Main) {
                chatModel.chatsContext.addChat(memberChat)
              }
              openDirectChat(rhId, memberContact.contactId)
              closeAll()
            }
            progressIndicator = false
          }
        } else if (connectionStats != null) {
          if (connectionStats.ratchetSyncAllowed) {
            showFixConnectionAlert(syncConnection = { syncMemberConnection() })
          } else if (connectionStats.ratchetSyncInProgress) {
            AlertManager.shared.showAlertMsg(
              generalGetString(MR.strings.cant_send_message_to_member_alert_title),
              generalGetString(MR.strings.encryption_renegotiation_in_progress)
            )
          } else {
            AlertManager.shared.showAlertMsg(
              generalGetString(MR.strings.cant_send_message_to_member_alert_title),
              generalGetString(MR.strings.connection_not_ready)
            )
          }
        }
      },
      connectViaAddress = { connReqUri ->
        connectViaMemberAddressAlert(rhId, connReqUri)
      },
      blockMember = { blockMemberAlert(rhId, groupInfo, member) },
      unblockMember = { unblockMemberAlert(rhId, groupInfo, member) },
      blockForAll = { banMembersDialog(rhId, groupInfo, listOf(member), close) },
      unblockForAll = { unblockForAllAlert(rhId, groupInfo, member) },
      removeMember = { removeMemberDialog(rhId, groupInfo, member, chatModel, close) },
      deleteMemberMessages = { deleteMemberMessagesDialog(rhId, groupInfo, member, chatModel, close) },
      onRoleSelected = {
        if (it == newRole.value) return@GroupMemberInfoLayout
        if (it >= GroupMemberRole.Moderator && member.blockedByAdmin) {
          unblockBeforeRoleChangeAlert(rhId, groupInfo, member)
          return@GroupMemberInfoLayout
        }
        val prevValue = newRole.value
        newRole.value = it
        updateMemberRoleDialog(it, groupInfo, member.memberCurrent, onDismiss = {
          newRole.value = prevValue
        }) {
          updateMembersRole(newRole.value, rhId, groupInfo, listOf(member.groupMemberId), onFailure = { newRole.value = prevValue })
        }
      },
      switchMemberAddress = {
        showSwitchAddressAlert(switchAddress = {
          withBGApi {
            val r = chatModel.controller.apiSwitchGroupMember(rhId, groupInfo.apiId, member.groupMemberId)
            if (r != null) {
              connStats.value = r.second
              withContext(Dispatchers.Main) {
                chatModel.chatsContext.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              withContext(Dispatchers.Main) {
                chatModel.secondaryChatsContext.value?.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              close.invoke()
            }
          }
        })
      },
      abortSwitchMemberAddress = {
        showAbortSwitchAddressAlert(abortSwitchAddress = {
          withBGApi {
            val r = chatModel.controller.apiAbortSwitchGroupMember(rhId, groupInfo.apiId, member.groupMemberId)
            if (r != null) {
              connStats.value = r.second
              withContext(Dispatchers.Main) {
                chatModel.chatsContext.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              withContext(Dispatchers.Main) {
                chatModel.secondaryChatsContext.value?.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              close.invoke()
            }
          }
        })
      },
      syncMemberConnection = {
        syncMemberConnection()
      },
      syncMemberConnectionForce = {
        showSyncConnectionForceAlert(syncConnectionForce = {
          withBGApi {
            val r = chatModel.controller.apiSyncGroupMemberRatchet(rhId, groupInfo.apiId, member.groupMemberId, force = true)
            if (r != null) {
              connStats.value = r.second
              withContext(Dispatchers.Main) {
                chatModel.chatsContext.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              withContext(Dispatchers.Main) {
                chatModel.secondaryChatsContext.value?.updateGroupMemberConnectionStats(rhId, groupInfo, r.first, r.second)
              }
              close.invoke()
            }
          }
        })
      },
      verifyClicked = {
        ModalManager.end.showModalCloseable { close ->
          remember { derivedStateOf { chatModel.getGroupMember(member.groupMemberId) } }.value?.let { mem ->
            VerifyCodeView(
              mem.displayName,
              connectionCode.value,
              mem.verified,
              verify = { code ->
                chatModel.controller.apiVerifyGroupMember(rhId, mem.groupId, mem.groupMemberId, code)?.let { r ->
                  val (verified, existingCode) = r
                  val code = if (verified) SecurityCode(existingCode, Clock.System.now()) else null
                  val copy = if (groupInfo.useRelays) {
                    mem.copy(memberVerifiedCode = code)
                  } else {
                    mem.copy(activeConn = mem.activeConn?.copy(connectionCode = code))
                  }
                  withContext(Dispatchers.Main) {
                    chatModel.chatsContext.upsertGroupMember(rhId, groupInfo, copy)
                  }
                  withContext(Dispatchers.Main) {
                    chatModel.secondaryChatsContext.value?.upsertGroupMember(rhId, groupInfo, copy)
                  }
                  r
                }
              },
              close,
              verifyDescription = if (groupInfo.useRelays) MR.strings.to_verify_channel_member_key else MR.strings.to_verify_compare,
            )
          }
        }
      },
      openedFromSupportChat = openedFromSupportChat
    )

    if (progressIndicator) {
      ProgressIndicator()
    }
  }
}

fun removeMemberDialog(rhId: Long?, groupInfo: GroupInfo, member: GroupMember, chatModel: ChatModel, close: (() -> Unit)? = null) {
  if (member.memberRole == GroupMemberRole.Relay) {
    val isLastActive = groupInfo.useRelays && run {
      val activeRelays = chatModel.groupMembers.value.filter { it.memberRole == GroupMemberRole.Relay && it.memberCurrent }
      activeRelays.size <= 1
    }
    val message = if (isLastActive) generalGetString(MR.strings.last_active_relay_warning)
      else generalGetString(MR.strings.relay_will_be_removed_from_channel)
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(MR.strings.button_remove_relay_question),
      message,
      buttons = {
        Column {
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMember(rhId, groupInfo, member, withMessages = false, chatModel, close)
          }) {
            Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
          }) {
            Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
          }
        }
      })
  } else if (member.blockedByAdmin && member.canBanAndRemove(groupInfo)) {
    removeBannedMembersDialog(rhId, groupInfo, listOf(member)) { close?.invoke() }
  } else if (groupInfo.useRelays) {
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(MR.strings.button_remove_subscriber_question),
      generalGetString(MR.strings.subscriber_will_be_removed_from_channel_cannot_be_undone),
      belowTextContent = { CannotBlockWarning(listOf(member)) },
      buttons = {
        Column {
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMember(rhId, groupInfo, member, withMessages = false, chatModel, close)
          }) {
            Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMember(rhId, groupInfo, member, withMessages = true, chatModel, close)
          }) {
            Text(generalGetString(MR.strings.remove_member_delete_messages_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
          }) {
            Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
          }
        }
      })
  } else withBGApi {
    val submembers = submembersOf(rhId, groupInfo, member)
    val messageId = if (groupInfo.businessChat == null)
      MR.strings.member_will_be_removed_from_group_cannot_be_undone
    else
      MR.strings.member_will_be_removed_from_chat_cannot_be_undone
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(MR.strings.button_remove_member_question),
      generalGetString(messageId) + removedSubmembersText(listOf(member), submembers),
      belowTextContent = { CannotBlockWarning(listOf(member)) },
      buttons = {
        Column {
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMember(rhId, groupInfo, member, withMessages = false, chatModel, close)
          }) {
            Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMember(rhId, groupInfo, member, withMessages = true, chatModel, close)
          }) {
            Text(generalGetString(MR.strings.remove_member_delete_messages_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
          }) {
            Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
          }
        }
      })
  }
}

fun deleteMemberMessagesDialog(rhId: Long?, groupInfo: GroupInfo, member: GroupMember, chatModel: ChatModel, close: (() -> Unit)? = null) = withBGApi {
  deleteMemberMessagesAlert(rhId, groupInfo, member, submembersOf(rhId, groupInfo, member), chatModel, close)
}

fun deleteMemberMessagesAlert(rhId: Long?, groupInfo: GroupInfo, member: GroupMember, submembers: List<GroupMember>, chatModel: ChatModel, close: (() -> Unit)? = null) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.button_delete_member_messages_question),
    text = generalGetString(MR.strings.member_messages_will_be_deleted_cannot_be_undone) + deletedSubmemberMessagesText(submembers),
    confirmText = generalGetString(MR.strings.delete_member_messages_confirmation),
    onConfirm = {
      removeMember(rhId, groupInfo, member, withMessages = true, chatModel, close)
    },
    destructive = true,
  )
}

fun removeMember(rhId: Long?, groupInfo: GroupInfo, member: GroupMember, withMessages: Boolean, chatModel: ChatModel, close: (() -> Unit)? = null) {
  withBGApi {
    val r = chatModel.controller.apiRemoveMembers(rhId, member.groupId, listOf(member.groupMemberId), withMessages = withMessages)
    if (r != null) {
      val (updatedGroupInfo, removedMembers) = r
      withContext(Dispatchers.Main) {
        chatModel.chatsContext.updateGroup(rhId, updatedGroupInfo)
        removedMembers.forEach { removedMember ->
          chatModel.chatsContext.upsertGroupMember(rhId, updatedGroupInfo, removedMember)
          if (withMessages) {
            chat.simplex.common.platform.chatModel.chatsContext.removeMemberItems(rhId, removedMember, byMember = groupInfo.membership, groupInfo)
          }
        }
      }
    }
    close?.invoke()
  }
}

@Composable
fun GroupMemberInfoLayout(
  rhId: Long?,
  groupInfo: GroupInfo,
  member: GroupMember,
  scrollToItemId: MutableState<Long?>,
  connStats: MutableState<ConnectionStats?>,
  newRole: MutableState<GroupMemberRole>,
  developerTools: Boolean,
  connectionCode: String?,
  connectionLoaded: Boolean,
  groupRelay: GroupRelay? = null,
  getContactChat: (Long) -> Chat?,
  openDirectChat: (Long) -> Unit,
  createMemberContact: () -> Unit,
  connectViaAddress: (String) -> Unit,
  blockMember: () -> Unit,
  unblockMember: () -> Unit,
  blockForAll: () -> Unit,
  unblockForAll: () -> Unit,
  removeMember: () -> Unit,
  deleteMemberMessages: () -> Unit,
  onRoleSelected: (GroupMemberRole) -> Unit,
  switchMemberAddress: () -> Unit,
  abortSwitchMemberAddress: () -> Unit,
  syncMemberConnection: () -> Unit,
  syncMemberConnectionForce: () -> Unit,
  verifyClicked: () -> Unit,
  openedFromSupportChat: Boolean
) {
  val cStats = connStats.value
  fun knownDirectChat(contactId: Long): Pair<Chat, Contact>? {
    val chat = getContactChat(contactId)
    return if (chat != null && chat.chatInfo is ChatInfo.Direct && chat.chatInfo.contact.directOrUsed) {
      chat to chat.chatInfo.contact
    } else {
      null
    }
  }

  @Composable
  fun SupportChatButton() {
    val scope = rememberCoroutineScope()

    SettingsActionItem(
      painterResource(MR.images.ic_flag),
      stringResource(MR.strings.button_support_chat_member),
      click = {
        val scopeInfo = GroupChatScopeInfo.MemberSupport(groupMember_ = member)
        val supportChatInfo = ChatInfo.Group(groupInfo, groupChatScope = scopeInfo)
        scope.launch {
          showMemberSupportChatView(
            chatModel.chatId,
            scrollToItemId = scrollToItemId,
            supportChatInfo,
            scopeInfo
          )
        }
      },
      iconColor = MaterialTheme.colors.secondary,
    )
  }

  @Composable
  fun ModeratorDestructiveSection() {
    val canBlockForAll = member.canBlockForAll(groupInfo)
    val canRemove = member.canBeRemoved(groupInfo)
    if (canBlockForAll || canRemove) {
      SectionDividerSpaced()
      SectionView {
        if (canBlockForAll) {
          if (member.blockedByAdmin) {
            UnblockForAllButton(unblockForAll)
          } else {
            BlockForAllButton(blockForAll)
          }
        }
        if (canRemove) {
          if (member.memberStatus != GroupMemberStatus.MemRemoved && (member.memberStatus != GroupMemberStatus.MemLeft || member.memberRole == GroupMemberRole.Relay)) {
            RemoveMemberButton(groupInfo.useRelays, member.memberRole == GroupMemberRole.Relay, removeMember)
          } else if (member.memberRole != GroupMemberRole.Relay) {
            DeleteMemberMessagesButton(deleteMemberMessages)
          }
        }
      }
    }
  }

  @Composable
  fun NonAdminBlockSection() {
    SectionDividerSpaced()
    SectionView {
      if (member.blockedByAdmin) {
        SettingsActionItem(
          painterResource(MR.images.ic_back_hand),
          stringResource(MR.strings.member_blocked_by_admin),
          click = null,
          disabled = true
        )
      } else if (member.memberSettings.showMessages) {
        BlockMemberButton(blockMember)
      } else {
        UnblockMemberButton(unblockMember)
      }
    }
  }

  ColumnWithScrollBar {
    Row(
      Modifier.fillMaxWidth(),
      horizontalArrangement = Arrangement.Center
    ) {
      GroupMemberInfoHeader(member)
    }
    SectionDividerSpaced()

    val contactId = member.memberContactId

    if (!groupInfo.useRelays && member.memberVia == null) {
      Box(
        Modifier.fillMaxWidth(),
        contentAlignment = Alignment.Center
      ) {
        Row(
          Modifier
            .widthIn(max = 320.dp)
            .padding(horizontal = DEFAULT_PADDING),
          horizontalArrangement = Arrangement.SpaceEvenly,
          verticalAlignment = Alignment.CenterVertically
        ) {
          val knownChat = if (contactId != null) knownDirectChat(contactId) else null
          if (knownChat != null) {
            val (chat, contact) = knownChat
            val knownContactConnectionStats: MutableState<ConnectionStats?> = remember { mutableStateOf(null) }

            LaunchedEffect(contact.contactId) {
              withBGApi {
                val contactInfo = chatModel.controller.apiContactInfo(chat.remoteHostId, chat.chatInfo.apiId)
                if (contactInfo != null) {
                  knownContactConnectionStats.value = contactInfo.first
                }
              }
            }

            OpenChatButton(modifier = Modifier.fillMaxWidth(0.33f), onClick = { openDirectChat(contact.contactId) })
            AudioCallButton(modifier = Modifier.fillMaxWidth(0.5f), chat, contact, knownContactConnectionStats)
            VideoButton(modifier = Modifier.fillMaxWidth(1f), chat, contact, knownContactConnectionStats)
          } else if (groupInfo.fullGroupPreferences.directMessages.on(groupInfo.membership)) {
            if (contactId != null) {
              OpenChatButton(modifier = Modifier.fillMaxWidth(0.33f), onClick = { openDirectChat(contactId) }) // legacy - only relevant for direct contacts created when joining group
            } else {
              OpenChatButton(
                modifier = Modifier.fillMaxWidth(0.33f),
                disabledLook = !(member.sendMsgEnabled || (member.activeConn?.connectionStats?.ratchetSyncAllowed ?: false)),
                onClick = { createMemberContact() }
              )
            }
            InfoViewActionButton(modifier = Modifier.fillMaxWidth(0.5f), painterResource(MR.images.ic_call), generalGetString(MR.strings.info_view_call_button), disabled = false, disabledLook = true, onClick = {
              showSendMessageToEnableCallsAlert()
            })
            InfoViewActionButton(modifier = Modifier.fillMaxWidth(1f), painterResource(MR.images.ic_videocam), generalGetString(MR.strings.info_view_video_button), disabled = false, disabledLook = true, onClick = {
              showSendMessageToEnableCallsAlert()
            })
          } else { // no known contact chat && directMessages are off
            val messageId = if (groupInfo.businessChat == null) MR.strings.direct_messages_are_prohibited_in_group else MR.strings.direct_messages_are_prohibited_in_chat
            InfoViewActionButton(modifier = Modifier.fillMaxWidth(0.33f), painterResource(MR.images.ic_chat_bubble), generalGetString(MR.strings.info_view_message_button), disabled = false, disabledLook = true, onClick = {
              showDirectMessagesProhibitedAlert(generalGetString(MR.strings.cant_send_message_to_member_alert_title), messageId)
            })
            InfoViewActionButton(modifier = Modifier.fillMaxWidth(0.5f), painterResource(MR.images.ic_call), generalGetString(MR.strings.info_view_call_button), disabled = false, disabledLook = true, onClick = {
              showDirectMessagesProhibitedAlert(generalGetString(MR.strings.cant_call_member_alert_title), messageId)
            })
            InfoViewActionButton(modifier = Modifier.fillMaxWidth(1f), painterResource(MR.images.ic_videocam), generalGetString(MR.strings.info_view_video_button), disabled = false, disabledLook = true, onClick = {
              showDirectMessagesProhibitedAlert(generalGetString(MR.strings.cant_call_member_alert_title), messageId)
            })
          }
        }
      }

      SectionDividerSpaced()
    }

    val memberConnected = member.memberActive || (groupInfo.useRelays && member.memberCurrent)
    val showMemberSupportChat = !openedFromSupportChat &&
      groupInfo.membership.memberRole >= GroupMemberRole.Moderator &&
      member.memberRole != GroupMemberRole.Relay &&
      member.memberVia == null &&
      ((groupInfo.fullGroupPreferences.support.on && member.memberRole < GroupMemberRole.Moderator)
        || member.supportChat != null)
    // the same condition decides whether the code is requested, so the row is shown disabled until it arrives
    val canVerifyCode = member.canVerifyCode(groupInfo) && (connectionCode != null || !connectionLoaded)
    val canSyncConn = cStats != null && cStats.ratchetSyncAllowed

    if (memberConnected && (showMemberSupportChat || canVerifyCode || canSyncConn)) {
      SectionView {
        if (showMemberSupportChat) {
          SupportChatButton()
        }
        if (canVerifyCode) {
          VerifyCodeButton(member.verified, verifyClicked, disabled = connectionCode == null)
        }
        if (canSyncConn) {
          SynchronizeConnectionButton(syncMemberConnection)
        }
//        } else if (developerTools) {
//          SynchronizeConnectionButtonForce(syncMemberConnectionForce)
//        }
      }
      SectionDividerSpaced()
    }

    if (member.contactLink != null) {
      SectionView(stringResource(MR.strings.address_section_title)) {
        SimpleXLinkQRCode(member.contactLink)
        val clipboard = LocalClipboardManager.current
        ShareAddressButton { clipboard.shareText(simplexChatLink(member.contactLink)) }
        if (contactId != null) {
          if (knownDirectChat(contactId) == null && !groupInfo.fullGroupPreferences.directMessages.on(groupInfo.membership)) {
            ConnectViaAddressButton(onClick = { connectViaAddress(member.contactLink) })
          }
        } else {
          ConnectViaAddressButton(onClick = { connectViaAddress(member.contactLink) })
        }
      }
      SectionTextFooter(stringResource(MR.strings.you_can_share_this_address_with_your_contacts).format(member.displayName))
      SectionDividerSpaced()
    }

    val memberSectionTitle = if (groupInfo.useRelays) {
      when (member.memberRole) {
        GroupMemberRole.Relay -> stringResource(MR.strings.member_info_section_title_relay)
        GroupMemberRole.Owner -> stringResource(MR.strings.member_info_section_title_owner)
        GroupMemberRole.Moderator -> stringResource(MR.strings.member_info_section_title_moderator)
        GroupMemberRole.Member -> stringResource(MR.strings.member_info_section_title_contributor)
        else -> stringResource(MR.strings.member_info_section_title_subscriber)
      }
    } else {
      stringResource(MR.strings.member_info_section_title_member)
    }
    SectionView(title = memberSectionTitle) {
      val titleId = if (groupInfo.useRelays) MR.strings.info_row_channel
        else if (groupInfo.businessChat == null) MR.strings.info_row_group
        else MR.strings.info_row_chat
      InfoRow(stringResource(titleId), groupInfo.displayName)
      val roles = remember { member.canChangeRoleTo(groupInfo) }
      if (roles != null) {
        RoleSelectionRow(roles, newRole, onRoleSelected, groupInfo.isChannel)
      } else {
        InfoRow(stringResource(MR.strings.role_in_group), member.memberRole.text(isChannel = groupInfo.isChannel))
      }
      val via = member.memberVia
      if (via != null) {
        InfoRow(stringResource(MR.strings.info_row_via), via.memberName)
      }
      val relayLink = member.relayLink
      if (relayLink != null) {
        InfoRow(stringResource(MR.strings.info_row_relay_link), String.format(generalGetString(MR.strings.via_relay_hostname), hostFromRelayLink(relayLink)))
      }
      val relayAddress = groupRelay?.userChatRelay?.address
      if (relayAddress != null) {
        InfoRow(stringResource(MR.strings.info_row_relay_address), String.format(generalGetString(MR.strings.via_relay_hostname), hostFromRelayLink(relayAddress)))
        val clipboard = LocalClipboardManager.current
        ShareRelayAddressButton { clipboard.shareText(simplexChatLink(relayAddress)) }
      }
      if (groupRelay?.relayStatus == RelayStatus.Rejected) {
        InfoRow(stringResource(MR.strings.member_info_status), stringResource(MR.strings.member_info_relay_status_rejected_by_operator))
      }
    }
    if (groupInfo.useRelays && member.memberRole == GroupMemberRole.Relay) {
      SectionTextFooter(
        if (groupInfo.isOwner) stringResource(MR.strings.relay_section_footer_owner)
        else stringResource(MR.strings.relay_section_footer_subscriber)
      )
    }
    if (cStats != null) {
      SectionDividerSpaced()
      SectionView(title = stringResource(MR.strings.conn_stats_section_title_servers)) {
        val subStatus = cStats.subStatus
        if (subStatus != null) {
          SectionItemView({
            AlertManager.shared.showAlertMsg(
              generalGetString(MR.strings.network_status),
              subStatus.statusExplanation
            )
          }) {
            SubStatusRow(subStatus)
          }
        }
        SwitchAddressButton(
          disabled = cStats.rcvQueuesInfo.any { it.rcvSwitchStatus != null } || !member.sendMsgEnabled,
          switchAddress = switchMemberAddress
        )
        if (cStats.rcvQueuesInfo.any { it.rcvSwitchStatus != null }) {
          AbortSwitchAddressButton(
            disabled = cStats.rcvQueuesInfo.any { it.rcvSwitchStatus != null && !it.canAbortSwitch } || !member.sendMsgEnabled,
            abortSwitchAddress = abortSwitchMemberAddress
          )
        }
        val rcvServers = cStats.rcvQueuesInfo.map { it.rcvServer }
        if (rcvServers.isNotEmpty()) {
          SimplexServers(stringResource(MR.strings.receiving_via), rcvServers)
        }
        val sndServers = cStats.sndQueuesInfo.map { it.sndServer }
        if (sndServers.isNotEmpty()) {
          SimplexServers(stringResource(MR.strings.sending_via), sndServers)
        }
      }
    } else if (!connectionLoaded && memberConnected) {
      SectionDividerSpaced()
      SectionView(title = stringResource(MR.strings.conn_stats_section_title_servers)) {
        // the status is set from the same receiving queues as the servers below, so it is reserved with them
        SectionItemView {
          Row(verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(4.dp)) {
            Text(stringResource(MR.strings.network_status))
            Icon(painterResource(MR.images.ic_info), stringResource(MR.strings.network_status), tint = MaterialTheme.colors.secondary)
          }
        }
        SwitchAddressButton(disabled = true, switchAddress = {})
        SimplexServers(stringResource(MR.strings.receiving_via), emptyList())
        SimplexServers(stringResource(MR.strings.sending_via), emptyList())
      }
    }

    val connFailedErr = member.activeConn?.connFailedErr
    if (connFailedErr != null) {
      SectionDividerSpaced()
      SectionView(title = stringResource(MR.strings.info_row_connection_failed), icon = painterResource(MR.images.ic_warning), iconTint = Color.Red, leadingIcon = true) {
        SectionItemView {
          Text(
            connFailedErr,
            color = MaterialTheme.colors.secondary
          )
        }
      }
    }

    if (groupInfo.membership.memberRole >= GroupMemberRole.Moderator) {
      ModeratorDestructiveSection()
    } else if (!groupInfo.useRelays) {
      NonAdminBlockSection()
    }

    if (developerTools) {
      SectionDividerSpaced()
      SectionView(title = stringResource(MR.strings.section_title_for_console)) {
        InfoRow(stringResource(MR.strings.info_row_local_name), member.localDisplayName)
        InfoRow(stringResource(MR.strings.info_row_database_id), member.groupMemberId.toString())
        val conn = member.activeConn
        if (conn != null) {
          val connLevelDesc =
            if (conn.connLevel == 0) stringResource(MR.strings.conn_level_desc_direct)
            else String.format(generalGetString(MR.strings.conn_level_desc_indirect), conn.connLevel)
          InfoRow(stringResource(MR.strings.info_row_connection), connLevelDesc)
        }
        if (!groupInfo.useRelays || member.memberRole == GroupMemberRole.Relay) {
          SectionItemView({
            withBGApi {
              val info = controller.apiGroupMemberQueueInfo(rhId, groupInfo.apiId, member.groupMemberId)
              if (info != null) {
                AlertManager.shared.showAlertMsg(
                  title = generalGetString(MR.strings.message_queue_info),
                  text = queueInfoText(info)
                )
              }
            }
          }) {
            Text(stringResource(MR.strings.info_row_debug_delivery))
          }
        }
      }
    }
    SectionBottomSpacer()
  }
}

private fun showSendMessageToEnableCallsAlert() {
  AlertManager.shared.showAlertMsg(
    title = generalGetString(MR.strings.cant_call_member_alert_title),
    text = generalGetString(MR.strings.cant_call_member_send_message_alert_text)
  )
}

private fun showDirectMessagesProhibitedAlert(title: String, messageId: StringResource) {
  AlertManager.shared.showAlertMsg(
    title = title,
    text = generalGetString(messageId)
  )
}

@Composable
fun GroupMemberInfoHeader(member: GroupMember) {
  Column(
    Modifier.padding(horizontal = 16.dp),
    horizontalAlignment = Alignment.CenterHorizontally
  ) {
    MemberProfileImage(size = 160.dp, member, color = if (isInDarkTheme()) GroupDark else SettingsSecondaryLight, modifier = Modifier.centeredIn(192.dp))
    val displayName = member.displayName.trim() // alias if set
    val badge = member.nameBadge
    val text = buildAnnotatedString {
      if (member.verified) {
        appendInlineContent(id = "shieldIcon")
      }
      append(displayName)
      if (badge != null) {
        append(" ")
        appendInlineContent(id = "nameBadge")
      }
    }
    val nameFontSize = MaterialTheme.typography.h1.fontSize
    val uriHandler = LocalUriHandler.current
    val inlineContent: Map<String, InlineTextContent> = buildMap {
      put(
        "shieldIcon",
        InlineTextContent(
          Placeholder(24.sp, 24.sp, PlaceholderVerticalAlign.TextCenter)
        ) {
          Icon(painterResource(MR.images.ic_verified_user), null, tint = MaterialTheme.colors.secondary)
        }
      )
      if (badge != null) {
        put("nameBadge", nameBadgeInline(badge, nameFontSize) { showBadgeInfoAlert(displayName, badge, uriHandler) })
      }
    }
    val clipboard = LocalClipboardManager.current
    val copyNameToClipboard = fun(name: String) {
      clipboard.setText(AnnotatedString(name))
      showToast(generalGetString(MR.strings.copied))
    }
    val copyDisplayName = { copyNameToClipboard(displayName) }
    Text(
      text,
      inlineContent = inlineContent,
      style = MaterialTheme.typography.h1.copy(fontWeight = FontWeight.Normal),
      textAlign = TextAlign.Center,
      maxLines = 3,
      overflow = TextOverflow.Ellipsis,
      modifier = Modifier.combinedClickable(onClick = copyDisplayName, onLongClick = copyDisplayName).onRightClick(copyDisplayName)
    )
    // passing actual display name here, as alias is used above
    ChatInfoDescription(member, member.memberProfile.displayName.trim(), copyNameToClipboard)
  }
}

@Composable
fun BlockMemberButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_visibility_off),
    stringResource(MR.strings.hide_messages_button),
    click = onClick,
    textColor = Color.Red,
    iconColor = Color.Red,
  )
}

@Composable
fun UnblockMemberButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_visibility),
    stringResource(MR.strings.show_messages_button),
    click = onClick
  )
}

@Composable
fun BlockForAllButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_back_hand),
    stringResource(MR.strings.block_for_all),
    click = onClick,
    textColor = Color.Red,
    iconColor = Color.Red,
  )
}

@Composable
fun UnblockForAllButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_do_not_touch),
    stringResource(MR.strings.unblock_for_all),
    click = onClick
  )
}

@Composable
fun RemoveMemberButton(useRelays: Boolean = false, isRelay: Boolean = false, onClick: () -> Unit) {
  val label = if (isRelay) MR.strings.button_remove_relay
    else if (useRelays) MR.strings.button_remove_subscriber
    else MR.strings.button_remove_member
  SettingsActionItem(
    painterResource(MR.images.ic_delete),
    stringResource(label),
    click = onClick,
    textColor = Color.Red,
    iconColor = Color.Red,
  )
}

@Composable
fun DeleteMemberMessagesButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_delete),
    stringResource(MR.strings.button_delete_member_messages),
    click = onClick,
    textColor = Color.Red,
    iconColor = Color.Red,
  )
}

@Composable
fun ShareRelayAddressButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_share_filled),
    stringResource(MR.strings.share_relay_address),
    onClick,
    iconColor = MaterialTheme.colors.primary,
    textColor = MaterialTheme.colors.primary,
  )
}

@Composable
fun OpenChatButton(
  modifier: Modifier,
  disabledLook: Boolean = false,
  onClick: () -> Unit
) {
  InfoViewActionButton(
    modifier = modifier,
    icon = painterResource(MR.images.ic_chat_bubble),
    title = generalGetString(MR.strings.info_view_message_button),
    disabled = false,
    disabledLook = disabledLook,
    onClick = onClick
  )
}

@Composable
fun ConnectViaAddressButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_link),
    stringResource(MR.strings.connect_button),
    click = onClick,
    textColor = MaterialTheme.colors.primary,
    iconColor = MaterialTheme.colors.primary,
  )
}

@Composable
private fun RoleSelectionRow(
  roles: List<GroupMemberRole>,
  selectedRole: MutableState<GroupMemberRole>,
  onSelected: (GroupMemberRole) -> Unit,
  isChannel: Boolean
) {
  Row(
    Modifier.fillMaxWidth(),
    verticalAlignment = Alignment.CenterVertically,
    horizontalArrangement = Arrangement.SpaceBetween
  ) {
    val values = remember { roles.map { it to it.text(isChannel = isChannel) } }
    ExposedDropDownSettingRow(
      generalGetString(MR.strings.change_role),
      values,
      selectedRole,
      icon = null,
      enabled = remember { mutableStateOf(true) },
      onSelected = onSelected
    )
  }
}

@Composable
fun MemberProfileImage(
  size: Dp,
  mem: GroupMember,
  color: Color = MaterialTheme.colors.secondaryVariant,
  backgroundColor: Color? = null,
  async: Boolean = false,
  modifier: Modifier = Modifier
) {
  ProfileImage(
    size = size,
    image = mem.image,
    icon = peerTypeIcon(mem.memberProfile.peerType),
    color = color,
    backgroundColor = backgroundColor,
    blurred = mem.blocked,
    async = async,
    modifier = modifier
  )
}

@Preview
@Composable
fun PreviewPeerTypePlaceholders() {
  SimpleXTheme {
    val peerTypes = listOf(null, ChatPeerType.Human, ChatPeerType.Agent, ChatPeerType.Bot)
    fun contactLink(peerType: ChatPeerType?) = MsgChatLink.Contact("", Profile.sampleData.copy(peerType = peerType), false)
    Column(Modifier.background(MaterialTheme.colors.background)) {
      Row { peerTypes.forEach { MemberImage(GroupMember.sampleData.copy(memberProfile = LocalProfile.sampleData.copy(peerType = it)), 31.dp, Modifier.centeredIn(MEMBER_IMAGE_SIZE)) } }
      Row { peerTypes.forEach { ChatInfoImage(ChatInfo.ContactRequest(UserContactRequest(1, VersionRange(1, 1), "alice", LocalProfile.sampleData.copy(peerType = it), Clock.System.now(), Clock.System.now())), 31.dp, modifier = Modifier.centeredIn(MEMBER_IMAGE_SIZE)) } }
      Row { peerTypes.forEach { ProfileImage(31.dp, null, contactLink(it).iconRes, modifier = Modifier.centeredIn(MEMBER_IMAGE_SIZE)) } }
      Row { peerTypes.forEach { Icon(painterResource(contactLink(it).smallIconRes), null, Modifier.size(MEMBER_IMAGE_SIZE), MaterialTheme.colors.secondary) } }
    }
  }
}

fun updateMembersRole(newRole: GroupMemberRole, rhId: Long?, groupInfo: GroupInfo, memberIds: List<Long>, onFailure: () -> Unit = {}, onSuccess: () -> Unit = {}) {
  withBGApi {
    kotlin.runCatching {
      val members = chatModel.controller.apiMembersRole(rhId, groupInfo.groupId, memberIds, newRole)
      withContext(Dispatchers.Main) {
        members.forEach { member ->
          chatModel.chatsContext.upsertGroupMember(rhId, groupInfo, member)
        }
      }
      withContext(Dispatchers.Main) {
        members.forEach { member ->
          chatModel.secondaryChatsContext.value?.upsertGroupMember(rhId, groupInfo, member)
        }
      }
      onSuccess()
    }.onFailure {
      onFailure()
    }
  }
}

fun unblockBeforeRoleChangeAlert(rhId: Long?, gInfo: GroupInfo, member: GroupMember) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.unblock_first),
    text = String.format(generalGetString(MR.strings.unblock_before_role_change), member.displayName),
    confirmText = generalGetString(MR.strings.unblock_member_confirmation),
    onConfirm = { blockMemberForAll(rhId, gInfo, listOf(member.groupMemberId), false) },
    parseHtml = false
  )
}

fun updateMemberRoleDialog(
  newRole: GroupMemberRole,
  groupInfo: GroupInfo,
  memberCurrent: Boolean,
  onDismiss: () -> Unit,
  onConfirm: () -> Unit
) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.change_member_role_question),
    text = if (memberCurrent) {
      if (groupInfo.isChannel)
        String.format(generalGetString(MR.strings.member_role_will_be_changed_with_notification_channel), newRole.text(isChannel = groupInfo.isChannel))
      else if (groupInfo.businessChat == null)
        String.format(generalGetString(MR.strings.member_role_will_be_changed_with_notification), newRole.text(isChannel = groupInfo.isChannel))
      else
        String.format(generalGetString(MR.strings.member_role_will_be_changed_with_notification_chat), newRole.text(isChannel = groupInfo.isChannel))
    } else
      String.format(generalGetString(MR.strings.member_role_will_be_changed_with_invitation), newRole.text(isChannel = groupInfo.isChannel)),
    confirmText = generalGetString(MR.strings.change_verb),
    onDismiss = onDismiss,
    onConfirm = onConfirm,
    onDismissRequest = onDismiss
  )
}

fun updateMembersRoleDialog(
  newRole: GroupMemberRole,
  groupInfo: GroupInfo,
  onConfirm: () -> Unit
) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.change_member_role_question),
    text = if (groupInfo.businessChat == null)
      String.format(generalGetString(MR.strings.member_role_will_be_changed_with_notification), newRole.text(isChannel = groupInfo.isChannel))
    else
      String.format(generalGetString(MR.strings.member_role_will_be_changed_with_notification_chat), newRole.text(isChannel = groupInfo.isChannel)),
    confirmText = generalGetString(MR.strings.change_verb),
    onConfirm = onConfirm,
  )
}

fun connectViaMemberAddressAlert(rhId: Long?, connReqUri: String) {
  try {
    withBGApi {
      planAndConnect(rhId, connReqUri, close = { ModalManager.closeAllModalsEverywhere() })
    }
  } catch (e: RuntimeException) {
    AlertManager.shared.showAlertMsg(
      title = generalGetString(MR.strings.invalid_connection_link),
      text = generalGetString(MR.strings.this_string_is_not_a_connection_link)
    )
  }
}

fun blockMemberAlert(rhId: Long?, gInfo: GroupInfo, mem: GroupMember) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.hide_messages_question),
    text = generalGetString(MR.strings.block_member_desc).format(mem.displayName),
    confirmText = generalGetString(MR.strings.hide_verb),
    onConfirm = {
      toggleShowMemberMessages(rhId, gInfo, mem, false)
    },
    destructive = true,
  )
}

fun unblockMemberAlert(rhId: Long?, gInfo: GroupInfo, mem: GroupMember) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.show_messages_question),
    text = generalGetString(MR.strings.unblock_member_desc).format(mem.displayName),
    confirmText = generalGetString(MR.strings.show_verb),
    onConfirm = {
      toggleShowMemberMessages(rhId, gInfo, mem, true)
    },
  )
}

fun toggleShowMemberMessages(rhId: Long?, gInfo: GroupInfo, member: GroupMember, showMessages: Boolean) {
  val updatedMemberSettings = member.memberSettings.copy(showMessages = showMessages)
  updateMemberSettings(rhId, gInfo, member, updatedMemberSettings)
}

fun updateMemberSettings(rhId: Long?, gInfo: GroupInfo, member: GroupMember, memberSettings: GroupMemberSettings) {
  withBGApi {
    val success = ChatController.apiSetMemberSettings(rhId, gInfo.groupId, member.groupMemberId, memberSettings)
    if (success) {
      withContext(Dispatchers.Main) {
        chatModel.chatsContext.upsertGroupMember(rhId, gInfo, member.copy(memberSettings = memberSettings))
      }
      withContext(Dispatchers.Main) {
        chatModel.secondaryChatsContext.value?.upsertGroupMember(rhId, gInfo, member.copy(memberSettings = memberSettings))
      }
    }
  }
}

class BanDialogAction(val title: String, val action: (BanDuration) -> Unit)

fun showBanDialog(title: String, text: AnnotatedString, actions: List<BanDialogAction>, warning: String? = null, withDuration: Boolean = true) {
  AlertManager.shared.showAlertDialogButtonsColumn(title) {
    val duration = remember { mutableStateOf(BanDuration.Day) }
    Column(Modifier.verticalScroll(rememberScrollState())) {
      BanDialogText(text)
      if (warning != null) {
        PreviousVersionWarning(warning, Modifier.padding(horizontal = DEFAULT_PADDING))
        Spacer(Modifier.height(DEFAULT_PADDING))
      }
      if (withDuration) {
        ExposedDropDownSettingRow(
          generalGetString(MR.strings.ban_for),
          BanDuration.entries.map { it to it.text },
          duration,
          onSelected = { duration.value = it }
        )
      }
      actions.forEach { a ->
        SectionItemView({
          AlertManager.shared.hideAlert()
          a.action(duration.value)
        }) {
          Text(a.title, Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
        }
      }
      SectionItemView({
        AlertManager.shared.hideAlert()
      }) {
        Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
      }
    }
  }
}

@Composable
private fun BanDialogText(text: AnnotatedString) {
  Text(text, Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING), fontSize = 16.sp, textAlign = TextAlign.Center, color = MaterialTheme.colors.secondary)
  Spacer(Modifier.height(DEFAULT_PADDING))
}

@Composable
fun PreviousVersionWarning(text: String, modifier: Modifier = Modifier) {
  Text(
    buildAnnotatedString {
      appendInlineContent(id = "warningIcon")
      append(" ")
      append(text)
    },
    modifier.fillMaxWidth(),
    inlineContent = mapOf(
      "warningIcon" to InlineTextContent(Placeholder(18.sp, 18.sp, PlaceholderVerticalAlign.TextCenter)) {
        Icon(painterResource(MR.images.ic_warning), null, tint = WarningOrange)
      }
    ),
    fontSize = 16.sp,
    textAlign = TextAlign.Center,
    color = MaterialTheme.colors.secondary
  )
}

fun previousVersionWarningText(members: List<GroupMember>, one: StringResource, many: StringResource): String? =
  when (val count = members.count { !it.supportsLinkNotice }) {
    0 -> null
    1 -> generalGetString(one)
    else -> String.format(generalGetString(many), count)
  }

suspend fun submembersOf(rhId: Long?, groupInfo: GroupInfo, member: GroupMember): List<GroupMember> =
  if (member.memberRole >= GroupMemberRole.Admin) chatModel.controller.apiListSubmembers(rhId, groupInfo.groupId, member.groupMemberId) else loadedSubmembers(listOf(member))

fun loadedSubmembers(members: List<GroupMember>): List<GroupMember> =
  ChatModel.groupMembers.value.filter { m -> members.any { it.groupMemberId == m.memberVia?.groupMemberId } }

fun removedSubmembersText(members: List<GroupMember>, submembers: List<GroupMember>): String {
  val (one, many) =
    if (members.size == 1) MR.strings.also_member_via_this_member to MR.strings.also_members_via_this_member
    else MR.strings.also_member_via_these_members to MR.strings.also_members_via_these_members
  val count = submembers.count { m ->
    m.memberStatus !in listOf(GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)
        && members.none { it.groupMemberId == m.groupMemberId }
  }
  return when (count) {
    0 -> ""
    1 -> "\n" + generalGetString(one)
    else -> "\n" + String.format(generalGetString(many), count)
  }
}

fun deletedSubmemberMessagesText(submembers: List<GroupMember>): String =
  when (val count = submembers.size) {
    0 -> ""
    1 -> "\n" + generalGetString(MR.strings.also_messages_of_member_via_this_member)
    else -> "\n" + String.format(generalGetString(MR.strings.also_messages_of_members_via_this_member), count)
  }

@Composable
fun CannotBlockWarning(members: List<GroupMember>) {
  val warning = if (members.any { it.blockedByAdmin }) previousVersionWarningText(members, MR.strings.member_previous_version_cannot_ban, MR.strings.members_previous_version_cannot_ban) else null
  if (warning != null) {
    Spacer(Modifier.height(DEFAULT_PADDING_HALF))
    PreviousVersionWarning(warning)
  }
}

fun banMembersDialog(rhId: Long?, gInfo: GroupInfo, members: List<GroupMember>, close: (() -> Unit)? = null, onSuccess: () -> Unit = {}) {
  val canRemove = members.all { it.canBanAndRemove(gInfo) }
  val memberIds = members.map { it.groupMemberId }
  val removed: () -> Unit = { onSuccess(); close?.invoke() }
  val ban = BanDialogAction(generalGetString(MR.strings.block_member_confirmation)) { blockMemberForAll(rhId, gInfo, memberIds, true, onSuccess) }
  val actions = if (canRemove) {
    listOf(
      ban,
      BanDialogAction(generalGetString(MR.strings.ban_and_remove)) { removeBannedMembersDialog(rhId, gInfo, members, removed) }
    )
  } else {
    listOf(ban)
  }
  val member = members.singleOrNull()
  val title = generalGetString(
    if (member != null) {
      if (gInfo.useRelays) MR.strings.block_subscriber_for_all_question else MR.strings.block_for_all_question
    } else {
      if (gInfo.useRelays) MR.strings.block_subscribers_for_all_question else MR.strings.block_members_for_all_question
    }
  )
  val text = if (member != null) {
    formatWithBoldName(generalGetString(if (canRemove) MR.strings.ban_member_desc_ban_and_remove else MR.strings.ban_member_desc), member.displayName)
  } else if (gInfo.useRelays) {
    AnnotatedString(generalGetString(if (canRemove) MR.strings.ban_subscribers_desc_ban_and_remove else MR.strings.ban_subscribers_desc))
  } else {
    AnnotatedString(generalGetString(if (canRemove) MR.strings.ban_members_desc_ban_and_remove else MR.strings.ban_members_desc))
  }
  val warning = if (member == null && gInfo.membership.memberRole >= GroupMemberRole.Admin) previousVersionWarningText(members, MR.strings.member_previous_version_ban_only, MR.strings.members_previous_version_ban_only) else null
  showBanDialog(title, text, actions, warning, withDuration = false)
}

fun removeBannedMembersDialog(rhId: Long?, gInfo: GroupInfo, members: List<GroupMember>, onSuccess: () -> Unit = {}) {
  val title = generalGetString(
    if (members.size == 1) {
      if (gInfo.useRelays) MR.strings.button_remove_subscriber_question else MR.strings.button_remove_member_question
    } else {
      MR.strings.button_remove_members_question
    }
  )
  val member = members.singleOrNull()
  val text = if (member != null) {
    formatWithBoldName(generalGetString(MR.strings.remove_banned_member_desc), member.displayName)
  } else {
    AnnotatedString(generalGetString(if (gInfo.useRelays) MR.strings.remove_banned_subscribers_desc else MR.strings.remove_banned_members_desc))
  }
  showBanDialog(
    title,
    text + AnnotatedString(removedSubmembersText(members, loadedSubmembers(members))),
    listOf(
      BanDialogAction(generalGetString(MR.strings.remove_member_confirmation)) { removeBannedMembers(rhId, gInfo, members, it, withMessages = false, onSuccess) },
      BanDialogAction(generalGetString(MR.strings.remove_member_delete_messages_confirmation)) { removeBannedMembers(rhId, gInfo, members, it, withMessages = true, onSuccess) }
    )
  )
}

const val FOREVER_CONFIRMATION_WORD = "yes"

fun removeBannedMembers(rhId: Long?, gInfo: GroupInfo, members: List<GroupMember>, duration: BanDuration, withMessages: Boolean, onSuccess: () -> Unit = {}) {
  val memberIds = members.map { it.groupMemberId }
  if (duration == BanDuration.Forever) {
    val member = members.singleOrNull()
    val desc = if (member != null) {
      formatWithBoldName(generalGetString(if (gInfo.useRelays) MR.strings.remove_forever_subscriber_desc else MR.strings.remove_forever_desc), member.displayName)
    } else {
      AnnotatedString(generalGetString(if (gInfo.useRelays) MR.strings.remove_forever_subscribers_desc else MR.strings.remove_forever_members_desc))
    }
    showTypedConfirmationDialog(
      title = generalGetString(MR.strings.remove_forever_question),
      text = desc + AnnotatedString(removedSubmembersText(members, loadedSubmembers(members))),
      word = FOREVER_CONFIRMATION_WORD,
      confirmText = generalGetString(MR.strings.remove_member_confirmation)
    ) {
      removeMembers(rhId, gInfo, memberIds, withMessages, duration.notice, onSuccess)
    }
  } else {
    removeMembers(rhId, gInfo, memberIds, withMessages, duration.notice, onSuccess)
  }
}

fun showTypedConfirmationDialog(title: String, text: AnnotatedString, word: String, confirmText: String, content: @Composable () -> Unit = {}, confirm: () -> Unit) {
  AlertManager.shared.showAlertDialogButtonsColumn(title) {
    val field = remember { mutableStateOf("") }
    val matches = field.value.trim().lowercase() == word
    Column(Modifier.verticalScroll(rememberScrollState())) {
      BanDialogText(text)
      content()
      val focusRequester = remember { FocusRequester() }
      TextEditor(field, Modifier, String.format(generalGetString(MR.strings.type_to_confirm), word), focusRequester = focusRequester, maxLines = 1)
      LaunchedEffect(Unit) {
        delay(300)
        focusRequester.requestFocus()
      }
      Spacer(Modifier.height(DEFAULT_PADDING_HALF))
      SectionItemView({
        AlertManager.shared.hideAlert()
        confirm()
      }, disabled = !matches) {
        Text(confirmText, Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = if (matches) Color.Red else MaterialTheme.colors.secondary)
      }
      SectionItemView({
        AlertManager.shared.hideAlert()
      }) {
        Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
      }
    }
  }
}

fun unblockForAllAlert(rhId: Long?, gInfo: GroupInfo, mem: GroupMember) {
  val titleId = if (gInfo.useRelays) MR.strings.unblock_subscriber_for_all_question else MR.strings.unblock_for_all_question
  val textId = if (gInfo.useRelays) MR.strings.lift_ban_subscriber_desc else MR.strings.lift_ban_desc
  AlertManager.shared.showAlertDialog(
    title = generalGetString(titleId),
    text = generalGetString(textId).format(mem.displayName),
    confirmText = generalGetString(MR.strings.unblock_for_all),
    onConfirm = {
      blockMemberForAll(rhId, gInfo, listOf(mem.groupMemberId), false)
    },
  )
}

fun unblockForAllAlert(rhId: Long?, gInfo: GroupInfo, memberIds: List<Long>, onSuccess: () -> Unit = {}) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.unblock_members_for_all_question),
    text = generalGetString(if (gInfo.useRelays) MR.strings.unblock_subscribers_desc else MR.strings.unblock_members_desc),
    confirmText = generalGetString(MR.strings.unblock_for_all),
    onConfirm = {
      blockMemberForAll(rhId, gInfo, memberIds, false, onSuccess = onSuccess)
    },
  )
}

fun blockMemberForAll(rhId: Long?, gInfo: GroupInfo, memberIds: List<Long>, blocked: Boolean, onSuccess: () -> Unit = {}) {
  withBGApi {
    val updatedMembers = ChatController.apiBlockMembersForAll(rhId, gInfo.groupId, memberIds, blocked)
    withContext(Dispatchers.Main) {
      updatedMembers.forEach { updatedMember ->
        chatModel.chatsContext.upsertGroupMember(rhId, gInfo, updatedMember)
      }
    }
    withContext(Dispatchers.Main) {
      updatedMembers.forEach { updatedMember ->
        chatModel.secondaryChatsContext.value?.upsertGroupMember(rhId, gInfo, updatedMember)
      }
    }
    onSuccess()
  }
}

@Preview
@Composable
fun PreviewGroupMemberInfoLayout() = GroupMemberInfoLayoutPreview(GroupMember.sampleData, connectionCode = "123")

@Preview
@Composable
fun PreviewGroupMemberInfoLayoutSubmember() {
  val admin = GroupMember.sampleData.copy(memberRole = GroupMemberRole.Admin)
  GroupMemberInfoLayoutPreview(previewClaudeSubmember(6, "reviewer"), connectionCode = null, groupInfo = GroupInfo.sampleData.copy(membership = admin))
}

@Composable
internal fun GroupMemberInfoLayoutPreview(member: GroupMember, connectionCode: String?, groupInfo: GroupInfo = GroupInfo.sampleData, connectionLoaded: Boolean = true) {
  SimpleXTheme {
    GroupMemberInfoLayout(
      rhId = null,
      groupInfo = groupInfo,
      member = member,
      scrollToItemId = remember { mutableStateOf(null) },
      connStats = remember { mutableStateOf(null) },
      newRole = remember { mutableStateOf(GroupMemberRole.Member) },
      developerTools = false,
      connectionCode = connectionCode,
      connectionLoaded = connectionLoaded,
      getContactChat = { Chat.sampleData },
      openDirectChat = {},
      createMemberContact = {},
      connectViaAddress = {},
      blockMember = {},
      unblockMember = {},
      blockForAll = {},
      unblockForAll = {},
      removeMember = {},
      deleteMemberMessages = {},
      onRoleSelected = {},
      switchMemberAddress = {},
      abortSwitchMemberAddress = {},
      syncMemberConnection = {},
      syncMemberConnectionForce = {},
      verifyClicked = {},
      openedFromSupportChat = false,
    )
  }
}

private val previewModeratorGroupInfo = previewOwnerGroupInfo.copy(membership = previewOwnerGroupInfo.membership.copy(memberRole = GroupMemberRole.Moderator))

private val previewChannelModeratorInfo = previewChannelInfo.copy(membership = previewChannelInfo.membership.copy(memberRole = GroupMemberRole.Moderator))

private val previewBannedMembers = listOf(previewBanMember.copy(blockedByAdmin = true), previewBanMember.copy(groupMemberId = 3, blockedByAdmin = true))

@Preview
@Composable
fun PreviewBanMemberDialog() = AlertPreview { banMembersDialog(null, previewOwnerGroupInfo, listOf(previewBanMember)) }

@Preview
@Composable
fun PreviewBanMemberDialogModerator() = AlertPreview { banMembersDialog(null, previewModeratorGroupInfo, listOf(previewBanMember)) }

@Preview
@Composable
fun PreviewBanMembersDialog() = AlertPreview { banMembersDialog(null, previewOwnerGroupInfo, listOf(previewBanMember, previewBanMember.copy(groupMemberId = 3))) }

@Preview
@Composable
fun PreviewBanMembersDialogPreviousVersion() = AlertPreview { banMembersDialog(null, previewOwnerGroupInfo, listOf(previewBanMember) + previewPreviousVersionMembers) }

@Preview
@Composable
fun PreviewRemoveBannedMemberDialog() = AlertPreview { removeBannedMembersDialog(null, previewOwnerGroupInfo, previewBannedMembers.take(1)) }

@Preview
@Composable
fun PreviewRemoveBannedMembersDialog() = AlertPreview { removeBannedMembersDialog(null, previewOwnerGroupInfo, previewBannedMembers) }

@Preview
@Composable
fun PreviewRemoveForeverDialog() = AlertPreview { removeBannedMembers(null, previewOwnerGroupInfo, previewBannedMembers.take(1), BanDuration.Forever, withMessages = false) }

@Preview
@Composable
fun PreviewDeleteMemberMessagesWithSubmembers() =
  AlertPreview { deleteMemberMessagesAlert(null, previewOwnerGroupInfo, previewClaude, listOf(previewClaudeSubmember(6, "reviewer"), previewClaudeSubmember(7, "tester")), ChatModel) }

@Preview
@Composable
fun PreviewLiftBanAlert() = AlertPreview { unblockForAllAlert(null, previewOwnerGroupInfo, previewBannedMembers.first()) }

@Preview
@Composable
fun PreviewLiftBanMembersAlert() = AlertPreview { unblockForAllAlert(null, previewOwnerGroupInfo, previewBannedMembers.map { it.groupMemberId }) }

@Preview
@Composable
fun PreviewHideMessagesAlert() = AlertPreview { blockMemberAlert(null, GroupInfo.sampleData, previewBanMember) }

@Preview
@Composable
fun PreviewShowMessagesAlert() = AlertPreview { unblockMemberAlert(null, GroupInfo.sampleData, previewBanMember.copy(memberSettings = GroupMemberSettings(showMessages = false))) }

@Preview
@Composable
fun PreviewBanSubscriberDialog() = AlertPreview { banMembersDialog(null, previewChannelInfo, listOf(previewBanMember)) }

@Preview
@Composable
fun PreviewBanSubscriberDialogModerator() = AlertPreview { banMembersDialog(null, previewChannelModeratorInfo, listOf(previewBanMember)) }

@Preview
@Composable
fun PreviewRemoveBannedSubscriberDialog() = AlertPreview { removeBannedMembersDialog(null, previewChannelInfo, previewBannedMembers.take(1)) }

@Preview
@Composable
fun PreviewRemoveSubscriberForeverDialog() = AlertPreview { removeBannedMembers(null, previewChannelInfo, previewBannedMembers.take(1), BanDuration.Forever, withMessages = false) }

@Preview
@Composable
fun PreviewLiftBanSubscriberAlert() = AlertPreview { unblockForAllAlert(null, previewChannelInfo, previewBannedMembers.first()) }
