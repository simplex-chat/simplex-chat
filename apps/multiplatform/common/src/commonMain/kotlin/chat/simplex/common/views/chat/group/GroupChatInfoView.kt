package chat.simplex.common.views.chat.group

import CARD_PADDING
import InfoRow
import LocalCardScreen
import SectionBottomSpacer
import SectionItemView
import SectionItemViewLongClickable
import SectionItemViewSpaceBetween
import SectionDividerSpaced
import SectionTextFooter
import SectionView
import androidx.compose.animation.*
import androidx.compose.animation.core.animateDpAsState
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.background
import androidx.compose.foundation.clickable
import androidx.compose.foundation.combinedClickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.lazy.*
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.ui.draw.clip
import androidx.compose.ui.graphics.RectangleShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.AnnotatedString
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.input.TextFieldValue
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.usersettings.*
import chat.simplex.common.model.GroupInfo
import chat.simplex.common.platform.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.chatlist.*
import chat.simplex.common.views.database.TtlOptions
import chat.simplex.common.views.newchat.SimpleXLinkQRCode
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import kotlinx.coroutines.*

const val SMALL_GROUPS_RCPS_MEM_LIMIT: Int = 20
val MEMBER_ROW_AVATAR_SIZE = 42.dp
val MEMBER_ROW_VERTICAL_PADDING = 8.dp

@Composable
fun ModalData.GroupChatInfoView(
  chatsCtx: ChatModel.ChatsContext,
  rhId: Long?,
  chatId: String,
  groupLink: GroupLink?,
  groupLinkLoaded: Boolean,
  selectedItems: MutableState<Set<Long>?>,
  appBar: MutableState<@Composable (BoxScope.() -> Unit)?>,
  scrollToItemId: MutableState<Long?>,
  onGroupLinkUpdated: (GroupLink?) -> Unit,
  close: () -> Unit,
  onSearchClicked: () -> Unit
) {
  BackHandler(onBack = close)
  // TODO derivedStateOf?
  val chat = chatModel.chats.value.firstOrNull { ch -> ch.id == chatId && ch.remoteHostId == rhId }
  val currentUser = chatModel.currentUser.value
  val developerTools = chatModel.controller.appPrefs.developerTools.get()
  if (chat != null && chat.chatInfo is ChatInfo.Group && currentUser != null) {
    val groupInfo = chat.chatInfo.groupInfo
    val sendReceipts = remember(groupInfo.id, groupInfo.chatSettings.sendRcpts, currentUser.sendRcptsSmallGroups) { mutableStateOf(SendReceipts.fromBool(groupInfo.chatSettings.sendRcpts, currentUser.sendRcptsSmallGroups)) }
    val chatItemTTL = remember(groupInfo.id) { mutableStateOf(if (groupInfo.chatItemTTL != null) ChatItemTTL.fromSeconds(groupInfo.chatItemTTL) else null) }
    val deletingItems = rememberSaveable(groupInfo.id) { mutableStateOf(false) }
    val scope = rememberCoroutineScope()
    val activeSortedMembers = remember { chatModel.groupMembers }.value
      .filter { it.memberStatus != GroupMemberStatus.MemLeft && it.memberStatus != GroupMemberStatus.MemRemoved }
      .sortedByDescending { it.memberRole }

    GroupChatInfoLayout(
      chat,
      groupInfo,
      currentUser,
      sendReceipts = sendReceipts,
      setSendReceipts = { sendRcpts ->
        val chatSettings = (chat.chatInfo.chatSettings ?: ChatSettings.defaults).copy(sendRcpts = sendRcpts.bool)
        updateChatSettings(chat.remoteHostId, chat.chatInfo, chatSettings, chatModel)
        sendReceipts.value = sendRcpts
      },
      chatItemTTL = chatItemTTL,
      setChatItemTTL = {
        if (it == chatItemTTL.value) {
          return@GroupChatInfoLayout
        }
        val previousChatTTL = chatItemTTL.value
        chatItemTTL.value = it

        setChatTTLAlert(chatsCtx, chat.remoteHostId, chat.chatInfo, chatItemTTL, previousChatTTL, deletingItems)
      },
      activeSortedMembers = activeSortedMembers,
      developerTools,
      onLocalAliasChanged = { setGroupAlias(chat, it, chatModel) },
      groupLink,
      groupLinkLoaded,
      selectedItems,
      appBar,
      scrollToItemId,
      addMembers = {
        scope.launch(Dispatchers.Default) {
          setGroupMembers(rhId, groupInfo, chatModel)
          if (!isActive) return@launch

          ModalManager.end.showModalCloseable(showClose = true) { close ->
            AddGroupMembersView(rhId, groupInfo, false, chatModel, close)
          }
        }
      },
      showMemberInfo = { member, groupRelay ->
        val connStats = mutableStateOf<ConnectionStats?>(null)
        val connectionCode = mutableStateOf<String?>(null)
        val connectionLoaded = mutableStateOf(false)
        ModalManager.end.showModalCloseable(showClose = true, cardScreen = true) { closeCurrent ->
          GroupMemberInfoView(rhId, groupInfo, member, scrollToItemId, connStats, connectionCode, connectionLoaded, chatModel, openedFromSupportChat = false, groupRelay = groupRelay, close = closeCurrent) {
            closeCurrent()
            close()
          }
        }
        withBGApi {
          val r = chatModel.controller.apiGroupMemberInfo(rhId, groupInfo.groupId, member.groupMemberId)
          val stats = r?.second
          val (_, code) = if ((member.memberActive || (groupInfo.useRelays && member.memberCurrent)) && member.memberRole != GroupMemberRole.Relay) {
            val memCode = chatModel.controller.apiGetGroupMemberCode(rhId, groupInfo.apiId, member.groupMemberId)
            member to memCode?.second
          } else {
            member to null
          }
          connStats.value = stats
          connectionCode.value = code
          connectionLoaded.value = true
        }
      },
      editGroupProfile = {
        ModalManager.end.showCustomModal { close -> GroupProfileView(rhId, groupInfo, chatModel, close) }
      },
      addOrEditWelcomeMessage = {
        ModalManager.end.showCustomModal { close -> GroupWelcomeView(chatModel, rhId, groupInfo, close) }
      },
      openMemberSupport = {
        ModalManager.end.showCustomModal { close ->
          MemberSupportView(
            rhId,
            chat,
            groupInfo,
            scrollToItemId,
            close
          )
        }
      },
      openPreferences = {
        ModalManager.end.showCustomModal { close ->
          GroupPreferencesView(
            chatModel,
            rhId,
            chat.id,
            close
          )
        }
      },
      deleteGroup = { deleteGroupDialog(chat, groupInfo, chatModel, close) },
      deleteAndBan = { deleteAndBanCustomerDialog(chat, groupInfo, close) },
      clearChat = { clearChatDialog(chat, close) },
      leaveGroup = { leaveGroupDialog(rhId, groupInfo, chatModel, close) },
      manageGroupLink = {
          ModalManager.end.showModal(cardScreen = true) { GroupLinkView(chatModel, rhId, groupInfo, groupLink, onGroupLinkUpdated, isChannel = groupInfo.useRelays, shareGroupInfo = groupInfo) }
      },
      manageWebPage = {
          ModalManager.end.showCustomModal { close -> ChannelWebPageView(rhId, groupInfo, chatModel, close) }
      },
      setSimplexName = {
          ModalManager.end.showCustomModal { close ->
            val domain = groupInfo.groupProfile.publicGroup?.publicGroupAccess?.groupDomainClaim?.shortName
            SetSimplexDomainView(
              title = generalGetString(MR.strings.set_simplex_name),
              footer = generalGetString(MR.strings.set_channel_simplex_name_footer),
              placeholder = "#channelname.simplex",
              simplexName = if (domain == null) "" else "#$domain",
              save = { domain ->
                val access = groupInfo.groupProfile.publicGroup?.publicGroupAccess ?: PublicGroupAccess()
                val newAccess = access.copy(groupDomainClaim = domain?.let { SimplexDomainClaim(it) })
                val gInfo = chatModel.controller.apiSetPublicGroupAccess(rhId, groupInfo.groupId, newAccess)
                if (gInfo != null) {
                  withContext(Dispatchers.Main) { chatModel.chatsContext.updateGroup(rhId, gInfo) }
                  true
                } else false
              },
              close = close
            )
          }
      },
      openChannelReport = { showChannelReport(rhId, groupInfo) },
      onSearchClicked = onSearchClicked,
      deletingItems = deletingItems
    )
  }
}

fun deleteGroupDialog(chat: Chat, groupInfo: GroupInfo, chatModel: ChatModel, close: (() -> Unit)? = null) {
  val titleId = if (groupInfo.useRelays) MR.strings.delete_channel_question
    else if (groupInfo.businessChat == null) MR.strings.delete_group_question
    else MR.strings.delete_chat_question
  val messageId =
    if (groupInfo.useRelays) {
      if (groupInfo.membership.memberCurrent) MR.strings.delete_channel_for_all_subscribers_cannot_undo_warning
      else MR.strings.delete_channel_for_self_cannot_undo_warning
    } else if (groupInfo.businessChat == null) {
      if (groupInfo.membership.memberCurrent) MR.strings.delete_group_for_all_members_cannot_undo_warning
      else MR.strings.delete_group_for_self_cannot_undo_warning
    } else {
      if (groupInfo.membership.memberCurrent) MR.strings.delete_chat_for_all_members_cannot_undo_warning
      else MR.strings.delete_chat_for_self_cannot_undo_warning
    }
  val title = generalGetString(titleId)
  val text = "${groupInfo.displayName}\n\n${generalGetString(messageId)}"
  val customerNotifiedId = if (chatModel.userAddress.value?.addressSettings?.businessAddress == true) MR.strings.contact_will_be_notified_can_connect_again else MR.strings.contact_will_be_notified
  when {
    groupInfo.isOwner && groupInfo.membership.memberActive && groupInfo.businessChat == null ->
      deleteOwnGroupDialog(chat.remoteHostId, groupInfo, title, text, keepConversationText = null, close)
    groupInfo.isCustomerChatOwner ->
      deleteOwnGroupDialog(chat.remoteHostId, groupInfo, title, text, formatWithBoldName(generalGetString(customerNotifiedId), groupInfo.displayName), close)
    else ->
      AlertManager.shared.showAlertDialog(
        title = title,
        text = text,
        parseHtml = false,
        confirmText = generalGetString(MR.strings.delete_verb),
        onConfirm = { deleteGroupChat(chat.remoteHostId, groupInfo, ChatDeleteMode.Full(notify = true), notice = null, close) },
        destructive = true,
      )
  }
}

private fun deleteOwnGroupDialog(rhId: Long?, groupInfo: GroupInfo, title: String, text: String, keepConversationText: AnnotatedString?, close: (() -> Unit)?) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = title,
    text = text,
    parseHtml = false,
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          keepGroupConversationDialog(rhId, groupInfo, title, keepConversationText, close)
        }) {
          Text(generalGetString(MR.strings.delete_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.error)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
        }) {
          Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
      }
    }
  )
}

private fun keepGroupConversationDialog(rhId: Long?, groupInfo: GroupInfo, title: String, text: AnnotatedString?, close: (() -> Unit)?) {
  showKeepConversationDialog(title, text, generalGetString(MR.strings.delete_verb), notify = true, keepLabel = if (groupInfo.useRelays) MR.strings.keep_messages else MR.strings.keep_conversation) { chatDeleteMode ->
    deleteGroupChat(rhId, groupInfo, chatDeleteMode, notice = null, close)
  }
}

fun deleteGroupChat(rhId: Long?, groupInfo: GroupInfo, chatDeleteMode: ChatDeleteMode, notice: LinkNotice?, close: (() -> Unit)?) {
  withBGApi {
    val deletedGroupInfo = chatModel.controller.apiDeleteGroup(rhId, groupInfo.apiId, chatDeleteMode, notice)
    if (deletedGroupInfo != null) {
      withContext(Dispatchers.Main) {
        if (chatDeleteMode is ChatDeleteMode.Entity) {
          chatModel.chatsContext.updateGroup(rhId, deletedGroupInfo)
        } else {
          chatModel.chatsContext.removeChat(rhId, groupInfo.id)
        }
        if (chatModel.chatId.value == groupInfo.id) {
          chatModel.chatId.value = null
          ModalManager.end.closeModals()
        }
        ntfManager.cancelNotificationsForChat(groupInfo.id)
        close?.invoke()
      }
    }
  }
}

fun canDeleteAndBanCustomer(groupInfo: GroupInfo, members: List<GroupMember>): Boolean =
  groupInfo.isCustomerChatOwner && members.any { it.memberId == groupInfo.businessChat?.customerId && it.canBanAndRemove(groupInfo) }

fun deleteAndBanCustomerDialog(chat: Chat, groupInfo: GroupInfo, close: (() -> Unit)? = null) {
  deleteAndBanDialog(groupInfo.displayName, MR.strings.delete_chat_with_for_all_members_cannot_undo_warning) { chatDeleteMode, notice ->
    deleteGroupChat(chat.remoteHostId, groupInfo, chatDeleteMode, notice, close)
  }
}

fun deleteAndBanCustomer(chat: Chat, groupInfo: GroupInfo) {
  withBGApi {
    val members = chatModel.controller.apiListMembers(chat.remoteHostId, groupInfo.groupId)
    if (members == null) {
      AlertManager.shared.showAlertMsg(generalGetString(MR.strings.error_loading_members))
    } else if (canDeleteAndBanCustomer(groupInfo, members)) {
      deleteAndBanCustomerDialog(chat, groupInfo)
    } else {
      showCantBanCustomerAlert(groupInfo)
    }
  }
}

private fun showCantBanCustomerAlert(groupInfo: GroupInfo) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = generalGetString(MR.strings.cant_ban),
    text = formatWithBoldName(generalGetString(MR.strings.cant_ban_customer_desc), groupInfo.displayName),
    buttons = {
      SectionItemView({
        AlertManager.shared.hideAlert()
      }) {
        Text(generalGetString(MR.strings.ok), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
      }
    }
  )
}

fun leaveGroupDialog(rhId: Long?, groupInfo: GroupInfo, chatModel: ChatModel, close: (() -> Unit)? = null) {
  val titleId = if (groupInfo.useRelays) MR.strings.leave_channel_question
    else if (groupInfo.businessChat == null) MR.strings.leave_group_question
    else MR.strings.leave_chat_question
  val messageId = if (groupInfo.useRelays)
    MR.strings.you_will_stop_receiving_messages_from_this_channel_chat_history_will_be_preserved
  else if (groupInfo.businessChat == null)
    MR.strings.you_will_stop_receiving_messages_from_this_group_chat_history_will_be_preserved
  else
    MR.strings.you_will_stop_receiving_messages_from_this_chat_chat_history_will_be_preserved
  AlertManager.shared.showAlertDialog(
    title = generalGetString(titleId),
    text = "${groupInfo.displayName}\n\n${generalGetString(messageId)}",
    parseHtml = false,
    confirmText = generalGetString(MR.strings.leave_group_button),
    onConfirm = {
      withLongRunningApi(60_000) {
        chatModel.controller.leaveGroup(rhId, groupInfo.groupId)
        close?.invoke()
      }
    },
    destructive = true,
  )
}

fun removeMemberAlert(rhId: Long?, groupInfo: GroupInfo, mem: GroupMember) {
  if (mem.memberRole == GroupMemberRole.Relay) {
    val isLastActive = groupInfo.useRelays && mem.memberCurrent && run {
      val activeRelays = ChatModel.groupMembers.value.filter { it.memberRole == GroupMemberRole.Relay && it.memberCurrent }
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
            removeMembers(rhId, groupInfo, listOf(mem.groupMemberId), withMessages = false)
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
  } else if (mem.blockedByAdmin && mem.canBanAndRemove(groupInfo)) {
    removeBannedMembersDialog(rhId, groupInfo, listOf(mem))
  } else if (groupInfo.useRelays) {
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(MR.strings.button_remove_subscriber_question),
      generalGetString(MR.strings.subscriber_will_be_removed_from_channel_cannot_be_undone),
      belowTextContent = { CannotBlockWarning(listOf(mem)) },
      buttons = {
        Column {
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMembers(rhId, groupInfo, listOf(mem.groupMemberId), withMessages = false)
          }) {
            Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMembers(rhId, groupInfo, listOf(mem.groupMemberId), withMessages = true)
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
  } else {
    val titleId = MR.strings.button_remove_member_question
    val messageId = if (groupInfo.businessChat == null)
      MR.strings.member_will_be_removed_from_group_cannot_be_undone
    else
      MR.strings.member_will_be_removed_from_chat_cannot_be_undone
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(titleId),
      generalGetString(messageId),
      belowTextContent = { CannotBlockWarning(listOf(mem)) },
      buttons = {
        Column {
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMembers(rhId, groupInfo, listOf(mem.groupMemberId), withMessages = false)
          }) {
            Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
            removeMembers(rhId, groupInfo, listOf(mem.groupMemberId), withMessages = true)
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

internal fun removeMembersAlert(rhId: Long?, groupInfo: GroupInfo, members: List<GroupMember>, onSuccess: () -> Unit = {}) {
  if (members.any { it.blockedByAdmin } && members.all { it.canBanAndRemove(groupInfo) }) {
    removeBannedMembersDialog(rhId, groupInfo, members, onSuccess = onSuccess)
    return
  }
  val memberIds = members.map { it.groupMemberId }
  val messageId = if (groupInfo.businessChat == null)
    MR.strings.members_will_be_removed_from_group_cannot_be_undone
  else
    MR.strings.members_will_be_removed_from_chat_cannot_be_undone
  AlertManager.shared.showAlertDialogButtonsColumn(
    generalGetString(MR.strings.button_remove_members_question),
    generalGetString(messageId),
    belowTextContent = { CannotBlockWarning(members) },
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          removeMembers(rhId, groupInfo, memberIds, withMessages = false, onSuccess = onSuccess)
        }) {
          Text(generalGetString(MR.strings.remove_member_confirmation), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
          removeMembers(rhId, groupInfo, memberIds, withMessages = true, onSuccess = onSuccess)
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

@Composable
fun SearchButton(
  modifier: Modifier,
  chat: Chat,
  group: GroupInfo,
  close: () -> Unit,
  onSearchClicked: () -> Unit
) {
  val disabled = !group.ready || chat.chatItems.isEmpty()

  InfoViewActionButton(
    modifier = modifier,
    icon = painterResource(MR.images.ic_search),
    title = generalGetString(MR.strings.info_view_search_button),
    disabled = disabled,
    disabledLook = disabled,
    onClick = {
      if (appPlatform.isAndroid) {
        close.invoke()
      }
      onSearchClicked()
    }
  )
}

@Composable
fun MuteButton(
  modifier: Modifier,
  chat: Chat,
  groupInfo: GroupInfo
) {
  val nextNotificationMode = groupInfo.chatSettings.enableNtfs.nextMode(true)

  InfoViewActionButton(
    modifier = modifier,
    icon =  painterResource(nextNotificationMode.icon),
    title = generalGetString(nextNotificationMode.text(true)),
    disabled = !groupInfo.ready,
    disabledLook = !groupInfo.ready,
    onClick = {
      toggleNotifications(chat.remoteHostId, chat.chatInfo, nextNotificationMode, chatModel)
    }
  )
}

@Composable
fun AddGroupMembersButton(
  modifier: Modifier,
  chat: Chat,
  groupInfo: GroupInfo
) {
  InfoViewActionButton(
    modifier = modifier,
    icon =  if (groupInfo.incognito) painterResource(MR.images.ic_add_link) else painterResource(MR.images.ic_person_add_500),
    title = stringResource(MR.strings.action_button_add_members),
    disabled = !groupInfo.ready,
    disabledLook = !groupInfo.ready,
    onClick = {
      if (groupInfo.incognito) {
        openGroupLink(groupInfo = groupInfo, rhId = chat.remoteHostId)
      } else {
        addGroupMembers(groupInfo = groupInfo, rhId = chat.remoteHostId)
      }
    }
  )
}

@Composable
fun ChannelLinkActionButton(
  modifier: Modifier,
  groupInfo: GroupInfo,
  groupLinkLoaded: Boolean,
  manageGroupLink: () -> Unit
) {
  InfoViewActionButton(
    modifier = modifier,
    icon = painterResource(MR.images.ic_link),
    title = stringResource(MR.strings.action_button_channel_link),
    disabled = !groupInfo.ready || !groupLinkLoaded,
    disabledLook = !groupInfo.ready || !groupLinkLoaded,
    onClick = manageGroupLink
  )
}

@Composable
fun UserSupportChatButton(
  chat: Chat,
  groupInfo: GroupInfo,
  scrollToItemId: MutableState<Long?>
) {
  val scope = rememberCoroutineScope()

  SettingsActionItemWithContent(
    painterResource(if (chat.supportUnreadCount > 0) MR.images.ic_flag_filled else MR.images.ic_flag),
    stringResource(MR.strings.button_support_chat),
    click = {
      val scopeInfo = GroupChatScopeInfo.MemberSupport(groupMember_ = null)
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
    iconColor = (if (chat.supportUnreadCount > 0) MaterialTheme.colors.primary else MaterialTheme.colors.secondary),
  ) {
    if (chat.supportUnreadCount > 0) {
      UnreadBadge(
        text = unreadCountStr(chat.supportUnreadCount),
        backgroundColor = MaterialTheme.colors.primary
      )
    }
  }
}

@Composable
fun ModalData.GroupChatInfoLayout(
  chat: Chat,
  groupInfo: GroupInfo,
  currentUser: User,
  sendReceipts: State<SendReceipts>,
  setSendReceipts: (SendReceipts) -> Unit,
  chatItemTTL: MutableState<ChatItemTTL?>,
  setChatItemTTL: (ChatItemTTL?) -> Unit,
  activeSortedMembers: List<GroupMember>,
  developerTools: Boolean,
  onLocalAliasChanged: (String) -> Unit,
  groupLink: GroupLink?,
  groupLinkLoaded: Boolean,
  selectedItems: MutableState<Set<Long>?>,
  appBar: MutableState<@Composable (BoxScope.() -> Unit)?>,
  scrollToItemId: MutableState<Long?>,
  addMembers: () -> Unit,
  showMemberInfo: (GroupMember, GroupRelay?) -> Unit,
  editGroupProfile: () -> Unit,
  addOrEditWelcomeMessage: () -> Unit,
  openMemberSupport: () -> Unit,
  openPreferences: () -> Unit,
  deleteGroup: () -> Unit,
  deleteAndBan: () -> Unit,
  clearChat: () -> Unit,
  leaveGroup: () -> Unit,
  manageGroupLink: () -> Unit,
  manageWebPage: () -> Unit,
  setSimplexName: () -> Unit,
  openChannelReport: () -> Unit,
  close: () -> Unit = { ModalManager.closeAllModalsEverywhere()},
  onSearchClicked: () -> Unit,
  deletingItems: State<Boolean>
) {
  val listState = remember { appBarHandler.listState }
  val scope = rememberCoroutineScope()
  val showMemberSearch = activeSortedMembers.size > 8
  KeyChangeEffect(chat.id) {
    scope.launch { listState.scrollToItem(0) }
  }
  val searchText = remember(chat.id) { stateGetOrPut("searchText:${chat.id}") { TextFieldValue() } }
  val filteredMembers = remember(activeSortedMembers, searchText) {
    derivedStateOf {
      val s = searchText.value.text.trim().lowercase()
      if (!showMemberSearch || s.isEmpty()) activeSortedMembers else activeSortedMembers.filter { m -> m.anyNameContains(s) }
    }
  }
  Box {
    val oneHandUI = remember { appPrefs.oneHandUI.state }
    val selectedItemsBarHeight = if (selectedItems.value != null) AppBarHeight * fontSizeSqrtMultiplier else 0.dp
    val navBarPadding = WindowInsets.navigationBars.asPaddingValues().calculateBottomPadding()
    val imePadding = WindowInsets.ime.asPaddingValues().calculateBottomPadding()
  LazyColumnWithScrollBar(
    state = listState,
    contentPadding = if (oneHandUI.value) {
      PaddingValues(
        top = WindowInsets.statusBars.asPaddingValues().calculateTopPadding() + DEFAULT_PADDING + 5.dp,
        bottom = navBarPadding +
            imePadding +
            selectedItemsBarHeight +
            // TODO: that's workaround but works. Actually, something in the codebase doesn't consume padding for AppBar and it produce
            // different padding when the user has NavigationBar and doesn't have it with ime shown (developer options helps to test it nav bars)
            (if (navBarPadding > 0.dp && imePadding > 0.dp) 0.dp else AppBarHeight * fontSizeSqrtMultiplier)
      )
    } else {
      PaddingValues(
        top = topPaddingToContent(false),
        bottom = if (imePadding > 0.dp) {
          imePadding + selectedItemsBarHeight
        } else {
          navBarPadding + selectedItemsBarHeight
        }
      )
    }
  ) {
    item {
      Row(
        Modifier.fillMaxWidth(),
        horizontalArrangement = Arrangement.Center
      ) {
        GroupChatInfoHeader(chat.chatInfo, groupInfo)
      }

      LocalAliasEditor(chat.id, groupInfo.localAlias, isContact = false, updateValue = onLocalAliasChanged)

      SectionDividerSpaced()

      Box(
        Modifier.fillMaxWidth(),
        contentAlignment = Alignment.Center
      ) {
        val showThreeButtons = if (groupInfo.useRelays) groupInfo.isOwner else groupInfo.canAddMembers
        Row(
          Modifier
            .widthIn(max = if (showThreeButtons) 320.dp else 230.dp)
            .padding(horizontal = DEFAULT_PADDING),
          horizontalArrangement = Arrangement.SpaceEvenly,
          verticalAlignment = Alignment.CenterVertically
        ) {
          if (groupInfo.useRelays && groupInfo.isOwner) {
            SearchButton(modifier = Modifier.fillMaxWidth(0.33f), chat, groupInfo, close, onSearchClicked)
            ChannelLinkActionButton(modifier = Modifier.fillMaxWidth(0.5f), groupInfo, groupLinkLoaded, manageGroupLink)
            MuteButton(modifier = Modifier.fillMaxWidth(1f), chat, groupInfo)
          } else if (!groupInfo.useRelays && groupInfo.canAddMembers) {
            SearchButton(modifier = Modifier.fillMaxWidth(0.33f), chat, groupInfo, close, onSearchClicked)
            AddGroupMembersButton(modifier = Modifier.fillMaxWidth(0.5f), chat, groupInfo)
            MuteButton(modifier = Modifier.fillMaxWidth(1f), chat, groupInfo)
          } else {
            SearchButton(modifier = Modifier.fillMaxWidth(0.5f), chat, groupInfo, close, onSearchClicked)
            MuteButton(modifier = Modifier.fillMaxWidth(1f), chat, groupInfo)
          }
        }
      }

      SectionDividerSpaced()

      if (groupInfo.useRelays && groupInfo.membership.memberIncognito) {
        SectionView(generalGetString(MR.strings.incognito)) {
          SectionItemViewSpaceBetween {
            Text(generalGetString(MR.strings.incognito_random_profile))
            Text(groupInfo.membership.chatViewName, color = Indigo)
          }
        }
        SectionDividerSpaced()
      }

      var anyTopSectionRowShow = false
      val channelLink = groupInfo.groupProfile.publicGroup?.groupLink
      val showUserSupportChat = groupInfo.membership.memberActive &&
        ((groupInfo.fullGroupPreferences.support.on && groupInfo.membership.memberRole < GroupMemberRole.Moderator)
          || groupInfo.membership.supportChat != null)

      if (groupInfo.useRelays) {
        SectionView {
          if (groupInfo.isOwner && groupLink != null) {
            anyTopSectionRowShow = true
            ChannelLinkButton(manageGroupLink)
          } else if (channelLink != null && (groupLinkLoaded || !groupInfo.isOwner)) {
            anyTopSectionRowShow = true
            ChannelLinkQRCodeSection(channelLink)
            ShareViaChatButton {
              chatModel.sharedContent.value = SharedContent.ChatLink(groupInfo)
              chatModel.chatId.value = null
              ModalManager.closeAllModalsEverywhere()
            }
          }
          if (groupInfo.canModerate || activeSortedMembers.any { it.memberRole >= GroupMemberRole.Owner }) {
            anyTopSectionRowShow = true
            ChannelMembersButton(chat.remoteHostId, groupInfo, showMemberInfo)
          }
          if (groupInfo.membership.memberRole >= GroupMemberRole.Moderator) {
            anyTopSectionRowShow = true
            MemberSupportButton(chat, openMemberSupport)
          }
          if (showUserSupportChat) {
            anyTopSectionRowShow = true
            UserSupportChatButton(chat, groupInfo, scrollToItemId)
          }
        }
        if (!groupInfo.isOwner && channelLink != null) {
          SectionTextFooter(stringResource(MR.strings.you_can_share_channel_link_anybody_will_be_able_to_connect))
        }
        if (groupInfo.isOwner && groupLink != null) {
          SectionDividerSpaced()
          val channelDomain = groupInfo.groupProfile.publicGroup?.publicGroupAccess?.groupDomainClaim?.shortName
          SectionView(title = if (channelDomain != null) generalGetString(MR.strings.channel_simplex_name) else null) {
            SettingsActionItem(
              painterResource(MR.images.ic_tag),
              channelDomain ?: generalGetString(MR.strings.get_simplex_name_beta),
              setSimplexName,
              iconColor = MaterialTheme.colors.secondary
            )
          }
        }
      } else {
        SectionView {
          if (groupInfo.canAddMembers && groupInfo.businessChat == null && groupLinkLoaded) {
            anyTopSectionRowShow = true
            if (groupLink == null) {
              CreateGroupLinkButton(manageGroupLink)
            } else {
              GroupLinkButton(manageGroupLink)
            }
          }
          if (groupInfo.businessChat == null && groupInfo.membership.memberRole >= GroupMemberRole.Moderator) {
            anyTopSectionRowShow = true
            MemberSupportButton(chat, openMemberSupport)
          }
          if (groupInfo.canModerate) {
            anyTopSectionRowShow = true
            GroupReportsButton(chat) {
              scope.launch {
                showGroupReportsView(chatModel.chatId, scrollToItemId, chat.chatInfo)
              }
            }
          }
          if (showUserSupportChat) {
            anyTopSectionRowShow = true
            UserSupportChatButton(chat, groupInfo, scrollToItemId)
          }
        }
      }
      if (anyTopSectionRowShow) {
        SectionDividerSpaced()
      }
      SectionView {
        if (groupInfo.isOwner && groupInfo.businessChat?.chatType == null) {
          val editProfileTitleId = if (groupInfo.useRelays) MR.strings.button_edit_channel_profile else MR.strings.button_edit_group_profile
          EditGroupProfileButton(editProfileTitleId, editGroupProfile)
        }
        if (groupInfo.groupProfile.description != null || (groupInfo.isOwner && groupInfo.businessChat?.chatType == null)) {
          AddOrEditWelcomeMessage(groupInfo.groupProfile.description, addOrEditWelcomeMessage)
        }
        val prefsTitleId = if (groupInfo.useRelays) MR.strings.channel_preferences
          else if (groupInfo.businessChat == null) MR.strings.group_preferences
          else MR.strings.chat_preferences
        GroupPreferencesButton(prefsTitleId, openPreferences)
      }
      val footerId = if (groupInfo.useRelays) MR.strings.only_channel_owners_can_change_prefs
        else if (groupInfo.businessChat == null) MR.strings.only_group_owners_can_change_prefs
        else MR.strings.only_chat_owners_can_change_prefs
      SectionTextFooter(stringResource(footerId))
      SectionDividerSpaced()

      SectionView {
        if (!groupInfo.useRelays) {
          if (activeSortedMembers.filter { it.memberCurrent }.size <= SMALL_GROUPS_RCPS_MEM_LIMIT) {
            SendReceiptsOption(currentUser, sendReceipts, setSendReceipts)
          } else {
            SendReceiptsOptionDisabled()
          }
        }
        WallpaperButton {
          ModalManager.end.showModal(cardScreen = true) {
            val chat = remember { derivedStateOf { chatModel.chats.value.firstOrNull { it.id == chat.id } } }
            val c = chat.value
            if (c != null) {
              ChatWallpaperEditorModal(c)
            }
          }
        }
        ChatTTLOption(chatItemTTL, setChatItemTTL, deletingItems)
      }
      SectionTextFooter(stringResource(MR.strings.chat_ttl_options_footer))
      SectionDividerSpaced()

      if (!groupInfo.nextConnectPrepared && !groupInfo.useRelays) {
        SectionView(title = String.format(generalGetString(MR.strings.group_info_section_title_num_members), activeSortedMembers.count() + 1), cardShape = RoundedCornerShape(topStart = 16.dp, topEnd = 16.dp)) {
          if (groupInfo.canAddMembers) {
            val onAddMembersClick = if (chat.chatInfo.incognito) ::cantInviteIncognitoAlert else addMembers
            val tint = if (chat.chatInfo.incognito) MaterialTheme.colors.secondary else MaterialTheme.colors.primary
            val addMembersTitleId = when (groupInfo.businessChat?.chatType) {
              BusinessChatType.Customer -> MR.strings.button_add_team_members
              BusinessChatType.Business -> MR.strings.button_add_friends
              null -> MR.strings.button_add_members
            }
            AddMembersButton(addMembersTitleId, tint, onAddMembersClick)
          }
          if (showMemberSearch) {
            SectionItemView(padding = PaddingValues(start = 14.dp, end = DEFAULT_PADDING_HALF)) {
              MemberListSearchRowView(searchText)
            }
          }
          SectionItemView(minHeight = 54.dp, padding = PaddingValues(horizontal = DEFAULT_PADDING)) {
            MemberRow(groupInfo.membership, user = true, isChannel = groupInfo.isChannel)
          }
        }
      }
    }
    if (!groupInfo.nextConnectPrepared && !groupInfo.useRelays) {
      itemsIndexed(filteredMembers.value, key = { _, m -> m.groupMemberId }) { index, member ->
        val isLast = index == filteredMembers.value.lastIndex
        val shape = if (isLast) RoundedCornerShape(bottomStart = 16.dp, bottomEnd = 16.dp) else RectangleShape
        val cardModifier = if (LocalCardScreen.current) Modifier.padding(horizontal = CARD_PADDING).fillMaxWidth().clip(shape).background(sectionCardColor()) else Modifier.fillMaxWidth()
        Column(cardModifier) {
          Divider()
          val showMenu = remember { mutableStateOf(false) }
          val canBeSelected = groupInfo.membership.memberRole >= member.memberRole && member.memberRole < GroupMemberRole.Moderator
          SectionItemViewLongClickable(
            click = {
              if (selectedItems.value != null) {
                if (canBeSelected) {
                  toggleItemSelection(member.groupMemberId, selectedItems)
                }
              } else {
                showMemberInfo(member, null)
              }
            },
            longClick = { showMenu.value = true },
            minHeight = 54.dp,
            padding = PaddingValues(horizontal = DEFAULT_PADDING)
          ) {
            Box(contentAlignment = Alignment.CenterStart) {
              androidx.compose.animation.AnimatedVisibility(selectedItems.value != null, enter = fadeIn(), exit = fadeOut()) {
                SelectedListItem(Modifier.alpha(if (canBeSelected) 1f else 0f).padding(start = 2.dp), member.groupMemberId, selectedItems)
              }
              val selectionOffset by animateDpAsState(if (selectedItems.value != null) 20.dp + 22.dp * fontSizeMultiplier else 0.dp)
              DropDownMenuForMember(chat.remoteHostId, member, groupInfo, selectedItems, showMenu)
              Box(Modifier.padding(start = selectionOffset)) {
                MemberRow(member, isChannel = groupInfo.isChannel)
              }
            }
          }
        }
      }
    }
    item {
      if (!groupInfo.nextConnectPrepared && !groupInfo.useRelays) {
        SectionDividerSpaced()
      }
      SectionView {
        if (groupInfo.useRelays && (groupInfo.isOwner || activeSortedMembers.any { it.memberRole == GroupMemberRole.Relay })) {
          ChannelRelaysButton(chat.remoteHostId, groupInfo, showMemberInfo)
        }
        if (groupInfo.useRelays && groupInfo.publicGroupReportedAt != null) {
          ChannelReportButton(MR.strings.you_reported_this_channel, openChannelReport)
        } else if (groupInfo.useRelays && !groupInfo.isOwner && groupInfo.membership.memberCurrent && activeSortedMembers.any { it.memberRole == GroupMemberRole.Relay && it.sendMsgEnabled }) {
          ChannelReportButton(MR.strings.report_channel_to_operators, openChannelReport)
        }
        ClearChatButton(clearChat)
        if (groupInfo.canDelete) {
          val titleId = if (groupInfo.useRelays) MR.strings.button_delete_channel
            else if (groupInfo.businessChat == null) MR.strings.button_delete_group
            else MR.strings.button_delete_chat
          DeleteGroupButton(titleId, deleteGroup)
        }
        if (canDeleteAndBanCustomer(groupInfo, activeSortedMembers)) {
          DeleteAndBanButton(deleteAndBan)
        }
        if (groupInfo.membership.memberCurrentOrPending) {
          val hasOtherOwner = activeSortedMembers.any {
            it.memberRole == GroupMemberRole.Owner && it.groupMemberId != groupInfo.membership.groupMemberId
          }
          if (!groupInfo.useRelays || !groupInfo.isOwner || hasOtherOwner) {
            val titleId = if (groupInfo.useRelays) MR.strings.button_leave_channel
              else if (groupInfo.businessChat == null) MR.strings.button_leave_group
              else MR.strings.button_leave_chat
            LeaveGroupButton(titleId, leaveGroup)
          }
        }
      }

      if (groupInfo.useRelays && groupInfo.isOwner) {
        SectionDividerSpaced()
        SectionView(title = stringResource(MR.strings.advanced_options)) {
          ChannelWebPageButton(groupInfo, manageWebPage)
        }
      }

      if (developerTools) {
        SectionDividerSpaced()
        SectionView(title = stringResource(MR.strings.section_title_for_console)) {
          InfoRow(stringResource(MR.strings.info_row_local_name), groupInfo.localDisplayName)
          InfoRow(stringResource(MR.strings.info_row_database_id), groupInfo.apiId.toString())
        }
      }
      SectionBottomSpacer()
    }
  }
    if (!oneHandUI.value) {
      NavigationBarBackground(oneHandUI.value, oneHandUI.value)
    }
    SelectedItemsButtonsToolbar(chat, groupInfo, selectedItems, rememberUpdatedState(activeSortedMembers))
    SelectedItemsCounterToolbarSetter(groupInfo, selectedItems, filteredMembers, appBar)
  }
}

@Composable
private fun BoxScope.SelectedItemsButtonsToolbar(chat: Chat, groupInfo: GroupInfo, selectedItems: MutableState<Set<Long>?>, activeMembers: State<List<GroupMember>>) {
  val oneHandUI = remember { appPrefs.oneHandUI.state }
  Column(Modifier.align(Alignment.BottomCenter)) {
    AnimatedVisibility(selectedItems.value != null) {
      SelectedItemsMembersToolbar(
        selectedItems = selectedItems,
        activeMembers = activeMembers,
        groupInfo = groupInfo,
        delete = {
          removeMembersAlert(chat.remoteHostId, groupInfo, selectedMembers(selectedItems.value!!, activeMembers.value)) {
            selectedItems.value = null
          }
        },
        blockForAll = { block ->
          if (block) {
            banMembersDialog(chat.remoteHostId, groupInfo, selectedMembers(selectedItems.value!!, activeMembers.value)) {
              selectedItems.value = null
            }
          } else {
            unblockForAllAlert(chat.remoteHostId, groupInfo, selectedItems.value!!.sorted()) {
              selectedItems.value = null
            }
          }
        },
        changeRole = { toRole ->
          updateMembersRoleDialog(toRole, groupInfo) {
            updateMembersRole(toRole, chat.remoteHostId, groupInfo, selectedItems.value!!.sorted()) {
              selectedItems.value = null
            }
          }
        }
      )
    }
    if (oneHandUI.value) {
      // That's placeholder to take some space for bottom app bar in oneHandUI
      Box(Modifier.height(AppBarHeight * fontSizeSqrtMultiplier))
    }
  }
}

private fun selectedMembers(selected: Set<Long>, members: List<GroupMember>): List<GroupMember> =
  members.filter { it.groupMemberId in selected }.sortedBy { it.groupMemberId }

@Composable
private fun SelectedItemsCounterToolbarSetter(
  groupInfo: GroupInfo,
  selectedItems: MutableState<Set<Long>?>,
  filteredMembers: State<List<GroupMember>>,
  appBar: MutableState<@Composable (BoxScope.() -> Unit)?>
) {
  LaunchedEffect(
    groupInfo,
    /* variable, not value - intentionally - to reduce work but handle variable change because it changes in remember(members) { derivedState {} } */
    filteredMembers
  ) {
    snapshotFlow { selectedItems.value == null }
      .collect { nullItems ->
        if (!nullItems) {
          appBar.value = {
            SelectedItemsCounterToolbar(selectedItems, !remember { appPrefs.oneHandUI.state }.value) {
              if (!groupInfo.membership.memberActive) return@SelectedItemsCounterToolbar
              val ids: MutableSet<Long> = mutableSetOf()
              for (mem in filteredMembers.value) {
                if (groupInfo.membership.memberActive && groupInfo.membership.memberRole >= mem.memberRole && mem.memberRole < GroupMemberRole.Moderator) {
                  ids.add(mem.groupMemberId)
                }
              }
              if (ids.isNotEmpty() && (selectedItems.value ?: setOf()).containsAll(ids)) {
                selectedItems.value = (selectedItems.value ?: setOf()).minus(ids)
              } else {
                selectedItems.value = (selectedItems.value ?: setOf()).union(ids)
              }
            }
          }
        } else {
          appBar.value = null
        }
      }
  }
}

@Composable
fun ChatTTLOption(chatItemTTL: State<ChatItemTTL?>, setChatItemTTL: (ChatItemTTL?) -> Unit, deletingItems: State<Boolean>) {
  Box {
    TtlOptions(
      chatItemTTL,
      enabled = remember { derivedStateOf { !deletingItems.value } },
      onSelected = setChatItemTTL,
      default = chatModel.chatItemTTL
    )
    if (deletingItems.value) {
      Box(Modifier.matchParentSize()) {
        ProgressIndicator()
      }
    }
  }
}

@Composable
private fun GroupChatInfoHeader(cInfo: ChatInfo, groupInfo: GroupInfo) {
  Column(
    Modifier.padding(horizontal = DEFAULT_PADDING),
    horizontalAlignment = Alignment.CenterHorizontally
  ) {
    ChatInfoImage(cInfo, size = 160.dp, iconColor = if (isInDarkTheme()) GroupDark else SettingsSecondaryLight, modifier = Modifier.centeredIn(192.dp))
    val clipboard = LocalClipboardManager.current
    val copyNameToClipboard = fun(name: String) {
      clipboard.setText(AnnotatedString(name))
      showToast(generalGetString(MR.strings.copied))
    }
    val displayName = groupInfo.groupProfile.displayName.trim()
    val copyDisplayName = { copyNameToClipboard(displayName) }
    Text(
      displayName,
      style = MaterialTheme.typography.h1.copy(fontWeight = FontWeight.Normal),
      color = MaterialTheme.colors.onBackground,
      textAlign = TextAlign.Center,
      maxLines = 3,
      overflow = TextOverflow.Ellipsis,
      modifier = Modifier.combinedClickable(onClick = copyDisplayName, onLongClick = copyDisplayName).onRightClick(copyDisplayName)
    )
    ChatInfoDescription(cInfo, displayName, copyNameToClipboard)
    GroupSimplexNameView(groupInfo)
    val webPage = groupInfo.groupProfile.publicGroup?.publicGroupAccess?.groupWebPage
    if (webPage != null) {
      val uriHandler = LocalUriHandler.current
      Text(
        webPage,
        style = MaterialTheme.typography.body2,
        color = MaterialTheme.colors.primary,
        maxLines = 1,
        overflow = TextOverflow.Ellipsis,
        modifier = Modifier.clickable { openBrowserAlert(webPage, uriHandler, clipboard) }
      )
    }
    if (groupInfo.useRelays) {
      val count = groupInfo.groupSummary.publicMemberCount
      if (count != null && count > 0) {
        Text(
          subscriberCountStr(count),
          style = MaterialTheme.typography.body2,
          color = MaterialTheme.colors.secondary,
          modifier = Modifier.padding(bottom = 2.dp)
        )
      }
    }
  }
}

@Composable
private fun MemberSupportButton(chat: Chat, onClick: () -> Unit) {
  SettingsActionItemWithContent(
    painterResource(if (chat.supportUnreadCount > 0) MR.images.ic_flag_filled else MR.images.ic_flag),
    stringResource(MR.strings.member_support),
    click = onClick,
    iconColor = (if (chat.supportUnreadCount > 0) MaterialTheme.colors.primary else MaterialTheme.colors.secondary)
  ) {
    if (chat.supportUnreadCount > 0) {
      UnreadBadge(
        text = unreadCountStr(chat.supportUnreadCount),
        backgroundColor = MaterialTheme.colors.primary
      )
    }
  }
}

@Composable
private fun GroupPreferencesButton(titleId: StringResource, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_toggle_on),
    stringResource(titleId),
    click = onClick
  )
}

@Composable
private fun GroupReportsButton(chat: Chat, onClick: () -> Unit) {
  SettingsActionItemWithContent(
    painterResource(if (chat.chatStats.reportsCount > 0) MR.images.ic_flag_filled else MR.images.ic_flag),
    stringResource(MR.strings.group_reports_member_reports),
    click = onClick,
    iconColor = (if (chat.chatStats.reportsCount > 0) Color.Red else MaterialTheme.colors.secondary)
  ) {
    if (chat.chatStats.reportsCount > 0) {
      UnreadBadge(
        text = unreadCountStr(chat.chatStats.reportsCount),
        backgroundColor = Color.Red
      )
    }
  }
}

@Composable
private fun SendReceiptsOption(currentUser: User, state: State<SendReceipts>, onSelected: (SendReceipts) -> Unit) {
  val values = remember(currentUser.sendRcptsSmallGroups) {
    mutableListOf(SendReceipts.Yes, SendReceipts.No, SendReceipts.UserDefault(currentUser.sendRcptsSmallGroups)).map { it to it.text }
  }
  ExposedDropDownSettingRow(
    generalGetString(MR.strings.send_receipts),
    values,
    state,
    icon = painterResource(MR.images.ic_double_check),
    enabled = remember { mutableStateOf(true) },
    onSelected = onSelected
  )
}

@Composable
fun SendReceiptsOptionDisabled() {
  SettingsActionItemWithContent(
    icon = painterResource(MR.images.ic_double_check),
    text = generalGetString(MR.strings.send_receipts),
    click = {
      AlertManager.shared.showAlertMsg(
        title = generalGetString(MR.strings.send_receipts_disabled_alert_title),
        text = String.format(generalGetString(MR.strings.send_receipts_disabled_alert_msg), SMALL_GROUPS_RCPS_MEM_LIMIT)
      )
    }
  ) {
    Text(generalGetString(MR.strings.send_receipts_disabled), color = MaterialTheme.colors.secondary)
  }
}

@Composable
private fun AddMembersButton(titleId: StringResource, tint: Color = MaterialTheme.colors.primary, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_add),
    stringResource(titleId),
    onClick,
    iconColor = tint,
    textColor = tint
  )
}

@Composable
fun MemberRow(member: GroupMember, user: Boolean = false, infoPage: Boolean = true, showlocalAliasAndFullName: Boolean = false, selected: Boolean = false, isChannel: Boolean = false) {
  @Composable
  fun MemberInfo() {
    if (member.blockedByAdmin) {
      Text(stringResource(MR.strings.member_info_member_blocked), color = MaterialTheme.colors.secondary)
    } else if (!member.memberSettings.showMessages) {
      Text(stringResource(MR.strings.member_info_member_hidden), color = MaterialTheme.colors.secondary)
    } else {
      val role = member.memberRole
      if (role in listOf(GroupMemberRole.Owner, GroupMemberRole.Admin, GroupMemberRole.Moderator, GroupMemberRole.Observer)) {
        Text(role.text(isChannel = isChannel), color = MaterialTheme.colors.secondary)
      }
    }
  }

  fun memberConnStatus(): String {
    return if (member.activeConn?.connStatus is ConnStatus.Failed) {
      generalGetString(MR.strings.member_info_member_failed)
    } else if (member.activeConn?.connDisabled == true) {
      generalGetString(MR.strings.member_info_member_disabled)
    } else if (member.activeConn?.connInactive == true) {
      generalGetString(MR.strings.member_info_member_inactive)
    } else {
      member.memberStatus.shortText
    }
  }

  Row(
    Modifier.fillMaxWidth(),
    horizontalArrangement = Arrangement.SpaceBetween,
    verticalAlignment = Alignment.CenterVertically
  ) {
    Row(
      Modifier.weight(1f).padding(top = MEMBER_ROW_VERTICAL_PADDING, end = DEFAULT_PADDING, bottom = MEMBER_ROW_VERTICAL_PADDING),
      verticalAlignment = Alignment.CenterVertically,
      horizontalArrangement = Arrangement.spacedBy(4.dp)
    ) {
      MemberProfileImage(size = 35.dp, member, async = true, modifier = Modifier.centeredIn(MEMBER_ROW_AVATAR_SIZE))
      Spacer(Modifier.width(DEFAULT_PADDING_HALF))
      Column {
        Row(verticalAlignment = Alignment.CenterVertically) {
          if (member.verified) {
            MemberVerifiedShield()
          }
          NameWithBadge(
            if (showlocalAliasAndFullName) member.localAliasAndFullName else member.chatViewName,
            member.nameBadge,
            maxLines = 1, overflow = TextOverflow.Ellipsis,
            color = if (member.memberIncognito) Indigo else Color.Unspecified
          )
        }

        if (infoPage) {
          val statusDescr =
            if (user) String.format(generalGetString(MR.strings.group_info_member_you), member.memberStatus.shortText) else memberConnStatus()
          Text(
            statusDescr,
            color = MaterialTheme.colors.secondary,
            fontSize = 12.sp,
            maxLines = 1,
            overflow = TextOverflow.Ellipsis
          )
        }
      }
    }
    if (infoPage) {
      MemberInfo()
    }
    if (selected) {
      Icon(
        painterResource(
          MR.images.ic_check
        ),
        null,
        Modifier.size(20.dp),
        tint = MaterialTheme.colors.primary,
      )
    }
  }
}

@Composable
fun MemberVerifiedShield() {
  Icon(painterResource(MR.images.ic_verified_user), null, Modifier.padding(end = 3.dp).size(16.dp), tint = MaterialTheme.colors.secondary)
}

@Composable
private fun DropDownMenuForMember(rhId: Long?, member: GroupMember, groupInfo: GroupInfo, selectedItems: MutableState<Set<Long>?>, showMenu: MutableState<Boolean>) {
  if (groupInfo.membership.memberRole >= GroupMemberRole.Moderator) {
    val canBlockForAll = member.canBlockForAll(groupInfo)
    val canRemove = member.canBeRemoved(groupInfo)
    if (canBlockForAll || canRemove) {
      DefaultDropdownMenu(showMenu) {
        if (canBlockForAll) {
          if (member.blockedByAdmin) {
            ItemAction(stringResource(MR.strings.unblock_for_all), painterResource(MR.images.ic_do_not_touch), onClick = {
              unblockForAllAlert(rhId, groupInfo, member)
              showMenu.value = false
            })
          } else {
            ItemAction(stringResource(MR.strings.block_for_all), painterResource(MR.images.ic_back_hand), color = MaterialTheme.colors.error, onClick = {
              banMembersDialog(rhId, groupInfo, listOf(member))
              showMenu.value = false
            })
          }
        }
        if (canRemove) {
          ItemAction(stringResource(MR.strings.remove_member_button), painterResource(MR.images.ic_delete), color = MaterialTheme.colors.error, onClick = {
            removeMemberAlert(rhId, groupInfo, member)
            showMenu.value = false
          })
        }
        if (selectedItems.value == null && member.memberRole < GroupMemberRole.Moderator) {
          Divider()
          SelectItemAction(showMenu) { toggleItemSelection(member.groupMemberId, selectedItems) }
        }
      }
    }
  } else if (!member.blockedByAdmin) {
    DefaultDropdownMenu(showMenu) {
      if (member.memberSettings.showMessages) {
        ItemAction(stringResource(MR.strings.hide_messages_button), painterResource(MR.images.ic_visibility_off), color = MaterialTheme.colors.error, onClick = {
          blockMemberAlert(rhId, groupInfo, member)
          showMenu.value = false
        })
      } else {
        ItemAction(stringResource(MR.strings.show_messages_button), painterResource(MR.images.ic_visibility), onClick = {
          unblockMemberAlert(rhId, groupInfo, member)
          showMenu.value = false
        })
      }
    }
  }
}

@Composable
private fun GroupLinkButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_link),
    stringResource(MR.strings.group_link),
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun CreateGroupLinkButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_add_link),
    stringResource(MR.strings.create_group_link),
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun ChannelLinkButton(onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_link),
    stringResource(MR.strings.channel_link),
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun ChannelWebPageButton(groupInfo: GroupInfo, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_travel_explore),
    stringResource(if (groupInfo.isChannel) MR.strings.channel_webpage else MR.strings.group_webpage),
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun ChannelLinkQRCodeSection(groupLink: String) {
  val clipboard = LocalClipboardManager.current
  Box(Modifier.padding(vertical = DEFAULT_PADDING_HALF)) {
    SimpleXLinkQRCode(connReq = groupLink)
  }
  SectionItemView({
    clipboard.shareText(simplexChatLink(groupLink))
  }) {
    Icon(painterResource(MR.images.ic_share), null, tint = MaterialTheme.colors.primary)
    Spacer(Modifier.width(8.dp))
    Text(stringResource(MR.strings.share_link), color = MaterialTheme.colors.primary)
  }
}

@Composable
private fun ShareViaChatButton(onClick: () -> Unit) {
  SectionItemView(onClick) {
    Icon(painterResource(MR.images.ic_forward), null, tint = MaterialTheme.colors.primary)
    Spacer(Modifier.width(8.dp))
    Text(stringResource(MR.strings.share_via_chat), color = MaterialTheme.colors.primary)
  }
}

@Composable
private fun ChannelMembersButton(rhId: Long?, groupInfo: GroupInfo, showMemberInfo: (GroupMember, GroupRelay?) -> Unit) {
  val title = if (groupInfo.canModerate) {
    stringResource(MR.strings.channel_members_title_subscribers)
  } else {
    stringResource(MR.strings.channel_members_section_owners)
  }
  SettingsActionItem(
    painterResource(MR.images.ic_group),
    title,
    click = {
      withBGApi {
        setGroupMembers(rhId, groupInfo, chatModel)
        ModalManager.end.showModalCloseable(true) { close ->
          ChannelMembersView(rhId, groupInfo, chatModel, close) { member -> showMemberInfo(member, null) }
        }
      }
    },
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun ChannelRelaysButton(rhId: Long?, groupInfo: GroupInfo, showMemberInfo: (GroupMember, GroupRelay?) -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_wifi_tethering),
    stringResource(MR.strings.button_channel_relays),
    click = {
      withBGApi {
        setGroupMembers(rhId, groupInfo, chatModel)
        ModalManager.end.showModalCloseable(true) { close ->
          ChannelRelaysView(rhId, groupInfo, chatModel, close, showMemberInfo)
        }
      }
    },
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun ChannelReportButton(titleId: StringResource, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_flag),
    stringResource(titleId),
    onClick
  )
}

@Composable
fun EditGroupProfileButton(titleId: StringResource = MR.strings.button_edit_group_profile, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_edit),
    stringResource(titleId),
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun AddOrEditWelcomeMessage(welcomeMessage: String?, onClick: () -> Unit) {
  val text = if (welcomeMessage == null) {
    stringResource(MR.strings.button_add_welcome_message)
  } else {
    stringResource(MR.strings.button_welcome_message)
  }
  SettingsActionItem(
    painterResource(MR.images.ic_maps_ugc),
    text,
    onClick,
    iconColor = MaterialTheme.colors.secondary
  )
}

@Composable
private fun LeaveGroupButton(titleId: StringResource, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_logout),
    stringResource(titleId),
    onClick,
    iconColor = Color.Red,
    textColor = Color.Red
  )
}

@Composable
private fun DeleteGroupButton(titleId: StringResource, onClick: () -> Unit) {
  SettingsActionItem(
    painterResource(MR.images.ic_delete),
    stringResource(titleId),
    onClick,
    iconColor = Color.Red,
    textColor = Color.Red
  )
}

@Composable
fun MemberListSearchRowView(
  searchText: MutableState<TextFieldValue> = rememberSaveable(stateSaver = TextFieldValue.Saver) { mutableStateOf(TextFieldValue()) }
) {
  Box(Modifier.width(36.dp), contentAlignment = Alignment.Center) {
    Icon(painterResource(MR.images.ic_search), stringResource(MR.strings.search_verb), tint = MaterialTheme.colors.secondary)
  }
  Spacer(Modifier.width(14.dp))
  SearchTextField(Modifier.fillMaxWidth(), searchText = searchText, alwaysVisible = true) {
    searchText.value = searchText.value.copy(it)
  }
}

private fun setGroupAlias(chat: Chat, localAlias: String, chatModel: ChatModel) = withBGApi {
  val chatRh = chat.remoteHostId
  chatModel.controller.apiSetGroupAlias(chatRh, chat.chatInfo.apiId, localAlias)?.let {
    withContext(Dispatchers.Main) {
      chatModel.chatsContext.updateGroup(chatRh, it)
    }
  }
}

fun removeMembers(rhId: Long?, groupInfo: GroupInfo, memberIds: List<Long>, withMessages: Boolean, notice: LinkNotice? = null, onSuccess: () -> Unit = {}) {
  withBGApi {
    val r = chatModel.controller.apiRemoveMembers(rhId, groupInfo.groupId, memberIds, withMessages = withMessages, notice = notice)
    if (r != null) {
      val (updatedGroupInfo, updatedMembers) = r
      withContext(Dispatchers.Main) {
        chatModel.chatsContext.updateGroup(rhId, updatedGroupInfo)
        updatedMembers.forEach { updatedMember ->
          chatModel.chatsContext.upsertGroupMember(rhId, updatedGroupInfo, updatedMember)
          if (withMessages) {
            chatModel.chatsContext.removeMemberItems(rhId, updatedMember, byMember = groupInfo.membership, groupInfo)
          }
        }
      }
      withContext(Dispatchers.Main) {
        updatedMembers.forEach { updatedMember ->
          chatModel.secondaryChatsContext.value?.upsertGroupMember(rhId, updatedGroupInfo, updatedMember)
          if (withMessages) {
            chatModel.chatsContext.removeMemberItems(rhId, updatedMember, byMember = groupInfo.membership, groupInfo)
          }
        }
      }
      onSuccess()
    }
  }
}

fun <T> toggleItemSelection(itemId: T, selectedItems: MutableState<Set<T>?>) {
  val select = selectedItems.value?.contains(itemId) != true
  if (select) {
    val sel = selectedItems.value ?: setOf()
    selectedItems.value = sel + itemId
  } else {
    val sel = (selectedItems.value ?: setOf()).toMutableSet()
    sel.remove(itemId)
    selectedItems.value = sel
  }
}

@Preview
@Composable
fun PreviewGroupChatInfoLayout() {
  SimpleXTheme {
    ModalData().GroupChatInfoLayoutPreview(
      chat = Chat(
        remoteHostId = null,
        chatInfo = ChatInfo.Direct.sampleData,
        chatItems = arrayListOf()
      ),
      groupInfo = GroupInfo.sampleData,
      members = listOf(GroupMember.sampleData, GroupMember.sampleData, GroupMember.sampleData)
    )
  }
}

@Preview
@Composable
fun PreviewBusinessChatInfoLayout() {
  val customer = GroupMember.sampleData.copy(groupMemberId = 2, memberId = "customer", activeConn = Connection.sampleData.copy(peerChatVRange = VersionRange(1, LINK_NOTICE_VERSION)))
  val modalData = remember { ModalData().apply { appBarHandler.listState = LazyListState(Int.MAX_VALUE) } }
  SimpleXTheme {
    modalData.GroupChatInfoLayoutPreview(previewGroupChat(previewBusinessChatInfo), previewBusinessChatInfo, listOf(customer))
  }
}

@Preview
@Composable
fun PreviewSubscriberChannelInfoLayout() {
  val modalData = remember { ModalData().apply { appBarHandler.listState = LazyListState(Int.MAX_VALUE) } }
  SimpleXTheme {
    ModalView(close = {}, cardScreen = true) {
      modalData.GroupChatInfoLayoutPreview(previewGroupChat(previewSubscriberChannelInfo), previewSubscriberChannelInfo, previewSubscriberChannelMembers, deletingItems = false)
    }
  }
}

@Preview
@Composable
fun PreviewSubscriberChannelInfoLayoutReported() {
  val modalData = remember { ModalData().apply { appBarHandler.listState = LazyListState(Int.MAX_VALUE) } }
  SimpleXTheme {
    ModalView(close = {}, cardScreen = true) {
      val groupInfo = previewSubscriberChannelInfo.copy(publicGroupReportedAt = previewDate)
      modalData.GroupChatInfoLayoutPreview(previewGroupChat(groupInfo), groupInfo, previewSubscriberChannelMembers, deletingItems = false)
    }
  }
}

@Composable
private fun ModalData.GroupChatInfoLayoutPreview(chat: Chat, groupInfo: GroupInfo, members: List<GroupMember>, deletingItems: Boolean = true) {
  GroupChatInfoLayout(
    chat = chat,
    groupInfo = groupInfo,
    User.sampleData,
    sendReceipts = remember { mutableStateOf(SendReceipts.Yes) },
    setSendReceipts = {},
    chatItemTTL = remember { mutableStateOf(ChatItemTTL.fromSeconds(0)) },
    setChatItemTTL = {},
    activeSortedMembers = members,
    developerTools = false,
    onLocalAliasChanged = {},
    groupLink = null,
    groupLinkLoaded = true,
    selectedItems = remember { mutableStateOf(null) },
    appBar = remember { mutableStateOf(null) },
    scrollToItemId = remember { mutableStateOf(null) },
    addMembers = {},
    showMemberInfo = { _, _ -> },
    editGroupProfile = {},
    addOrEditWelcomeMessage = {},
    openMemberSupport = {},
    openPreferences = {},
    deleteGroup = {},
    deleteAndBan = {},
    clearChat = {},
    leaveGroup = {},
    manageGroupLink = {},
    manageWebPage = {},
    onSearchClicked = {},
    setSimplexName = {},
    openChannelReport = {},
    deletingItems = remember { mutableStateOf(deletingItems) }
  )
}

val previewOwnerGroupInfo = GroupInfo.sampleData.copy(
  membership = GroupMember.sampleData.copy(memberRole = GroupMemberRole.Owner, memberProfile = LocalProfile.sampleData.copy(displayName = "bob", fullName = "Bob"))
)

val previewBusinessChatInfo = previewOwnerGroupInfo.copy(
  groupProfile = GroupProfile.sampleData.copy(displayName = "alice", fullName = "Alice"),
  businessChat = BusinessChatInfo(BusinessChatType.Customer, businessId = "business", customerId = "customer")
)

val previewChannelInfo = previewOwnerGroupInfo.copy(
  useRelays = true,
  groupProfile = GroupProfile.sampleData.copy(displayName = "news", fullName = "News", publicGroup = PublicGroupProfile(GroupType.Channel, groupLink = "", publicGroupId = "news"))
)

val previewSubscriberChannelInfo = previewChannelInfo.copy(
  membership = GroupMember.sampleData.copy(memberRole = GroupMemberRole.Observer, memberProfile = LocalProfile.sampleData.copy(displayName = "bob", fullName = "Bob"))
)

val previewChannelRelayMembers = (1L..3L).map { i ->
  GroupMember.sampleData.copy(
    groupMemberId = 10 + i,
    memberId = "relay$i",
    memberRole = GroupMemberRole.Relay,
    localDisplayName = "SimpleX Chat Relay $i",
    memberProfile = LocalProfile.sampleData.copy(displayName = "SimpleX Chat Relay $i", fullName = "")
  )
}

private val previewSubscriberChannelMembers = listOf(GroupMember.sampleData.copy(groupMemberId = 2, memberRole = GroupMemberRole.Owner)) + previewChannelRelayMembers

val previewBanMember = GroupMember.sampleData.copy(groupMemberId = 2, activeConn = Connection.sampleData.copy(peerChatVRange = VersionRange(1, LINK_NOTICE_VERSION)))

val previewPreviousVersionMembers = listOf(4L, 5L).map { previewBanMember.copy(groupMemberId = it, activeConn = Connection.sampleData.copy(peerChatVRange = VersionRange(1, LINK_NOTICE_VERSION - 1))) }

private fun previewGroupChat(groupInfo: GroupInfo) = Chat(remoteHostId = null, chatInfo = ChatInfo.Group(groupInfo, groupChatScope = null), chatItems = listOf())

@Preview
@Composable
fun PreviewDeleteGroupDialog() = AlertPreview { deleteGroupDialog(previewGroupChat(previewOwnerGroupInfo), previewOwnerGroupInfo, ChatModel) }

@Preview
@Composable
fun PreviewDeleteGroupKeepConversationDialog() = AlertPreview { keepGroupConversationDialog(null, previewOwnerGroupInfo, generalGetString(MR.strings.delete_group_question), text = null, close = null) }

@Preview
@Composable
fun PreviewDeleteChannelDialog() = AlertPreview { deleteGroupDialog(previewGroupChat(previewChannelInfo), previewChannelInfo, ChatModel) }

@Preview
@Composable
fun PreviewDeleteChannelKeepConversationDialog() = AlertPreview { keepGroupConversationDialog(null, previewChannelInfo, generalGetString(MR.strings.delete_channel_question), text = null, close = null) }

@Preview
@Composable
fun PreviewDeleteBusinessChatDialog() = AlertPreview { deleteGroupDialog(previewGroupChat(previewBusinessChatInfo), previewBusinessChatInfo, ChatModel) }

@Preview
@Composable
fun PreviewDeleteBusinessChatKeepConversationDialog() {
  val canConnectAgain = formatWithBoldName(generalGetString(MR.strings.contact_will_be_notified_can_connect_again), previewBusinessChatInfo.displayName)
  AlertPreview { keepGroupConversationDialog(null, previewBusinessChatInfo, generalGetString(MR.strings.delete_chat_question), canConnectAgain, close = null) }
}

@Preview
@Composable
fun PreviewDeleteAndBanCustomerDialog() = AlertPreview { deleteAndBanCustomerDialog(previewGroupChat(previewBusinessChatInfo), previewBusinessChatInfo) }

@Preview
@Composable
fun PreviewCantBanCustomerAlert() = AlertPreview { showCantBanCustomerAlert(previewBusinessChatInfo) }

@Preview
@Composable
fun PreviewRemoveMembersPreviousVersion() = AlertPreview { removeMembersAlert(null, previewOwnerGroupInfo, (listOf(previewBanMember) + previewPreviousVersionMembers).map { it.copy(blockedByAdmin = true) }) }

@Composable
private fun MemberMenuPreview(groupInfo: GroupInfo, member: GroupMember) {
  val showMenu = remember { mutableStateOf(true) }
  SimpleXTheme {
    Column(Modifier.fillMaxSize()) {
      Box(Modifier.padding(horizontal = DEFAULT_PADDING), contentAlignment = Alignment.CenterStart) {
        DropDownMenuForMember(null, member, groupInfo, remember { mutableStateOf(null) }, showMenu)
        MemberRow(member)
      }
    }
  }
}

@Preview
@Composable
fun PreviewMemberMenuOwner() {
  MemberMenuPreview(previewOwnerGroupInfo, previewBanMember)
}

@Preview
@Composable
fun PreviewBannedMemberMenuOwner() {
  MemberMenuPreview(previewOwnerGroupInfo, previewBanMember.copy(blockedByAdmin = true))
}

@Preview
@Composable
fun PreviewMemberMenuMember() {
  MemberMenuPreview(GroupInfo.sampleData, previewBanMember)
}
