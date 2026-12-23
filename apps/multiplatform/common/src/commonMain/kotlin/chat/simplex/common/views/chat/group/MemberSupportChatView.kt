package chat.simplex.common.views.chat.group

import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chatlist.*
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource

@Composable
private fun MemberSupportChatView(
  chatInfo: ChatInfo,
  memberSupportChatsCtx: ChatModel.ChatsContext,
  staleChatId: State<String?>,
  scrollToItemId: MutableState<Long?>
) {
  KeyChangeEffect(chatModel.chatId.value) {
    ModalManager.end.closeModals()
  }
  if (appPlatform.isAndroid) {
    DisposableEffect(Unit) {
      onDispose {
        val chat = chatModel.chats.value.firstOrNull { ch -> ch.id == chatInfo.id }
        if (
          memberSupportChatsCtx.isUserSupportChat
          && chat?.chatInfo?.groupInfo_?.membership?.memberPending == true
        ) {
          withBGApi {
            chatModel.chatId.value = null
          }
        }
      }
    }
  }
  ChatView(memberSupportChatsCtx, staleChatId, scrollToItemId, onComposed = {})
}

@Composable
fun MemberSupportChatAppBar(
  chatsCtx: ChatModel.ChatsContext,
  rhId: Long?,
  chat: Chat,
  scopeMember_: GroupMember?,
  scrollToItemId: MutableState<Long?>,
  close: () -> Unit,
  onSearchValueChanged: (String) -> Unit
) {
  val oneHandUI = remember { ChatController.appPrefs.oneHandUI.state }
  val chatBottomBar = remember { ChatController.appPrefs.chatBottomBar.state }
  val showSearch = rememberSaveable { mutableStateOf(false) }
  val onBackClicked = {
    if (!showSearch.value) {
      close()
    } else {
      onSearchValueChanged("")
      showSearch.value = false
    }
  }
  BackHandler(onBack = onBackClicked)
  if (chat.chatInfo is ChatInfo.Group && scopeMember_ != null) {
    val groupInfo = chat.chatInfo.groupInfo
    DefaultAppBar(
      navigationButton = { NavigationButtonBack(onBackClicked) },
      title = { MemberSupportChatToolbarTitle(scopeMember_) },
      onTitleClick = {
        val connStats = mutableStateOf<ConnectionStats?>(null)
        val connectionCode = mutableStateOf<String?>(null)
        val codeUpgrade = mutableStateOf(false)
        val connectionLoaded = mutableStateOf(false)
        ModalManager.end.showModalCloseable(showClose = true, cardScreen = true) { closeCurrent ->
          GroupMemberInfoView(rhId, groupInfo, scopeMember_, scrollToItemId, connStats, connectionCode, codeUpgrade, connectionLoaded, chatModel, openedFromSupportChat = true, close = closeCurrent) {
            closeCurrent()
            close()
          }
        }
        withBGApi {
          val r = chatModel.controller.apiGroupMemberInfo(rhId, groupInfo.groupId, scopeMember_.groupMemberId)
          val stats = r?.second
          val (code, upgrade) = if ((scopeMember_.memberActive || (groupInfo.useRelays && scopeMember_.memberCurrent)) && scopeMember_.memberRole != GroupMemberRole.Relay) {
            val memCode = chatModel.controller.apiGetGroupMemberCode(rhId, groupInfo.apiId, scopeMember_.groupMemberId)
            memCode?.second to (memCode?.third ?: false)
          } else {
            null to false
          }
          connStats.value = stats
          connectionCode.value = code
          codeUpgrade.value = upgrade
          connectionLoaded.value = true
        }
      },
      onTop = !oneHandUI.value || !chatBottomBar.value,
      showSearch = showSearch.value,
      onSearchValueChanged = onSearchValueChanged,
      buttons = {
        IconButton({ showSearch.value = true }) {
          Icon(painterResource(MR.images.ic_search), stringResource(MR.strings.search_verb), tint = MaterialTheme.colors.primary)
        }
      }
    )
  } else {
    DefaultAppBar(
      navigationButton = { NavigationButtonBack(onBackClicked) },
      fixedTitleText = stringResource(MR.strings.support_chat),
      onTitleClick = null,
      onTop = !oneHandUI.value || !chatBottomBar.value,
      showSearch = showSearch.value,
      onSearchValueChanged = onSearchValueChanged,
      buttons = {
        IconButton({ showSearch.value = true }) {
          Icon(painterResource(MR.images.ic_search), stringResource(MR.strings.search_verb), tint = MaterialTheme.colors.primary)
        }
      }
    )
  }
  ItemsReload(chatsCtx)
}

@Composable
fun MemberSupportChatToolbarTitle(member: GroupMember, imageSize: Dp = 33.dp, imageBox: Dp = 40.dp, iconColor: Color = MaterialTheme.colors.secondaryVariant.mixWith(MaterialTheme.colors.onBackground, 0.97f)) {
  Row(
    horizontalArrangement = Arrangement.Center,
    verticalAlignment = Alignment.CenterVertically
  ) {
    MemberProfileImage(size = imageSize * fontSizeSqrtMultiplier, member, iconColor, modifier = Modifier.centeredIn(imageBox * fontSizeSqrtMultiplier))
    Column(
      Modifier.padding(start = 8.dp),
      horizontalAlignment = Alignment.CenterHorizontally
    ) {
      Row(verticalAlignment = Alignment.CenterVertically) {
        if (member.verified) {
          MemberVerifiedShield()
        }
        NameWithBadge(
          member.displayName, member.nameBadge, fontWeight = FontWeight.SemiBold,
          maxLines = 1, overflow = TextOverflow.Ellipsis
        )
      }
      if (member.fullName != "" && member.fullName != member.displayName && member.localAlias.isEmpty()) {
        Text(
          member.fullName,
          maxLines = 1, overflow = TextOverflow.Ellipsis
        )
      }
    }
  }
}

suspend fun showMemberSupportChatView(staleChatId: State<String?>, scrollToItemId: MutableState<Long?>, chatInfo: ChatInfo, scopeInfo: GroupChatScopeInfo) {
  val memberSupportChatsCtx = ChatModel.ChatsContext(secondaryContextFilter = SecondaryContextFilter.GroupChatScopeContext(scopeInfo))
  openChat(secondaryChatsCtx = memberSupportChatsCtx, chatModel.remoteHostId(), chatInfo)
  ModalManager.end.showCustomModal(true, id = ModalViewId.SECONDARY_CHAT) { close ->
    ModalView({}, showAppBar = false) {
      if (chatInfo is ChatInfo.Group && chatInfo.groupChatScope != null) {
        MemberSupportChatView(chatInfo, memberSupportChatsCtx, staleChatId, scrollToItemId)
      } else {
        LaunchedEffect(Unit) {
          close()
        }
      }
    }
  }
}
