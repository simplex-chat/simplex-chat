package chat.simplex.common.views.chat.group

import SectionBottomSpacer
import SectionItemView
import SectionItemViewLongClickable
import SectionTextFooter
import SectionView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.chat.item.ItemAction
import chat.simplex.common.views.chatlist.setGroupMembers
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource

@Composable
fun ChannelRelaysView(
  rhId: Long?,
  groupInfo: GroupInfo,
  chatModel: ChatModel,
  close: () -> Unit,
  showMemberInfo: (GroupMember, GroupRelay?) -> Unit
) {
  BackHandler(onBack = close)
  val groupRelays = ChannelRelaysModel.groupRelays

  LaunchedEffect(Unit) {
    setGroupMembers(rhId, groupInfo, chatModel)
    if (groupInfo.isOwner) {
      val relays = chatModel.controller.apiGetGroupRelays(rhId, groupInfo.groupId)
      ChannelRelaysModel.set(groupId = groupInfo.groupId, groupRelays = relays)
    }
  }

  ChannelRelaysLayout(
    rhId = rhId,
    groupInfo = groupInfo,
    chatModel = chatModel,
    relayMembers = remember { chatModel.groupMembers }.value
      .filter { it.memberRole == GroupMemberRole.Relay && it.memberStatus != GroupMemberStatus.MemRemoved && it.memberStatus != GroupMemberStatus.MemGroupDeleted },
    groupRelays = groupRelays,
    showMemberInfo = showMemberInfo
  )
}

@Composable
private fun ChannelRelaysLayout(
  rhId: Long?,
  groupInfo: GroupInfo,
  chatModel: ChatModel,
  relayMembers: List<GroupMember>,
  groupRelays: List<GroupRelay>,
  showMemberInfo: (GroupMember, GroupRelay?) -> Unit
) {
  ColumnWithScrollBar {
    AppBarTitle(generalGetString(MR.strings.channel_relays_title))

    if (relayMembers.isEmpty()) {
      SectionView {
        SectionItemView(padding = PaddingValues(horizontal = DEFAULT_PADDING)) {
          Text(
            generalGetString(MR.strings.no_chat_relays),
            color = MaterialTheme.colors.secondary
          )
        }
      }
    } else {
      SectionView {
        relayMembers.forEachIndexed { index, member ->
          if (index > 0) {
            Divider()
          }
          val showMenu = remember { mutableStateOf(false) }
          SectionItemViewLongClickable(
            click = { showMemberInfo(member, groupRelays.firstOrNull { it.groupMemberId == member.groupMemberId }) },
            longClick = { showMenu.value = true },
            minHeight = 54.dp,
            padding = PaddingValues(horizontal = DEFAULT_PADDING)
          ) {
            if (groupInfo.isOwner && member.canBeRemoved(groupInfo)) {
              DefaultDropdownMenu(showMenu) {
                ItemAction(generalGetString(MR.strings.button_remove_relay), painterResource(MR.images.ic_delete), color = MaterialTheme.colors.error, onClick = {
                  removeMemberAlert(rhId, groupInfo, member)
                  showMenu.value = false
                })
              }
            }
            val statusText = if (groupInfo.isOwner) {
              ownerRelayStatusText(member, groupRelays)
            } else {
              subscriberRelayStatusText(member)
            }
            RelayMemberRow(member, statusText)
          }
        }
      }
      SectionTextFooter(generalGetString(MR.strings.chat_relays_forward_messages))
    }
    if (groupInfo.isOwner) {
      SectionView {
        SectionItemView(click = {
          // Backend gate (APIAddGroupRelays) rejects any chatRelayId already in group_relays
          // regardless of relayStatus, so all current rows must be excluded from the add list.
          val existingRelayIds = groupRelays.mapNotNull { it.userChatRelay.chatRelayId }.toSet()
          ModalManager.end.showModalCloseable(showClose = true, cardScreen = true) { close ->
            AddGroupRelayView(
              rhId = rhId,
              groupInfo = groupInfo,
              existingRelayIds = existingRelayIds,
              onRelayAdded = { withBGApi { setGroupMembers(rhId, groupInfo, chatModel) } },
              close = close
            )
          }
        }, padding = PaddingValues(horizontal = DEFAULT_PADDING)) {
          Icon(
            painterResource(MR.images.ic_add),
            contentDescription = null,
            tint = MaterialTheme.colors.primary
          )
          Spacer(Modifier.width(4.dp))
          Text(
            generalGetString(MR.strings.add_relay_button),
            color = MaterialTheme.colors.primary
          )
        }
      }
    }
    SectionBottomSpacer()
  }
}

@Composable
private fun RelayMemberRow(member: GroupMember, statusText: String) {
  Row(
    Modifier.fillMaxWidth(),
    verticalAlignment = Alignment.CenterVertically,
    horizontalArrangement = Arrangement.spacedBy(4.dp)
  ) {
    MemberProfileImage(size = 38.dp, member)
    Spacer(Modifier.width(2.dp))
    Column(Modifier.weight(1f)) {
      Text(
        member.chatViewName,
        maxLines = 1,
        overflow = TextOverflow.Ellipsis,
        color = MaterialTheme.colors.onBackground
      )
      Text(
        statusText,
        maxLines = 1,
        fontSize = 12.sp,
        color = MaterialTheme.colors.secondary
      )
    }
  }
}

private fun subscriberRelayStatusText(member: GroupMember): String {
  return if (member.activeConn?.connDisabled == true) {
    generalGetString(MR.strings.member_info_member_disabled)
  } else if (member.activeConn?.connInactive == true) {
    generalGetString(MR.strings.member_info_member_inactive)
  } else {
    relayConnStatus(member).first
  }
}

private fun ownerRelayStatusText(member: GroupMember, groupRelays: List<GroupRelay>): String {
  val relayStatus = groupRelays.firstOrNull { it.groupMemberId == member.groupMemberId }?.relayStatus
  return if (relayStatus == RelayStatus.Rejected) {
    generalGetString(MR.strings.relay_status_rejected)
  } else if (member.memberStatus in listOf(GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)) {
    relayConnStatus(member).first
  } else if (member.activeConn?.connStatus is ConnStatus.Failed) {
    generalGetString(MR.strings.relay_conn_status_failed)
  } else if (member.activeConn?.connDisabled == true) {
    generalGetString(MR.strings.member_info_member_disabled)
  } else if (member.activeConn?.connInactive == true) {
    generalGetString(MR.strings.member_info_member_inactive)
  } else if (groupRelays.firstOrNull { it.groupMemberId == member.groupMemberId }?.deliverySuspended == true) {
    generalGetString(MR.strings.relay_delivery_suspended)
  } else {
    relayStatus?.text ?: relayConnStatus(member).first
  }
}

fun relayConnStatus(member: GroupMember): Pair<String, Color> {
  when (member.memberStatus) {
    GroupMemberStatus.MemLeft -> return generalGetString(MR.strings.relay_conn_status_removed_by_operator) to Color.Red
    GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted -> return member.memberStatus.text to Color.Red
    else -> {}
  }
  return when (member.activeConn?.connStatus) {
    is ConnStatus.Ready -> generalGetString(MR.strings.relay_conn_status_connected) to Color.Green
    is ConnStatus.Deleted -> generalGetString(MR.strings.relay_conn_status_deleted) to Color.Red
    is ConnStatus.Failed -> generalGetString(MR.strings.relay_conn_status_failed) to Color.Red
    else -> generalGetString(MR.strings.relay_conn_status_connecting) to WarningYellow
  }
}

fun previewOwnerChannelRelays(suspended: Int): List<GroupRelay> = previewChannelRelayMembers.mapIndexed { i, m ->
  GroupRelay(
    groupRelayId = m.groupMemberId,
    groupMemberId = m.groupMemberId,
    userChatRelay = UserChatRelay(chatRelayId = m.groupMemberId, address = "", relayProfile = RelayProfile(m.displayName, ""), domains = listOf("simplex.im"), preset = true, enabled = true, deleted = false),
    relayStatus = RelayStatus.Active,
    relayCap = RelayCapabilities(),
    deliverySuspended = i < suspended
  )
}

@Preview
@Composable
fun PreviewChannelRelaysLayout() {
  SimpleXTheme {
    ModalView(close = {}) {
      ChannelRelaysLayout(null, previewChannelInfo, ChatModel, previewChannelRelayMembers, previewOwnerChannelRelays(suspended = 2), showMemberInfo = { _, _ -> })
    }
  }
}

fun hostFromRelayLink(link: String): String {
  val ft = parseToMarkdown(link)
  if (ft != null) {
    for (f in ft) {
      val format = f.format
      if (format is Format.SimplexLink) {
        val host = format.smpHosts.firstOrNull()
        if (host != null) return host
      }
    }
  }
  return link
}
