package chat.simplex.common.views.chat.item

import SectionItemView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.*
import androidx.compose.foundation.interaction.*
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.clip
import androidx.compose.ui.draw.drawWithCache
import androidx.compose.ui.geometry.*
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.drawscope.clipPath
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.graphics.vector.ImageVector
import androidx.compose.ui.platform.*
import androidx.compose.ui.text.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatModel.controller
import chat.simplex.common.model.ChatModel.currentUser
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chatlist.openChat
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource
import dev.icerock.moko.resources.StringResource
import kotlinx.datetime.Instant
import kotlin.math.*

// TODO refactor so that FramedItemView can show all CIContent items if they're deleted (see Swift code)

private val msgRectMaxRadius = 18.dp
private val msgClusterMinRadius = 4.dp
private val msgBubbleMaxRadius = msgRectMaxRadius * 1.2f
val msgTailWidthDp = 9.dp
private val msgTailMinHeightDp = msgTailWidthDp * 1.254f // ~56deg
private val msgTailMaxHeightDp = msgTailWidthDp * 1.732f // 60deg

val chatEventStyle = SpanStyle(fontSize = 12.sp, fontWeight = FontWeight.Light, color = CurrentColors.value.colors.secondary)

fun chatEventText(ci: ChatItem, isChannel: Boolean = false, ts: AnnotatedString): AnnotatedString =
  chatEventText(ci.content.text(isChannel), ts)

fun chatEventText(eventText: String, ts: AnnotatedString): AnnotatedString =
  buildAnnotatedString {
    withStyle(chatEventStyle) { append(eventText); append(ts) }
  }

data class ChatItemReactionMenuItem (
  val name: String,
  val image: String?,
  val onClick: (() -> Unit)?,
  val icon: ImageResource = MR.images.ic_account_circle_filled
)

private val REACTION_SPACING = 4.dp
private val REACTION_PADDING = 0.dp

// Spec: spec/client/chat-view.md#ChatItemView
@Composable
fun ChatItemView(
  chatsCtx: ChatModel.ChatsContext,
  rhId: Long?,
  chat: Chat,
  cItem: ChatItem,
  composeState: MutableState<ComposeState>,
  imageProvider: (() -> ImageGalleryProvider)? = null,
  useLinkPreviews: Boolean,
  linkMode: SimplexLinkMode,
  revealed: State<Boolean>,
  highlighted: State<Boolean>,
  hoveredItemId: MutableState<Long?>,
  range: State<IntRange?>,
  selectedChatItems: MutableState<Set<Long>?>,
  searchIsNotBlank: State<Boolean>,
  fillMaxWidth: Boolean = true,
  selectChatItem: () -> Unit,
  deleteMessage: (Long, CIDeleteMode) -> Unit,
  deleteMessages: (List<Long>) -> Unit,
  archiveReports: (List<Long>, Boolean) -> Unit,
  receiveFile: (Long) -> Unit,
  cancelFile: (Long) -> Unit,
  joinGroup: (Long, () -> Unit) -> Unit,
  acceptCall: (Contact) -> Unit,
  scrollToItem: (Long) -> Unit,
  scrollToItemId: MutableState<Long?>,
  scrollToQuotedItemFromItem: (Long) -> Unit,
  acceptFeature: (Contact, ChatFeature, Int?) -> Unit,
  openDirectChat: (Long) -> Unit,
  forwardItem: (ChatInfo, ChatItem) -> Unit,
  updateContactStats: (Contact) -> Unit,
  updateMemberStats: (GroupInfo, GroupMember) -> Unit,
  syncContactConnection: (Contact) -> Unit,
  syncMemberConnection: (GroupInfo, GroupMember) -> Unit,
  findModelChat: (String) -> Chat?,
  findModelMember: (String) -> GroupMember?,
  setReaction: (ChatInfo, ChatItem, Boolean, MsgReaction) -> Unit,
  showItemDetails: (ChatInfo, ChatItem) -> Unit,
  reveal: (Boolean) -> Unit,
  showMemberInfo: (GroupInfo, GroupMember) -> Unit,
  showChatInfo: () -> Unit,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  itemSeparation: ItemSeparation,
  preview: Boolean = false,
  swipeOffset: Float = 0f,
  bubbleInteractionSource: MutableInteractionSource = remember { MutableInteractionSource() },
  bottomSeparated: Boolean = true,
) {
  val cInfo = chat.chatInfo
  val uriHandler = LocalUriHandler.current
  val sent = cItem.chatDir.sent
  val layout = LocalChatLayout.current
  val alignEnd = sent && layout != ChatLayoutMode.Terminal
  val alignment = if (alignEnd) Alignment.CenterEnd else Alignment.CenterStart
  val showMenu = remember { mutableStateOf(false) }
  val fullDeleteAllowed = remember(cInfo) { cInfo.featureEnabled(ChatFeature.FullDelete) }
  val onLinkLongClick = { _: String -> showMenu.value = true }
  val live = remember { derivedStateOf { composeState.value.liveMessage != null } }.value

  Box(
    modifier = (if (fillMaxWidth) Modifier.fillMaxWidth() else Modifier),
    contentAlignment = alignment,
  ) {
    val info = cItem.meta.itemStatus.statusInto ?: cItem.meta.msgVerified?.sigMissingInfo
    val onClick = if (info != null) {
      {
        AlertManager.shared.showAlertMsg(
          title = info.first,
          text = info.second,
        )
      }
    } else { {} }

    @Composable
    fun ChatItemReactions() {
      Row(verticalAlignment = Alignment.CenterVertically, modifier = Modifier.chatItemOffset(cItem, itemSeparation.largeGap, inverted = true, revealed = true).padding(start = if (layout == ChatLayoutMode.Terminal) CHAT_ITEM_TEXT_PADDING - REACTION_SPACING - REACTION_PADDING else 0.dp)) {
        cItem.reactions.forEach { r ->
          val showReactionMenu = remember { mutableStateOf(false) }
          val reactionMenuItems = remember { mutableStateOf(emptyList<ChatItemReactionMenuItem>()) }
          val interactionSource = remember { MutableInteractionSource() }
          val enterInteraction = remember { HoverInteraction.Enter() }
          KeyChangeEffect(highlighted.value) {
            if (highlighted.value) {
              interactionSource.emit(enterInteraction)
            } else {
              interactionSource.emit(HoverInteraction.Exit(enterInteraction))
            }
          }

          val reactionBackground = if (r.userReacted) surfaceContainerColor() else surfaceContainerHighColor()
          var modifier = Modifier
            .padding(horizontal = REACTION_SPACING, vertical = 2.dp)
            .height(26.dp)
            .clip(CircleShape)
            .background(reactionBackground)
            .border(1.dp, MaterialTheme.colors.surface, CircleShape)
          if (cInfo.featureEnabled(ChatFeature.Reactions)) {
            fun showReactionsMenu() {
              when (cInfo) {
                is ChatInfo.Group -> {
                  withBGApi {
                    try {
                      val members = controller.apiGetReactionMembers(rhId, cInfo.groupInfo.groupId, cItem.id, r.reaction)
                      if (members != null) {
                        showReactionMenu.value = true
                        reactionMenuItems.value = members.map {
                          val enabled = cInfo.groupInfo.membership.groupMemberId != it.groupMember.groupMemberId
                          val click = if (enabled) ({ showMemberInfo(cInfo.groupInfo, it.groupMember) }) else null
                          ChatItemReactionMenuItem(it.groupMember.displayName, it.groupMember.image, click, peerTypeIcon(it.groupMember.memberProfile.peerType))
                        }
                      }
                    } catch (e: Exception) {
                      Log.d(TAG, "chatItemView ChatItemReactions onLongClick: unexpected exception: ${e.stackTraceToString()}")
                    }
                  }
                }
                is ChatInfo.Direct -> {
                  showReactionMenu.value = true
                  val reactions = mutableListOf<ChatItemReactionMenuItem>()

                  if (!r.userReacted || r.totalReacted > 1) {
                    val contact = cInfo.contact
                    reactions.add(ChatItemReactionMenuItem(contact.displayName, contact.image, showChatInfo, contact.chatIconName))
                  }

                  if (r.userReacted) {
                    reactions.add(ChatItemReactionMenuItem(generalGetString(MR.strings.sender_you_pronoun), currentUser.value?.image, null))
                  }
                  reactionMenuItems.value = reactions
                }
                else -> {}
              }
            }
            modifier = modifier
              .combinedClickable(
                onClick = {
                  if (cItem.allowAddReaction || r.userReacted) {
                    setReaction(cInfo, cItem, !r.userReacted, r.reaction)
                  }
                },
                onLongClick = {
                  showReactionsMenu()
                },
                interactionSource = interactionSource,
                indication = LocalIndication.current
              )
              .onRightClick { showReactionsMenu() }
          }
          Row(modifier.padding(horizontal = 7.dp, vertical = REACTION_PADDING), verticalAlignment = Alignment.CenterVertically) {
            ReactionIcon(r.reaction.text, fontSize = 17.sp)
            DefaultDropdownMenu(showMenu = showReactionMenu) {
              reactionMenuItems.value.forEach { m ->
                ItemAction(
                  text = m.name,
                  trailing = { ProfileImage(37.dp, m.image, m.icon, modifier = Modifier.centeredIn(44.dp)) },
                  onClick = {
                    val click = m.onClick
                    if (click != null) {
                      click()
                      showReactionMenu.value = false
                    }
                  },
                  lineLimit = 1,
                  color = if (m.onClick == null) MaterialTheme.colors.secondary else MaterialTheme.colors.onSurface
                )
              }
            }
            if (r.totalReacted > 1) {
              Spacer(Modifier.width(4.dp))
              Text(
                "${r.totalReacted}",
                fontSize = 12.sp,
                lineHeight = 12.sp,
                fontWeight = FontWeight.Medium,
                color = if (r.userReacted) MaterialTheme.colors.onSurface else onSurfaceVariantColor(),
              )
            }
          }
        }
      }
    }

    @Composable
    fun GoToItemInnerButton(alignStart: Boolean, icon: ImageResource, iconSize: Dp = 22.dp, parentActivated: State<Boolean>, onClick: () -> Unit) {
      val buttonInteractionSource = remember { MutableInteractionSource() }
      val buttonHovered = buttonInteractionSource.collectIsHoveredAsState()
      val buttonPressed = buttonInteractionSource.collectIsPressedAsState()
      val buttonActivated = remember { derivedStateOf { buttonHovered.value || buttonPressed.value } }

      val fullyVisible = parentActivated.value || buttonActivated.value || hoveredItemId.value == cItem.id
      val mixAlpha = 0.6f
      val mixedBackgroundColor = if (fullyVisible) {
        if (MaterialTheme.colors.isLight) {
          MaterialTheme.colors.secondary.mixWith(Color.White, mixAlpha)
        } else {
          MaterialTheme.colors.secondary.mixWith(Color.Black, mixAlpha)
        }
      } else {
        Color.Unspecified
      }
      val iconTint = if (fullyVisible) {
        Color.White
      } else {
        if (MaterialTheme.colors.isLight) {
          MaterialTheme.colors.secondary.mixWith(Color.White, mixAlpha)
        } else {
          MaterialTheme.colors.secondary.mixWith(Color.Black, mixAlpha)
        }
      }

      IconButton(
        onClick,
        Modifier
          .padding(start = if (alignStart) 0.dp else DEFAULT_PADDING_HALF + 3.dp, end = if (alignStart) DEFAULT_PADDING_HALF + 3.dp else 0.dp)
          .then(if (fullyVisible) Modifier.background(mixedBackgroundColor, CircleShape) else Modifier)
          .size(22.dp),
        interactionSource = buttonInteractionSource
      ) {
        Icon(painterResource(icon), null, Modifier.size(iconSize), tint = iconTint)
      }
    }

    // improvement could be to track "forwarded from" scope and open it
    @Composable
    fun GoToItemButton(alignStart: Boolean, parentActivated: State<Boolean>) {
      val chatTypeApiIdMsgId = cItem.meta.itemForwarded?.chatTypeApiIdMsgId
      if (searchIsNotBlank.value) {
        GoToItemInnerButton(alignStart, MR.images.ic_search, 17.dp, parentActivated) {
          withBGApi {
            openChat(secondaryChatsCtx = null, rhId, cInfo.chatType, cInfo.apiId, cItem.id)
            closeReportsIfNeeded()
          }
        }
      } else if (chatTypeApiIdMsgId != null) {
        GoToItemInnerButton(alignStart, MR.images.ic_arrow_forward, 22.dp, parentActivated) {
          val (chatType, apiId, msgId) = chatTypeApiIdMsgId
          withBGApi {
            openChat(secondaryChatsCtx = null, rhId, chatType, apiId, msgId)
            closeReportsIfNeeded()
          }
        }
      }
    }

    Column(horizontalAlignment = if (alignEnd) Alignment.End else Alignment.Start) {
      val canReply = (cItem.content is CIContent.SndMsgContent || cItem.content is CIContent.RcvMsgContent) &&
          cInfo !is ChatInfo.Local && !cItem.isReport && !cItem.meta.isLive && cItem.meta.itemDeleted == null
      Box {
        Row(verticalAlignment = Alignment.CenterVertically) {
        val bubbleHovered = bubbleInteractionSource.collectIsHoveredAsState()
        val markedDeleted = cItem.meta.itemDeleted != null && (!revealed.value || cItem.isDeletedContent)
        if (alignEnd) {
          GoToItemButton(true, bubbleHovered)
        }
        Column(Modifier.weight(1f, fill = false)) {
          val enterInteraction = remember { HoverInteraction.Enter() }
          LaunchedEffect(highlighted.value, hoveredItemId.value) {
            if ((highlighted.value && layout != ChatLayoutMode.Terminal) || hoveredItemId.value == cItem.id) {
              bubbleInteractionSource.emit(enterInteraction)
            } else {
              bubbleInteractionSource.emit(HoverInteraction.Exit(enterInteraction))
            }
          }
          Column(
            Modifier
              .then(if (layout == ChatLayoutMode.Terminal) Modifier else Modifier.clipChatItem(cItem, itemSeparation.largeGap, revealed.value, topSeparated = itemSeparation.largeGap, bottomSeparated = bottomSeparated))
              .hoverable(bubbleInteractionSource)
              .combinedClickable(
                onLongClick = { showMenu.value = true },
                onClick = {
                  if (appPlatform.isAndroid && (searchIsNotBlank.value || cItem.meta.itemForwarded?.chatTypeApiIdMsgId != null)) {
                    hoveredItemId.value = if (hoveredItemId.value == cItem.id) null else cItem.id
                  }
                  onClick()
                }, interactionSource = bubbleInteractionSource, indication = if (layout == ChatLayoutMode.Terminal) null else LocalIndication.current)
              .onRightClick { showMenu.value = true },
          ) {
            @Composable
            fun framedItemView() {
              val voice = cItem.content.msgContent as? MsgContent.MCVoice
              FramedItemView(chatsCtx, chat, cItem, uriHandler, imageProvider, linkMode = linkMode, showViaProxy = showViaProxy, showMenu, showTimestamp = showTimestamp, tailVisible = itemSeparation.largeGap, topSeparated = itemSeparation.largeGap, bottomSeparated = bottomSeparated, receiveFile, onLinkLongClick, scrollToItem, scrollToItemId, scrollToQuotedItemFromItem, endButton = if (layout == ChatLayoutMode.Terminal && !searchIsNotBlank.value && cItem.meta.itemForwarded?.chatTypeApiIdMsgId != null) { { GoToItemButton(false, bubbleHovered) } } else null, voicePlayback = voice?.let { rememberVoicePlayback(cItem.file, it.duration) })
            }

            fun deleteMessageQuestionText(): String {
              return if (!sent || fullDeleteAllowed || cInfo is ChatInfo.Local) {
                generalGetString(MR.strings.delete_message_cannot_be_undone_warning)
              } else {
                generalGetString(MR.strings.delete_message_mark_deleted_warning)
              }
            }

            @Composable
            fun MsgReactionsMenu() {
              val rs = MsgReaction.supported.mapNotNull { r ->
                if (null == cItem.reactions.find { it.userReacted && it.reaction.text == r.text }) {
                  r
                } else {
                  null
                }
              }
              if (rs.isNotEmpty()) {
                Row(
                  modifier = Modifier
                    .padding(horizontal = 8.dp, vertical = 8.dp)
                    .width(320.dp)
                    .height(56.dp)
                    .clip(RoundedCornerShape(30.dp))
                    .background(surfaceContainerHighColor())
                    .horizontalScroll(rememberScrollState())
                    .padding(horizontal = 4.dp),
                  horizontalArrangement = Arrangement.SpaceEvenly,
                  verticalAlignment = Alignment.CenterVertically
                ) {
                  rs.forEach() { r ->
                    Box(
                      Modifier.size(36.dp, 48.dp).clip(CircleShape).clickable {
                        setReaction(cInfo, cItem, true, r)
                        showMenu.value = false
                      },
                      contentAlignment = Alignment.Center
                    ) {
                      ReactionIcon(r.text, 26.sp)
                    }
                  }
                }
              }
            }

            @Composable
            fun DeleteItemMenu() {
              DefaultDropdownMenu(showMenu) {
                DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                if (cItem.canBeDeletedForSelf) {
                  Divider()
                  SelectItemAction(showMenu, selectChatItem)
                }
              }
            }

            @Composable
            fun FullScreenItemAction() {
              val ctx = LocalItemContext.current
              if (ctx.longText?.value == true) {
                ItemAction(stringResource(MR.strings.full_screen_view), painterResource(MR.images.ic_article), onClick = {
                  showFullMessage(chatsCtx, chat, cItem, ctx.editCommandMsg)
                  showMenu.value = false
                })
              }
            }

            @Composable
            fun MsgContentItemDropdownMenu() {
              val saveFileLauncher = rememberSaveFileLauncher(ciFile = cItem.file)
              when {
                // cItem.id check is a special case for live message chat item which has negative ID while not sent yet
                cItem.isReport && cItem.meta.itemDeleted == null && cInfo is ChatInfo.Group -> {
                  DefaultDropdownMenu(showMenu) {
                    if (cItem.chatDir !is CIDirection.GroupSnd && cInfo.groupInfo.membership.memberRole >= GroupMemberRole.Moderator) {
                      ArchiveReportItemAction(cItem.id, cInfo.groupInfo.membership.memberActive, showMenu, archiveReports)
                    }
                    FullScreenItemAction()
                    DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages, buttonText = stringResource(MR.strings.delete_report))
                    Divider()
                    SelectItemAction(showMenu, selectChatItem)
                  }
                }
                cItem.content.msgContent != null && cItem.id >= 0 && !cItem.isReport -> {
                  DefaultDropdownMenu(showMenu) {
                    if (cInfo.featureEnabled(ChatFeature.Reactions) && cItem.allowAddReaction) {
                      MsgReactionsMenu()
                    }
                    if (cItem.meta.itemDeleted == null && !live && !cItem.localNote && cInfo.sendMsgEnabled) {
                      ItemAction(stringResource(MR.strings.reply_verb), painterResource(MR.images.ic_reply), onClick = {
                        if (composeState.value.editing) {
                          composeState.value = ComposeState(contextItem = ComposeContextItem.QuotedItem(cItem), useLinkPreviews = useLinkPreviews)
                        } else {
                          composeState.value = composeState.value.copy(contextItem = ComposeContextItem.QuotedItem(cItem))
                        }
                        showMenu.value = false
                      })
                    }
                    val clipboard = LocalClipboardManager.current
                    val cachedRemoteReqs = remember { CIFile.cachedRemoteFileRequests }
                    val copyAndShareAllowed = when {
                      cItem.content.text.isNotEmpty() -> true
                      cItem.file?.forwardingAllowed() == true -> true
                      else -> false
                    }

                    if (copyAndShareAllowed) {
                      ItemAction(stringResource(MR.strings.share_verb), painterResource(MR.images.ic_share), onClick = {
                        var fileSource = getLoadedFileSource(cItem.file)
                        val shareIfExists = {
                          when (val f = fileSource) {
                            null -> clipboard.shareText(cItem.content.text)
                            else -> shareFile(cItem.text, f)
                          }
                          showMenu.value = false
                        }
                        if (chatModel.connectedToRemote() && fileSource == null) {
                          withLongRunningApi(slow = 600_000) {
                            cItem.file?.loadRemoteFile(true)
                            fileSource = getLoadedFileSource(cItem.file)
                            shareIfExists()
                          }
                        } else shareIfExists()
                      })
                    }
                    if (copyAndShareAllowed) {
                      ItemAction(stringResource(MR.strings.copy_verb), painterResource(MR.images.ic_content_copy), onClick = {
                        copyItemToClipboard(cItem, clipboard)
                        showMenu.value = false
                      })
                    }
                    FullScreenItemAction()
                    if (cItem.file != null && (getLoadedFilePath(cItem.file) != null || (chatModel.connectedToRemote() && cachedRemoteReqs[cItem.file.fileSource] != false && cItem.file.loaded))) {
                      SaveContentItemAction(cItem, saveFileLauncher, showMenu)
                    } else if (cItem.file != null && cItem.file.fileStatus is CIFileStatus.RcvInvitation && fileSizeValid(cItem.file)) {
                      ItemAction(stringResource(MR.strings.download_file), painterResource(MR.images.ic_arrow_downward), onClick = {
                        withBGApi {
                          Log.d(TAG, "ChatItemView downloadFileAction")
                          val user = chatModel.currentUser.value
                          if (user != null) {
                            controller.receiveFile(rhId, user, cItem.file.fileId)
                          }
                        }
                        showMenu.value = false
                      })
                    }
                    if (cItem.meta.editable && cItem.content.msgContent !is MsgContent.MCVoice && !live) {
                      ItemAction(stringResource(MR.strings.edit_verb), painterResource(MR.images.ic_edit_filled), onClick = {
                        composeState.value = ComposeState(editingItem = cItem, useLinkPreviews = useLinkPreviews)
                        showMenu.value = false
                      })
                    }
                    if (cItem.meta.itemDeleted == null &&
                      (cItem.file == null || cItem.file.forwardingAllowed()) &&
                      !cItem.isLiveDummy && !live
                    ) {
                      ItemAction(stringResource(MR.strings.forward_chat_item), painterResource(MR.images.ic_forward), onClick = {
                        forwardItem(cInfo, cItem)
                        showMenu.value = false
                      })
                    }
                    ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                    if (revealed.value) {
                      HideItemAction(revealed, showMenu, reveal)
                    }
                    if (cItem.meta.itemDeleted == null && cItem.file != null && cItem.file.cancelAction != null && !cItem.localNote) {
                      CancelFileItemAction(cItem.file.fileId, showMenu, cancelFile = cancelFile, cancelAction = cItem.file.cancelAction)
                    }
                    if (!(live && cItem.meta.isLive) && !preview) {
                      DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                    }
                    if (cItem.chatDir !is CIDirection.GroupSnd) {
                      val groupInfo = cItem.memberToModerate(cInfo)?.first
                      if (groupInfo != null) {
                        ModerateItemAction(cItem, questionText = moderateMessageQuestionText(cInfo.featureEnabled(ChatFeature.FullDelete), 1), showMenu, deleteMessage)
                      } else if (cItem.meta.itemDeleted == null && cInfo is ChatInfo.Group && cInfo.groupInfo.groupFeatureEnabled(GroupFeature.Reports) && cInfo.groupInfo.membership.memberRole == GroupMemberRole.Member && !live) {
                        ReportItemAction(cItem, composeState, showMenu)
                      }
                    }
                    if (cItem.canBeDeletedForSelf) {
                      Divider()
                      SelectItemAction(showMenu, selectChatItem)
                    }
                  }
                }
                cItem.meta.itemDeleted != null -> {
                  DefaultDropdownMenu(showMenu) {
                    if (revealed.value) {
                      HideItemAction(revealed, showMenu, reveal)
                    } else if (!cItem.isDeletedContent) {
                      RevealItemAction(revealed, showMenu, reveal)
                    } else if (range.value != null) {
                      ExpandItemAction(revealed, showMenu, reveal)
                    }
                    ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                    DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                    if (cItem.canBeDeletedForSelf) {
                      Divider()
                      SelectItemAction(showMenu, selectChatItem)
                    }
                  }
                }
                cItem.isDeletedContent -> {
                  DefaultDropdownMenu(showMenu) {
                    ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                    DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                    if (cItem.canBeDeletedForSelf) {
                      Divider()
                      SelectItemAction(showMenu, selectChatItem)
                    }
                  }
                }
                cItem.mergeCategory != null && ((range.value?.count() ?: 0) > 1 || revealed.value) -> {
                  DefaultDropdownMenu(showMenu) {
                    if (revealed.value) {
                      ShrinkItemAction(revealed, showMenu, reveal)
                    } else {
                      ExpandItemAction(revealed, showMenu, reveal)
                    }
                    DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                    if (cItem.canBeDeletedForSelf) {
                      Divider()
                      SelectItemAction(showMenu, selectChatItem)
                    }
                  }
                }
                else -> {
                  DefaultDropdownMenu(showMenu) {
                    DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                    if (selectedChatItems.value == null) {
                      Divider()
                      SelectItemAction(showMenu, selectChatItem)
                    }
                  }
                }
              }
            }

            @Composable
            fun MarkedDeletedItemDropdownMenu() {
              DefaultDropdownMenu(showMenu) {
                if (!cItem.isDeletedContent) {
                  RevealItemAction(revealed, showMenu, reveal)
                }
                ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                if (cItem.canBeDeletedForSelf) {
                  Divider()
                  SelectItemAction(showMenu, selectChatItem)
                }
              }
            }

            @Composable
            fun ContentItem() {
              val mc = cItem.content.msgContent
              if (!cItem.hasQuoteOrHeader(layout) && !cItem.meta.isLive) {
                if (mc is MsgContent.MCText && isShortEmoji(cItem.content.text)) {
                  EmojiItemView(cItem, cInfo.timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
                } else if (mc is MsgContent.MCVoice && cItem.content.text.isEmpty()) {
                  CIVoiceView(mc.duration, cItem.file, cItem.meta.itemEdited, cItem.chatDir.sent, hasText = false, cItem, cInfo.timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp, longClick = { onLinkLongClick("") }, receiveFile = receiveFile)
                } else {
                  framedItemView()
                }
              } else {
                framedItemView()
              }
              MsgContentItemDropdownMenu()
            }

            @Composable fun LegacyDeletedItem() {
              DeletedItemView(cItem, cInfo.timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
              DefaultDropdownMenu(showMenu) {
                ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = deleteMessageQuestionText(), deleteMessage, deleteMessages)
                if (cItem.canBeDeletedForSelf) {
                  Divider()
                  SelectItemAction(showMenu, selectChatItem)
                }
              }
            }

            @Composable fun CallItem(status: CICallStatus, duration: Int) {
              CompositionLocalProvider(LocalBubbleLayout provides false) {
                CICallItemView(cInfo, cItem, status, duration, showTimestamp = showTimestamp, acceptCall, cInfo.timedMessagesTTL)
              }
              DeleteItemMenu()
            }

            fun mergedGroupEventText(chatItem: ChatItem, reversedChatItems: List<ChatItem>): String? {
              val (count, ns) = chatModel.getConnectedMemberNames(chatItem, reversedChatItems)
              val members = when {
                ns.size == 1 -> String.format(generalGetString(MR.strings.rcv_group_event_1_member_connected), ns[0])
                ns.size == 2 -> String.format(generalGetString(MR.strings.rcv_group_event_2_members_connected), ns[0], ns[1])
                ns.size == 3 -> String.format(generalGetString(MR.strings.rcv_group_event_3_members_connected), ns[0], ns[1], ns[2])
                ns.size > 3 -> String.format(generalGetString(MR.strings.rcv_group_event_n_members_connected), ns[0], ns[1], ns.size - 2)
                else -> ""
              }
              return if (count <= 1) {
                null
              } else if (ns.isEmpty()) {
                generalGetString(if (cInfo.isChannel) MR.strings.rcv_channel_events_count else MR.strings.rcv_group_events_count).format(count)
              } else if (count > ns.size) {
                members + " " + generalGetString(MR.strings.rcv_group_and_other_events).format(count - ns.size)
              } else {
                members
              }
            }

            fun eventItemViewText(reversedChatItems: List<ChatItem>, ts: AnnotatedString): AnnotatedString {
              val memberDisplayName = cItem.memberDisplayName
              val t = mergedGroupEventText(cItem, reversedChatItems)
              return if (!revealed.value && t != null) {
                chatEventText(t, ts)
              } else if (memberDisplayName != null) {
                buildAnnotatedString {
                  withStyle(chatEventStyle) { append(memberDisplayName) }
                  append(" ")
                }.plus(chatEventText(cItem, cInfo.isChannel, ts))
              } else {
                chatEventText(cItem, cInfo.isChannel, ts)
              }
            }

            @Composable fun EventItemView() {
              val reversedChatItems = chatsCtx.chatItems.value.asReversed()
              ChatEventWithMeta(cItem) { separator, ts ->
                CIEventView(eventItemViewText(reversedChatItems, separator + ts))
              }
            }

            @Composable fun PendingReviewEventItemView() {
              Text(
                buildAnnotatedString {
                  withStyle(chatEventStyle.copy(fontWeight = FontWeight.Bold)) { append(cItem.content.text(cInfo.isChannel)) }
                },
                Modifier.padding(chatEventPadding()),
                style = chatEventTextStyle()
              )
            }

            @Composable
            fun DeletedItem() {
              MarkedDeletedItemView(chatsCtx, cItem, cInfo, cInfo.timedMessagesTTL, revealed, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
              DefaultDropdownMenu(showMenu) {
                if (revealed.value) {
                  HideItemAction(revealed, showMenu, reveal)
                } else if (!cItem.isDeletedContent) {
                  RevealItemAction(revealed, showMenu, reveal)
                } else if (range.value != null) {
                  ExpandItemAction(revealed, showMenu, reveal)
                }
                ItemInfoAction(cInfo, cItem, showItemDetails, showMenu)
                DeleteItemAction(chatsCtx, cInfo, cItem, revealed, showMenu, questionText = generalGetString(MR.strings.delete_message_cannot_be_undone_warning), deleteMessage, deleteMessages)
                if (cItem.canBeDeletedForSelf) {
                  Divider()
                  SelectItemAction(showMenu, selectChatItem)
                }
              }
            }

            @Composable
            fun e2eeInfoText(sId: StringResource) {
              Text(
                buildAnnotatedString {
                  withStyle(chatEventStyle) { append(annotatedStringResource(sId)) }
                },
                Modifier.padding(chatEventPadding()),
                style = chatEventTextStyle()
              )
            }

            @Composable
            fun DirectE2EEInfoText(e2EEInfo: E2EEInfo) {
              e2eeInfoText(when (e2EEInfo.pqEnabled) {
                true -> MR.strings.e2ee_info_pq
                false -> MR.strings.e2ee_info_no_pq
                null -> MR.strings.e2ee_info_e2ee
              })
            }

            @Composable
            fun GroupE2EEInfoText(e2EEInfo: E2EEInfo) {
              e2eeInfoText(if (e2EEInfo.public == true) MR.strings.e2ee_info_no_e2ee else MR.strings.e2ee_info_no_pq)
            }

            if (markedDeleted) {
              MarkedDeletedItemView(chatsCtx, cItem, cInfo, cInfo.timedMessagesTTL, revealed, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
              MarkedDeletedItemDropdownMenu()
            } else {
              when (val c = cItem.content) {
                is CIContent.SndMsgContent -> ContentItem()
                is CIContent.RcvMsgContent -> ContentItem()
                is CIContent.SndDeleted -> LegacyDeletedItem()
                is CIContent.RcvDeleted -> LegacyDeletedItem()
                is CIContent.SndCall -> CallItem(c.status, c.duration)
                is CIContent.RcvCall -> CallItem(c.status, c.duration)
                is CIContent.RcvIntegrityError -> {
                  IntegrityErrorItemView(c.msgError, cItem, showTimestamp, cInfo.timedMessagesTTL)
                  DeleteItemMenu()
                }
                is CIContent.RcvMsgErrorContent -> {
                  RcvMsgErrorItemView(c.rcvMsgError, cItem, showTimestamp, cInfo.timedMessagesTTL)
                }
                is CIContent.RcvDecryptionError -> {
                  CIRcvDecryptionError(c.msgDecryptError, c.msgCount, cInfo, cItem, updateContactStats = updateContactStats, updateMemberStats = updateMemberStats, syncContactConnection = syncContactConnection, syncMemberConnection = syncMemberConnection, findModelChat = findModelChat, findModelMember = findModelMember)
                  DeleteItemMenu()
                }
                is CIContent.RcvGroupInvitation -> {
                  CIGroupInvitationView(cItem, c.groupInvitation, c.memberRole, joinGroup = joinGroup, chatIncognito = cInfo.incognito, groupChat = cInfo is ChatInfo.Group, showTimestamp = showTimestamp, timedMessagesTTL = cInfo.timedMessagesTTL)
                  DeleteItemMenu()
                }
                is CIContent.SndGroupInvitation -> {
                  CIGroupInvitationView(cItem, c.groupInvitation, c.memberRole, joinGroup = joinGroup, chatIncognito = cInfo.incognito, groupChat = cInfo is ChatInfo.Group, showTimestamp = showTimestamp, timedMessagesTTL = cInfo.timedMessagesTTL)
                  DeleteItemMenu()
                }
                is CIContent.RcvDirectEventContent -> {
                  EventItemView()
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvGroupEventContent -> {
                  when (c.rcvGroupEvent) {
                    is RcvGroupEvent.MemberCreatedContact -> CIMemberCreatedContactView(cItem, openDirectChat)
                    is RcvGroupEvent.NewMemberPendingReview -> PendingReviewEventItemView()
                    else -> EventItemView()
                  }
                  MsgContentItemDropdownMenu()
                }
                is CIContent.SndGroupEventContent -> {
                  when (c.sndGroupEvent) {
                    is SndGroupEvent.UserPendingReview -> PendingReviewEventItemView()
                    else -> EventItemView()
                  }
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvConnEventContent -> {
                  EventItemView()
                  MsgContentItemDropdownMenu()
                }
                is CIContent.SndConnEventContent -> {
                  EventItemView()
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvChatFeature -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.feature, c.enabled.iconColor, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.SndChatFeature -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.feature, c.enabled.iconColor, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvChatPreference -> {
                  val ct = if (cInfo is ChatInfo.Direct) cInfo.contact else null
                  CIFeaturePreferenceView(cItem, ct, c.feature, c.allowed, acceptFeature)
                  DeleteItemMenu()
                }
                is CIContent.SndChatPreference -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.feature, MaterialTheme.colors.secondary, icon = c.feature.icon, revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvGroupFeature -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.groupFeature, c.preference.enabled(c.memberRole_, (cInfo as? ChatInfo.Group)?.groupInfo?.membership).iconColor, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.SndGroupFeature -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.groupFeature, c.preference.enabled(c.memberRole_, (cInfo as? ChatInfo.Group)?.groupInfo?.membership).iconColor, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvChatFeatureRejected -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.feature, MaterialTheme.colors.error, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.RcvGroupFeatureRejected -> {
                  CIChatFeatureView(chatsCtx, cInfo, cItem, c.groupFeature, MaterialTheme.colors.error, revealed = revealed, showMenu = showMenu)
                  MsgContentItemDropdownMenu()
                }
                is CIContent.SndModerated -> DeletedItem()
                is CIContent.RcvModerated -> DeletedItem()
                is CIContent.RcvBlocked -> DeletedItem()
                is CIContent.SndDirectE2EEInfo -> DirectE2EEInfoText(c.e2eeInfo)
                is CIContent.RcvDirectE2EEInfo -> DirectE2EEInfoText(c.e2eeInfo)
                is CIContent.SndGroupE2EEInfo -> GroupE2EEInfoText(c.e2eeInfo)
                is CIContent.RcvGroupE2EEInfo -> GroupE2EEInfoText(c.e2eeInfo)
                is CIContent.ChatBanner -> Spacer(modifier = Modifier.size(0.dp))
                is CIContent.InvalidJSON -> {
                  CIInvalidJSONView(c.json)
                  DeleteItemMenu()
                }
              }
            }
          }
        }
        if (!alignEnd && (layout != ChatLayoutMode.Terminal || searchIsNotBlank.value || markedDeleted)) {
          GoToItemButton(false, bubbleHovered)
        }
        }
        if (canReply && swipeOffset < 0) {
          Icon(
            painterResource(MR.images.ic_reply),
            contentDescription = null,
            modifier = Modifier.align(Alignment.CenterEnd).offset(x = 26.dp).size(18.dp).alpha(minOf(1f, -swipeOffset / 30f)),
            tint = MaterialTheme.colors.secondary
          )
        }
      }
      if (cItem.content.msgContent != null && (cItem.meta.itemDeleted == null || revealed.value) && cItem.reactions.isNotEmpty()) {
        ChatItemReactions()
      }
    }
  }
}

fun ChatItem.hasQuoteOrHeader(layout: ChatLayoutMode): Boolean =
  quotedItem != null || meta.itemForwarded != null || meta.itemDeleted != null || isReport || (layout != ChatLayoutMode.Terminal && meta.isLive)

@Composable
expect fun ReactionIcon(text: String, fontSize: TextUnit = TextUnit.Unspecified)

@Composable
expect fun SaveContentItemAction(cItem: ChatItem, saveFileLauncher: FileChooserLauncher, showMenu: MutableState<Boolean>)

@Composable
fun CancelFileItemAction(
  fileId: Long,
  showMenu: MutableState<Boolean>,
  cancelFile: (Long) -> Unit,
  cancelAction: CancelAction
) {
  ItemAction(
    stringResource(cancelAction.uiActionId),
    painterResource(MR.images.ic_close),
    onClick = {
      showMenu.value = false
      cancelFileAlertDialog(fileId, cancelFile = cancelFile, cancelAction = cancelAction)
    },
    color = MaterialTheme.colors.error
  )
}

@Composable
fun ItemInfoAction(
  cInfo: ChatInfo,
  cItem: ChatItem,
  showItemDetails: (ChatInfo, ChatItem) -> Unit,
  showMenu: MutableState<Boolean>
) {
  ItemAction(
    stringResource(MR.strings.info_menu),
    painterResource(MR.images.ic_info),
    onClick = {
      showItemDetails(cInfo, cItem)
      showMenu.value = false
    }
  )
}


@Composable
fun DeleteItemAction(
  chatsCtx: ChatModel.ChatsContext,
  cInfo: ChatInfo,
  cItem: ChatItem,
  revealed: State<Boolean>,
  showMenu: MutableState<Boolean>,
  questionText: String,
  deleteMessage: (Long, CIDeleteMode) -> Unit,
  deleteMessages: (List<Long>) -> Unit,
  buttonText: String = stringResource(MR.strings.delete_verb),
) {
  ItemAction(
    buttonText,
    painterResource(MR.images.ic_delete),
    onClick = {
      showMenu.value = false
      if (!revealed.value) {
        val reversedChatItems = chatsCtx.chatItems.value.asReversed()
        val currIndex = chatModel.getChatItemIndexOrNull(cItem, reversedChatItems)
        val ciCategory = cItem.mergeCategory
        if (currIndex != null && ciCategory != null) {
          val (prevHidden, _) = chatModel.getPrevShownChatItem(currIndex, ciCategory, reversedChatItems)
          val range = chatViewItemsRange(currIndex, prevHidden)
          if (range != null) {
            val itemIds: ArrayList<Long> = arrayListOf()
            for (i in range) {
              itemIds.add(reversedChatItems[i].id)
            }
            deleteMessagesAlertDialog(
              itemIds,
              generalGetString(MR.strings.delete_messages_cannot_be_undone_warning),
              forAll = false,
              deleteMessages = { ids, _ -> deleteMessages(ids) }
            )
          } else {
            deleteMessageAlertDialog(cItem, questionText, cInfo, deleteMessage = deleteMessage)
          }
        } else {
          deleteMessageAlertDialog(cItem, questionText, cInfo, deleteMessage = deleteMessage)
        }
      } else {
        deleteMessageAlertDialog(cItem, questionText, cInfo, deleteMessage = deleteMessage)
      }
    },
    color = MaterialTheme.colors.error
  )
}

@Composable
fun ModerateItemAction(
  cItem: ChatItem,
  questionText: String,
  showMenu: MutableState<Boolean>,
  deleteMessage: (Long, CIDeleteMode) -> Unit
) {
  ItemAction(
    stringResource(MR.strings.moderate_verb),
    painterResource(MR.images.ic_flag),
    onClick = {
      showMenu.value = false
      moderateMessageAlertDialog(cItem, questionText, deleteMessage = deleteMessage)
    },
    color = MaterialTheme.colors.error
  )
}

@Composable
fun SelectItemAction(
  showMenu: MutableState<Boolean>,
  selectItem: () -> Unit,
) {
  ItemAction(
    stringResource(MR.strings.select_verb),
    painterResource(MR.images.ic_check_circle),
    onClick = {
      showMenu.value = false
      selectItem()
    }
  )
}

@Composable
private fun RevealItemAction(revealed: State<Boolean>, showMenu: MutableState<Boolean>, reveal: (Boolean) -> Unit) {
  ItemAction(
    stringResource(MR.strings.reveal_verb),
    painterResource(MR.images.ic_visibility),
    onClick = {
      reveal(true)
      showMenu.value = false
    }
  )
}

@Composable
private fun HideItemAction(revealed: State<Boolean>, showMenu: MutableState<Boolean>, reveal: (Boolean) -> Unit) {
  ItemAction(
    stringResource(MR.strings.hide_verb),
    painterResource(MR.images.ic_visibility_off),
    onClick = {
      reveal(false)
      showMenu.value = false
    }
  )
}

@Composable
private fun ExpandItemAction(revealed: State<Boolean>, showMenu: MutableState<Boolean>, reveal: (Boolean) -> Unit) {
  ItemAction(
    stringResource(MR.strings.expand_verb),
    painterResource(MR.images.ic_expand_all),
    onClick = {
      reveal(true)
      showMenu.value = false
    },
  )
}

@Composable
private fun ShrinkItemAction(revealed: State<Boolean>, showMenu: MutableState<Boolean>, reveal: (Boolean) -> Unit) {
  ItemAction(
    stringResource(MR.strings.hide_verb),
    painterResource(MR.images.ic_collapse_all),
    onClick = {
      reveal(false)
      showMenu.value = false
    },
  )
}

@Composable
private fun ReportItemAction(
  cItem: ChatItem,
  composeState: MutableState<ComposeState>,
  showMenu: MutableState<Boolean>,
) {
  ItemAction(
    stringResource(MR.strings.report_verb),
    painterResource(MR.images.ic_flag),
    onClick = {
      AlertManager.shared.showAlertDialogButtons(
        title = generalGetString(MR.strings.report_reason_alert_title),
        buttons = {
          ReportReason.supportedReasons.forEach { reason ->
            SectionItemView({
              if (composeState.value.editing) {
                composeState.value = ComposeState(
                  contextItem = ComposeContextItem.ReportedItem(cItem, reason),
                  useLinkPreviews = false,
                  preview = ComposePreview.NoPreview,
                )
              } else {
                composeState.value = composeState.value.copy(
                  contextItem = ComposeContextItem.ReportedItem(cItem, reason),
                  useLinkPreviews = false,
                  preview = ComposePreview.NoPreview,
                )
              }
              AlertManager.shared.hideAlert()
            }) {
              Text(reason.text, Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.error)
            }
          }
          SectionItemView({
            AlertManager.shared.hideAlert()
          }) {
            Text(stringResource(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
          }
        }
      )
      showMenu.value = false
    },
    color = MaterialTheme.colors.error
  )
}

@Composable
private fun ArchiveReportItemAction(id: Long, allowForAll: Boolean, showMenu: MutableState<Boolean>, archiveReports: (List<Long>, Boolean) -> Unit) {
  ItemAction(
    stringResource(MR.strings.archive_report),
    painterResource(MR.images.ic_inventory_2),
    onClick = {
      showArchiveReportsAlert(listOf(id), allowForAll, archiveReports)
      showMenu.value = false
    }
  )
}

fun showArchiveReportsAlert(ids: List<Long>, allowForAll: Boolean, archiveReports: (List<Long>, Boolean) -> Unit) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = if (ids.size == 1) {
      generalGetString(MR.strings.report_archive_alert_title)
    } else {
      generalGetString(MR.strings.report_archive_alert_title_nth).format(ids.size)
    },
    text = null,
    buttons = {
      // Archive for me
      SectionItemView({
        AlertManager.shared.hideAlert()
        archiveReports(ids, false)
      }) {
        Text(
          generalGetString(MR.strings.report_archive_for_me),
          Modifier.fillMaxWidth(),
          textAlign = TextAlign.Center,
          color = MaterialTheme.colors.error
        )
      }
      if (allowForAll) {
        // Archive for all moderators
        SectionItemView({
          AlertManager.shared.hideAlert()
          archiveReports(ids, true)
        }) {
          Text(
            stringResource(MR.strings.report_archive_for_all_moderators),
            Modifier.fillMaxWidth(),
            textAlign = TextAlign.Center,
            color = MaterialTheme.colors.error
          )
        }
      }
    }
  )
}

@Composable
fun ItemAction(text: String, icon: Painter, color: Color = Color.Unspecified, onClick: () -> Unit) {
  val finalColor = if (color == Color.Unspecified) {
    MaterialTheme.colors.onSurface
  } else color
  DropdownMenuItem(onClick, contentPadding = PaddingValues(horizontal = 16.dp)) {
    Row(verticalAlignment = Alignment.CenterVertically) {
      Icon(icon, null, Modifier.size(24.dp), tint = finalColor)
      Spacer(Modifier.width(16.dp))
      Text(
        text,
        modifier = Modifier
          .fillMaxWidth()
          .weight(1F),
        color = finalColor,
        style = MaterialTheme.typography.body1,
        maxLines = 1,
        overflow = TextOverflow.Ellipsis
      )
    }
  }
}

@Composable
fun ItemAction(text: String, icon: ImageBitmap, textColor: Color = Color.Unspecified, iconColor: Color = Color.Unspecified, onClick: () -> Unit) {
  val finalColor = if (textColor == Color.Unspecified) {
    MaterialTheme.colors.onSurface
  } else textColor
  DropdownMenuItem(onClick, contentPadding = PaddingValues(horizontal = 16.dp)) {
    Row(verticalAlignment = Alignment.CenterVertically) {
      if (iconColor == Color.Unspecified) {
        Image(icon, null, Modifier.size(24.dp))
      } else {
        Icon(icon, null, Modifier.size(24.dp), tint = iconColor)
      }
      Spacer(Modifier.width(16.dp))
      Text(
        text,
        modifier = Modifier
          .fillMaxWidth()
          .weight(1F),
        color = finalColor,
        style = MaterialTheme.typography.body1,
        maxLines = 1,
        overflow = TextOverflow.Ellipsis
      )
    }
  }
}

@Composable
fun ItemAction(
  text: String,
  trailing: @Composable () -> Unit,
  color: Color = Color.Unspecified,
  onClick: () -> Unit,
  lineLimit: Int = Int.MAX_VALUE
) {
  val finalColor = if (color == Color.Unspecified) {
    MaterialTheme.colors.onSurface
  } else color
  DropdownMenuItem(onClick, contentPadding = PaddingValues(horizontal = 16.dp)) {
    Row(verticalAlignment = Alignment.CenterVertically) {
      Text(
        text,
        modifier = Modifier
          .fillMaxWidth()
          .weight(1F)
          .padding(end = 15.dp),
        color = finalColor,
        style = MaterialTheme.typography.body1,
        maxLines = lineLimit,
        overflow = TextOverflow.Ellipsis
      )
      trailing()
    }
  }
}

@Composable
fun ItemAction(text: String, icon: ImageVector, onClick: () -> Unit, color: Color = Color.Unspecified) {
  val finalColor = if (color == Color.Unspecified) {
    MaterialTheme.colors.onSurface
  } else color
  DropdownMenuItem(onClick, contentPadding = PaddingValues(horizontal = 16.dp)) {
    Row(verticalAlignment = Alignment.CenterVertically) {
      Icon(icon, null, Modifier.size(24.dp), tint = finalColor)
      Spacer(Modifier.width(16.dp))
      Text(
        text,
        modifier = Modifier
          .fillMaxWidth()
          .weight(1F),
        color = finalColor,
        style = MaterialTheme.typography.body1,
        maxLines = 1,
        overflow = TextOverflow.Ellipsis
      )
    }
  }
}

@Composable
fun ItemAction(text: String, color: Color = Color.Unspecified, onClick: () -> Unit) {
  val finalColor = if (color == Color.Unspecified) {
    MaterialTheme.colors.onSurface
  } else color
  DropdownMenuItem(onClick, contentPadding = PaddingValues(horizontal = 16.dp)) {
    Text(
      text,
      modifier = Modifier
        .fillMaxWidth()
        .weight(1F),
      color = finalColor,
      style = MaterialTheme.typography.body1,
      maxLines = 1,
      overflow = TextOverflow.Ellipsis
    )
  }
}

@Composable
fun chatItemTailEnabled(): Boolean = remember { appPreferences.chatItemTail.state }.value && LocalChatLayout.current != ChatLayoutMode.Terminal

@Composable
fun chatItemTailRendered(chatItem: ChatItem, tailVisible: Boolean, revealed: Boolean): Boolean =
  shapeStyle(chatItem, chatItemTailEnabled(), tailVisible, revealed).let { it is ShapeStyle.Bubble && it.tailVisible }

@Composable
fun Modifier.chatItemOffset(cItem: ChatItem, tailVisible: Boolean, inverted: Boolean = false, revealed: Boolean): Modifier {
  val offset = if (chatItemTailRendered(cItem, tailVisible, revealed)) {
    if (cItem.chatDir.sent) msgTailWidthDp else -msgTailWidthDp
  } else 0.dp

  return this.offset(x = if (inverted) (-1f * offset) else offset)
}

@Composable
fun Modifier.clipChatItem(chatItem: ChatItem? = null, tailVisible: Boolean = false, revealed: Boolean = false, topSeparated: Boolean = true, bottomSeparated: Boolean = true): Modifier {
  val chatItemRoundness = remember { appPreferences.chatItemRoundness.state }
  val style = shapeStyle(chatItem, chatItemTailEnabled(), tailVisible, revealed)
  val cornerRoundness = chatItemRoundness.value.coerceIn(0f, 1f)

  return when (style) {
    is ShapeStyle.Bubble -> {
      // Modifier.clip of the bubble GenericShape mis-hit-tests its path on very tall
      // items, dropping long-press on the lower part of the bubble (issue #6991). Clip
      // in the draw pass instead — drawing is clipped identically (the press ripple
      // included), with no effect on hit-test.
      val shape = if (style.tailVisible) {
        chatItemShape(cornerRoundness, LocalDensity.current, true, chatItem?.chatDir?.sent == true)
      } else {
        bubbleClusterShape(cornerRoundness, topSeparated, bottomSeparated, chatItem?.chatDir?.sent == true)
      }
      this.drawWithCache {
        val path = Path().apply {
          addOutline(shape.createOutline(size, layoutDirection, this@drawWithCache))
        }
        onDrawWithContent {
          clipPath(path) { this@onDrawWithContent.drawContent() }
        }
      }
    }
    // RoundRect hit-tests correctly — no bug here, keep the antialiased Modifier.clip.
    is ShapeStyle.RoundRect -> this.clip(RoundedCornerShape(style.radius * cornerRoundness))
  }
}

private fun bubbleClusterShape(roundness: Float, topSeparated: Boolean, bottomSeparated: Boolean, sent: Boolean): Shape {
  val big = msgRectMaxRadius * roundness
  val small = msgClusterMinRadius * roundness
  val topStart = if (topSeparated) big else if (sent) big else small
  val topEnd = if (topSeparated) big else if (sent) small else big
  val bottomEnd = if (bottomSeparated) big else if (sent) small else big
  val bottomStart = if (bottomSeparated) big else if (sent) big else small
  return RoundedCornerShape(topStart = topStart, topEnd = topEnd, bottomEnd = bottomEnd, bottomStart = bottomStart)
}

@Composable
fun terminalCardShape(): Shape = RoundedCornerShape(msgRectMaxRadius * remember { appPreferences.chatItemRoundness.state }.value.coerceIn(0f, 1f))

private fun chatItemShape(roundness: Float, density: Density, tailVisible: Boolean, sent: Boolean = false): GenericShape = GenericShape { size, _ ->
  val (msgTailWidth, msgBubbleMaxRadius) = with(density) { Pair(msgTailWidthDp.toPx(), msgBubbleMaxRadius.toPx()) }
  val width = size.width
  val height = size.height
  val rxMax = min(msgBubbleMaxRadius, width / 2)
  val ryMax = min(msgBubbleMaxRadius, height / 2)
  val rx = roundness * rxMax
  val ry = roundness * ryMax
  val tailHeight = with(density) {
    min(
      msgTailMinHeightDp.toPx() + roundness * (msgTailMaxHeightDp.toPx() - msgTailMinHeightDp.toPx()),
      height / 2
    )
  }
  moveTo(rx, 0f)
  lineTo(width - rx, 0f) // Top Line
  if (roundness > 0) {
    quadraticBezierTo(width, 0f, width, ry) // Top-right corner
  }
  if (height > 2 * ry) {
    lineTo(width, height - ry) // Right side
  }
  if (roundness > 0) {
    quadraticBezierTo(width, height, width - rx, height) // Bottom-right corner
  }
  if (tailVisible) {
    lineTo(0f, height) // Bottom line
    if (roundness > 0) {
      val d = tailHeight - msgTailWidth * msgTailWidth / tailHeight
      val controlPoint = Offset(msgTailWidth, height - tailHeight + d * sqrt(roundness))
      quadraticBezierTo(controlPoint.x, controlPoint.y, msgTailWidth, height - tailHeight)
    } else {
      lineTo(msgTailWidth, height - tailHeight)
    }

    if (height > ry + tailHeight) {
      lineTo(msgTailWidth, ry)
    }
  } else {
    lineTo(rx, height) // Bottom line
    if (roundness > 0) {
      quadraticBezierTo(0f, height, 0f, height - ry) // Bottom-left corner
    }
    if (height > 2 * ry) {
      lineTo(0f, ry) // Left side
    }
  }
  if (roundness > 0) {
    val bubbleInitialX = if (tailVisible) msgTailWidth else 0f
    quadraticBezierTo(bubbleInitialX, 0f, bubbleInitialX + rx, 0f) // Top-left corner
  }

  if (sent) {
    val matrix = Matrix()
    matrix.scale(-1f, 1f)
    this.transform(matrix)
    this.translate(Offset(size.width, 0f))
  }
}

sealed class ShapeStyle {
  data class Bubble(val tailVisible: Boolean, val startPadding: Boolean) : ShapeStyle()
  data class RoundRect(val radius: Dp) : ShapeStyle()
}

val shapeStyle: (chatItem: ChatItem?, tailEnabled: Boolean, tailVisible: Boolean, revealed: Boolean) -> ShapeStyle =
  if (appPlatform.isDesktop || (platform.androidApiLevel ?: 0) > 27) ::shapeStyleWithTail
  else { _, _, _, _ -> ShapeStyle.RoundRect(msgRectMaxRadius) }

fun shapeStyleWithTail(chatItem: ChatItem? = null, tailEnabled: Boolean, tailVisible: Boolean, revealed: Boolean): ShapeStyle {
  if (chatItem == null) {
    return ShapeStyle.RoundRect(msgRectMaxRadius)
  }

  when (chatItem.content) {
    is CIContent.SndMsgContent,
    is CIContent.RcvMsgContent,
    is CIContent.RcvDecryptionError,
    is CIContent.RcvMsgErrorContent,
    is CIContent.SndDeleted,
    is CIContent.RcvDeleted,
    is CIContent.RcvIntegrityError,
    is CIContent.SndModerated,
    is CIContent.RcvModerated,
    is CIContent.RcvBlocked,
    is CIContent.InvalidJSON -> {
      if (chatItem.meta.itemDeleted != null && (!revealed || chatItem.isDeletedContent)) {
        return ShapeStyle.RoundRect(msgRectMaxRadius)
      }

      val tail = when (val content = chatItem.content.msgContent) {
        is MsgContent.MCImage,
        is MsgContent.MCVideo,
        is MsgContent.MCVoice -> {
          if (content.text.isEmpty()) {
            false
          } else {
            tailVisible
          }
        }
        is MsgContent.MCText -> {
          if (isShortEmoji(content.text)) {
            false
          } else {
            tailVisible
          }
        }
        null -> false
        else -> tailVisible
      }
      return if (tailEnabled) {
        ShapeStyle.Bubble(tail, !chatItem.chatDir.sent)
      } else {
        ShapeStyle.Bubble(false, !chatItem.chatDir.sent)
      }
    }

    is CIContent.RcvGroupInvitation,
    is CIContent.SndGroupInvitation -> return ShapeStyle.RoundRect(msgRectMaxRadius)
    else -> return ShapeStyle.RoundRect(8.dp)
  }
}

private fun closeReportsIfNeeded() {
  if (appPlatform.isAndroid && ModalManager.end.isLastModalOpen(ModalViewId.SECONDARY_CHAT)) {
    ModalManager.end.closeModals()
  }
}

fun cancelFileAlertDialog(fileId: Long, cancelFile: (Long) -> Unit, cancelAction: CancelAction) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(cancelAction.alert.titleId),
    text = generalGetString(cancelAction.alert.messageId),
    confirmText = generalGetString(cancelAction.alert.confirmId),
    destructive = true,
    onConfirm = {
      cancelFile(fileId)
    }
  )
}

fun deleteMessageAlertDialog(chatItem: ChatItem, questionText: String, chatInfo: ChatInfo, deleteMessage: (Long, CIDeleteMode) -> Unit) {
  val canDeleteForEveryone = chatItem.meta.deletable && !chatItem.localNote && !chatItem.isReport
  val editorial = publicGroupEditor(chatInfo)
  AlertManager.shared.showAlertDialogButtons(
    title = generalGetString(MR.strings.delete_message__question),
    text = questionText,
    buttons = {
      Row(
        Modifier
          .fillMaxWidth()
          .padding(horizontal = 8.dp, vertical = 2.dp),
        horizontalArrangement = Arrangement.Center,
      ) {
        if (editorial) {
          TextButton(onClick = {
            deleteMessage(chatItem.id, CIDeleteMode.cidmHistory)
            AlertManager.shared.hideAlert()
          }) { Text(stringResource(MR.strings.from_history), color = MaterialTheme.colors.error) }
        } else {
          TextButton(onClick = {
            deleteMessage(chatItem.id, CIDeleteMode.cidmInternal)
            AlertManager.shared.hideAlert()
          }) { Text(stringResource(MR.strings.for_me_only), color = MaterialTheme.colors.error) }
        }
        if (canDeleteForEveryone) {
          Spacer(Modifier.padding(horizontal = 4.dp))
          TextButton(onClick = {
            deleteMessage(chatItem.id, CIDeleteMode.cidmBroadcast)
            AlertManager.shared.hideAlert()
          }) { Text(stringResource(MR.strings.for_everybody), color = MaterialTheme.colors.error) }
        }
      }
    }
  )
}

fun deleteMessagesAlertDialog(itemIds: List<Long>, questionText: String, forAll: Boolean, editorial: Boolean = false, deleteMessages: (List<Long>, Boolean) -> Unit) {
  AlertManager.shared.showAlertDialogButtons(
    title = generalGetString(MR.strings.delete_messages__question).format(itemIds.size),
    text = questionText,
    buttons = {
      Row(
        Modifier
          .fillMaxWidth()
          .padding(horizontal = 8.dp, vertical = 2.dp),
        horizontalArrangement = Arrangement.Center,
      ) {
        TextButton(onClick = {
          deleteMessages(itemIds, false)
          AlertManager.shared.hideAlert()
        }) { Text(stringResource(if (editorial) MR.strings.from_history else MR.strings.for_me_only), color = MaterialTheme.colors.error) }

        if (forAll) {
          TextButton(onClick = {
            deleteMessages(itemIds, true)
            AlertManager.shared.hideAlert()
          }) { Text(stringResource(MR.strings.for_everybody), color = MaterialTheme.colors.error) }
        }
      }
    }
  )
}

fun moderateMessageQuestionText(fullDeleteAllowed: Boolean, count: Int): String {
  return if (fullDeleteAllowed) {
    generalGetString(if (count == 1) MR.strings.moderate_message_will_be_deleted_warning else MR.strings.moderate_messages_will_be_deleted_warning)
  } else {
    generalGetString(if (count == 1) MR.strings.moderate_message_will_be_marked_warning else MR.strings.moderate_messages_will_be_marked_warning)
  }
}

fun moderateMessageAlertDialog(chatItem: ChatItem, questionText: String, deleteMessage: (Long, CIDeleteMode) -> Unit) {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.delete_member_message__question),
    text = questionText,
    confirmText = generalGetString(MR.strings.delete_verb),
    destructive = true,
    onConfirm = {
      deleteMessage(chatItem.id, CIDeleteMode.cidmBroadcast)
    }
  )
}

fun moderateMessagesAlertDialog(itemIds: List<Long>, questionText: String, deleteMessages: (List<Long>) -> Unit) {
  AlertManager.shared.showAlertDialog(
    title = if (itemIds.size == 1) generalGetString(MR.strings.delete_member_message__question) else generalGetString(MR.strings.delete_members_messages__question).format(itemIds.size),
    text = questionText,
    confirmText = generalGetString(MR.strings.delete_verb),
    destructive = true,
    onConfirm = { deleteMessages(itemIds) }
  )
}

expect fun copyItemToClipboard(cItem: ChatItem, clipboard: ClipboardManager)

val previewDate = Instant.fromEpochSeconds(1_736_936_100)

fun previewDated(chatItem: ChatItem): ChatItem =
  chatItem.copy(meta = chatItem.meta.copy(itemTs = previewDate, createdAt = previewDate, updatedAt = previewDate))

@Composable
fun BubblePreview(content: @Composable () -> Unit) {
  CompositionLocalProvider(LocalBubbleLayout provides (LocalChatLayout.current != ChatLayoutMode.Terminal), content = content)
}

@Preview
@Composable
fun PreviewChatItemView(
  chatItem: ChatItem = ChatItem.getSampleData(1, CIDirection.DirectSnd(), previewDate, "hello"),
  showTimestamp: Boolean = true,
  chat: Chat = Chat.sampleData
) = BubblePreview {
  ChatItemView(
    chatsCtx = ChatModel.ChatsContext(secondaryContextFilter = null),
    rhId = null,
    chat,
    chatItem,
    useLinkPreviews = true,
    linkMode = SimplexLinkMode.DESCRIPTION,
    composeState = remember { mutableStateOf(ComposeState(useLinkPreviews = true)) },
    revealed = remember { mutableStateOf(false) },
    highlighted = remember { mutableStateOf(false) },
    hoveredItemId = remember { mutableStateOf(null) },
    range = remember { mutableStateOf(0..1) },
    selectedChatItems = remember { mutableStateOf(setOf()) },
    searchIsNotBlank = remember { mutableStateOf(false) },
    selectChatItem = {},
    deleteMessage = { _, _ -> },
    deleteMessages = { _ -> },
    archiveReports = { _, _ -> },
    receiveFile = { _ -> },
    cancelFile = {},
    joinGroup = { _, _ -> },
    acceptCall = { _ -> },
    scrollToItem = {},
    scrollToItemId = remember { mutableStateOf(null) },
    scrollToQuotedItemFromItem = {},
    acceptFeature = { _, _, _ -> },
    openDirectChat = { _ -> },
    forwardItem = { _, _ -> },
    updateContactStats = { },
    updateMemberStats = { _, _ -> },
    syncContactConnection = { },
    syncMemberConnection = { _, _ -> },
    findModelChat = { null },
    findModelMember = { null },
    setReaction = { _, _, _, _ -> },
    showItemDetails = { _, _ -> },
    reveal = {},
    showMemberInfo = { _, _ ->},
    showChatInfo = {},
    showViaProxy = false,
    showTimestamp = showTimestamp,
    preview = true,
    itemSeparation = ItemSeparation(timestamp = true, largeGap = true, null)
  )
}

@Preview
@Composable
fun PreviewChatItemViewEmptyLines() = PreviewChatItemView(
  ChatItem.getSampleData(1, CIDirection.DirectSnd(), previewDate, "### Gaps\n\none empty line above\n\n\ntwo empty lines above\n\n### After one empty line\n- list entry\n\n- after one empty line\n\n").copy(
    formattedText = listOf(
      FormattedText("### ", Format.Markup(BlockToken.HeadingMark(3))),
      FormattedText("Gaps"),
      FormattedText("\n\n", Format.Markup(BlockToken.ParagraphBreak(2))),
      FormattedText("one empty line above"),
      FormattedText("\n\n\n", Format.Markup(BlockToken.ParagraphBreak(3))),
      FormattedText("two empty lines above"),
      FormattedText("\n\n", Format.Markup(BlockToken.ParagraphBreak(2))),
      FormattedText("### ", Format.Markup(BlockToken.HeadingMark(3))),
      FormattedText("After one empty line"),
      FormattedText("\n", Format.Markup(BlockToken.LineBreak())),
      FormattedText("- ", Format.Markup(BlockToken.ListMark())),
      FormattedText("list entry"),
      FormattedText("\n\n", Format.Markup(BlockToken.ParagraphBreak(2))),
      FormattedText("- ", Format.Markup(BlockToken.ListMark())),
      FormattedText("after one empty line"),
      FormattedText("\n", Format.Markup(BlockToken.LineBreak()))
    ),
    markdownBlocks = listOf(
      MarkdownBlock.Heading(3, SegmentRange(1, 2)),
      MarkdownBlock.Paragraph(SegmentRange(3, 4)),
      MarkdownBlock.Paragraph(SegmentRange(5, 6)),
      MarkdownBlock.Heading(3, SegmentRange(8, 9)),
      MarkdownBlock.ItemList(listOf(ListEntry(content = SegmentRange(11, 12), items = listOf()), ListEntry(content = SegmentRange(14, 15), items = listOf())))
    )
  )
)

@Preview
@Composable
fun PreviewChatItemViewEmptyLinesTerminal() = CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
  PreviewChatItemViewEmptyLines()
}

@Preview
@Composable
fun PreviewChatItemViewHighPriority() = PreviewChatItemViewLayouts(
  listOf(
    ChatItem.getSampleData(1, CIDirection.DirectRcv(), previewDate, "Tests passed: 211", CIStatus.RcvNew(), priority = 1) to true,
    ChatItem.getSampleData(2, CIDirection.DirectRcv(), previewDate, "Build is green", CIStatus.RcvRead(), priority = 1) to true,
    ChatItem.getSampleData(3, CIDirection.DirectRcv(), previewDate, "Starting the release", CIStatus.RcvNew()) to true,
    ChatItem.getSampleData(4, CIDirection.DirectSnd(), previewDate, "Deployed to staging", CIStatus.SndSent(SndCIStatusProgress.Complete), priority = 1) to true,
    ChatItem.getSampleData(5, CIDirection.DirectRcv(), previewDate, "Tests failed: 2", CIStatus.RcvNew(), priority = 1) to false,
    ChatItem.getSampleData(6, CIDirection.DirectRcv(), previewDate, "Fixing them now", CIStatus.RcvNew()) to true
  )
)

@Preview
@Composable
fun PreviewChatItemViewLive() = PreviewChatItemViewLayouts(
  listOf(
    ChatItem.getSampleData(1, CIDirection.DirectRcv(), previewDate, "Checking the build", CIStatus.RcvRead(), itemLive = true) to true,
    ChatItem.getSampleData(2, CIDirection.DirectRcv(), previewDate, "Running the tests", CIStatus.RcvRead(), itemLive = true) to false,
    ChatItem.getSampleData(3, CIDirection.DirectRcv(), previewDate, "Tests started", CIStatus.RcvRead()) to true,
    ChatItem.getSampleData(4, CIDirection.DirectRcv(), previewDate, "The build is green", CIStatus.RcvRead()) to true
  )
)

@Composable
private fun PreviewChatItemViewLayouts(items: List<Pair<ChatItem, Boolean>>) {
  Column {
    listOf("Classic layout" to ChatLayoutMode.Classic, "Terminal layout" to ChatLayoutMode.Terminal).forEach { (title, layout) ->
      Text(title, Modifier.padding(start = 20.dp, top = 8.dp), color = MaterialTheme.colors.secondary, fontSize = 13.sp)
      CompositionLocalProvider(LocalChatLayout provides layout) {
        items.forEach { (item, showTimestamp) -> PreviewChatItemView(item, showTimestamp) }
      }
    }
  }
}

@Preview
@Composable
fun PreviewChatItemViewDeletedContent() = BubblePreview {
  SimpleXTheme {
    ChatItemView(
      chatsCtx = ChatModel.ChatsContext(secondaryContextFilter = null),
      rhId = null,
      Chat.sampleData,
      ChatItem.getDeletedContentSampleData(ts = previewDate),
      useLinkPreviews = true,
      linkMode = SimplexLinkMode.DESCRIPTION,
      composeState = remember { mutableStateOf(ComposeState(useLinkPreviews = true)) },
      revealed = remember { mutableStateOf(false) },
      highlighted = remember { mutableStateOf(false) },
      hoveredItemId = remember { mutableStateOf(null) },
      range = remember { mutableStateOf(0..1) },
      selectedChatItems = remember { mutableStateOf(setOf()) },
      searchIsNotBlank = remember { mutableStateOf(false) },
      selectChatItem = {},
      deleteMessage = { _, _ -> },
      deleteMessages = { _ -> },
      archiveReports = { _, _ -> },
      receiveFile = { _ -> },
      cancelFile = {},
      joinGroup = { _, _ -> },
      acceptCall = { _ -> },
      scrollToItem = {},
      scrollToItemId = remember { mutableStateOf(null) },
      scrollToQuotedItemFromItem = {},
      acceptFeature = { _, _, _ -> },
      openDirectChat = { _ -> },
      forwardItem = { _, _ -> },
      updateContactStats = { },
      updateMemberStats = { _, _ -> },
      syncContactConnection = { },
      syncMemberConnection = { _, _ -> },
      findModelChat = { null },
      findModelMember = { null },
      setReaction = { _, _, _, _ -> },
      showItemDetails = { _, _ -> },
      reveal = {},
      showMemberInfo = { _, _ ->},
      showChatInfo = {},
      showViaProxy = false,
      preview = true,
      showTimestamp = true,
      itemSeparation = ItemSeparation(timestamp = true, largeGap = true, null)
    )
  }
}
