package chat.simplex.common.views.chatlist

import SectionItemView
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.text.InlineTextContent
import androidx.compose.foundation.text.appendInlineContent
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.drawOutline
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.platform.LocalDensity
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.text.*
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.*
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.ui.draw.clip
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.style.*
import androidx.compose.ui.unit.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.GroupInfo
import chat.simplex.common.platform.*
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.newchat.planAndConnect
import chat.simplex.common.views.chat.item.*
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource

// Spec: spec/client/chat-list.md#ChatPreviewView
@Composable
fun ChatPreviewView(
  chat: Chat,
  showChatPreviews: Boolean,
  chatModelDraft: ComposeState?,
  chatModelDraftChatId: ChatId?,
  currentUserProfileDisplayName: String?,
  disabled: Boolean,
  linkMode: SimplexLinkMode,
  inProgress: Boolean,
  progressByTimeout: Boolean,
  defaultClickAction: () -> Unit
) {
  val cInfo = chat.chatInfo

  @Composable
  fun inactiveIcon() {
    Icon(
      painterResource(MR.images.ic_cancel_filled),
      stringResource(MR.strings.icon_descr_group_inactive),
      Modifier.size(18.sp.toDp()).background(MaterialTheme.colors.background, CircleShape),
      tint = MaterialTheme.colors.secondary
    )
  }

  @Composable
  fun chatPreviewImageOverlayIcon() {
    when (cInfo) {
      is ChatInfo.Direct ->
        if (!cInfo.contact.active) {
          inactiveIcon()
        }
      is ChatInfo.Group ->
        when (cInfo.groupInfo.membership.memberStatus) {
          GroupMemberStatus.MemRejected -> inactiveIcon()
          GroupMemberStatus.MemLeft -> inactiveIcon()
          GroupMemberStatus.MemRemoved -> inactiveIcon()
          GroupMemberStatus.MemGroupDeleted -> inactiveIcon()
          else -> {}
      }
      else -> {}
    }
  }

  @Composable
  fun chatPreviewTitleText(color: Color = Color.Unspecified) {
    Text(
      cInfo.chatViewName,
      maxLines = 1,
      overflow = TextOverflow.Ellipsis,
      style = MaterialTheme.typography.h3,
      fontWeight = FontWeight.Bold,
      color = color
    )
  }

  @Composable
  fun VerifiedIcon() {
    Icon(painterResource(MR.images.ic_verified_user), null, Modifier.size(19.sp.toDp()).padding(end = 3.sp.toDp(), top = 1.sp.toDp()), tint = MaterialTheme.colors.secondary)
  }

  fun messageDraft(draft: ComposeState, sp20: Dp): Pair<AnnotatedString.Builder.() -> Unit, Map<String, InlineTextContent>> {
    fun attachment(): Pair<ImageResource, String?>? =
      when (draft.preview) {
        is ComposePreview.FilePreview -> MR.images.ic_draft_filled to draft.preview.fileName
        is ComposePreview.MediaPreview -> MR.images.ic_image to null
        is ComposePreview.VoicePreview -> MR.images.ic_play_arrow_filled to durationText(draft.preview.durationMs / 1000)
        else -> null
      }

    val attachment = attachment()
    val inlineContentBuilder: AnnotatedString.Builder.() -> Unit = {
      appendInlineContent(id = "editIcon")
      append(" ")
      if (attachment != null) {
        appendInlineContent(id = "attachmentIcon")
        if (attachment.second != null) {
          append(attachment.second as String)
        }
        append(" ")
      }
    }
    val inlineContent: Map<String, InlineTextContent> = mapOf(
      "editIcon" to InlineTextContent(
        Placeholder(20.sp, 20.sp, PlaceholderVerticalAlign.TextCenter)
      ) {
        Icon(painterResource(MR.images.ic_edit_note), null, Modifier.size(sp20), tint = MaterialTheme.colors.primary)
      },
      "attachmentIcon" to InlineTextContent(
        Placeholder(20.sp, 20.sp, PlaceholderVerticalAlign.TextCenter)
      ) {
        Icon(if (attachment?.first != null) painterResource(attachment.first) else painterResource(MR.images.ic_edit_note), null, Modifier.size(sp20), tint = MaterialTheme.colors.secondary)
      }
    )
    return inlineContentBuilder to inlineContent
  }

  @Composable
  fun chatPreviewTitle() {
    val deleting by remember(disabled, chat.id) { mutableStateOf(chatModel.deletedChats.value.contains(chat.remoteHostId to chat.chatInfo.id)) }
    when (cInfo) {
      is ChatInfo.Direct -> {
        Row(verticalAlignment = Alignment.CenterVertically) {
          if (cInfo.contact.verified) {
            VerifiedIcon()
          }
          val color = if (deleting)
            MaterialTheme.colors.secondary
          else if ((cInfo.contact.nextAcceptContactRequest && cInfo.contact.groupDirectInv?.memberRemoved != true) || cInfo.contact.sendMsgToConnect) {
            MaterialTheme.colors.primary
          } else if (!cInfo.contact.sndReady) {
            MaterialTheme.colors.secondary
          } else {
            Color.Unspecified
          }
          NameWithBadge(
            cInfo.chatViewName,
            cInfo.nameBadge,
            maxLines = 1,
            overflow = TextOverflow.Ellipsis,
            style = MaterialTheme.typography.h3,
            fontWeight = FontWeight.Bold,
            color = color
          )
        }
      }
      is ChatInfo.Group -> {
        val color = if (deleting) {
          MaterialTheme.colors.secondary
        } else {
          when (cInfo.groupInfo.membership.memberStatus) {
            GroupMemberStatus.MemInvited -> if (chat.chatInfo.incognito) Indigo else MaterialTheme.colors.primary
            GroupMemberStatus.MemAccepted, GroupMemberStatus.MemRejected -> MaterialTheme.colors.secondary
            else -> if (cInfo.groupInfo.nextConnectPrepared) MaterialTheme.colors.primary else Color.Unspecified
          }
        }
        chatPreviewTitleText(color = color)
      }
      else -> chatPreviewTitleText()
    }
  }

  @Composable
  fun chatPreviewInfoText(): Pair<String, Color>? {
    return when (cInfo) {
      is ChatInfo.Direct ->
        if (cInfo.contact.isContactCard) {
          stringResource(MR.strings.contact_tap_to_connect) to MaterialTheme.colors.primary
        } else if (cInfo.contact.isBot && cInfo.contact.nextConnectPrepared) {
          stringResource(MR.strings.open_to_use_bot) to Color.Unspecified
        } else if (cInfo.contact.sendMsgToConnect) {
          stringResource(MR.strings.open_to_connect) to Color.Unspecified
        } else if (cInfo.contact.nextAcceptContactRequest) {
          if (cInfo.contact.contactRequestId != null && cInfo.contact.activeConn?.connStatus == ConnStatus.New) {
            stringResource(MR.strings.failed_to_accept) to Color.Unspecified
          } else {
            stringResource(MR.strings.open_to_accept) to Color.Unspecified
          }
        } else if (!cInfo.contact.sndReady && cInfo.contact.activeConn != null && cInfo.contact.active) {
          if ((cInfo.contact.preparedContact?.uiConnLinkType == ConnectionMode.Con && !cInfo.contact.isBot) || cInfo.contact.contactGroupMemberId != null) {
            stringResource(MR.strings.contact_should_accept) to Color.Unspecified
          } else {
            stringResource(MR.strings.contact_connection_pending) to Color.Unspecified
          }
        } else {
          null
        }

      is ChatInfo.Group ->
        if (cInfo.groupInfo.nextConnectPrepared) {
          stringResource(
            if (cInfo.groupInfo.businessChat?.chatType == BusinessChatType.Business) MR.strings.open_to_connect
            else MR.strings.group_preview_open_to_join
          ) to Color.Unspecified
        } else {
          when (cInfo.groupInfo.membership.memberStatus) {
            GroupMemberStatus.MemRejected -> stringResource(MR.strings.group_preview_rejected) to Color.Unspecified
            GroupMemberStatus.MemInvited -> groupInvitationPreviewText(currentUserProfileDisplayName, cInfo.groupInfo) to Color.Unspecified
            GroupMemberStatus.MemAccepted -> stringResource(MR.strings.group_connection_pending) to Color.Unspecified
            GroupMemberStatus.MemPendingReview, GroupMemberStatus.MemPendingApproval ->
              stringResource(MR.strings.reviewed_by_admins) to MaterialTheme.colors.secondary
            else -> null
          }
        }

      else -> null
    }
  }

  @Composable
  fun chatPreviewText() {
    val previewText = chatPreviewInfoText()
    val ci = chat.chatItems.lastOrNull()
    if (chatModelDraftChatId == chat.id && chatModelDraft != null) {
      val sp20 = with(LocalDensity.current) { 20.sp.toDp() }
      val (text: CharSequence, inlineTextContent) = remember(chatModelDraft) { chatModelDraft.message.text to messageDraft(chatModelDraft, sp20) }
      val formattedText = null
      MarkdownText(
        text,
        formattedText,
        toggleSecrets = false,
        linkMode = linkMode,
        maxLines = 2,
        overflow = TextOverflow.Ellipsis,
        style = TextStyle(
          fontFamily = Inter,
          fontSize = 15.sp,
          color = if (isInDarkTheme()) MessagePreviewDark else MessagePreviewLight,
          lineHeight = 21.sp
        ),
        inlineContent = inlineTextContent,
        modifier = Modifier.fillMaxWidth()
      )
    } else if (ci?.content?.hasMsgContent != true && previewText != null) {
      Text(previewText.first, color = previewText.second)
    } else if (ci != null && showChatPreviews) {
      val (text: CharSequence, inlineTextContent) = when {
        ci.meta.itemDeleted != null -> markedDeletedText(ci, chat.chatInfo) to null
        ci.content.msgContent is MsgContent.MCChat -> {
          val chatLink = (ci.content.msgContent as MsgContent.MCChat).chatLink
          val descr = chatLink.shortDescription?.let { "\n$it" } ?: ""
          (chatLink.displayName + descr) to null
        }
        else -> ci.text(chat.chatInfo.isChannel) to null
      }
      val formattedText: List<FormattedText>? = when {
        ci.meta.itemDeleted != null -> null
        ci.content.msgContent is MsgContent.MCChat -> null
        else -> ci.formattedText
      }
      val prefix = when (ci.content.msgContent) {
        is MsgContent.MCReport ->
          buildAnnotatedString {
            withStyle(SpanStyle(color = Color.Red, fontStyle = FontStyle.Italic)) {
              append(itemPrefixText(ci))
            }
          }

        else -> null
      }

      MarkdownText(
        text,
        formattedText,
        if (formattedText == null) null else ci.markdownBlocks,
        sender = when {
          cInfo is ChatInfo.Group && !ci.chatDir.sent && !ci.meta.showGroupAsSender -> ci.memberDisplayName
          else -> null
        },
        mentions = ci.mentions,
        userMemberId = when {
          cInfo is ChatInfo.Group -> cInfo.groupInfo.membership.memberId
          else -> null
        },
        messageSigned = ci.messageSigned,
        toggleSecrets = false,
        linkMode = linkMode,
        senderBold = true,
        maxLines = 2,
        overflow = TextOverflow.Ellipsis,
        style = TextStyle(
          fontFamily = Inter,
          fontSize = 15.sp,
          color = if (isInDarkTheme()) MessagePreviewDark else MessagePreviewLight,
          lineHeight = 21.sp
        ),
        inlineContent = inlineTextContent,
        modifier = Modifier.fillMaxWidth(),
        prefix = prefix
      )
    }
  }

  @Composable
  fun chatItemContentPreview(chat: Chat, ci: ChatItem?) {
    val mc = ci?.content?.msgContent
    val provider by remember(chat.id, ci?.id, ci?.file?.fileStatus) {
      mutableStateOf({ providerForGallery(chat.chatItems, ci?.id ?: 0) {} })
    }
    val uriHandler = LocalUriHandler.current
    val clipboard = LocalClipboardManager.current
    // Media in the chat list has no menu, so a menu opened from it must close at once, or the media stays revealed.
    val noMenu = remember { mutableStateOf(false) }
    LaunchedEffect(noMenu.value) { noMenu.value = false }
    when (mc) {
      is MsgContent.MCLink -> SmallContentPreview {
        val image = remember(mc.preview.image) { base64ToBitmap(mc.preview.image) }
        val blurred = remember { mutableStateOf(appPrefs.privacyMediaBlurRadius.get() > 0) }
        IconButton(
          { openBrowserAlert(mc.preview.uri, uriHandler, clipboard) },
          Modifier.desktopPointerHoverIconHand(),
        ) {
          Image(image, null, Modifier.desktopModifyBlurredState(blurred, noMenu).privacyBlur(fullSize = false, image, blurred, chatViewScrollState.collectAsState()), contentScale = ContentScale.Crop)
        }
        Box(Modifier.align(Alignment.TopEnd).size(15.sp.toDp()).background(Color.Black.copy(0.25f), CircleShape), contentAlignment = Alignment.Center) {
          Icon(painterResource(MR.images.ic_arrow_outward), null, Modifier.size(13.sp.toDp()), tint = Color.White)
        }
      }
      is MsgContent.MCImage -> SmallContentPreview {
        CIImageView(image = mc.image, file = ci.file, provider, noMenu, smallView = true) {
          val user = chatModel.currentUser.value ?: return@CIImageView
          withBGApi { chatModel.controller.receiveFile(chat.remoteHostId, user, it) }
        }
      }
      is MsgContent.MCVideo -> SmallContentPreview {
        CIVideoView(image = mc.image, mc.duration, file = ci.file, provider, noMenu, smallView = true) {
          val user = chatModel.currentUser.value ?: return@CIVideoView
          withBGApi { chatModel.controller.receiveFile(chat.remoteHostId, user, it) }
        }
      }
      is MsgContent.MCVoice -> SmallContentPreviewVoice() {
        CIVoiceView(mc.duration, ci.file, ci.meta.itemEdited, ci.chatDir.sent, hasText = false, ci, cInfo.timedMessagesTTL, showViaProxy = false, showTimestamp = true, smallView = true, longClick = {}) {
          val user = chatModel.currentUser.value ?: return@CIVoiceView
          withBGApi { chatModel.controller.receiveFile(chat.remoteHostId, user, it) }
        }
      }
      is MsgContent.MCFile -> SmallContentPreviewFile {
        CIFileView(ci.file, ci.meta, cInfo.timedMessagesTTL, showViaProxy = false, showTimestamp = true, showMenu = remember { mutableStateOf(false) }, smallView = true) {
          val user = chatModel.currentUser.value ?: return@CIFileView
          withBGApi { chatModel.controller.receiveFile(chat.remoteHostId, user, it) }
        }
      }
      is MsgContent.MCChat -> SmallContentPreview(borderColor = if (mc.chatLink.image != null) MaterialTheme.colors.onSurface.copy(alpha = 0.12f) else Color.Transparent) {
        Box(
          Modifier.fillMaxSize().clickable { withBGApi { planAndConnect(chat.remoteHostId, mc.chatLink.connLinkStr, linkOwnerSig = mc.ownerSig, close = null) } },
          contentAlignment = Alignment.Center
        ) {
          val image = mc.chatLink.image
          if (image != null) {
            Image(remember(image) { base64ToBitmap(image) }, null, contentScale = ContentScale.Crop, modifier = Modifier.fillMaxSize())
          } else {
            ProfileImage(36.5.sp.toDp(), icon = mc.chatLink.iconRes, color = if (isInDarkTheme()) FileDark else FileLight, modifier = Modifier.centeredIn(44.sp.toDp()))
          }
        }
      }
      else -> {}
    }
  }

  @Composable
  fun progressView() {
    CircularProgressIndicator(
      Modifier
        .size(15.sp.toDp())
        .offset(y = 2.sp.toDp()),
      color = MaterialTheme.colors.secondary,
      strokeWidth = 1.5.dp
    )
  }

  @Composable
  fun chatStatusImage() {
    if (cInfo is ChatInfo.Group) {
      if (progressByTimeout) {
        progressView()
      } else if (chat.chatStats.reportsCount > 0) {
        FlagIcon(color = MaterialTheme.colors.error)
      } else if (chat.supportUnreadCount > 0) {
        FlagIcon(color = MaterialTheme.colors.primary)
      } else if (chat.chatInfo.groupInfo_?.membership?.memberPending == true) {
        FlagIcon(color = MaterialTheme.colors.secondary)
      } else {
        IncognitoIcon(chat.chatInfo.incognito)
      }
    } else {
      IncognitoIcon(chat.chatInfo.incognito)
    }
  }

  Box(contentAlignment = Alignment.Center) {
    Row {
      Box(contentAlignment = Alignment.BottomEnd) {
        ChatInfoImage(cInfo, size = 60.dp * fontSizeSqrtMultiplier, modifier = Modifier.centeredIn(72.dp * fontSizeSqrtMultiplier))
        Box(Modifier.padding(end = 6.sp.toDp(), bottom = 6.sp.toDp())) {
          chatPreviewImageOverlayIcon()
        }
      }
      Spacer(Modifier.width(8.dp))
      Column(Modifier.weight(1f)) {
        Row {
          Box(Modifier.weight(1f)) {
            chatPreviewTitle()
          }
          Spacer(Modifier.width(8.sp.toDp()))
          val ts = getTimestampText(chat.chatItems.lastOrNull()?.takeIf { it.content !is CIContent.ChatBanner }?.meta?.itemTs ?: chat.chatInfo.chatTs)
          ChatListTimestampView(ts)
        }
        Row(Modifier.heightIn(min = 46.sp.toDp()).fillMaxWidth()) {
          Row(Modifier.padding(top = 3.sp.toDp()).weight(1f)) {
            val activeVoicePreview: MutableState<(ActiveVoicePreview)?> = remember(chat.id) { mutableStateOf(null) }
            val chat = activeVoicePreview.value?.chat ?: chat
            val ci = activeVoicePreview.value?.ci ?: chat.chatItems.lastOrNull()
            val mc = ci?.content?.msgContent
            val deleted = ci?.isDeletedContent == true || ci?.meta?.itemDeleted != null
            val showContentPreview = (showChatPreviews && chatModelDraftChatId != chat.id && !deleted) || activeVoicePreview.value != null
            if (ci != null && showContentPreview) {
              key(ci.id) { chatItemContentPreview(chat, ci) }
            }
            if (mc !is MsgContent.MCVoice || !showContentPreview || mc.text.isNotEmpty() || chatModelDraftChatId == chat.id) {
              Box(Modifier.offset(x = if (mc is MsgContent.MCFile && ci.meta.itemDeleted == null) -15.sp.toDp() else 0.dp)) {
                chatPreviewText()
              }
            }
            LaunchedEffect(AudioPlayer.currentlyPlaying.value, activeVoicePreview.value) {
              val playing = AudioPlayer.currentlyPlaying.value
              when {
                playing == null -> activeVoicePreview.value = null
                activeVoicePreview.value == null -> if (mc is MsgContent.MCVoice && playing.fileSource.filePath == ci.file?.fileSource?.filePath) {
                  activeVoicePreview.value = ActiveVoicePreview(chat, ci, mc)
                }

                else -> if (playing.fileSource.filePath != ci?.file?.fileSource?.filePath) {
                  activeVoicePreview.value = null
                }
              }
            }
            LaunchedEffect(chatModel.deletedChats.value) {
              val voicePreview = activeVoicePreview.value
              // Stop voice when deleting the chat
              if (chatModel.deletedChats.value.contains(chatModel.remoteHostId() to chat.id) && voicePreview?.ci != null) {
                AudioPlayer.stop(voicePreview.ci)
              }
            }
          }

          Spacer(Modifier.width(8.sp.toDp()))

          Box(Modifier.widthIn(min = 34.sp.toDp()), contentAlignment = Alignment.TopEnd) {
            val n = chat.chatStats.unreadCount
            val ntfsMode = chat.chatInfo.chatSettings?.enableNtfs
            val showNtfsIcon = !chat.chatInfo.ntfsEnabled(false) && (chat.chatInfo is ChatInfo.Direct || chat.chatInfo is ChatInfo.Group)
            if (n > 0 || chat.chatStats.unreadChat) {
              val unreadMentions = chat.chatStats.unreadMentions
              val (attentionIcon, attentionIconSize, badgeIconSize) = if (chat.chatStats.unreadHighPriority > 0) Triple(MR.images.ic_notifications_filled, 22.sp, 16.sp) else Triple(MR.images.ic_alternate_email, 16.sp, 11.2.sp)
              Row(Modifier.offset(y = 3.sp.toDp()), horizontalArrangement = Arrangement.spacedBy(2.sp.toDp()), verticalAlignment = Alignment.CenterVertically) {
                val mentionColor = when {
                  disabled -> MaterialTheme.colors.secondary
                  cInfo is ChatInfo.Group -> {
                    val enableNtfs = cInfo.groupInfo.chatSettings.enableNtfs
                    if (enableNtfs == MsgFilter.All || enableNtfs == MsgFilter.Mentions) MaterialTheme.colors.primaryVariant else MaterialTheme.colors.secondary
                  }

                  else -> if (showNtfsIcon) MaterialTheme.colors.secondary else MaterialTheme.colors.primaryVariant
                }
                if (unreadMentions > 0 && n > 1) {
                  Icon(
                    painterResource(attentionIcon),
                    contentDescription = generalGetString(MR.strings.notifications),
                    tint = mentionColor,
                    modifier = Modifier.size(20.sp.toDp()).requiredSize(attentionIconSize.toDp())
                  )
                }

                if (unreadMentions > 0 && n == 1) {
                  ChatPreviewBadge(mentionColor) {
                    Icon(
                      painterResource(attentionIcon),
                      contentDescription = generalGetString(MR.strings.notifications),
                      tint = Color.White,
                      modifier = Modifier.widthIn(max = 14.sp.toDp()).requiredSize(badgeIconSize.toDp())
                    )
                  }
                } else {
                  val onlySilent = chat.chatStats.allUnreadSilent && !chat.chatStats.unreadChat
                  val badgeColor = if (disabled || showNtfsIcon || onlySilent) MaterialTheme.colors.secondary else MaterialTheme.colors.primaryVariant
                  ChatPreviewBadge(badgeColor, outline = onlySilent) {
                    Text(if (n > 0) unreadCountStr(n) else "", color = if (onlySilent) badgeColor else Color.White, fontSize = 12.sp)
                  }
                }
              }
            } else if (showNtfsIcon && ntfsMode != null) {
              Icon(
                painterResource(ntfsMode.iconFilled),
                contentDescription = generalGetString(MR.strings.notifications),
                tint = MaterialTheme.colors.secondary,
                modifier = Modifier
                  .padding(start = 2.sp.toDp())
                  .size(18.sp.toDp())
                  .offset(x = 2.5.sp.toDp(), y = 2.sp.toDp())
              )
            } else if (chat.chatInfo.chatSettings?.favorite == true) {
              Icon(
                painterResource(MR.images.ic_star_filled),
                contentDescription = generalGetString(MR.strings.favorite_chat),
                tint = MaterialTheme.colors.secondary,
                modifier = Modifier
                  .size(20.sp.toDp())
                  .offset(x = 2.5.sp.toDp())
              )
            }
            Box(
              Modifier.offset(y = 28.sp.toDp()),
              contentAlignment = Alignment.Center
            ) {
              chatStatusImage()
            }
          }
        }
      }
    }
  }
}

@Composable
private fun SmallContentPreview(borderColor: Color = MaterialTheme.colors.onSurface.copy(alpha = 0.12f), content: @Composable BoxScope.() -> Unit) {
  Box(Modifier.padding(top = 2.sp.toDp(), end = 8.sp.toDp()).size(36.sp.toDp()).border(0.5.dp, borderColor, RoundedCornerShape(22)).clip(RoundedCornerShape(22))) {
    content()
  }
}

@Composable
private fun SmallContentPreviewVoice(content: @Composable () -> Unit) {
  Box(Modifier.padding(top = 2.sp.toDp(), end = 8.sp.toDp()).height(voiceMessageSizeBasedOnSquareSize(36f).sp.toDp())) {
    content()
  }
}

@Composable
private fun SmallContentPreviewFile(content: @Composable () -> Unit) {
  Box(Modifier.padding(top = 3.sp.toDp(), end = 8.sp.toDp()).offset(x = -8.sp.toDp(), y = -4.sp.toDp()).height(41.sp.toDp())) {
    content()
  }
}

@Composable
fun IncognitoIcon(incognito: Boolean) {
  if (incognito) {
    Icon(
      painterResource(MR.images.ic_theater_comedy),
      contentDescription = null,
      tint = MaterialTheme.colors.secondary,
      modifier = Modifier
        .size(21.sp.toDp())
        .offset(x = 1.sp.toDp())
    )
  }
}

@Composable
fun FlagIcon(color: Color) {
  Icon(
    painterResource(MR.images.ic_flag),
    contentDescription = null,
    tint = color,
    modifier = Modifier
      .size(21.sp.toDp())
      .offset(x = 2.sp.toDp())
  )
}

@Composable
private fun groupInvitationPreviewText(currentUserProfileDisplayName: String?, groupInfo: GroupInfo): String {
  return if (groupInfo.membership.memberIncognito)
    String.format(stringResource(MR.strings.group_preview_join_as), groupInfo.membership.memberProfile.displayName)
  else
    stringResource(MR.strings.group_preview_you_are_invited)
}

@Composable
fun UnreadBadge(
  text: String,
  backgroundColor: Color,
  yOffset: Dp? = null
) {
  Text(
    text,
    color = Color.White,
    fontSize = 10.sp,
    style = TextStyle(textAlign = TextAlign.Center),
    modifier = Modifier
      .offset(y = yOffset ?: 0.dp)
      .background(backgroundColor, shape = CircleShape)
      .badgeLayout()
      .padding(horizontal = 2.sp.toDp())
      .padding(vertical = 1.sp.toDp())
  )
}

@Composable
private fun ChatPreviewBadge(color: Color, outline: Boolean = false, content: @Composable () -> Unit) {
  Box(
    Modifier
      .then(if (outline) Modifier.drawBehind { drawOutline(CircleShape.createOutline(size, layoutDirection, this), color, style = Stroke(1.dp.toPx())) } else Modifier.background(color, CircleShape))
      .sizeIn(minWidth = 20.sp.toDp(), minHeight = 20.sp.toDp())
      .padding(horizontal = 4.sp.toDp()),
    contentAlignment = Alignment.Center
  ) {
    content()
  }
}

@Composable
fun unreadCountStr(n: Int): String {
  return if (n < 1000) "$n" else "${n / 1000}" + stringResource(MR.strings.thousand_abbreviation)
}

@Composable fun ChatListTimestampView(ts: String) {
  Box(contentAlignment = Alignment.BottomStart) {
    // This should be the same font style as in title to make date located on the same line as title
    Text(
      " ",
      style = MaterialTheme.typography.h3,
      fontWeight = FontWeight.Bold,
    )
    Text(
      ts,
      Modifier.padding(bottom = 5.sp.toDp()).offset(x = if (appPlatform.isDesktop) 1.5.sp.toDp() else 0.dp),
      color = MaterialTheme.colors.secondary,
      style = MaterialTheme.typography.body2.copy(fontSize = 13.sp),
    )
  }
}

private data class ActiveVoicePreview(
  val chat: Chat,
  val ci: ChatItem,
  val mc: MsgContent.MCVoice
)

@Preview/*(
  uiMode = Configuration.UI_MODE_NIGHT_YES,
  showBackground = true,
  name = "Dark Mode"
)*/
@Composable
fun PreviewChatPreviewView() {
  SimpleXTheme {
    ChatPreviewView(Chat.sampleData.copy(chatItems = Chat.sampleData.chatItems.map(::previewDated)), true, null, null, "", disabled = false, linkMode = SimplexLinkMode.DESCRIPTION, inProgress = false, progressByTimeout = false, {})
  }
}

@Preview
@Composable
fun PreviewChatPreviewViewPriority() {
  SimpleXTheme {
    Column {
      listOf(
        Triple("2 normal, 1 high priority", MsgFilter.All, Chat.ChatStats(unreadCount = 3, unreadMentions = 1, unreadHighPriority = 1)),
        Triple("1 high priority", MsgFilter.All, Chat.ChatStats(unreadCount = 1, unreadMentions = 1, unreadHighPriority = 1)),
        Triple("Mentions mode: 1 high priority", MsgFilter.Mentions, Chat.ChatStats(unreadCount = 3, unreadMentions = 1, unreadHighPriority = 1)),
        Triple("Muted: 1 high priority", MsgFilter.None, Chat.ChatStats(unreadCount = 3, unreadMentions = 1, unreadHighPriority = 1)),
        Triple("1 mention", MsgFilter.All, Chat.ChatStats(unreadCount = 3, unreadMentions = 1)),
        Triple("Silent only", MsgFilter.All, Chat.ChatStats(unreadCount = 3, unreadSilent = 3)),
        Triple("3 silent, 1 high priority", MsgFilter.All, Chat.ChatStats(unreadCount = 4, unreadMentions = 1, unreadSilent = 3, unreadHighPriority = 1))
      ).forEach { (name, enableNtfs, chatStats) ->
        val groupInfo = GroupInfo.sampleData.copy(
          localDisplayName = name,
          groupProfile = GroupProfile.sampleData.copy(displayName = name, fullName = ""),
          chatSettings = GroupInfo.sampleData.chatSettings.copy(enableNtfs = enableNtfs)
        )
        val chatItem = ChatItem.getSampleData(1, CIDirection.DirectRcv(), previewDate, "Tests passed: 211", CIStatus.RcvNew())
        val chat = Chat(remoteHostId = null, chatInfo = ChatInfo.Group(groupInfo, groupChatScope = null), chatItems = listOf(chatItem), chatStats = chatStats)
        ChatListNavLinkLayout(
          chatLinkPreview = {
            ChatPreviewView(chat, true, null, null, "", disabled = false, linkMode = SimplexLinkMode.DESCRIPTION, inProgress = false, progressByTimeout = false, {})
          },
          click = {},
          dropdownMenuItems = null,
          showMenu = remember { mutableStateOf(false) },
          disabled = false,
          selectedChat = remember { mutableStateOf(false) },
          nextChatSelected = remember { mutableStateOf(false) },
        )
      }
    }
  }
}
