@file:UseSerializers(UriSerializer::class, ComposeMessageSerializer::class)
package chat.simplex.common.views.chat

import SectionItemView
import androidx.compose.foundation.background
import androidx.compose.foundation.clickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.Saver
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.text.TextRange
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextDecoration
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import androidx.compose.ui.util.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatModel.controller
import chat.simplex.common.model.ChatModel.filesToDelete
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.badges.openBadgesView
import chat.simplex.common.views.chat.group.hostFromRelayLink
import chat.simplex.common.views.chat.group.relayConnStatus
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.LinkNoticeTarget
import chat.simplex.common.views.newchat.RelayProgressIndicator
import chat.simplex.common.views.newchat.RelayStatusIndicator
import chat.simplex.common.views.newchat.noShownBadge
import chat.simplex.common.views.newchat.relayDisplayName
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource
import kotlinx.coroutines.*
import kotlinx.coroutines.flow.distinctUntilChanged
import kotlinx.serialization.*
import kotlinx.serialization.descriptors.*
import kotlinx.serialization.encoding.Decoder
import kotlinx.serialization.encoding.Encoder
import java.io.File
import java.net.URI
import java.nio.file.Files
import kotlin.math.min

const val MAX_NUMBER_OF_MENTIONS = 3

// Spec: spec/client/compose.md#ComposePreview
@Serializable
sealed class ComposePreview {
  @Serializable object NoPreview: ComposePreview()
  @Serializable class CLinkPreview(val linkPreview: LinkPreview?): ComposePreview()
  @Serializable class ChatLinkPreview(val chatLink: MsgChatLink, val ownerSig: LinkOwnerSig? = null): ComposePreview()
  @Serializable class MediaPreview(val images: List<String>, val content: List<UploadContent>): ComposePreview()
  @Serializable data class VoicePreview(val voice: String, val durationMs: Int, val finished: Boolean): ComposePreview()
  @Serializable class FilePreview(val fileName: String, val uri: URI): ComposePreview()
}

@Serializable
sealed class ComposeContextItem {
  @Serializable object NoContextItem: ComposeContextItem()
  @Serializable class QuotedItem(val chatItem: ChatItem): ComposeContextItem()
  @Serializable class EditingItem(val chatItem: ChatItem): ComposeContextItem()
  @Serializable class ForwardingItems(val chatItems: List<ChatItem>, val fromChatInfo: ChatInfo): ComposeContextItem()
  @Serializable class ReportedItem(val chatItem: ChatItem, val reason: ReportReason): ComposeContextItem()
}

@Serializable
data class LiveMessage(
  val chatItem: ChatItem,
  val typedMsg: String,
  val sentMsg: String,
  val sent: Boolean
)

typealias MentionedMembers = Map<String, CIMention>

@Serializable
data class ComposeMessage(
  val text: String = "",
  val selection: TextRange = TextRange.Zero
) {
  constructor(text: String): this(text, TextRange(text.length))
}

@Serializer(forClass = TextRange::class)
object ComposeMessageSerializer : KSerializer<TextRange> {
  override val descriptor: SerialDescriptor = PrimitiveSerialDescriptor("TextRange", PrimitiveKind.LONG)
  override fun serialize(encoder: Encoder, value: TextRange) =
    encoder.encodeLong(packInts(value.start, value.end))
  override fun deserialize(decoder: Decoder): TextRange =
    decoder.decodeLong().let { value ->  TextRange(unpackInt1(value), unpackInt2(value)) }
}

// Spec: spec/client/compose.md#ComposeState
@Serializable
data class ComposeState(
  val message: ComposeMessage = ComposeMessage(),
  val parsedMessage: List<FormattedText> = emptyList(),
  val liveMessage: LiveMessage? = null,
  val preview: ComposePreview = ComposePreview.NoPreview,
  val contextItem: ComposeContextItem = ComposeContextItem.NoContextItem,
  val inProgress: Boolean = false,
  val progressByTimeout: Boolean = false,
  val useLinkPreviews: Boolean,
  val mentions: MentionedMembers = emptyMap(),
  // the max file size the user may attach, raised by their active badge unless the chat is incognito; kept in sync on chat switch
  val maxFileSize: Long = getMaxFileSize(FileProtocol.XFTP),
  val sendIncognito: Boolean = false
) {
  constructor(editingItem: ChatItem, liveMessage: LiveMessage? = null, useLinkPreviews: Boolean): this(
    ComposeMessage(
      when (val mc = editingItem.content.msgContent) {
        is MsgContent.MCChat -> stripTextLink(mc.text, mc.chatLink.connLinkStr)
        else -> editingItem.content.text
      }
    ),
    editingItem.formattedText ?: FormattedText.plain(editingItem.content.text),
    liveMessage,
    chatItemPreview(editingItem),
    ComposeContextItem.EditingItem(editingItem),
    useLinkPreviews = useLinkPreviews,
    mentions = editingItem.mentions ?: emptyMap()
  )

  val memberMentions: Map<String, Long>
    get() = parsedMessage
      .mapNotNull { (it.format as? Format.Mention)?.memberName }
      .distinct()
      .mapNotNull { name -> mentions[name]?.memberRef?.groupMemberId?.let { name to it } }
      .take(MAX_NUMBER_OF_MENTIONS)
      .toMap()

  fun signedForChainAddress(chat: Chat): Boolean {
    if (chat.chatInfo !is ChatInfo.Group || chat.groupFeatureEnabled(GroupFeature.SignMessages)) return false
    val typed = hasChainAddress(parsedMessage)
    return when (contextItem) {
      is ComposeContextItem.ForwardingItems -> typed || contextItem.chatItems.any { hasChainAddress(it.formattedText) }
      is ComposeContextItem.EditingItem -> typed && !contextItem.chatItem.messageSigned
      else -> typed && liveMessage?.chatItem?.messageSigned != true
    }
  }

  val editing: Boolean
    get() =
      when (contextItem) {
        is ComposeContextItem.EditingItem -> true
        else -> false
      }
  val forwarding: Boolean
    get() = when (contextItem) {
      is ComposeContextItem.ForwardingItems -> true
      else -> false
    }
  val reporting: Boolean
    get() = when (contextItem) {
      is ComposeContextItem.ReportedItem -> true
      else -> false
    }
  val submittingValidReport: Boolean
    get() = when (contextItem) {
      is ComposeContextItem.ReportedItem -> {
        when (contextItem.reason) {
          is ReportReason.Other -> message.text.isNotEmpty()
          else -> true
        }
      }
      else -> false
    }
  val sendEnabled: () -> Boolean
    get() = {
      val hasContent = when (preview) {
        is ComposePreview.MediaPreview -> true
        is ComposePreview.VoicePreview -> true
        is ComposePreview.ChatLinkPreview -> true
        is ComposePreview.FilePreview -> true
        else -> !whitespaceOnly || forwarding || liveMessage != null || submittingValidReport
      }
      hasContent && !inProgress
    }
  val endLiveDisabled: Boolean
    get() = liveMessage != null && message.text.isEmpty() && preview is ComposePreview.NoPreview && contextItem is ComposeContextItem.NoContextItem

  val commandReplacesDraft: Boolean
    get() = liveMessage == null && !inProgress && !(preview is ComposePreview.VoicePreview && !preview.finished)

  val linkPreviewAllowed: Boolean
    get() =
      when (preview) {
        is ComposePreview.ChatLinkPreview -> false
        is ComposePreview.MediaPreview -> false
        is ComposePreview.VoicePreview -> false
        is ComposePreview.FilePreview -> false
        else -> useLinkPreviews
      }
  val linkPreview: LinkPreview?
    get() =
      when (preview) {
        is ComposePreview.CLinkPreview -> preview.linkPreview
        else -> null
      }

  val attachmentDisabled: Boolean
    get() {
      if (editing || forwarding || liveMessage != null || inProgress || reporting) return true
      return when (preview) {
        ComposePreview.NoPreview -> false
        is ComposePreview.CLinkPreview -> false
        else -> true
      }
    }

  val attachmentPreview: Boolean
    get() = when (preview) {
      ComposePreview.NoPreview -> false
      is ComposePreview.CLinkPreview -> false
      is ComposePreview.ChatLinkPreview -> false
      is ComposePreview.MediaPreview -> preview.content.isNotEmpty()
      is ComposePreview.VoicePreview -> false
      is ComposePreview.FilePreview -> true
    }

  val placeholder: String
    get() = when (contextItem) {
      is ComposeContextItem.ReportedItem -> contextItem.reason.text
      else -> generalGetString(MR.strings.compose_message_placeholder)
    }

  val empty: Boolean
    get() = whitespaceOnly && preview is ComposePreview.NoPreview && contextItem is ComposeContextItem.NoContextItem

  val whitespaceOnly: Boolean
    get() = message.text.all { it.isWhitespace() }

  companion object {
    fun saver(): Saver<MutableState<ComposeState>, *> = Saver(
      save = { json.encodeToString(serializer(), it.value) },
      restore = {
        mutableStateOf(json.decodeFromString(it))
      }
    )
  }

  fun mentionMemberName(name: String): String {
    var n = 0
    var tryName = name

    while (mentions.containsKey(tryName)) {
      n++
      tryName = "${name}_$n"
    }

    return tryName
  }
}

sealed class RecordingState {
  object NotStarted: RecordingState()
  class Started(val filePath: String, val progressMs: Int = 0): RecordingState()
  class Finished(val filePath: String, val durationMs: Int): RecordingState()

  val filePathNullable: String?
    get() = (this as? Started)?.filePath
}

fun chatItemPreview(chatItem: ChatItem): ComposePreview {
  val fileName = chatItem.file?.fileName ?: ""
  return when (val mc = chatItem.content.msgContent) {
    is MsgContent.MCText -> ComposePreview.NoPreview
    is MsgContent.MCLink -> ComposePreview.CLinkPreview(linkPreview = mc.preview)
    // TODO: include correct type
    is MsgContent.MCImage -> ComposePreview.MediaPreview(images = listOf(mc.image), listOf(UploadContent.SimpleImage(getAppFileUri(fileName))))
    is MsgContent.MCVideo -> ComposePreview.MediaPreview(images = listOf(mc.image), listOf(UploadContent.SimpleImage(getAppFileUri(fileName))))
    is MsgContent.MCVoice -> ComposePreview.VoicePreview(voice = fileName, mc.duration / 1000, true)
    is MsgContent.MCFile -> ComposePreview.FilePreview(fileName, getAppFileUri(fileName))
    is MsgContent.MCReport -> ComposePreview.NoPreview
    is MsgContent.MCChat -> ComposePreview.NoPreview
    is MsgContent.MCUnknown, null -> ComposePreview.NoPreview
  }
}

fun showSendTextAsFileAlert(sendAsFile: () -> Unit) =
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.maximum_message_size_title),
    text = if ((chatModel.currentRemoteHost.value?.sessionState as? RemoteHostSessionState.Connected)?.hostEncryptsFiles ?: chatController.appPrefs.privacyEncryptLocalFiles.get()) {
      generalGetString(MR.strings.send_text_as_file)
    } else {
      generalGetString(MR.strings.send_text_as_file) + "\n" + generalGetString(MR.strings.text_file_saved_unencrypted)
    },
    confirmText = generalGetString(MR.strings.send_as_file),
    onConfirm = sendAsFile
  )

// Spec: spec/client/compose.md#AttachmentSelection
@Composable
expect fun AttachmentSelection(
  composeState: MutableState<ComposeState>,
  attachmentOption: MutableState<AttachmentOption?>,
  processPickedFile: (URI?, String?) -> Unit,
  processPickedMedia: (List<URI>, String?) -> Unit
)

fun MutableState<ComposeState>.onFilesAttached(uris: List<URI>) {
  // The extension is enough to classify every format except .webm, which is just as commonly an
  // audio-only container as a video one. An audio-only file has no frame to embed and is sent as a file,
  // but that can only be told from the content, so reading it is deferred to a background thread.
  // Only done here, where files arrive without the user saying how to send them (drag & drop, paste) -
  // an explicitly picked video is still sent as one.
  if (uris.none { isWebmUri(it) }) {
    attachFiles(uris, emptySet())
  } else {
    CoroutineScope(Dispatchers.IO).launch {
      attachFiles(uris, uris.filter { isWebmUri(it) && hasVideoTrack(it) }.toSet())
    }
  }
}

private fun MutableState<ComposeState>.attachFiles(uris: List<URI>, webmVideos: Set<URI>) {
  val groups = uris.groupBy { isImage(it) || (isVideoUri(it) && (!isWebmUri(it) || it in webmVideos)) }
  val media = groups[true] ?: emptyList()
  val files = groups[false] ?: emptyList()
  if (media.isNotEmpty()) {
    CoroutineScope(Dispatchers.IO).launch { processPickedMedia(media, null) }
  } else if (files.isNotEmpty()) {
    processPickedFile(uris.first(), null)
  }
}

private fun isVideoUri(uri: URI): Boolean {
  val name = getFileName(uri)?.lowercase() ?: return false
  return name.endsWith(".mov") || name.endsWith(".avi") || name.endsWith(".mp4") ||
      name.endsWith(".mpg") || name.endsWith(".mpeg") || name.endsWith(".mkv") ||
      name.endsWith(".webm")
}

private fun isWebmUri(uri: URI): Boolean = getFileName(uri)?.lowercase()?.endsWith(".webm") == true

// A badge only helps below the largest badge's limit, and not in incognito chats, so outside that
// the alert is informational as before.
fun showLargeFileAlert(fileSize: Long, incognito: Boolean, senderProfile: LocalProfile?) {
  val title = generalGetString(MR.strings.large_file)
  val text = largeFileMessage(fileSize, incognito, expiredBadgeReason(fileSize, senderProfile))
  if (!incognito && fileSize <= MAX_FILE_SIZE_XFTP_LEGEND && noShownBadge()) {
    AlertManager.shared.showAlertDialog(
      title = title,
      text = text,
      confirmText = generalGetString(MR.strings.ok),
      dismissText = generalGetString(MR.strings.badges_support_simplex_title),
      onDismiss = { if (!appPlatform.isDesktop || !ModalManager.end.hasModalOpen(ModalViewId.BADGES)) openBadgesView() }
    )
  } else {
    AlertManager.shared.showAlertMsg(title, text)
  }
}

fun MutableState<ComposeState>.processPickedFile(uri: URI?, text: String?) {
  if (uri != null) {
    val maxFileSize = value.maxFileSize
    val fileSize = getFileSize(uri)
    if (fileSize != null && fileSize <= maxFileSize) {
      val fileName = getFileName(uri)
      if (fileName != null) {
        value = value.copy(message = if (text != null) ComposeMessage(text) else value.message, preview = ComposePreview.FilePreview(fileName, uri))
      }
    } else if (fileSize != null) {
      showLargeFileAlert(fileSize, value.sendIncognito, chatModel.currentUser.value?.profile)
    } else {
      showWrongUriAlert()
    }
  }
}

suspend fun MutableState<ComposeState>.processPickedMedia(uris: List<URI>, text: String?) {
  val maxFileSize = value.maxFileSize
  val content = ArrayList<UploadContent>()
  val imagesPreview = ArrayList<String>()
  uris.forEach { uri ->
    var preview: String? = null
    val uploadContent: UploadContent? = when {
      isImage(uri) -> {
        // Image
        val drawable = getDrawableFromUri(uri)
        // Do not show alert in case it's already shown from the function above
        fun bitmapPreview() = getBitmapFromUri(uri, withAlertOnException = !AlertManager.shared.hasAlertsShown())?.let { resizeImageToStrSize(it, maxDataSize = 14000) }
        if (isAnimImage(uri, drawable)) {
          // It's a gif or webp
          val fileSize = getFileSize(uri)
          if (fileSize != null && fileSize <= maxFileSize) {
            preview = bitmapPreview()
            UploadContent.AnimatedImage(uri)
          } else {
            showLargeFileAlert(fileSize ?: 0, value.sendIncognito, chatModel.currentUser.value?.profile)
            null
          }
        } else {
          preview = resizeImageFileToStrSize(uri, maxDataSize = 14000) ?: bitmapPreview()
          UploadContent.SimpleImage(uri)
        }
      }
      else -> {
        // Video
        val res = getBitmapFromVideo(uri, withAlertOnException = true)
        preview = res.preview?.let { resizeImageToStrSize(it, maxDataSize = 14000) }
        val durationMs = res.duration
        UploadContent.Video(uri, durationMs?.div(1000)?.toInt() ?: 0)
      }
    }
    // content and imagesPreview must stay index-aligned and equal-length: both consumers
    // (ComposeImageView and sendMessageAsync) cross-index one list by the other's index.
    // Only pair them when a preview exists; otherwise skip the media entirely.
    if (preview != null && uploadContent != null) {
      content.add(uploadContent)
      imagesPreview.add(preview)
    } else if (uploadContent is UploadContent.Video && !AlertManager.shared.hasAlertsShown()) {
      // A corrupted/undecodable video can yield a null preview frame without throwing, so
      // getBitmapFromVideo shows no alert. Skip it (other picked media still send) and tell
      // the user instead of dropping it silently. hasAlertsShown guards against stacking the
      // alert across multiple bad items and against duplicating the one already shown on the
      // exception path. Image decode failures are already surfaced by getBitmapFromUri above.
      showVideoDecodingException()
    }
  }
  if (imagesPreview.isNotEmpty()) {
    value = value.copy(message = if (text != null) ComposeMessage(text) else value.message, preview = ComposePreview.MediaPreview(imagesPreview, content))
  }
}

fun sanitizeMessage(
  text: String,
  parsedMsg: List<FormattedText>,
  sanitize: (String) -> String? = { parseSanitizeUri(it, safe = true)?.uriInfo?.sanitized }
): Triple<String, List<FormattedText>, Int?> {
  val updatedMsg = StringBuilder()
  var copied = 0
  var searched = 0
  var sanitizedPos: Int? = null
  val updatedParsedMsg = parsedMsg.map { ft ->
    val updated = when (ft.format) {
      is Format.Uri -> sanitize(ft.text)?.let { FormattedText(text = it, format = Format.Uri()) }
      is Format.HyperLink -> sanitize(ft.format.linkUri)?.let { sanitized ->
        val linkPart = "](${ft.format.linkUri})"
        val updatedText =
          if (ft.text.contains(linkPart)) ft.text.replace(linkPart, "]($sanitized)")
          else if (ft.format.showText == null) sanitized
          else "[${ft.format.showText}]($sanitized)"
        FormattedText(text = updatedText, format = Format.HyperLink(showText = ft.format.showText, linkUri = sanitized))
      }
      else -> null
    }
    val i = text.indexOf(ft.text, searched)
    if (i < 0) ft
    else {
      searched = i + ft.text.length
      if (updated == null) ft
      else {
        updatedMsg.append(text, copied, i).append(updated.text)
        copied = searched
        sanitizedPos = updatedMsg.length
        updated
      }
    }
  }
  updatedMsg.append(text, copied, text.length)
  return Triple(updatedMsg.toString(), updatedParsedMsg, sanitizedPos)
}

// Spec: spec/client/compose.md#ComposeView
@Composable
fun ComposeView(
  rhId: Long?,
  chatModel: ChatModel,
  chatsCtx: ChatModel.ChatsContext,
  chat: Chat,
  composeState: MutableState<ComposeState>,
  showCommandsMenu: MutableState<Boolean>,
  attachmentOption: MutableState<AttachmentOption?>,
  showChooseAttachment: () -> Unit,
  focusRequester: FocusRequester?,
) {
  val cancelledLinks = rememberSaveable { mutableSetOf<String>() }
  val chatScope = remember(chatsCtx) { chatsCtx.groupScopeInfo?.toChatScope() }
  val scopeChatId = remember { chat.id }
  fun isSimplexLink(link: String): Boolean =
    link.startsWith("https://simplex.chat", true) || link.startsWith("http://simplex.chat", true)

  fun getMessageLinks(parsedMsg: List<FormattedText>?): Pair<String?, Boolean> {
    if (parsedMsg == null) return null to false
    val simplexLink = parsedMsg.any { ft -> ft.format is Format.SimplexLink }
    for (ft in parsedMsg) {
      val link = ft.linkUri
      if (link != null && !cancelledLinks.contains(link) && !isSimplexLink(link)) {
        return link to simplexLink
      }
    }
    return null to simplexLink
  }

  val linkUrl = rememberSaveable { mutableStateOf<String?>(null) }
  // default value parsed because of draft
  val hasSimplexLink = rememberSaveable { mutableStateOf(getMessageLinks(parseToMarkdown(composeState.value.message.text)).second) }
  val prevLinkUrl = rememberSaveable { mutableStateOf<String?>(null) }
  val pendingLinkUrl = rememberSaveable { mutableStateOf<String?>(null) }
  val useLinkPreviews = true
  val saveLastDraft = chatModel.controller.appPrefs.privacySaveLastDraft.get()
  val smallFont = MaterialTheme.typography.body1.copy(color = MaterialTheme.colors.onBackground)
  val textStyle = remember(MaterialTheme.colors.isLight) { mutableStateOf(smallFont) }
  val recState: MutableState<RecordingState> = remember { mutableStateOf(RecordingState.NotStarted) }
  val emojiPickerShown = rememberSaveable { mutableStateOf(false) }
  val liveAddressDeclined = remember { mutableStateOf(false) }
  AttachmentSelection(composeState, attachmentOption, composeState::processPickedFile) { uris, text -> CoroutineScope(Dispatchers.IO).launch { composeState.processPickedMedia(uris, text) } }

  suspend fun fetchAndUpdateLinkPreview(url: String) {
    composeState.value = composeState.value.copy(preview = ComposePreview.CLinkPreview(null))
    val lp = getLinkPreview(url)
    if (lp != null && pendingLinkUrl.value == url) {
      composeState.value = composeState.value.copy(preview = ComposePreview.CLinkPreview(lp))
      pendingLinkUrl.value = null
    } else if (pendingLinkUrl.value == url) {
      composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
      pendingLinkUrl.value = null
    }
  }

  fun loadLinkPreview(url: String, wait: Long? = null) {
    if (pendingLinkUrl.value == url) {
      withLongRunningApi(slow = 60_000) {
        if (wait != null) delay(wait)
        if (pendingLinkUrl.value != url) return@withLongRunningApi
        if (chatModel.controller.appPrefs.privacyLinkPreviewsShowAlert.get()) {
          val socksEnabled = chatModel.controller.appPrefs.networkUseSocksProxy.get()
          showLinkPreviewsConfirmAlert(socksEnabled) { enable ->
            if (enable != null) {
              chatModel.controller.appPrefs.privacyLinkPreviewsShowAlert.set(false)
              chatModel.controller.appPrefs.privacyLinkPreviews.set(enable)
              if (enable) {
                withLongRunningApi(slow = 60_000) { fetchAndUpdateLinkPreview(url) }
              } else if (pendingLinkUrl.value == url) {
                composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
                pendingLinkUrl.value = null
              }
            } else {
              cancelledLinks.add(url)
              if (pendingLinkUrl.value == url) {
                composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
                pendingLinkUrl.value = null
              }
            }
          }
          return@withLongRunningApi
        }
        fetchAndUpdateLinkPreview(url)
      }
    }
  }

  fun showLinkPreview(parsedMessage: List<FormattedText>?) {
    prevLinkUrl.value = linkUrl.value
    val linkParsed = getMessageLinks(parsedMessage)
    linkUrl.value = linkParsed.first
    hasSimplexLink.value = linkParsed.second
    val url = linkUrl.value
    if (url != null) {
      if (url != composeState.value.linkPreview?.uri && url != pendingLinkUrl.value) {
        pendingLinkUrl.value = url
        loadLinkPreview(url, wait = if (prevLinkUrl.value == url) null else 1500L)
      }
    } else {
      composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
    }
  }

  fun resetLinkPreview() {
    linkUrl.value = null
    prevLinkUrl.value = null
    pendingLinkUrl.value = null
    cancelledLinks.clear()
  }

  fun clearPrevDraft(prevChatId: String?) {
    if (chatModel.draftChatId.value == draftChatId(prevChatId, chatScope)) {
      chatModel.draft.value = null
      chatModel.draftChatId.value = null
    }
  }

  fun clearCurrentDraft(forChat: Chat = chat) {
    if (chatModel.draftChatId.value == draftChatId(forChat.id, chatScope)) {
      chatModel.draft.value = null
      chatModel.draftChatId.value = null
    }
  }

  fun clearState(live: Boolean = false) {
    if (live) {
      composeState.value = composeState.value.copy(inProgress = false, progressByTimeout = false)
    } else {
      composeState.value = ComposeState(useLinkPreviews = useLinkPreviews, maxFileSize = composeState.value.maxFileSize)
      resetLinkPreview()
    }
    recState.value = RecordingState.NotStarted
    textStyle.value = smallFont
    chatModel.removeLiveDummy()
  }

  fun deleteUnusedFiles() {
    val sharedPaths = when (val shared = chatModel.sharedContent.value) {
      null -> emptyList()
      is SharedContent.Media -> shared.uris.map { it.toString() }
      is SharedContent.File -> listOf(shared.uri.toString())
      is SharedContent.Text -> emptyList()
      is SharedContent.Forward -> emptyList()
      is SharedContent.ChatLink -> emptyList()
      is SharedContent.MyAddress -> emptyList()
    }
    val draftPaths = listOfNotNull((chatModel.draft.value?.preview as? ComposePreview.VoicePreview)?.voice)
    val keptPaths = sharedPaths + draftPaths
    // When sharing a file and pasting it in SimpleX itself, the file shouldn't be deleted before sending or before leaving the chat after sharing
    chatModel.filesToDelete.removeAll { file ->
      if (keptPaths.any { it.endsWith(file.name) }) {
        false
      } else {
        file.delete()
        true
      }
    }
  }

  suspend fun send(chat: Chat, mc: MsgContent, quoted: Long?, file: CryptoFile? = null, live: Boolean = false, ttl: Int?, mentions: Map<String, Long>, sign: Boolean = false, onLargeMsg: (() -> Unit)? = null, quoteOptional: Boolean = false): ChatItem? {
    val cInfo = chat.chatInfo
    var quoteTooLarge = false
    val chatItems = if (chat.chatInfo.chatType == ChatType.Local)
      chatModel.controller.apiCreateChatItems(
        rh = chat.remoteHostId,
        noteFolderId = chat.chatInfo.apiId,
        composedMessages = listOf(ComposedMessage(file, null, mc, mentions))
      )
    else
      chatModel.controller.apiSendMessages(
        rh = chat.remoteHostId,
        type = cInfo.chatType,
        id = cInfo.apiId,
        scope = cInfo.groupChatScope(),
        sendAsGroup = cInfo.sendAsGroup,
        live = live,
        ttl = ttl,
        sign = sign,
        composedMessages = listOf(ComposedMessage(file, quoted, mc, mentions)),
        onLargeMsg = if (quoteOptional && quoted != null) { { quoteTooLarge = true } } else onLargeMsg
      )
    if (quoteTooLarge) return send(chat, mc, null, file, live, ttl, mentions, sign, onLargeMsg)
    if (!chatItems.isNullOrEmpty()) {
      chatItems.forEach { aChatItem ->
        withContext(Dispatchers.Main) {
          chatModel.addSentChatItem(chatsCtx, chat.remoteHostId, aChatItem.chatInfo, aChatItem.chatItem)
        }
      }
      return chatItems.first().chatItem
    }
    if (file != null) removeFile(file.filePath)
    return null
  }

  // TODO [short links] connectCheckLinkPreview
  // the state is passed in by a send that must not read the current one - see sendMessageAsync
  fun checkLinkPreview(cs: ComposeState = composeState.value): MsgContent {
    val msgText = cs.message.text
    return when (val composePreview = cs.preview) {
      is ComposePreview.CLinkPreview -> {
        val parsedMsg = parseToMarkdown(msgText)
        val url = getMessageLinks(parsedMsg).first
        val lp = composePreview.linkPreview
        if (lp != null && url == lp.uri) {
          MsgContent.MCLink(msgText, preview = lp)
        } else {
          MsgContent.MCText(msgText)
        }
      }

      else -> MsgContent.MCText(msgText)
    }
  }

  fun sending() {
    composeState.value = composeState.value.copy(inProgress = true)
  }

  // composeState and its inProgress flag are shared between the chats opened in this view, and sending is not cancelled
  // when the chat is switched - a send may only clear or reset the state while it still holds the message that was sent
  fun composeHasSentMessage(): Boolean = chatModel.chatId.value == chat.id && composeState.value.inProgress

  suspend fun sendMemberContactInvitation() {
    val mc = checkLinkPreview()
    sending()
    val contact = chatModel.controller.apiSendMemberContactInvitation(chat.remoteHostId, chat.chatInfo.apiId, mc)
    if (contact != null) {
      withContext(Dispatchers.Main) {
        chatsCtx.updateContact(chat.remoteHostId, contact)
        if (composeHasSentMessage()) clearState()
      }
    } else withContext(Dispatchers.Main) {
      if (composeHasSentMessage()) composeState.value = composeState.value.copy(inProgress = false)
    }
  }

  suspend fun sendConnectPreparedContact() {
    val mc = checkLinkPreview()
    sending()
    val incognito = if (chat.chatInfo.profileChangeProhibited) chat.chatInfo.incognito else chatModel.controller.appPrefs.incognito.get()
    val contact = chatModel.controller.apiConnectPreparedContact(
      rh = chat.remoteHostId,
      contactId = chat.chatInfo.apiId,
      incognito = incognito,
      msg = mc
    )
    if (contact != null) {
      withContext(Dispatchers.Main) {
        chatsCtx.updateContact(chat.remoteHostId, contact)
        if (composeHasSentMessage()) clearState()
      }
    } else withContext(Dispatchers.Main) {
      if (composeHasSentMessage()) composeState.value = composeState.value.copy(inProgress = false)
    }
  }

  fun showSendConnectPreparedContactAlert() {
    val empty = composeState.value.whitespaceOnly
    AlertManager.shared.showAlertDialogStacked(
      title = generalGetString(MR.strings.compose_view_send_contact_request_alert_question),
      text = generalGetString(MR.strings.compose_view_send_contact_request_alert_text),
      confirmText = (
          if (empty)
            generalGetString(MR.strings.compose_view_send_request_without_message)
          else
            generalGetString(MR.strings.compose_view_send_request)
          ),
      onConfirm = { withApi { sendConnectPreparedContact() } },
      dismissText = (
          if (empty)
            generalGetString(MR.strings.compose_view_add_message)
          else
            generalGetString(MR.strings.cancel_verb)
          )
    )
  }

  suspend fun connectPreparedGroup() {
    val mc = checkLinkPreview()
    sending()
    val incognito = if (chat.chatInfo.profileChangeProhibited) chat.chatInfo.incognito else chatModel.controller.appPrefs.incognito.get()
    val result = chatModel.controller.apiConnectPreparedGroup(
      rh = chat.remoteHostId,
      groupId = chat.chatInfo.apiId,
      noticeTarget = chat.chatInfo.groupInfo_?.let { LinkNoticeTarget.fromGroupInfo(it) } ?: LinkNoticeTarget.Group,
      incognito = incognito,
      msg = mc
    )
    if (result != null) {
      val (groupInfo, relayResults) = result
      withContext(Dispatchers.Main) {
        chatsCtx.updateGroup(chat.remoteHostId, groupInfo)
        chatModel.channelRelayHostnames.remove(groupInfo.groupId)
        chatModel.groupMembers.value = relayResults.map { it.relayMember }
        chatModel.populateGroupMembersIndexes()
        if (composeHasSentMessage()) clearState()
      }
    } else withContext(Dispatchers.Main) {
      if (composeHasSentMessage()) composeState.value = composeState.value.copy(inProgress = false)
    }
  }

  // toChat is the chat the message was composed in - it differs from the one this view shows only for the live message
  // committed by a chat switch, which has no context item, so the forwarding, editing and reporting branches below
  // cannot run with a different chat. cs is that send's state, captured before the switch replaced it.
  suspend fun sendMessageAsync(text: String?, live: Boolean, ttl: Int?, sign: Boolean = false, toChat: Chat = chat, cs: ComposeState = composeState.value, textFile: CryptoFile? = null): List<ChatItem>? {
    // a send for another chat may not write to composeState, even after that chat is opened again - it was handed over
    fun composeIsForSend(): Boolean = toChat.id == chat.id
    var sent: List<ChatItem>?
    var lastMessageFailedToSend: ComposeState? = null
    var largeMsg = false
    val msgText = text ?: cs.message.text

    suspend fun forwardItem(rhId: Long?, forwardedItem: List<ChatItem>, fromChatInfo: ChatInfo, ttl: Int?): List<ChatItem>? {
      val chatItems = controller.apiForwardChatItems(
        rh = rhId,
        toChatType = chat.chatInfo.chatType,
        toChatId = chat.chatInfo.apiId,
        toScope = chat.chatInfo.groupChatScope(),
        sendAsGroup = chat.chatInfo.sendAsGroup,
        fromChatType = fromChatInfo.chatType,
        fromChatId = fromChatInfo.apiId,
        fromScope = fromChatInfo.groupChatScope(),
        itemIds = forwardedItem.map { it.id },
        ttl = ttl
      )

      withContext(Dispatchers.Main) {
        chatItems?.forEach { chatItem ->
          chatModel.addSentChatItem(chatsCtx, rhId, chat.chatInfo, chatItem)
        }
      }

      if (chatItems != null && chatItems.count() < forwardedItem.count()) {
        AlertManager.shared.showAlertMsg(
          title = String.format(generalGetString(MR.strings.forward_files_messages_deleted_after_selection_title), forwardedItem.count() - chatItems.count()),
          text = generalGetString(MR.strings.forward_files_messages_deleted_after_selection_desc)
        )
      }

      return chatItems
    }

    fun constructFailedMessage(cs: ComposeState): ComposeState {
      val preview = when (cs.preview) {
        is ComposePreview.MediaPreview -> {
          ComposePreview.MediaPreview(
            if (cs.preview.images.isNotEmpty()) listOf(cs.preview.images.last()) else emptyList(),
            if (cs.preview.content.isNotEmpty()) listOf(cs.preview.content.last()) else emptyList()
          )
        }
        else -> cs.preview
      }
      return cs.copy(inProgress = false, preview = preview)
    }

    fun updateMsgContent(msgContent: MsgContent): MsgContent {
      return when (msgContent) {
        is MsgContent.MCText -> checkLinkPreview(cs)
        is MsgContent.MCLink -> checkLinkPreview(cs)
        is MsgContent.MCImage -> MsgContent.MCImage(msgText, image = msgContent.image)
        is MsgContent.MCVideo -> MsgContent.MCVideo(msgText, image = msgContent.image, duration = msgContent.duration)
        is MsgContent.MCVoice -> MsgContent.MCVoice(msgText, duration = msgContent.duration)
        is MsgContent.MCFile -> MsgContent.MCFile(msgText)
        is MsgContent.MCReport -> MsgContent.MCReport(msgText, reason = msgContent.reason)
        is MsgContent.MCChat -> {
          val linkStr = msgContent.chatLink.connLinkStr
          val text = if (msgText.isEmpty()) linkStr else "$msgText\n$linkStr"
          MsgContent.MCChat(text, chatLink = msgContent.chatLink, ownerSig = msgContent.ownerSig)
        }
        is MsgContent.MCUnknown -> MsgContent.MCUnknown(type = msgContent.type, text = msgText, json = msgContent.json)
      }
    }

    fun showReportsInSupportChatAlert() {
      AlertManager.shared.showAlertDialog(
        title = generalGetString(MR.strings.report_sent_alert_title),
        text = generalGetString(MR.strings.report_sent_alert_msg_view_in_support_chat),
        confirmText = generalGetString(MR.strings.ok),
        dismissText = generalGetString(MR.strings.dont_show_again),
        onDismiss = {
          chatModel.controller.appPrefs.showReportsInSupportChatAlert.set(false)
        },
      )
    }

    suspend fun sendReport(reportReason: ReportReason, chatItemId: Long): List<ChatItem>? {
      val cItems = chatModel.controller.apiReportMessage(chat.remoteHostId, chat.chatInfo.apiId, chatItemId, reportReason, msgText)
      if (chatModel.controller.appPrefs.showReportsInSupportChatAlert.get()) showReportsInSupportChatAlert()
      return cItems?.map { it.chatItem }
    }

    suspend fun updateMessage(ei: ChatItem, chat: Chat, live: Boolean): ChatItem? {
      val cInfo = chat.chatInfo
      val oldMsgContent = ei.content.msgContent
      if (oldMsgContent != null) {
        val updatedItem = chatModel.controller.apiUpdateChatItem(
          rh = chat.remoteHostId,
          type = cInfo.chatType,
          id = cInfo.apiId,
          scope = cInfo.groupChatScope(),
          itemId = ei.meta.itemId,
          updatedMessage = UpdatedMessage(updateMsgContent(oldMsgContent), cs.memberMentions),
          live = live
        )
        if (updatedItem != null) {
          withContext(Dispatchers.Main) {
            chatsCtx.upsertChatItem(chat.remoteHostId, cInfo, updatedItem.chatItem)
          }
        }
        return updatedItem?.chatItem
      }
      return null
    }

    val liveMessage = cs.liveMessage
    if (!live && composeIsForSend()) {
      if (liveMessage != null) composeState.value = cs.copy(liveMessage = null)
      sending()
    }
    if (!cs.forwarding || chatModel.draft.value?.forwarding == true) {
      clearCurrentDraft(toChat)
    }

    if (cs.contextItem is ComposeContextItem.ForwardingItems) {
      sent = forwardItem(chat.remoteHostId, cs.contextItem.chatItems, cs.contextItem.fromChatInfo, ttl = ttl)
      if (sent == null) {
        lastMessageFailedToSend = constructFailedMessage(cs)
      }
      if (cs.message.text.isNotEmpty()) {
        sent?.mapIndexed { index, message ->
          if (index == sent!!.lastIndex) {
            // the current state, not cs: forwarding is never reached from the chat switch, and keeps what was typed
            // while it was in flight
            send(chat, checkLinkPreview(), quoted = message.id, live = false, ttl = ttl, mentions = cs.memberMentions, sign = sign)
          } else {
            message
          }
        }
      }
    }
    else if (cs.contextItem is ComposeContextItem.EditingItem) {
      val ei = cs.contextItem.chatItem
      val updatedMessage = updateMessage(ei, chat, live)
      sent = if (updatedMessage != null) listOf(updatedMessage) else null
      lastMessageFailedToSend = if (updatedMessage == null) constructFailedMessage(cs) else null
    } else if (liveMessage != null && liveMessage.sent) {
      val updatedMessage = updateMessage(liveMessage.chatItem, toChat, live)
      sent = if (updatedMessage != null) listOf(updatedMessage) else null
    } else if (cs.contextItem is ComposeContextItem.ReportedItem) {
      sent = sendReport(cs.contextItem.reason, cs.contextItem.chatItem.id)
    } else {
      val msgs: ArrayList<MsgContent> = ArrayList()
      val files: ArrayList<CryptoFile> = ArrayList()
      val remoteHost = chatModel.currentRemoteHost.value
      when (val preview = cs.preview) {
        ComposePreview.NoPreview -> if (textFile == null) msgs.add(MsgContent.MCText(msgText))
        is ComposePreview.CLinkPreview -> if (textFile == null) msgs.add(checkLinkPreview(cs))
        is ComposePreview.ChatLinkPreview -> {
          val linkStr = preview.chatLink.connLinkStr
          val text = if (msgText.isEmpty()) linkStr else "$msgText\n$linkStr"
          msgs.add(MsgContent.MCChat(text, preview.chatLink, preview.ownerSig))
        }
        is ComposePreview.MediaPreview -> {
          // TODO batch send: batch media previews
          preview.content.forEachIndexed { index, it ->
            val file = when (it) {
              is UploadContent.SimpleImage ->
                if (remoteHost == null) saveImage(it.uri)
                else desktopSaveImageInTmp(it.uri)
              is UploadContent.AnimatedImage ->
                if (remoteHost == null) saveAnimImage(it.uri)
                else CryptoFile.desktopPlain(it.uri)
              is UploadContent.Video ->
                if (remoteHost == null) saveFileFromUri(it.uri, cs.maxFileSize, hiddenFileNamePrefix = "video")
                else CryptoFile.desktopPlain(it.uri)
            }
            if (file != null) {
              files.add(file)
              if (it is UploadContent.Video) {
                msgs.add(MsgContent.MCVideo(if (preview.content.lastIndex == index) msgText else "", preview.images[index], it.duration))
              } else {
                msgs.add(MsgContent.MCImage(if (preview.content.lastIndex == index) msgText else "", preview.images[index]))
              }
            }
          }
        }
        is ComposePreview.VoicePreview -> {
          val tmpFile = File(preview.voice)
          AudioPlayer.stop(tmpFile.absolutePath)
          if (remoteHost == null) {
            val actualFile = File(getAppFilePath(tmpFile.name.replaceAfter(RecorderInterface.extension, "")))
            val file = withContext(Dispatchers.IO) {
              if (chatController.appPrefs.privacyEncryptLocalFiles.get()) {
                val args = try {
                  encryptCryptoFile(tmpFile.absolutePath, actualFile.absolutePath)
                } catch (e: Exception) {
                  Log.e(TAG, "Unable to encrypt plain file: " + e.stackTraceToString())
                  AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.error), text = e.stackTraceToString())
                  return@withContext null
                } finally {
                  tmpFile.delete()
                }
                CryptoFile(actualFile.name, args)
              } else {
                Files.move(tmpFile.toPath(), actualFile.toPath())
                CryptoFile.plain(actualFile.name)
              }
            }
            if (file != null) {
              files.add(file)
              msgs.add(MsgContent.MCVoice(if (msgs.isEmpty()) msgText else "", preview.durationMs / 1000))
            }
            deleteUnusedFiles()
          } else {
            files.add(CryptoFile.plain(tmpFile.absolutePath))
            // It will be deleted on JVM shutdown or next start (if the app crashes unexpectedly)
            filesToDelete.remove(tmpFile)
            msgs.add(MsgContent.MCVoice(if (msgs.isEmpty()) msgText else "", preview.durationMs / 1000))
          }
        }
        is ComposePreview.FilePreview -> {
          val file = if (remoteHost == null) {
            saveFileFromUri(preview.uri, cs.maxFileSize)
          } else {
            CryptoFile.desktopPlain(preview.uri)
          }
          if (file != null) {
            files.add((file))
            msgs.add(MsgContent.MCFile(if (msgs.isEmpty()) msgText else ""))
          }
        }
      }
      if (textFile != null) {
        files.add(textFile)
        msgs.add(MsgContent.MCFile(""))
      }
      val offerTextFile = textFile == null && !live && cs.liveMessage == null && msgText.isNotEmpty() &&
          (chatsCtx.secondaryContextFilter != null || toChat.groupFeatureEnabled(GroupFeature.Files)) &&
          (cs.preview is ComposePreview.NoPreview || cs.preview is ComposePreview.CLinkPreview || cs.preview is ComposePreview.MediaPreview || cs.preview is ComposePreview.FilePreview)
      val quotedItemId: Long? = when (cs.contextItem) {
        is ComposeContextItem.QuotedItem -> cs.contextItem.chatItem.id
        else -> null
      }
      sent = null
      msgs.forEachIndexed { index, content ->
        if (index > 0) delay(100)
        var file = files.getOrNull(index)
        if (remoteHost != null && file != null) {
          file = controller.storeRemoteFile(
            rhId = remoteHost.remoteHostId,
            storeEncrypted = if (content is MsgContent.MCVideo) false else null,
            localFile = file
          )
        }
        val sendResult = if (file == null && files.getOrNull(index) != null) null else send(toChat, content, if (index == 0) quotedItemId else null, file,
          live = if (content !is MsgContent.MCVoice && index == msgs.lastIndex) live else false,
          ttl = ttl,
          mentions = cs.memberMentions,
          sign = sign,
          onLargeMsg = if (offerTextFile && index == msgs.lastIndex) { { largeMsg = true } } else null,
          quoteOptional = textFile != null
        )
        sent = if (sendResult != null) listOf(sendResult) else null
        if (sent == null && index == msgs.lastIndex && cs.liveMessage == null) {
          constructFailedMessage(cs)
          // it's the last message in the series so if it fails, restore it in ComposeView for editing
          lastMessageFailedToSend = constructFailedMessage(cs)
        }
      }
    }
    val wasForwarding = cs.forwarding
    val forwardingFromChatId = (cs.contextItem as? ComposeContextItem.ForwardingItems)?.fromChatInfo?.id
    val lastFailed = lastMessageFailedToSend
    // composeState is shared between the chats opened in this view, and this runs after the send API call, so the user
    // could have switched chats or typed another message in the meantime - only the message that was sent may be
    // cleared or restored. On Main, so that these checks and changes are not interleaved with the user switching
    // chats or typing.
    withContext(Dispatchers.Main) {
      val chatIsOpen = composeIsForSend() && chatModel.chatId.value == chat.id
      // a live message is held in the compose state of the chat it is sent to, but only while that chat is the one open
      val liveSend = live || cs.liveMessage != null
      val sentMessageInCompose = chatIsOpen && (liveSend || composeState.value.inProgress)
      if (sentMessageInCompose) {
        if (lastFailed == null) {
          clearState(live)
        } else {
          composeState.value = lastFailed
        }
      }
      val draft = chatModel.draft.value
      if (wasForwarding && chatModel.draftChatId.value == draftChatId(chat.chatInfo.id, chatScope) && forwardingFromChatId != chat.chatInfo.id && draft != null) {
        if (sentMessageInCompose) composeState.value = draft
      } else {
        clearCurrentDraft(toChat)
        // liveSend excluded: a failing keystroke send would otherwise write a draft on every attempt
        if (!sentMessageInCompose && !liveSend && lastFailed != null) {
          // the message was not sent, so it is restored in the chat it was composed in, or kept as its draft if another chat is open
          if (chatIsOpen && composeState.value.empty) {
            composeState.value = lastFailed
          } else if (saveLastDraft) {
            chatModel.draft.value = lastFailed
            chatModel.draftChatId.value = draftChatId(chat.id, chatScope)
          }
        }
      }
      if (largeMsg && lastFailed != null && chatIsOpen && composeState.value == lastFailed) {
        showSendTextAsFileAlert {
          withLongRunningApi(slow = 120_000) {
            val textFile = saveTextFile(msgText)
            if (textFile != null) sendMessageAsync("", false, ttl, sign, toChat, lastFailed, textFile)
          }
        }
      }
    }
    return sent
  }

  // toChat and composed are for the chat switch, which hands the compose state over to the chat it opened; passing
  // toChat without doing that leaves the sent message in the input
  fun sendMessage(ttl: Int?, sign: Boolean = false, toChat: Chat = chat, composed: ComposeState? = null) {
    withLongRunningApi(slow = 120_000) {
      sendMessageAsync(null, false, ttl, sign, toChat, composed ?: composeState.value)
    }
  }

  fun onMessageChange(s: ComposeMessage) {
    var parsedMessage = parseToMarkdown(s.text)
    if (chatModel.controller.appPrefs.privacySanitizeLinks.get() && parsedMessage != null) {
      val (updatedMsg, updatedParsedMsg, sanitizedPos) = sanitizeMessage(s.text, parsedMessage)
      if (sanitizedPos == null) {
        composeState.value = composeState.value.copy(message = s, parsedMessage = parsedMessage)
      } else {
        val pos = min(updatedMsg.count(), if (sanitizedPos < s.selection.start) s.selection.start else sanitizedPos)
        val message = s.copy(text = updatedMsg, selection = TextRange(pos))
        composeState.value = composeState.value.copy(message = message, parsedMessage = updatedParsedMsg)
        parsedMessage = updatedParsedMsg
      }
    } else {
      composeState.value = composeState.value.copy(message = s, parsedMessage = parsedMessage ?: FormattedText.plain(s.text))
    }
    if (isShortEmoji(s.text)) {
      textStyle.value = if (s.text.codePoints().count() < 4) largeEmojiFont else mediumEmojiFont
    } else {
      textStyle.value = smallFont
      if (composeState.value.linkPreviewAllowed && chatModel.controller.appPrefs.privacyLinkPreviews.get()) {
        if (s.text.isNotEmpty()) {
          showLinkPreview(parsedMessage)
        } else {
          resetLinkPreview()
          hasSimplexLink.value = false
          composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
        }
      } else {
        resetLinkPreview()
        hasSimplexLink.value = s.text.isNotEmpty() && !chat.groupFeatureEnabled(GroupFeature.SimplexLinks) && getMessageLinks(parsedMessage).second
        if (composeState.value.linkPreviewAllowed) composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
      }
    }
  }

  fun onAudioAdded(filePath: String, durationMs: Int, finished: Boolean) {
    val file = File(filePath)
    chatModel.filesToDelete.add(file)
    composeState.value = composeState.value.copy(preview = ComposePreview.VoicePreview(filePath, durationMs, finished))
  }

  fun allowVoiceToContact() {
    val contact = (chat.chatInfo as ChatInfo.Direct?)?.contact ?: return
    withBGApi {
      chatModel.controller.allowFeatureToContact(chat.remoteHostId, contact, ChatFeature.Voice)
    }
  }

  fun cancelLinkPreview() {
    val pendingLink = pendingLinkUrl.value
    if (pendingLink != null) {
      cancelledLinks.add(pendingLink)
    }
    val uri = composeState.value.linkPreview?.uri
    if (uri != null) {
      cancelledLinks.add(uri)
    }
    pendingLinkUrl.value = null
    composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
  }

  fun cancelImages() {
    composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
  }

  fun cancelVoice() {
    val filePath = recState.value.filePathNullable
    recState.value = RecordingState.NotStarted
    composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
    withBGApi {
      RecorderInterface.stopRecording?.invoke()
      AudioPlayer.stop(filePath)
      filePath?.let { File(it).delete() }
    }
  }

  fun cancelFile() {
    composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview)
  }

  fun truncateToWords(s: String): String {
    var acc = ""
    val word = StringBuilder()
    for (c in s) {
      if (c.isLetter() || c.isDigit()) {
        word.append(c)
      } else {
        acc = acc + word.toString() + c
        word.clear()
      }
    }
    return acc
  }

  suspend fun liveAddressConfirmed(): Boolean {
    if (!chatModel.controller.appPrefs.showAddressSigningNotice.get() || !composeState.value.signedForChainAddress(chat)) {
      liveAddressDeclined.value = false
      return true
    }
    if (liveAddressDeclined.value) return false
    val confirmed = CompletableDeferred<Boolean>()
    showAddressSigningNotice(send = { confirmed.complete(true) }, cancel = { confirmed.complete(false) })
    return confirmed.await().also { liveAddressDeclined.value = !it }
  }

  suspend fun sendLiveMessage() {
    val cs = composeState.value
    val typedMsg = cs.message.text
    if ((cs.sendEnabled() || cs.contextItem is ComposeContextItem.QuotedItem) && (cs.liveMessage == null || !cs.liveMessage.sent) && liveAddressConfirmed()) {
      val ci = sendMessageAsync(typedMsg, live = true, ttl = null)
      if (!ci.isNullOrEmpty()) {
        composeState.value = composeState.value.copy(liveMessage = LiveMessage(ci.last(), typedMsg = typedMsg, sentMsg = typedMsg, sent = true))
      }
    } else if (cs.liveMessage == null) {
      val cItem = chatModel.addLiveDummy(chat.chatInfo)
      composeState.value = composeState.value.copy(liveMessage = LiveMessage(cItem, typedMsg = typedMsg, sentMsg = typedMsg, sent = false))
    }
  }

  fun liveMessageToSend(lm: LiveMessage, t: String): String? {
    val s = if (t != lm.typedMsg) truncateToWords(t) else t
    return if (s != lm.sentMsg) s else null
  }

  suspend fun updateLiveMessage() {
    val typedMsg = composeState.value.message
    val liveMessage = composeState.value.liveMessage
    if (liveMessage != null) {
      val sentMsg = liveMessageToSend(liveMessage, typedMsg.text)
      if (sentMsg != null && liveAddressConfirmed()) {
        val ci = sendMessageAsync(sentMsg, live = true, ttl = null)
        if (!ci.isNullOrEmpty()) {
          composeState.value = composeState.value.copy(liveMessage = LiveMessage(ci.last(), typedMsg = typedMsg.text, sentMsg = sentMsg, sent = true))
        }
      } else if (liveMessage.typedMsg != typedMsg.text) {
        composeState.value = composeState.value.copy(liveMessage = liveMessage.copy(typedMsg = typedMsg.text))
      }
    }
  }

  fun editPrevMessage() {
    if (composeState.value.contextItem != ComposeContextItem.NoContextItem || composeState.value.preview != ComposePreview.NoPreview) return
    val lastEditable = chatsCtx.chatItems.value.findLast { it.meta.editable }
    if (lastEditable != null) {
      composeState.value = ComposeState(editingItem = lastEditable, useLinkPreviews = useLinkPreviews).copy(maxFileSize = composeState.value.maxFileSize)
    }
  }

  @Composable
  fun previewView() {
    when (val preview = composeState.value.preview) {
      ComposePreview.NoPreview -> {}
      is ComposePreview.CLinkPreview -> ComposeLinkView(
        preview.linkPreview,
        ::cancelLinkPreview,
        cancelEnabled = !composeState.value.inProgress
      )
      is ComposePreview.ChatLinkPreview -> ComposeChatLinkView(
        chatLink = preview.chatLink,
        cancelEnabled = !composeState.value.inProgress,
        cancelPreview = { composeState.value = composeState.value.copy(preview = ComposePreview.NoPreview) }
      )
      is ComposePreview.MediaPreview -> ComposeImageView(
        preview,
        ::cancelImages,
        cancelEnabled = !composeState.value.editing && !composeState.value.inProgress
      )
      is ComposePreview.VoicePreview -> ComposeVoiceView(
        preview.voice,
        preview.durationMs,
        preview.finished,
        cancelEnabled = !composeState.value.editing && !composeState.value.inProgress,
        ::cancelVoice
      )
      is ComposePreview.FilePreview -> ComposeFileView(
        preview.fileName,
        ::cancelFile,
        cancelEnabled = !composeState.value.editing && !composeState.value.inProgress
      )
    }
  }

  @Composable
  fun MsgNotAllowedView(reason: String, icon: Painter) {
    val color = MaterialTheme.appColors.receivedQuote
    Row(Modifier.fillMaxWidth().background(color).padding(horizontal = DEFAULT_PADDING_HALF, vertical = DEFAULT_PADDING_HALF * 1.5f), verticalAlignment = Alignment.CenterVertically) {
      Icon(icon, null, tint = MaterialTheme.colors.secondary)
      Spacer(Modifier.width(DEFAULT_PADDING_HALF))
      Text(reason, fontStyle = FontStyle.Italic)
    }
  }

  @Composable
  fun ReportReasonView(reason: ReportReason) {
    val reportText = when (reason) {
      is ReportReason.Spam -> generalGetString(MR.strings.report_compose_reason_header_spam)
      is ReportReason.Content -> generalGetString(MR.strings.report_compose_reason_header_illegal)
      is ReportReason.Profile -> generalGetString(MR.strings.report_compose_reason_header_profile)
      is ReportReason.Community -> generalGetString(MR.strings.report_compose_reason_header_community)
      is ReportReason.Other -> generalGetString(MR.strings.report_compose_reason_header_other)
      is ReportReason.Unknown -> null // should never happen
    }

    if (reportText != null) {
      val color = MaterialTheme.appColors.receivedQuote
      Row(Modifier.fillMaxWidth().background(color).padding(horizontal = DEFAULT_PADDING_HALF, vertical = DEFAULT_PADDING_HALF * 1.5f), verticalAlignment = Alignment.CenterVertically) {
        Text(reportText, fontStyle = FontStyle.Italic, fontSize = 12.sp)
      }
    }
  }

  @Composable
  fun contextItemView() {
    when (val contextItem = composeState.value.contextItem) {
      ComposeContextItem.NoContextItem -> {}
      is ComposeContextItem.QuotedItem -> ContextItemView(listOf(contextItem.chatItem), painterResource(MR.images.ic_reply), chatInfo = chat.chatInfo) {
        composeState.value = composeState.value.copy(contextItem = ComposeContextItem.NoContextItem)
      }
      is ComposeContextItem.EditingItem -> ContextItemView(listOf(contextItem.chatItem), painterResource(MR.images.ic_edit_filled),  chatInfo = chat.chatInfo) {
        clearState()
      }
      is ComposeContextItem.ForwardingItems -> ContextItemView(contextItem.chatItems, painterResource(MR.images.ic_forward), showSender = false,  chatInfo = chat.chatInfo) {
        composeState.value = composeState.value.copy(contextItem = ComposeContextItem.NoContextItem)
      }
      is ComposeContextItem.ReportedItem -> ContextItemView(listOf(contextItem.chatItem), painterResource(MR.images.ic_flag), chatInfo = chat.chatInfo, contextIconColor = messageErrorColor(contextItem.chatItem.chatDir.sent)) {
        composeState.value = composeState.value.copy(contextItem = ComposeContextItem.NoContextItem)
      }
    }
  }

  val ownerRelayState = ownerRelayState(chat, chatModel)
  val subscriberRelayState = subscriberRelayState(chat, chatModel)

  val userCantSendReason = rememberUpdatedState(chat.chatInfo.userCantSendReason((ownerRelayState?.noActiveRelays ?: subscriberRelayState?.noActiveRelays) == true))
  val sendMsgEnabled = rememberUpdatedState(userCantSendReason.value == null)
  val nextSendGrpInv = rememberUpdatedState(chat.nextSendGrpInv)
  val emojiEnabled = sendMsgEnabled.value && composeState.value.preview !is ComposePreview.VoicePreview
  LaunchedEffect(emojiEnabled) {
    if (!emojiEnabled) emojiPickerShown.value = false
  }
  KeyChangeEffect(emojiPickerShown.value) {
    if (!emojiPickerShown.value && emojiEnabled) focusRequester?.requestFocus()
  }

  fun onEmoji(emoji: String) {
    if (!composeState.value.inProgress) onMessageChange(composeState.value.message.insertingEmoji(emoji))
  }

  @Composable
  fun CommandsButton() {
    val commandsEnabled = chat.chatInfo.sendMsgEnabled && chat.chatInfo.menuCommands.isNotEmpty()
    IconButton(
      onClick = { showCommandsMenu.value = !showCommandsMenu.value },
      enabled = commandsEnabled
    ) {
      Box(
        modifier = Modifier.size(28.dp).clip(CircleShape),
        contentAlignment = Alignment.Center
      ) {
        Text("//", style = MaterialTheme.typography.h3.copy(fontStyle = FontStyle.Italic, color = if (commandsEnabled) MaterialTheme.colors.primary else MaterialTheme.colors.secondary))
      }
    }
  }

  @Composable
  fun AttachmentButton(outer: Boolean = false) {
    val isGroupAndProhibitedFiles =
      chatsCtx.secondaryContextFilter == null
          && chat.chatInfo is ChatInfo.Group
          && !chat.chatInfo.groupInfo.fullGroupPreferences.files.on(chat.chatInfo.groupInfo.membership)
    val attachmentClicked = if (isGroupAndProhibitedFiles) {
      {
        AlertManager.shared.showAlertMsg(
          title = generalGetString(MR.strings.files_and_media_prohibited),
          text = generalGetString(MR.strings.only_owners_can_enable_files_and_media)
        )
      }
    } else {
      showChooseAttachment
    }
    val attachmentEnabled =
      !composeState.value.attachmentDisabled
          && sendMsgEnabled.value
          && !isGroupAndProhibitedFiles
          && !nextSendGrpInv.value
    if (outer) {
      ComposeOuterActionButton(
        icon = painterResource(MR.images.ic_add),
        contentDescription = stringResource(MR.strings.attach),
        enabled = attachmentEnabled,
        onClick = attachmentClicked
      )
    } else {
      IconButton(
        attachmentClicked,
        enabled = attachmentEnabled,
        modifier = Modifier.size(44.dp)
      ) {
        Icon(
          painterResource(MR.images.ic_add),
          contentDescription = stringResource(MR.strings.attach),
          tint = if (attachmentEnabled) MaterialTheme.colors.onSurface else MaterialTheme.colors.secondary,
          modifier = Modifier.size(24.dp)
        )
      }
    }
  }

  @Composable
  fun ComposeTrailingActions(voiceControlsShown: Boolean) {
    val cInfo = chat.chatInfo
    Row(
      Modifier.padding(end = 4.dp),
      verticalAlignment = Alignment.CenterVertically,
      horizontalArrangement = Arrangement.spacedBy((-4).dp)
    ) {
      val msg = composeState.value.message.text.trim()
      val showAttachment = cInfo !is ChatInfo.Direct || cInfo.contact.profile.peerType != ChatPeerType.Bot || cInfo.featureEnabled(ChatFeature.Files)
      if (cInfo.useCommands && (!showAttachment || msg.isEmpty() || msg.startsWith("/"))) {
        CommandsButton()
      }
      if (showAttachment && !voiceControlsShown) {
        AttachmentButton()
      }
      if (appPlatform.isDesktop) {
        ComposeEmojiButton(emojiPickerShown, emojiEnabled, ::onEmoji)
      }
    }
  }

  val allowedVoiceByPrefs = remember(chat.chatInfo) { chat.chatInfo.featureEnabled(ChatFeature.Voice) }
  LaunchedEffect(allowedVoiceByPrefs) {
    if (!allowedVoiceByPrefs && composeState.value.preview is ComposePreview.VoicePreview) {
      // Voice was disabled right when this user records it, just cancel it
      cancelVoice()
    }
  }
  val needToAllowVoiceToContact = remember(chat.chatInfo) {
    chat.chatInfo is ChatInfo.Direct && with(chat.chatInfo.contact.mergedPreferences.voice) {
      ((userPreference as? ContactUserPref.User)?.preference?.allow == FeatureAllowed.NO || (userPreference as? ContactUserPref.Contact)?.preference?.allow == FeatureAllowed.NO) &&
          contactPreference.allow == FeatureAllowed.YES
    }
  }
  LaunchedEffect(Unit) {
    snapshotFlow { recState.value }
      .distinctUntilChanged()
      .collect {
        when (it) {
          is RecordingState.Started -> onAudioAdded(it.filePath, it.progressMs, false)
          is RecordingState.Finished -> if (it.durationMs > 300) {
            onAudioAdded(it.filePath, it.durationMs, true)
          } else {
            cancelVoice()
          }
          is RecordingState.NotStarted -> {}
        }
      }
  }

  KeyChangeEffect(chatModel.chatId.value) { prevChatId ->
    val cs = composeState.value
    if (cs.liveMessage != null && (cs.message.text.isNotEmpty() || cs.liveMessage.sent)) {
      // the chat is already switched, so the live message goes to the chat with the id it had before the switch
      val liveMessageChat = if (prevChatId == null || prevChatId == chat.id) chat else chatsCtx.getChat(prevChatId)
      // if that chat is gone there is nowhere to send it, and it must not be sent to the chat opened instead
      // cs is captured on this thread, before the compose state is replaced below
      val noticeDue = liveMessageChat != null && chatModel.controller.appPrefs.showAddressSigningNotice.get() && cs.signedForChainAddress(liveMessageChat)
      if (liveMessageChat != null && !noticeDue) sendMessage(null, toChat = liveMessageChat, composed = cs) else clearState()
      resetLinkPreview()
      clearPrevDraft(prevChatId)
      deleteUnusedFiles()
      // the sent message belongs to the chat it was composed in; the chat opened next shows its own draft
      val draft = chatModel.draft.value
      composeState.value = if (draft != null && chatModel.draftChatId.value == draftChatId(chatModel.chatId.value, chatScope)) draft
        else ComposeState(useLinkPreviews = useLinkPreviews)
    } else if (cs.inProgress) {
      clearPrevDraft(prevChatId)
      // the message being sent must not be kept in the compose state, it is shared with the chat opened next;
      // if it fails to send it is restored in this chat or saved as its draft
      clearState()
      // clearState() does not load the draft of the chat opened next, and without this it is never shown and is
      // dropped when that chat is left
      val draft = chatModel.draft.value
      if (draft != null && chatModel.draftChatId.value == draftChatId(chatModel.chatId.value, chatScope)) {
        composeState.value = draft
      }
    } else if (!cs.empty) {
      if (cs.preview is ComposePreview.VoicePreview && !cs.preview.finished) {
        recState.value = RecordingState.NotStarted
        RecorderInterface.stopRecording?.invoke()
        composeState.value = cs.copy(preview = cs.preview.copy(finished = true))
      }
      if (saveLastDraft) {
        chatModel.draft.value = composeState.value
        chatModel.draftChatId.value = draftChatId(prevChatId, chatScope)
      }
      composeState.value = ComposeState(useLinkPreviews = useLinkPreviews)
    } else if (chatModel.draftChatId.value == draftChatId(chatModel.chatId.value, chatScope) && chatModel.draft.value != null) {
      composeState.value = chatModel.draft.value ?: ComposeState(useLinkPreviews = useLinkPreviews)
    } else {
      clearPrevDraft(prevChatId)
      deleteUnusedFiles()
    }
    chatModel.removeLiveDummy()
    CIFile.cachedRemoteFileRequests.clear()
  }
  // Must be composed after KeyChangeEffect above (effects run in composition order),
  // so that on chat switch the previous chat's draft is saved before it is cleared here.
  LaunchedEffect(rememberUpdatedState(chat.chatInfo.sendMsgEnabled).value) {
    if (!chat.chatInfo.sendMsgEnabled) {
      clearCurrentDraft()
      clearState()
    }
  }
  // keep the attach size limit in sync with the chat: the user's active badge raises it, but not in incognito chats where no badge is presented
  LaunchedEffect(chat.chatInfo) {
    val incognito = if (chat.chatInfo.profileChangeProhibited) chat.chatInfo.incognito else chatModel.controller.appPrefs.incognito.get()
    composeState.value = composeState.value.copy(
      maxFileSize = getMaxFileSize(FileProtocol.XFTP, if (incognito) null else chatModel.currentUser.value?.profile),
      sendIncognito = incognito
    )
  }
  if (appPlatform.isDesktop) {
    // the same ComposeView is reused when switching chats, so `chat` captured by onDispose would be the chat opened first, not the current one
    val currentChatId = rememberUpdatedState(chat.id)
    // Don't enable this on Android, it breaks it, This method only works on desktop. For Android there is a `KeyChangeEffect(chatModel.chatId.value)`
    DisposableEffect(Unit) {
      onDispose {
        if (chatModel.sharedContent.value is SharedContent.Forward && saveLastDraft && !composeState.value.empty) {
          chatModel.draft.value = composeState.value
          chatModel.draftChatId.value = draftChatId(currentChatId.value, chatScope)
        }
      }
    }
  }
  // support chat is closed without changing chat id, and then `KeyChangeEffect(chatModel.chatId.value)` doesn't save the draft
  DisposableEffect(Unit) {
    onDispose {
      val cs = composeState.value
      // chat change is handled by KeyChangeEffect, unfinished voice recording should not replace the saved draft
      if (chatScope == null || chatModel.chatId.value != scopeChatId || (cs.preview is ComposePreview.VoicePreview && !cs.preview.finished)) return@onDispose
      if (saveLastDraft && !cs.empty) {
        chatModel.draft.value = cs
        chatModel.draftChatId.value = draftChatId(scopeChatId, chatScope)
      } else clearPrevDraft(scopeChatId)
    }
  }

  @Composable
  fun SendMsgView_(
    disableSendButton: Boolean,
    placeholder: String? = null,
    sendToConnect: (() -> Unit)? = null,
    trailingActions: (@Composable (Boolean) -> Unit)? = null,
    attachmentAction: (@Composable () -> Unit)? = null,
  ) {
    val timedMessageAllowed = remember(chat.chatInfo) { chat.chatInfo.featureEnabled(ChatFeature.TimedMessages) }
    val sendButtonColor =
      if (chat.chatInfo.incognito)
        if (isInDarkTheme()) Indigo else Indigo.copy(alpha = 0.7F)
      else MaterialTheme.colors.primary
    SendMsgView(
      composeState,
      showVoiceRecordIcon = true,
      recState,
      chat.chatInfo is ChatInfo.Direct,
      liveMessageAlertShown = chatModel.controller.appPrefs.liveMessageAlertShown,
      sendMsgEnabled = sendMsgEnabled.value,
      userCantSendReason = userCantSendReason.value,
      sendButtonEnabled = sendMsgEnabled.value && !disableSendButton,
      sendToConnect = sendToConnect,
      hideSendButton = chat.chatInfo.nextConnect && !nextSendGrpInv.value && composeState.value.whitespaceOnly,
      nextConnect = chat.chatInfo.nextConnect,
      needToAllowVoiceToContact = needToAllowVoiceToContact,
      allowedVoiceByPrefs = allowedVoiceByPrefs,
      allowVoiceToContact = ::allowVoiceToContact,
      sendButtonColor = sendButtonColor,
      timedMessageAllowed = timedMessageAllowed,
      showSign = (chat.chatInfo as? ChatInfo.Group)?.groupInfo?.useRelays == true,
      signMessageAlertShown = chatModel.controller.appPrefs.signMessageAlertShown,
      customDisappearingMessageTimePref = chatModel.controller.appPrefs.customDisappearingMessageTime,
      placeholder = if (userCantSendReason.value != null) "" else placeholder ?: composeState.value.placeholder,
      sendMessage = { ttl ->
        val send = {
          sendMessage(ttl)
          resetLinkPreview()
        }
        if (chatModel.controller.appPrefs.showAddressSigningNotice.get() && composeState.value.signedForChainAddress(chat)) showAddressSigningNotice(send, cancel = {}) else send()
      },
      sendSignedMessage = {
        sendMessage(null, sign = true)
        resetLinkPreview()
      },
      sendLiveMessage = if (chat.chatInfo.chatType != ChatType.Local) ::sendLiveMessage else null,
      updateLiveMessage = ::updateLiveMessage,
      cancelLiveMessage = {
        composeState.value = composeState.value.copy(liveMessage = null)
        chatModel.removeLiveDummy()
      },
      editPrevMessage = ::editPrevMessage,
      onFilesPasted = { composeState.onFilesAttached(it) },
      onMessageChange = ::onMessageChange,
      textStyle = textStyle,
      focusRequester = focusRequester,
      trailingActions = trailingActions,
      attachmentAction = attachmentAction,
    )
  }

  @Composable
  fun SendContactRequestView(
    disableSendButton: Boolean,
    icon: ImageResource,
    sendRequest: () -> Unit
  ) {
    Row(
      Modifier.padding(horizontal = DEFAULT_PADDING_HALF),
      verticalAlignment = Alignment.CenterVertically
    ) {
      Box(
        Modifier.weight(1f)
      ) {
        SendMsgView_(
          disableSendButton = disableSendButton,
          placeholder = generalGetString(MR.strings.compose_view_add_message),
          sendToConnect = sendRequest
        )
      }
      if (composeState.value.whitespaceOnly) {
        SimpleButtonIconEnded(
          text = stringResource(MR.strings.compose_view_connect),
          icon = painterResource(icon),
          style = MaterialTheme.typography.body2,
          color = if (composeState.value.inProgress) MaterialTheme.colors.secondary else MaterialTheme.colors.primary,
          disabled = composeState.value.inProgress,
          click = { withApi { sendRequest() } }
        )
      }
    }
  }

  @Composable
  fun ConnectButtonView(
    text: String,
    icon: ImageResource,
    connect: () -> Unit
  ) {
    var modifier = Modifier.height(57.dp).fillMaxWidth()
    modifier = if (composeState.value.inProgress) modifier else modifier.clickable(onClick = { connect() })
    Box(
      modifier,
      contentAlignment = Alignment.Center
    ) {
      Row(
        horizontalArrangement = Arrangement.spacedBy(8.dp),
        verticalAlignment = Alignment.CenterVertically
      ) {
        Icon(
          painterResource(icon),
          contentDescription = null,
          tint = if (composeState.value.inProgress) MaterialTheme.colors.secondary else MaterialTheme.colors.primary
        )
        Text(
          text,
          style = MaterialTheme.typography.body2,
          color = if (composeState.value.inProgress) MaterialTheme.colors.secondary else MaterialTheme.colors.primary
        )
      }
      if (composeState.value.progressByTimeout && chat.chatInfo.groupInfo_?.useRelays != true) {
        Box(
          Modifier.fillMaxWidth().padding(end = DEFAULT_PADDING_HALF),
          contentAlignment = Alignment.CenterEnd
        ) {
          ComposeProgressIndicator()
        }
      }
    }
  }

  @Composable
  fun ContextSendMessageToConnect(s: String) {
    Row(
      Modifier
        .height(60.dp)
        .fillMaxWidth()
        .padding(horizontal = DEFAULT_PADDING),
      verticalAlignment = Alignment.CenterVertically
    ) {
      Icon(
        painterResource(MR.images.ic_chat),
        contentDescription = null,
        modifier = Modifier
          .padding(end = 8.dp)
          .height(20.dp)
          .width(20.dp),
        tint = MaterialTheme.colors.secondary
      )
      Text(s)
    }
  }

  // In case a user sent something, state is in progress, the user rotates a screen to different orientation.
  // Without clearing the state the user will be unable to send anything until re-enters ChatView
  LaunchedEffect(Unit) {
    if (composeState.value.inProgress) {
      clearState()
    }
  }

  LaunchedEffect(chatModel.sharedContent.value) {
    // Important. If it's null, don't do anything, chat is not closed yet but will be after a moment
    if (chatModel.chatId.value == null) return@LaunchedEffect

    when (val shared = chatModel.sharedContent.value) {
      is SharedContent.Text -> onMessageChange(ComposeMessage(shared.text))
      is SharedContent.Media -> composeState.processPickedMedia(shared.uris, shared.text)
      is SharedContent.File -> composeState.processPickedFile(shared.uri, shared.text)
      is SharedContent.Forward -> composeState.value = composeState.value.copy(
        contextItem = ComposeContextItem.ForwardingItems(shared.chatItems, shared.fromChatInfo),
        preview = if (composeState.value.preview is ComposePreview.CLinkPreview) composeState.value.preview else ComposePreview.NoPreview
      )
      is SharedContent.ChatLink -> {
        val cInfo = chat.chatInfo
        val sendAsGroup = cInfo.sendAsGroup
        withBGApi {
          val mc = chatModel.controller.apiShareChatMsgContent(
            chat.remoteHostId, ChatType.Group, shared.groupInfo.groupId,
            cInfo.chatType, cInfo.apiId,
            cInfo.groupChatScope(), sendAsGroup
          )
          if (mc is MsgContent.MCChat) {
            composeState.value = composeState.value.copy(
              preview = ComposePreview.ChatLinkPreview(mc.chatLink, mc.ownerSig)
            )
          }
        }
      }
      is SharedContent.MyAddress -> {
        val cInfo = chat.chatInfo
        val sendAsGroup = cInfo.sendAsGroup
        withBGApi {
          val mc = chatModel.controller.apiShareMyAddress(
            chat.remoteHostId,
            cInfo.chatType, cInfo.apiId,
            cInfo.groupChatScope(), sendAsGroup
          )
          if (mc is MsgContent.MCChat) {
            composeState.value = composeState.value.copy(
              preview = ComposePreview.ChatLinkPreview(mc.chatLink, mc.ownerSig)
            )
          }
        }
      }
      null -> {}
    }
    chatModel.sharedContent.value = null
  }

  LaunchedEffect(composeState.value.inProgress) {
    val newProgressByTimeout = if (composeState.value.inProgress) {
      delay(1000)
      composeState.value.inProgress
    } else {
      false
    }
    composeState.value = composeState.value.copy(progressByTimeout = newProgressByTimeout)
  }

  val relayListExpanded = remember { mutableStateOf(false) }

  Column {
    val currentUser = chatModel.currentUser.value
    if (chat.chatInfo.nextConnectPrepared && !composeState.value.inProgress && currentUser != null) {
      ComposeContextProfilePickerView(
        rhId = rhId,
        chat = chat,
        currentUser = currentUser
      )
    }

    val gInfo = (chat.chatInfo as? ChatInfo.Group)?.groupInfo
    if (gInfo != null && gInfo.useRelays
      && gInfo.membership.memberStatus !in listOf(GroupMemberStatus.MemRejected, GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)
    ) {
      if (gInfo.membership.memberRole == GroupMemberRole.Owner) {
        ownerRelayState?.let { s ->
          if (s.relays.isEmpty() || s.activeCount < s.relays.size) {
            OwnerChannelRelayBar(chatModel, s.relays, s.activeCount, s.failedCount, s.removedCount, relayListExpanded)
          }
        }
      } else {
        subscriberRelayState?.let { s ->
          val showProgress = !gInfo.nextConnectPrepared || composeState.value.inProgress
          val resolvedCount = s.connectedCount + s.removedCount + s.failedCount
          if (s.total == 0 || s.removedCount + s.failedCount > 0 || resolvedCount < s.total) {
            SubscriberChannelRelayBar(s.hostnames, s.relayMembers, s.connectedCount, s.removedCount, s.failedCount, s.total, showProgress, relayListExpanded)
          }
        }
      }
    }

    if (
      chat.chatInfo is ChatInfo.Group
      && chatsCtx.secondaryContextFilter is SecondaryContextFilter.GroupChatScopeContext
      && chatsCtx.secondaryContextFilter.groupScopeInfo is GroupChatScopeInfo.MemberSupport
      && chatsCtx.secondaryContextFilter.groupScopeInfo.groupMember_ != null
      && chatsCtx.secondaryContextFilter.groupScopeInfo.groupMember_.memberPending
      && composeState.value.contextItem == ComposeContextItem.NoContextItem
      && composeState.value.preview == ComposePreview.NoPreview
    ) {
      ComposeContextPendingMemberActionsView(
        rhId = rhId,
        groupInfo = chat.chatInfo.groupInfo,
        member = chatsCtx.secondaryContextFilter.groupScopeInfo.groupMember_
      )
    }

    val ctx = composeState.value.contextItem
    if (ctx is ComposeContextItem.ReportedItem) {
      ReportReasonView(ctx.reason)
    }

    val simplexLinkProhibited = chatsCtx.secondaryContextFilter == null && hasSimplexLink.value && !chat.groupFeatureEnabled(GroupFeature.SimplexLinks)
    val fileProhibited = chatsCtx.secondaryContextFilter == null && composeState.value.attachmentPreview && !chat.groupFeatureEnabled(GroupFeature.Files)
    val voiceProhibited = composeState.value.preview is ComposePreview.VoicePreview && !chat.chatInfo.featureEnabled(ChatFeature.Voice)
    val disableSendButton = simplexLinkProhibited || fileProhibited || voiceProhibited
    if (composeState.value.preview !is ComposePreview.VoicePreview || composeState.value.editing) {
      if (simplexLinkProhibited) {
        MsgNotAllowedView(generalGetString(MR.strings.simplex_links_not_allowed), icon = painterResource(MR.images.ic_link))
      } else if (fileProhibited) {
        MsgNotAllowedView(generalGetString(MR.strings.files_and_media_not_allowed), icon = painterResource(MR.images.ic_draft))
      } else if (voiceProhibited) {
        MsgNotAllowedView(generalGetString(MR.strings.voice_messages_not_allowed), icon = painterResource(MR.images.ic_mic))
      }
      contextItemView()
      when {
        composeState.value.editing && composeState.value.preview is ComposePreview.VoicePreview -> {}
        composeState.value.editing && composeState.value.preview is ComposePreview.FilePreview -> {}
        else -> previewView()
      }
    } else {
      Box {
        Box(Modifier.align(Alignment.TopStart).padding(bottom = 69.dp)) {
          contextItemView()
        }
        Box(Modifier.align(Alignment.BottomStart)) {
          previewView()
        }
      }
    }

    Surface(color = MaterialTheme.colors.background, contentColor = MaterialTheme.colors.onSurface) {
      Divider(color = outlineVariantColor().copy(alpha = 0.5f))
      if (chat.chatInfo is ChatInfo.Group && chat.chatInfo.groupInfo.nextConnectPrepared) {
        if (chat.chatInfo.groupInfo.businessChat == null) {
          val isChannel = chat.chatInfo.groupInfo.useRelays
          ConnectButtonView(
            text = stringResource(if (isChannel) MR.strings.compose_view_join_channel else MR.strings.compose_view_join_group),
            icon = if (isChannel) MR.images.ic_bigtop_updates else MR.images.ic_group_filled,
            connect = { withApi { connectPreparedGroup() } }
          )
        } else {
          SendContactRequestView(
            disableSendButton = disableSendButton,
            icon = MR.images.ic_work_filled,
            sendRequest = { withApi { connectPreparedGroup() } }
          )
        }
      } else if (nextSendGrpInv.value) {
        Column {
          ContextSendMessageToConnect(generalGetString(MR.strings.compose_send_direct_message_to_connect))
          Divider()
          Row(verticalAlignment = Alignment.Bottom) {
            SendMsgView_(
              disableSendButton = disableSendButton,
              sendToConnect = { withApi { sendMemberContactInvitation() } },
              trailingActions = { voiceControlsShown -> ComposeTrailingActions(voiceControlsShown) },
              attachmentAction = { AttachmentButton(outer = true) },
            )
          }
        }
      } else if (
        chat.chatInfo is ChatInfo.Direct
        && chat.chatInfo.contact.nextConnectPrepared
        && chat.chatInfo.contact.preparedContact != null
      ) {
        when (chat.chatInfo.contact.preparedContact.uiConnLinkType) {
          ConnectionMode.Inv ->
            ConnectButtonView(
              text = stringResource(MR.strings.compose_view_connect),
              icon = MR.images.ic_person_add_filled,
              connect = { withApi { sendConnectPreparedContact() } }
            )
          ConnectionMode.Con ->
            if (chat.chatInfo.contact.isBot) {
              ConnectButtonView(
                text = stringResource(MR.strings.compose_view_connect),
                icon = MR.images.ic_bolt_filled,
                connect = { withApi { sendConnectPreparedContact() } }
              )
            } else {
              SendContactRequestView(
                disableSendButton = disableSendButton,
                icon = MR.images.ic_person_add_filled,
                sendRequest = { showSendConnectPreparedContactAlert() }
              )
            }
        }
      } else if (
        chat.chatInfo is ChatInfo.Direct
        && chat.chatInfo.contact.nextAcceptContactRequest
        && chat.chatInfo.contact.contactRequestId != null
      ) {
        ComposeContextContactRequestActionsView(
          rhId = rhId,
          contactRequestId = chat.chatInfo.contact.contactRequestId
        )
      } else if (
        chat.chatInfo is ChatInfo.Direct
        && chat.chatInfo.contact.nextAcceptContactRequest
        && chat.chatInfo.contact.groupDirectInv != null
      ) {
        ComposeContextMemberContactActionsView(
          rhId = rhId,
          contact = chat.chatInfo.contact,
          groupDirectInv = chat.chatInfo.contact.groupDirectInv
        )
      } else {
        Row(verticalAlignment = Alignment.Bottom) {
          val broadcastPlaceholder = (chat.chatInfo as? ChatInfo.Group)?.groupInfo?.let { gi ->
            if (gi.useRelays && gi.membership.memberRole >= GroupMemberRole.Owner && chat.chatInfo.groupChatScope() == null) generalGetString(MR.strings.compose_view_broadcast)
            else null
          }
          SendMsgView_(
            disableSendButton = disableSendButton,
            placeholder = broadcastPlaceholder,
            trailingActions = { voiceControlsShown -> ComposeTrailingActions(voiceControlsShown) },
            attachmentAction = { AttachmentButton(outer = true) },
          )
        }
      }
    }
  }
}

private fun hasChainAddress(formattedText: List<FormattedText>?): Boolean =
  formattedText.orEmpty().any { it.format is Format.ChainAddressLink }

fun showAddressSigningNotice(send: () -> Unit, cancel: () -> Unit) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = generalGetString(MR.strings.address_signing_notice_title),
    text = generalGetString(MR.strings.address_signing_notice_desc),
    onDismissRequest = cancel,
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          send()
        }) {
          Text(stringResource(MR.strings.sign_and_send), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
          chatModel.controller.appPrefs.showAddressSigningNotice.set(false)
          send()
        }) {
          Text(stringResource(MR.strings.dont_show_again), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
          cancel()
        }) {
          Text(stringResource(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
      }
    }
  )
}

private fun showLinkPreviewsConfirmAlert(socksEnabled: Boolean, onChoice: (Boolean?) -> Unit) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = generalGetString(MR.strings.link_previews_alert_title),
    text = AnnotatedString(
      if (socksEnabled)
        generalGetString(MR.strings.link_previews_alert_desc) + "\n\n" + generalGetString(MR.strings.link_previews_alert_desc_socks)
      else
        generalGetString(MR.strings.link_previews_alert_desc)
    ),
    onDismissRequest = { onChoice(null) },
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          onChoice(false)
        }) {
          Text(stringResource(MR.strings.link_previews_alert_disable), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
          onChoice(true)
        }) {
          Text(stringResource(MR.strings.link_previews_alert_enable), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = if (socksEnabled) MaterialTheme.colors.primary else MaterialTheme.colors.error)
        }
//        SectionItemView({
//          AlertManager.shared.hideAlert()
//          onChoice(null)
//        }) {
//          Text(stringResource(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.onBackground)
//        }
      }
    }
  )
}

@Composable
private fun OwnerChannelRelayBar(
  chatModel: ChatModel,
  relays: List<GroupRelay>,
  activeCount: Int,
  failedCount: Int,
  removedCount: Int,
  relayListExpanded: MutableState<Boolean>
) {
  val total = relays.size
  val allBroken = activeCount == 0 && (failedCount + removedCount) == total
  val members = chatModel.groupMembers.value.associateBy { it.groupMemberId }
  val sorted = relays.map { relay -> relay to members[relay.groupMemberId] }.sortedBy { relayDisplayName(it.first) }
  Column(Modifier.background(surfaceContainerHighColor())) {
    RelayBarHeader(relayListExpanded) {
      if (!allBroken && activeCount + failedCount + removedCount < total) {
        RelayProgressIndicator(active = activeCount, total = total)
      }
      if (total == 0) {
        Text(generalGetString(MR.strings.relay_bar_no_relays), color = MaterialTheme.colors.secondary)
        Icon(
          painterResource(MR.images.ic_warning),
          contentDescription = null,
          tint = WarningOrange,
          modifier = Modifier.size(18.dp)
        )
      } else if (allBroken) {
        val statusText = if (removedCount == total) {
          generalGetString(MR.strings.relay_bar_all_relays_removed)
        } else if (failedCount == total) {
          generalGetString(MR.strings.relay_bar_all_relays_failed)
        } else {
          generalGetString(MR.strings.relay_bar_no_active_relays)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
        Icon(
          painterResource(MR.images.ic_warning),
          contentDescription = null,
          tint = WarningOrange,
          modifier = Modifier.size(18.dp)
        )
      } else if (activeCount + failedCount + removedCount >= total) {
        val statusText = if (failedCount > 0 && removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_relays_not_active), failedCount + removedCount)
        } else if (failedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_relays_failed), failedCount)
        } else {
          String.format(generalGetString(MR.strings.relay_bar_relays_removed), removedCount)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
      } else {
        val statusText = if (failedCount > 0 && removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_active_with_errors), activeCount, total, failedCount + removedCount)
        } else if (failedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_active_with_failures), activeCount, total, failedCount)
        } else if (removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_active_with_removed), activeCount, total, removedCount)
        } else {
          String.format(generalGetString(MR.strings.relay_bar_active), activeCount, total)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
      }
    }
    if (relayListExpanded.value) {
      if (allBroken) {
        Text(
          generalGetString(MR.strings.relay_bar_owner_no_delivery),
          modifier = Modifier.fillMaxWidth().padding(start = 12.dp, end = DEFAULT_PADDING, bottom = 4.dp),
          color = MaterialTheme.colors.secondary,
          fontSize = 12.sp
        )
      }
      sorted.forEach { (relay, m) ->
        val failedErr = m?.activeConn?.connFailedErr
        RelayBarDetailRow(
          onClick = if (failedErr != null) {
            {
              AlertManager.shared.showAlertMsg(
                title = generalGetString(MR.strings.relay_connection_failed),
                text = failedErr
              )
            }
          } else null
        ) {
          Text(
            relayDisplayName(relay),
            color = MaterialTheme.colors.secondary,
            fontSize = 12.sp
          )
          Spacer(Modifier.weight(1f))
          RelayStatusIndicator(relay.relayStatus, connFailed = failedErr != null, memberStatus = m?.memberStatus)
        }
      }
    }
  }
}

@Composable
private fun SubscriberChannelRelayBar(
  hostnames: List<String>,
  relayMembers: List<GroupMember>,
  connectedCount: Int,
  removedCount: Int,
  failedCount: Int,
  total: Int,
  showProgress: Boolean,
  relayListExpanded: MutableState<Boolean>
) {
  val errorCount = removedCount + failedCount
  val allBroken = connectedCount == 0 && errorCount == total
  Column(Modifier.background(surfaceContainerHighColor())) {
    RelayBarHeader(relayListExpanded) {
      if (total == 0) {
        Text(generalGetString(MR.strings.relay_bar_no_relays), color = MaterialTheme.colors.secondary)
        Icon(
          painterResource(MR.images.ic_warning),
          contentDescription = null,
          tint = WarningOrange,
          modifier = Modifier.size(18.dp)
        )
      } else if (allBroken) {
        val statusText = if (removedCount == total) {
          generalGetString(MR.strings.relay_bar_all_relays_removed)
        } else if (failedCount == total) {
          generalGetString(MR.strings.relay_bar_all_relays_failed)
        } else {
          generalGetString(MR.strings.relay_bar_no_active_relays)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
        Icon(
          painterResource(MR.images.ic_warning),
          contentDescription = null,
          tint = WarningOrange,
          modifier = Modifier.size(18.dp)
        )
      } else if (connectedCount + removedCount + failedCount >= total && errorCount > 0) {
        val statusText = if (failedCount > 0 && removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_relays_not_active), failedCount + removedCount)
        } else if (failedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_relays_failed), failedCount)
        } else {
          String.format(generalGetString(MR.strings.relay_bar_relays_removed), removedCount)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
      } else {
        if (showProgress && connectedCount + errorCount < total) {
          RelayProgressIndicator(active = connectedCount, total = total)
        }
        val statusText = if (failedCount > 0 && removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_connected_with_errors), connectedCount, total, errorCount)
        } else if (failedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_connected_with_failures), connectedCount, total, failedCount)
        } else if (removedCount > 0) {
          String.format(generalGetString(MR.strings.relay_bar_connected_with_removed), connectedCount, total, removedCount)
        } else {
          String.format(generalGetString(MR.strings.relay_bar_connected), connectedCount, total)
        }
        Text(statusText, color = MaterialTheme.colors.secondary)
      }
    }
    if (relayListExpanded.value) {
      if (allBroken) {
        Text(
          generalGetString(MR.strings.relay_bar_subscriber_waiting),
          modifier = Modifier.fillMaxWidth().padding(start = 12.dp, end = DEFAULT_PADDING, bottom = 4.dp),
          color = MaterialTheme.colors.secondary,
          fontSize = 12.sp
        )
      }
      if (relayMembers.isEmpty()) {
        hostnames.forEach { relay ->
          RelayBarDetailRow {
            Text(
              String.format(generalGetString(MR.strings.via_relay_hostname), hostFromRelayLink(relay)),
              color = MaterialTheme.colors.secondary,
              fontSize = 12.sp
            )
            Spacer(Modifier.weight(1f))
          }
        }
      } else {
        relayMembers.forEach { m ->
          val host = m.relayLink?.let { hostFromRelayLink(it) }
          val failedErr = m.activeConn?.connFailedErr
          RelayBarDetailRow(
            onClick = if (failedErr != null) {
              {
                AlertManager.shared.showAlertMsg(
                  title = generalGetString(MR.strings.relay_connection_failed),
                  text = failedErr
                )
              }
            } else null
          ) {
            Text(
              String.format(generalGetString(MR.strings.via_relay_hostname), host ?: m.chatViewName),
              color = MaterialTheme.colors.secondary,
              fontSize = 12.sp
            )
            Spacer(Modifier.weight(1f))
            val (statusText, statusColor) = relayConnStatus(m)
            androidx.compose.foundation.Canvas(Modifier.size(8.dp)) {
              drawCircle(color = statusColor)
            }
            Spacer(Modifier.width(4.dp))
            Text(statusText, color = MaterialTheme.colors.secondary, fontSize = 12.sp)
            if (failedErr != null) {
              Spacer(Modifier.width(4.dp))
              Icon(
                painterResource(MR.images.ic_error),
                contentDescription = null,
                tint = MaterialTheme.colors.primary,
                modifier = Modifier.size(14.dp)
              )
            }
          }
        }
      }
    }
  }
}

@Composable
private fun RelayBarHeader(
  expanded: MutableState<Boolean>,
  content: @Composable RowScope.() -> Unit
) {
  Row(
    modifier = Modifier
      .fillMaxWidth()
      .clickable { expanded.value = !expanded.value }
      .padding(start = 12.dp, end = DEFAULT_PADDING_HALF, top = 8.dp, bottom = if (expanded.value) 4.dp else 8.dp),
    horizontalArrangement = Arrangement.spacedBy(8.dp),
    verticalAlignment = Alignment.CenterVertically
  ) {
    content()
    Spacer(Modifier.weight(1f))
    Icon(
      painterResource(if (expanded.value) MR.images.ic_chevron_down else MR.images.ic_chevron_up),
      contentDescription = null,
      tint = MaterialTheme.colors.secondary,
      modifier = Modifier.size(20.dp)
    )
  }
}

@Composable
private fun RelayBarDetailRow(
  onClick: (() -> Unit)? = null,
  content: @Composable RowScope.() -> Unit
) {
  val modifier = Modifier
    .fillMaxWidth()
    .padding(horizontal = 12.dp, vertical = 2.dp)
  Row(
    modifier = if (onClick != null) modifier.clickable(onClick = onClick) else modifier,
    verticalAlignment = Alignment.CenterVertically
  ) {
    content()
  }
}

private fun ownerRelayState(chat: Chat, chatModel: ChatModel): OwnerRelayState? {
  val gInfo = (chat.chatInfo as? ChatInfo.Group)?.groupInfo ?: return null
  if (!gInfo.useRelays || gInfo.membership.memberRole != GroupMemberRole.Owner ||
    gInfo.membership.memberStatus in listOf(GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)
  ) return null
  if (ChannelRelaysModel.groupId.value != gInfo.groupId) return null
  val relays = ChannelRelaysModel.groupRelays.toList()
  if (relays.isEmpty()) return OwnerRelayState(emptyList(), 0, 0, 0, true)
  val relayMembers = relays.map { relay ->
    relay to chatModel.groupMembers.value.firstOrNull { it.groupMemberId == relay.groupMemberId }
  }
  val removedCount = relayMembers.count { (_, m) -> relayMemberRemoved(m?.memberStatus) }
  val activeCount = relayMembers.count { (relay, m) -> !relayMemberRemoved(m?.memberStatus) && relay.relayStatus == RelayStatus.Active && m?.activeConn?.connFailedErr == null }
  val failedCount = relayMembers.count { (_, m) -> !relayMemberRemoved(m?.memberStatus) && m?.activeConn?.connFailedErr != null }
  val noActiveRelays = activeCount == 0 && (failedCount + removedCount) == relays.size
  return OwnerRelayState(relays, activeCount, failedCount, removedCount, noActiveRelays)
}

private data class OwnerRelayState(
  val relays: List<GroupRelay>,
  val activeCount: Int,
  val failedCount: Int,
  val removedCount: Int,
  val noActiveRelays: Boolean
)

private fun subscriberRelayState(chat: Chat, chatModel: ChatModel): SubscriberRelayState? {
  val gInfo = (chat.chatInfo as? ChatInfo.Group)?.groupInfo ?: return null
  if (!gInfo.useRelays || gInfo.membership.memberRole == GroupMemberRole.Owner ||
    gInfo.membership.memberStatus in listOf(GroupMemberStatus.MemRejected, GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)
  ) return null
  val hostnames = (chatModel.channelRelayHostnames[gInfo.groupId] ?: emptyList()).sorted()
  val relayMembers = chatModel.groupMembers.value
    .filter { it.memberRole == GroupMemberRole.Relay && it.memberStatus !in listOf(GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted) }
    .sortedBy { hostFromRelayLink(it.relayLink ?: "") }
  val removedCount = relayMembers.count { relayMemberRemoved(it.memberStatus) }
  val connectedCount = relayMembers.count { !relayMemberRemoved(it.memberStatus) && it.activeConn?.connStatus == ConnStatus.Ready && it.activeConn?.connFailedErr == null }
  val failedCount = relayMembers.count { !relayMemberRemoved(it.memberStatus) && it.activeConn?.connFailedErr != null }
  val total = if (relayMembers.isNotEmpty()) relayMembers.size else hostnames.size
  if (total == 0 && !chatModel.membersLoaded.value) return null
  val noActiveRelays = connectedCount == 0 && (removedCount + failedCount) == total
  return SubscriberRelayState(hostnames, relayMembers, connectedCount, removedCount, failedCount, total, noActiveRelays)
}

private data class SubscriberRelayState(
  val hostnames: List<String>,
  val relayMembers: List<GroupMember>,
  val connectedCount: Int,
  val removedCount: Int,
  val failedCount: Int,
  val total: Int,
  val noActiveRelays: Boolean
)

private fun relayMemberRemoved(status: GroupMemberStatus?): Boolean =
  status in listOf(GroupMemberStatus.MemLeft, GroupMemberStatus.MemRemoved, GroupMemberStatus.MemGroupDeleted)

