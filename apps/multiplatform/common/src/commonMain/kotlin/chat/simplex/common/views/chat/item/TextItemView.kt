package chat.simplex.common.views.chat.item

import SectionItemView
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.text.BasicText
import androidx.compose.foundation.text.InlineTextContent
import androidx.compose.foundation.text.appendInlineContent
import androidx.compose.material.Icon
import androidx.compose.material.MaterialTheme
import androidx.compose.material.Text
import androidx.compose.material.TextButton
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.draw.drawWithContent
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.geometry.toRect
import androidx.compose.ui.graphics.BlendMode
import androidx.compose.ui.graphics.Brush
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ColorFilter
import androidx.compose.ui.graphics.ColorMatrix
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.ImageShader
import androidx.compose.ui.graphics.Paint
import androidx.compose.ui.graphics.ShaderBrush
import androidx.compose.ui.graphics.TileMode
import androidx.compose.ui.graphics.drawscope.ContentDrawScope
import androidx.compose.ui.graphics.drawscope.clipPath
import androidx.compose.ui.graphics.drawscope.clipRect
import androidx.compose.ui.graphics.drawscope.drawIntoCanvas
import androidx.compose.ui.graphics.drawscope.rotate
import androidx.compose.ui.graphics.drawscope.scale
import androidx.compose.ui.input.pointer.*
import androidx.compose.ui.layout.*
import androidx.compose.ui.node.DrawModifierNode
import androidx.compose.ui.node.LayoutModifierNode
import androidx.compose.ui.node.ModifierNodeElement
import androidx.compose.ui.node.invalidateDraw
import androidx.compose.ui.node.invalidateMeasurement
import androidx.compose.ui.platform.*
import androidx.compose.ui.text.*
import androidx.compose.ui.text.AnnotatedString.Range
import androidx.compose.ui.text.font.*
import androidx.compose.ui.text.style.*
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.LayoutDirection
import androidx.compose.ui.unit.constrainHeight
import androidx.compose.ui.unit.TextUnit
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.em
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.ui.theme.CurrentColors
import androidx.compose.ui.graphics.luminance
import chat.simplex.common.ui.theme.DEFAULT_PADDING
import chat.simplex.common.ui.theme.SimpleXThemeOverride
import chat.simplex.common.ui.theme.ThemeManager
import chat.simplex.common.ui.theme.WarningOrange
import chat.simplex.common.ui.theme.appColors
import chat.simplex.common.views.chat.ItemSelection
import chat.simplex.common.views.chat.SelectionHighlightColor
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.QRCode
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import kotlinx.coroutines.*
import kotlin.math.min
import kotlin.math.roundToInt

val reserveTimestampStyle = SpanStyle(color = Color.Transparent)
val boldFont = SpanStyle(fontWeight = FontWeight.Medium)

@Composable
fun messageTextColor(sent: Boolean = false): Color {
  val base = MaterialTheme.colors.onSurface.copy(alpha = if (MaterialTheme.colors.isLight) 1f else 0.95f)
  return if (sent) {
    val bg = MaterialTheme.appColors.sentMessage
    if (bg.luminance() > 0.5f) {
      if (MaterialTheme.colors.isLight) MaterialTheme.colors.onSurface else Color(0xFF1B1D1D)
    } else {
      Color.White
    }
  } else {
    base
  }
}

fun bubbleContentColor(background: Color, fallback: Color): Color =
  if (background.luminance() > 0.5f) fallback else Color.White

@Composable
fun messageSecondaryColor(sent: Boolean = false): Color =
  if (sent) messageTextColor(true).copy(alpha = 0.78f) else MaterialTheme.colors.secondary

@Composable
fun messageLinkColor(sent: Boolean = false): Color =
  if (sent) messageTextColor(true) else MaterialTheme.colors.primary

@Composable
fun messageErrorColor(sent: Boolean = false): Color =
  if (!sent) {
    MaterialTheme.colors.error
  } else {
    val bg = MaterialTheme.appColors.sentMessage
    if (bg.luminance() > 0.5f) MaterialTheme.colors.error else Color(0xFFFFB4AB)
  }

@Composable
fun messageFormattedColor(color: Color, sent: Boolean = false): Color {
  if (!sent) return color
  val bg = MaterialTheme.appColors.sentMessage.luminance()
  val fg = color.luminance()
  val contrast = if (bg > fg) (bg + 0.05f) / (fg + 0.05f) else (fg + 0.05f) / (bg + 0.05f)
  return if (contrast < 3f) messageTextColor(true) else color
}

fun appendSender(b: AnnotatedString.Builder, sender: String?, senderBold: Boolean) {
  if (sender != null) {
    if (senderBold) b.withStyle(boldFont) { append(sender) }
    else b.append(sender)
    b.append(": ")
  }
}

private fun openMarkdownModal(modal: Format.Modal) {
  when (modal.modalName) {
    Format.Modal.Description -> showFullProfileDescription(modal.text)
  }
}

private fun showFullProfileDescription(description: String) {
  if (ModalManager.end.isTopModalOpen(ModalViewId.PROFILE_DESCRIPTION)) ModalManager.end.closeModal()
  ModalManager.end.showModalCloseable(id = ModalViewId.PROFILE_DESCRIPTION) { _ ->
    key(this) {
      ColumnWithScrollBar {
        AppBarTitle(generalGetString(MR.strings.profile_description__field))
        val parsed = parseToMarkdownText(description)
        MarkdownText(
          description,
          parsed?.formattedText,
          parsed?.markdownBlocks,
          toggleSecrets = true,
          style = MaterialTheme.typography.body1.copy(color = MaterialTheme.colors.onBackground, lineHeight = 22.sp),
          uriHandler = LocalUriHandler.current,
          linkMode = chatModel.simplexLinkMode.value,
          modifier = Modifier.padding(horizontal = DEFAULT_PADDING).padding(bottom = DEFAULT_PADDING),
          blockLayout = true,
        )
      }
    }
  }
}

sealed class FullMessage {
  class Text(val item: ChatItem): FullMessage()
  class MarkedDeleted(val item: ChatItem): FullMessage()
  object Closed: FullMessage()
}

fun fullMessage(items: List<ChatItem>, opened: ChatItem): FullMessage {
  val item = items.firstOrNull { it.id == opened.id } ?: return FullMessage.Closed
  return if (item.meta.itemDeleted != null && (opened.meta.itemDeleted == null || item.isDeletedContent)) FullMessage.MarkedDeleted(item)
  else FullMessage.Text(item)
}

fun showFullMessage(chatsCtx: ChatModel.ChatsContext, chat: Chat, ci: ChatItem, editCommandMsg: ((String) -> Unit)?) {
  val current = { fullMessage(chatsCtx.chatItems.value, ci) }
  val layout = chat.chatInfo.activeChatLayout(chatModel.currentUser.value)
  if (appPlatform.isDesktop && ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE)) ModalManager.center.closeModal()
  ModalManager.center.showModalCloseable(id = ModalViewId.FULL_MESSAGE, endButtons = {
    (current() as? FullMessage.Text)?.let { MarkdownFileCopyButton(it.item.content.text, it.item.content.text.encodeToByteArray().size, maxSize = null) }
  }) { close ->
    val chatInfo = chat.chatInfo
    when (val m = current()) {
      is FullMessage.Closed -> LaunchedEffect(Unit) { close() }
      is FullMessage.MarkedDeleted -> FullMessageScreen(chat, m.item, layout) {
        MarkedDeletedItemView(chatsCtx, m.item, chatInfo, chatInfo.timedMessagesTTL, remember { mutableStateOf(true) }, showViaProxy = false, showTimestamp = true)
      }
      is FullMessage.Text -> FullMessageScreen(chat, m.item, layout) {
        MarkdownText(
          itemText(m.item), m.item.formattedText, m.item.markdownBlocks,
          mentions = m.item.mentions,
          userMemberId = if (chatInfo is ChatInfo.Group) chatInfo.groupInfo.membership.memberId else null,
          messageSigned = m.item.messageSigned,
          toggleSecrets = true,
          sendCommandMsg = if (chatInfo.commandsTappable) { { msg -> sendCommandMsg(chatsCtx, chat, msg) } } else null,
          editCommandMsg = editCommandMsg?.let { edit -> { msg: String -> close(); edit(msg) } },
          style = MaterialTheme.typography.body1.copy(color = MaterialTheme.colors.onBackground, lineHeight = 22.sp),
          uriHandler = LocalUriHandler.current,
          linkMode = chatModel.simplexLinkMode.value,
          modifier = Modifier.padding(horizontal = DEFAULT_PADDING).padding(bottom = DEFAULT_PADDING),
          prefix = itemPrefix(m.item),
          stripLink = (m.item.content.msgContent as? MsgContent.MCChat)?.chatLink?.connLinkStr,
          blockLayout = true,
          cardColor = MaterialTheme.appColors.receivedQuote
        )
      }
    }
  }
}

@Composable
private fun FullMessageScreen(chat: Chat, item: ChatItem, layout: ChatLayoutMode, content: @Composable () -> Unit) {
  val chatInfo = chat.chatInfo
  val perChatTheme = remember(chatInfo, CurrentColors.value.base) { if (chatInfo is ChatInfo.Direct) chatInfo.contact.uiThemes?.preferredMode(!CurrentColors.value.colors.isLight) else if (chatInfo is ChatInfo.Group) chatInfo.groupInfo.uiThemes?.preferredMode(!CurrentColors.value.colors.isLight) else null }
  val overrides = if (perChatTheme != null) ThemeManager.currentColors(null, perChatTheme, chatModel.currentUser.value?.uiThemes, appPrefs.themeOverrides.get()) else null
  CompositionLocalProvider(LocalChatLayout provides layout, LocalBubbleLayout provides (layout != ChatLayoutMode.Terminal)) {
    SimpleXThemeOverride(overrides ?: CurrentColors.collectAsState().value) {
      ColumnWithScrollBar {
        AppBarTitle(generalGetString(if (item.localNote) MR.strings.saved_message_title else if (item.chatDir.sent) MR.strings.sent_message else MR.strings.received_message))
        content()
      }
    }
  }
}

private val noTyping: AnnotatedString = AnnotatedString("   ")

private val typingIndicators: List<AnnotatedString> = listOf(
  typing(FontWeight.Black) + typing() + typing(),
  typing(FontWeight.Bold) + typing(FontWeight.Black) + typing(),
  typing() + typing(FontWeight.Bold) + typing(FontWeight.Black),
  typing() + typing() + typing(FontWeight.Bold)
)


private fun typingIndicator(recent: Boolean, typingIdx: Int, color: Color): AnnotatedString = buildAnnotatedString {
  pushStyle(SpanStyle(color = color, fontFamily = FontFamily.Monospace, letterSpacing = (-1).sp))
  append(if (recent) typingIndicators[typingIdx] else noTyping)
}

private fun typing(w: FontWeight = FontWeight.Light): AnnotatedString =
  AnnotatedString(".", SpanStyle(fontWeight = w))

// Display text for a single formatted segment — must be coordinated with MarkdownText.
fun segmentDisplayText(ft: FormattedText, mentions: Map<String, CIMention>?, linkMode: SimplexLinkMode, messageSigned: Boolean = true, commands: Boolean = false): String =
  when (ft.format) {
    is Format.Mention -> {
      val mention = mentions?.get(ft.format.memberName)
      if (mention?.memberRef != null) {
        val name = if (mention.memberRef.localAlias.isNullOrEmpty()) mention.memberRef.displayName
          else "${mention.memberRef.localAlias} (${mention.memberRef.displayName})"
        mentionText(name)
      } else if (mention != null) mentionText(ft.format.memberName)
      else ft.text
    }
    is Format.Uri -> displayedUri(ft.text)
    is Format.HyperLink -> ft.format.showText ?: ft.text
    is Format.SimplexLink -> {
      val t = ft.format.showText
        ?: if (linkMode == SimplexLinkMode.DESCRIPTION) ft.format.linkType.description else null
      if (t != null) "$t ${ft.format.viaHosts}" else ft.text
    }
    is Format.ChainAddressLink -> ft.format.linkText(messageSigned).shown
    is Format.Command ->
      if (!commands) ft.text
      else if (ft.format.edit) "/${ft.format.commandStr}\u2060✎"
      else "/${ft.format.commandStr}"
    is Format.Escape -> ""
    is Format.Markup -> ft.format.token.drawnText
    else -> ft.text
  }

class FoldLimits(val maxLines: Int, val shownLines: Int)

fun foldLimits(meta: CIMeta): FoldLimits =
  if (meta.silent) FoldLimits(maxLines = 8, shownLines = 4) else FoldLimits(maxLines = 24, shownLines = 16)

fun foldCandidate(text: String, limits: FoldLimits): Boolean {
  var weight = 0
  for (c in text) {
    weight += if (c == '\n') 16 else 1
    if (weight > 16 * limits.maxLines) return true
  }
  return false
}

@Composable
fun ReadMoreFold(
  limits: FoldLimits,
  lineHeight: TextUnit,
  readMore: (() -> Unit)?,
  longText: MutableState<Boolean>?,
  readMoreLine: @Composable () -> Unit,
  content: @Composable () -> Unit
) {
  val line = with(LocalDensity.current) { lineHeight.toPx() }
  val maxHeight = (line * (limits.maxLines + 0.5f)).roundToInt()
  val shownHeight = (line * limits.shownLines).roundToInt()
  val measurePolicy = remember(maxHeight, shownHeight) {
    object : MeasurePolicy {
      override fun MeasureScope.measure(measurables: List<Measurable>, constraints: Constraints): MeasureResult {
        val bounded = constraints.copy(minHeight = 0)
        val shown = measurables[0].measure(bounded)
        val foldBottom = shown[FoldBottom]
        if (foldBottom == AlignmentLine.Unspecified) return layout(shown.width, constraints.constrainHeight(shown.height)) { shown.placeRelative(0, 0) }
        val more = measurables[1].measure(bounded.copy(minWidth = 0))
        val width = maxOf(shown.width, more.width)
        val lines = mapOf(LastBaseline to foldBottom + more[LastBaseline], LastLineLeft to width, LastLineRight to 0, CardBottom to 0)
        return layout(width, constraints.constrainHeight(foldBottom + more.height), lines) {
          shown.placeRelativeWithLayer(0, 0) { clip = true }
          more.placeRelative(0, foldBottom)
        }
      }

      override fun IntrinsicMeasureScope.maxIntrinsicWidth(measurables: List<IntrinsicMeasurable>, height: Int): Int {
        val width = measurables[0].maxIntrinsicWidth(height)
        return if (measurables.size > 1 && measurables[0].maxIntrinsicHeight(width) > maxHeight) maxOf(width, measurables[1].maxIntrinsicWidth(height)) else width
      }

      override fun IntrinsicMeasureScope.maxIntrinsicHeight(measurables: List<IntrinsicMeasurable>, width: Int): Int {
        val height = measurables[0].maxIntrinsicHeight(width)
        return if (measurables.size > 1 && height > maxHeight) shownHeight + measurables[1].maxIntrinsicHeight(width) else height
      }
    }
  }
  Layout({
    Box(Modifier.foldedText(maxHeight, shownHeight, line.roundToInt(), folds = readMore != null, longText)) {
      content()
    }
    if (readMore != null) Box { readMoreLine() }
  }, measurePolicy = measurePolicy)
}

private val FoldBottom = HorizontalAlignmentLine(::min)

private fun Modifier.foldedText(maxHeight: Int, shownHeight: Int, fadeHeight: Int, folds: Boolean, longText: MutableState<Boolean>?): Modifier =
  this then FoldedTextElement(maxHeight, shownHeight, fadeHeight, folds, longText)

private data class FoldedTextElement(
  val maxHeight: Int,
  val shownHeight: Int,
  val fadeHeight: Int,
  val folds: Boolean,
  val longText: MutableState<Boolean>?
): ModifierNodeElement<FoldedTextNode>() {
  override fun create() = FoldedTextNode(maxHeight, shownHeight, fadeHeight, folds, longText)

  override fun update(node: FoldedTextNode) {
    node.maxHeight = maxHeight
    node.shownHeight = shownHeight
    node.fadeHeight = fadeHeight
    node.folds = folds
    node.longText = longText
    node.invalidateMeasurement()
  }
}

private class FoldedTextNode(
  var maxHeight: Int,
  var shownHeight: Int,
  var fadeHeight: Int,
  var folds: Boolean,
  var longText: MutableState<Boolean>?
): Modifier.Node(), LayoutModifierNode, DrawModifierNode {
  private var folded = false
  private var clipHeight: Int? = null

  override fun MeasureScope.measure(measurable: Measurable, constraints: Constraints): MeasureResult {
    val placeable = measurable.measure(constraints.copy(maxHeight = Constraints.Infinity))
    val long = placeable.height > maxHeight
    longText?.value = long
    val height = constraints.constrainHeight(if (folds && long) shownHeight else placeable.height)
    val clip = if (placeable.height > height) height else null
    if (folded != (folds && long) || clipHeight != clip) {
      folded = folds && long
      clipHeight = clip
      invalidateDraw()
    }
    return layout(placeable.width, height, if (folded) mapOf(FoldBottom to height) else emptyMap()) { placeable.placeRelative(0, 0) }
  }

  override fun IntrinsicMeasureScope.minIntrinsicWidth(measurable: IntrinsicMeasurable, height: Int) = measurable.minIntrinsicWidth(height)

  override fun IntrinsicMeasureScope.maxIntrinsicWidth(measurable: IntrinsicMeasurable, height: Int) = measurable.maxIntrinsicWidth(height)

  override fun IntrinsicMeasureScope.minIntrinsicHeight(measurable: IntrinsicMeasurable, width: Int) = measurable.minIntrinsicHeight(width)

  override fun IntrinsicMeasureScope.maxIntrinsicHeight(measurable: IntrinsicMeasurable, width: Int) = measurable.maxIntrinsicHeight(width)

  override fun ContentDrawScope.draw() {
    val bottom = clipHeight?.toFloat() ?: return drawContent()
    if (!folded) return clipRect(bottom = bottom) { this@draw.drawContent() }
    drawIntoCanvas { it.saveLayer(Size(size.width, bottom).toRect(), Paint()) }
    drawContent()
    drawRect(
      Brush.verticalGradient(listOf(Color.Black, Color.Transparent), startY = bottom - fadeHeight, endY = bottom),
      topLeft = Offset(0f, bottom - fadeHeight),
      size = Size(size.width, fadeHeight.toFloat()),
      blendMode = BlendMode.DstIn
    )
    drawIntoCanvas { it.restore() }
  }
}

class ItemDisplay(val parts: List<Pair<String, String>>, val bases: List<Int>)

fun itemDisplay(ci: ChatItem, linkMode: SimplexLinkMode, commands: Boolean): ItemDisplay? {
  val fts = ci.formattedText ?: return null
  val segment = { ft: FormattedText ->
    val display = segmentDisplayText(ft, ci.mentions, linkMode, ci.messageSigned, commands)
    display to if (ft.format is Format.Markup) display else ft.text
  }
  val blocks = ci.markdownBlocks ?: return ItemDisplay(fts.map(segment), listOf(0))
  val parts = mutableListOf<Pair<String, String>>()
  var offset = itemPrefixText(ci).length
  val ranges = blockTextRanges(blocks)
  val bases = ranges.mapIndexed { i, t ->
    if (i > 0) {
      val separator = if (t.inRow) "\t" else "\n"
      parts += separator to separator.repeat(1 + emptyLines(fts, ranges[i - 1].range.to, t.range.from, between = true))
      offset += 1
    }
    val base = if (i == 0) 0 else offset
    for (j in t.range.from.coerceIn(0, fts.size) until t.range.to.coerceIn(0, fts.size)) {
      val part = segment(fts[j])
      parts += part
      offset += part.first.length
    }
    base
  }
  return ItemDisplay(parts, bases)
}

// Display-only prefix rendered before ci.text (e.g. "Spam: " for reports).
// Renderers and selection code MUST share this string — otherwise selection offsets drift from screen.
fun itemPrefixText(ci: ChatItem): String = when (val mc = ci.content.msgContent) {
  is MsgContent.MCReport -> if (mc.text.isEmpty()) mc.reason.text else "${mc.reason.text}: "
  else -> ""
}

@Composable
fun itemPrefix(ci: ChatItem, sentBubble: Boolean = false): AnnotatedString? =
  if (ci.content.msgContent is MsgContent.MCReport) buildAnnotatedString {
    withStyle(SpanStyle(color = messageErrorColor(sentBubble), fontStyle = FontStyle.Italic)) { append(itemPrefixText(ci)) }
  } else null

// Text transformations in MarkdownText must match segmentDisplayText above
@Composable
fun MarkdownText (
  text: CharSequence,
  formattedText: List<FormattedText>? = null,
  markdownBlocks: List<MarkdownBlock>? = null,
  sender: String? = null,
  meta: CIMeta? = null,
  chatTTL: Int? = null,
  encrypted: Boolean? = null,
  signedFileVerified: Boolean? = null,
  mentions: Map<String, CIMention>? = null,
  userMemberId: String? = null,
  messageSigned: Boolean? = null,
  toggleSecrets: Boolean,
  sendCommandMsg: ((String) -> Unit)? = null,
  editCommandMsg: ((String) -> Unit)? = null,
  style: TextStyle = MaterialTheme.typography.body1.copy(color = messageTextColor(), lineHeight = 22.sp),
  maxLines: Int = Int.MAX_VALUE,
  overflow: TextOverflow = TextOverflow.Clip,
  uriHandler: UriHandler? = null,
  senderBold: Boolean = false,
  modifier: Modifier = Modifier,
  linkMode: SimplexLinkMode,
  inlineContent: Pair<AnnotatedString.Builder.() -> Unit, Map<String, InlineTextContent>>? = null,
  onLinkLongClick: (link: String) -> Unit = {},
  showViaProxy: Boolean = false,
  showTimestamp: Boolean = true,
  prefix: AnnotatedString? = null,
  stripLink: String? = null,
  selection: ItemSelection? = null,
  textIndex: Int = 0,
  blockLayout: Boolean = false,
  range: IntRange? = null,
  softWrap: Boolean = true,
  cardColor: Color? = null,
  parentDirection: LayoutDirection? = null,
  onReadMore: (() -> Unit)? = null,
  isSentBubble: Boolean = false,
) {
  val text = if (stripLink != null) stripTextLink(text.toString(), stripLink) else text
  val formattedText = if (stripLink != null) stripFormattedTextLink(formattedText, stripLink) else formattedText
  val textLayoutDirection = remember (text) {
    if (isRtl(text.subSequence(0, kotlin.math.min(50, text.length)))) LayoutDirection.Rtl else LayoutDirection.Ltr
  }
  val metaCopy = if (meta != null) {
    metaReserveCopy(meta, chatTTL, encrypted, signedFileVerified, messageSecondaryColor(isSentBubble), showViaProxy = showViaProxy, showTimestamp = showTimestamp, breakBefore = range?.isEmpty() != true)
  } else null
  if (blockLayout && formattedText != null && markdownBlocks != null && range == null && (prefix == null || blockTextRanges(markdownBlocks).isNotEmpty())) {
    val direction = LocalLayoutDirection.current
    val layout = LocalChatLayout.current
    val trailingEmptyLines = if (layout == ChatLayoutMode.Terminal) 0 else trailingEmptyLines(text, formattedText, markdownBlocks)
    val ruleMinWidth = if (layout == ChatLayoutMode.Terminal && meta != null && markdownBlocks.isNotEmpty() && markdownBlocks.all { it is MarkdownBlock.Rule }) {
      val copy = metaReserveCopy(meta, chatTTL, encrypted, signedFileVerified, messageSecondaryColor(isSentBubble), showViaProxy = showViaProxy, showTimestamp = showTimestamp)
      with(LocalDensity.current) { rememberTextMeasurer().measure(copy, style).size.width.toDp() }
    } else 0.dp
    CompositionLocalProvider(LocalLayoutDirection provides textLayoutDirection) {
      MarkdownBlocks(
        formattedText, markdownBlocks, trailingEmptyLines, style, modifier, cardColor ?: MaterialTheme.appColors.receivedQuote,
        blockText = { index, r, blockStyle, blockModifier, blockSoftWrap, last ->
          MarkdownText(
            text, formattedText, markdownBlocks, sender = if (index == 0) sender else null, meta = if (last) meta else null, chatTTL = chatTTL,
            encrypted = encrypted, signedFileVerified = signedFileVerified,
            mentions = mentions, userMemberId = userMemberId, messageSigned = messageSigned, toggleSecrets = toggleSecrets, sendCommandMsg = sendCommandMsg, editCommandMsg = editCommandMsg, style = blockStyle,
            uriHandler = uriHandler, senderBold = senderBold, modifier = blockModifier, linkMode = linkMode, onLinkLongClick = onLinkLongClick,
            showViaProxy = showViaProxy, showTimestamp = showTimestamp, prefix = if (index == 0) prefix else null,
            selection = selection, textIndex = index, range = r.from until r.to, softWrap = blockSoftWrap, parentDirection = direction,
            isSentBubble = isSentBubble
          )
        },
        metaLine = if (layout == ChatLayoutMode.Terminal && meta?.isLive != true && trailingEmptyLines == 0) null else {
          {
            MarkdownText(
              text, formattedText, markdownBlocks, meta = meta, chatTTL = chatTTL, encrypted = encrypted, signedFileVerified = signedFileVerified, toggleSecrets = toggleSecrets, style = style,
              linkMode = linkMode, showViaProxy = showViaProxy, showTimestamp = showTimestamp, range = IntRange.EMPTY, parentDirection = if (layout == ChatLayoutMode.Terminal) direction else null,
              isSentBubble = isSentBubble
            )
          }
        },
        ruleMinWidth = ruleMinWidth
      )
    }
    return
  }
  val reserve = meta?.let {
    if (textLayoutDirection != (parentDirection ?: LocalLayoutDirection.current)) {
      AnnotatedString("\n")
    } else {
      metaCopy
    }
  }
  val scope = rememberCoroutineScope()
  CompositionLocalProvider(
    LocalLayoutDirection provides if (textLayoutDirection != LocalLayoutDirection.current)
      if (LocalLayoutDirection.current == LayoutDirection.Ltr) LayoutDirection.Rtl else LayoutDirection.Ltr
    else
      LocalLayoutDirection.current
  ) {
    var timer: Job? by remember { mutableStateOf(null) }
    var typingIdx by rememberSaveable { mutableStateOf(0) }
    val showSecrets = remember { mutableStateMapOf<String, Boolean>() }
    fun stopTyping() {
      timer?.cancel()
      timer = null
    }
    fun switchTyping() {
      if (meta != null && meta.isLive && meta.recent) {
        timer = timer ?: scope.launch {
          while (isActive) {
            typingIdx = (typingIdx + 1) % typingIndicators.size
            delay(250)
          }
        }
      } else {
        stopTyping()
      }
    }
    if (meta?.isLive == true) {
      LaunchedEffect(meta.recent, meta.isLive) {
        switchTyping()
      }
      DisposableEffectOnGone(
        whenGone = {
          stopTyping()
        }
      )
    }
    val textSelection = selection?.text(textIndex)
    if (formattedText == null) {
      var selectableEnd = 0
      val annotatedText = buildAnnotatedString {
        inlineContent?.first?.invoke(this)
        appendSender(this, sender, senderBold)
        if (prefix != null) append(prefix)
        if (text is String) append(text)
        else if (text is AnnotatedString) append(text)
        selectableEnd = this.length
        if (meta?.isLive == true) {
          append(typingIndicator(meta.recent, typingIdx, messageSecondaryColor(isSentBubble)))
        }
        if (reserve != null) withStyle(reserveTimestampStyle) { append(reserve) }
      }
      val clampedRange = textSelection?.highlightRange?.let { it.first .. minOf(it.last, selectableEnd - 1) }?.takeUnless { it.isEmpty() }
      if (textSelection != null) {
        SelectableText(annotatedText, style = style, modifier = modifier.then(textSelection.positionModifier), maxLines = maxLines, overflow = overflow, selectionRange = clampedRange, onTextLayoutResult = textSelection.onTextLayoutResult)
      } else {
        Text(annotatedText, style = style, modifier = modifier, maxLines = maxLines, overflow = overflow, inlineContent = inlineContent?.second ?: mapOf())
      }
    } else {
      var selectableEnd = 0
      var hasLinks = false
      var hasSecrets = false
      var hasCommands = false
      var hasModals = false
      val clipboard = LocalClipboardManager.current
      val hiddenSecrets = mutableListOf<IntRange>()
      val annotatedText = buildAnnotatedString {
        inlineContent?.first?.invoke(this)
        appendSender(this, sender, senderBold)
        if (prefix != null) append(prefix)
        val headings = if (range == null && markdownBlocks != null) headingSegments(formattedText.size, markdownBlocks) else null
        fun appendSecret(s: String) {
          val start = length
          withStyle(hiddenSecretStyle) { append(s) }
          hiddenSecrets += start until length
        }
        for (i in range?.let { it.first.coerceAtLeast(0) .. minOf(it.last, formattedText.lastIndex) } ?: formattedText.indices) {
          val ft = formattedText[i]
          val heading = headings?.get(i) == true
          if (heading) pushStyle(SpanStyle(fontWeight = FontWeight.Bold))
          if (ft.format == null) append(ft.text)
          else when(ft.format) {
            is Format.Bold -> withStyle(if (ft.format.singleStar) Format.Italic().style else ft.format.style) { append(ft.text) }
            is Format.Italic -> withStyle(ft.format.style) { append(ft.text) }
            is Format.StrikeThrough -> withStyle(ft.format.style) { append(ft.text) }
            is Format.Snippet -> withStyle(ft.format.style) { append(ft.text) }
            is Format.Small -> withStyle(ft.format.style.copy(color = messageSecondaryColor(isSentBubble))) { append(ft.text) }
            is Format.Colored -> withStyle(ft.format.style.copy(color = messageFormattedColor(ft.format.color.uiColor, isSentBubble))) { append(ft.text) }
            is Format.Secret -> {
              if (toggleSecrets) {
                hasSecrets = true
                val key = i.toString()
                withAnnotation(tag = "SECRET", annotation = key) {
                  if (showSecrets[key] == true) append(ft.text) else appendSecret(ft.text)
                }
              } else {
                appendSecret(ft.text)
              }
            }
            is Format.Mention -> {
              val mention = mentions?.get(ft.format.memberName)
              if (mention != null) {
                val ftStyle = ft.format.style
                if (mention.memberRef != null) {
                  val displayName = mention.memberRef.displayName
                  val name = if (mention.memberRef.localAlias.isNullOrEmpty()) {
                    displayName
                  } else {
                    "${mention.memberRef.localAlias} ($displayName)"
                  }
                  val mentionStyle = if (mention.memberId == userMemberId) ftStyle.copy(color = messageLinkColor(isSentBubble)) else ftStyle
                  withStyle(mentionStyle) { append(mentionText(name)) }
                } else {
                  withStyle(ftStyle) { append(mentionText(ft.format.memberName)) }
                }
              } else {
                append(ft.text)
              }
            }
            is Format.Command ->
              if (sendCommandMsg == null) {
                append(ft.text)
              } else {
                hasCommands = true
                val ftStyle = if (isSentBubble) ft.format.style.copy(color = messageLinkColor(true)) else ft.format.style
                val cmd = ft.format.commandStr
                if (ft.format.edit) {
                  withAnnotation(tag = "EDIT_COMMAND", annotation = cmd) {
                    withStyle(ftStyle) { append("/$cmd\u2060") }
                    appendInlineContent(EDIT_COMMAND_ICON, "✎")
                  }
                } else {
                  withAnnotation(tag = "COMMAND", annotation = cmd) {
                    withStyle(ftStyle) { append("/$cmd") }
                  }
                }
              }
            is Format.Uri -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              val s = ft.text
              val link = if (s.startsWith("http://") || s.startsWith("https://")) s else "https://$s"
              withAnnotation(tag = "WEB_URL", annotation = link) {
                withStyle(ftStyle) { append(displayedUri(ft.text)) }
              }
            }
            is Format.HyperLink -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              withAnnotation(tag = if (ft.format.isEmail) "OTHER_URL" else "WEB_URL", annotation = ft.format.linkUri) {
                withStyle(ftStyle) { append(ft.format.showText ?: ft.text) }
              }
            }
            is Format.SimplexLink -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              val link =
                if (linkMode == SimplexLinkMode.BROWSER && ft.format.showText == null && !ft.text.startsWith("[")) ft.text
                else ft.format.simplexUri
              val t = ft.format.showText ?: if (linkMode == SimplexLinkMode.DESCRIPTION) ft.format.linkType.description else null
              withAnnotation(tag = "SIMPLEX_URL", annotation = link) {
                if (t == null) {
                  withStyle(ftStyle) { append(ft.text) }
                } else {
                  withStyle(ftStyle) { append("$t ") }
                  withStyle(ftStyle.copy(fontStyle = FontStyle.Italic)) { append(ft.format.viaHosts) }
                }
              }
            }
            is Format.SimplexName -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              withAnnotation(tag = "SIMPLEX_NAME", annotation = i.toString()) {
                withStyle(ftStyle) { append(ft.text) }
              }
            }
            is Format.ChainAddressLink ->
              if (messageSigned == null) {
                append(ft.text)
              } else {
                hasLinks = true
                val linkText = ft.format.linkText(messageSigned)
                val ftStyle = if (linkText.warning != null) Format.linkStyle.copy(color = WarningOrange) else Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
                withAnnotation(tag = "CHAIN_ADDRESS", annotation = i.toString()) {
                  if (linkText.label != null) withStyle(ftStyle) { append("${linkText.label} ") }
                  if (linkText.signs.isNotEmpty()) withStyle(ftStyle.copy(fontWeight = FontWeight.SemiBold, textDecoration = if (linkText.label == null) TextDecoration.None else ftStyle.textDecoration)) { linkText.signs.forEach { append("$it\u00A0") } }
                  withStyle(ftStyle) { append(linkText.text) }
                  if (linkText.chainName != null) withStyle(ftStyle.copy(fontStyle = FontStyle.Italic)) { append(" (${linkText.chainName})") }
                  if (linkText.warning != null) withStyle(ftStyle) { append(" (${linkText.warning})") }
                }
              }
            is Format.Email -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              withAnnotation(tag = "OTHER_URL", annotation = "mailto:${ft.text}") {
                withStyle(ftStyle) { append(ft.text) }
              }
            }
            is Format.Phone -> {
              hasLinks = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              withAnnotation(tag = "OTHER_URL", annotation = "tel:${ft.text.replace(" ", "")}") {
                withStyle(ftStyle) { append(ft.text) }
              }
            }
            is Format.Modal -> {
              hasModals = true
              val ftStyle = Format.linkStyle.copy(color = messageLinkColor(isSentBubble))
              withAnnotation(tag = "MODAL", annotation = i.toString()) {
                withStyle(ftStyle) { append(ft.text) }
              }
            }
            is Format.Escape -> {}
            is Format.Markup -> append(
              if (range != null) ft.format.token.drawnText
              else if (markdownBlocks != null && !blockLayout) ft.format.token.previewText
              else ft.text
            )
            is Format.Unknown -> append(ft.text)
          }
          if (heading) pop()
        }
        selectableEnd = this.length
        if (meta?.isLive == true) {
          append(typingIndicator(meta.recent, typingIdx, messageSecondaryColor(isSentBubble)))
        }
        // With RTL language set globally links looks bad sometimes, better to add a new line to bo sure everything looks good
        /*if (metaText != null && hasLinks && LocalLayoutDirection.current == LayoutDirection.Rtl)
          withStyle(reserveTimestampStyle) { append("\n" + metaText) }
        else */if (reserve != null) withStyle(reserveTimestampStyle) { append(reserve) }
      }
      val clampedRange = textSelection?.highlightRange?.let { it.first .. minOf(it.last, selectableEnd - 1) }?.takeUnless { it.isEmpty() }
      val layoutResult = remember { mutableStateOf<TextLayoutResult?>(null) }
      val onTextLayout: (TextLayoutResult) -> Unit = { r ->
        layoutResult.value = r
        textSelection?.onTextLayoutResult?.invoke(r)
      }
      val textModifier = modifier
        .then(textSelection?.positionModifier ?: Modifier)
        .then(if (hiddenSecrets.isEmpty()) Modifier else Modifier.drawWithContent {
          drawContent()
          drawSecretPattern(hiddenSecrets, layoutResult.value)
        })
      if ((hasLinks && uriHandler != null) || hasSecrets || (hasCommands && sendCommandMsg != null) || hasModals) {
        val icon = remember { mutableStateOf(PointerIcon.Text) }
        ClickableText(annotatedText, style = style, selectionRange = clampedRange, modifier = textModifier.pointerHoverIcon(icon.value), softWrap = softWrap, maxLines = maxLines, overflow = overflow,
          inlineContent = editCommandIcon,
          onLongClick = { offset ->
            val withAnnotation: (String, (Range<String>) -> Unit) -> Unit = { tag, f ->
              annotatedText.getStringAnnotations(tag, start = offset, end = offset).firstOrNull()?.let(f)
            }
            if (hasLinks) {
              withAnnotation("WEB_URL") { a -> onLinkLongClick(a.item) }
              withAnnotation("SIMPLEX_URL") { a -> onLinkLongClick(a.item) }
              withAnnotation("OTHER_URL") { a -> onLinkLongClick(a.item) }
            }
            if (hasModals) withAnnotation("MODAL") { onLinkLongClick("") }
          },
          onClick = { offset ->
            val withAnnotation: (String, (Range<String>) -> Unit) -> Unit = { tag, f ->
              annotatedText.getStringAnnotations(tag, start = offset, end = offset).firstOrNull()?.let(f)
            }
            if (hasLinks && uriHandler != null) {
              withAnnotation("WEB_URL") { a -> openBrowserAlert(a.item, uriHandler, clipboard) }
              withAnnotation("OTHER_URL") { a -> safeOpenUri(a.item, uriHandler) }
              withAnnotation("SIMPLEX_URL") { a -> uriHandler.openVerifiedSimplexUri(a.item) }
              withAnnotation("SIMPLEX_NAME") { a ->
                val idx = a.item.toIntOrNull()
                val nameText = idx?.let { formattedText.getOrNull(it) }?.text
                // The name string is routed through the same connect path as a
                // link; planAndConnect resolves it on the core (name target).
                if (nameText != null) uriHandler.openVerifiedSimplexUri(nameText)
              }
              withAnnotation("CHAIN_ADDRESS") { a ->
                val link = a.item.toIntOrNull()?.let { formattedText.getOrNull(it)?.format } as? Format.ChainAddressLink
                if (link != null && messageSigned != null) showOpenWalletAlert(link, messageSigned, uriHandler, clipboard)
              }
            }
            if (hasSecrets) {
              withAnnotation("SECRET") { a ->
                val key = a.item
                showSecrets[key] = !(showSecrets[key] ?: false)
              }
            }
            if (hasCommands && sendCommandMsg != null) {
              withAnnotation("COMMAND") { a -> sendCommandMsg("/${a.item}") }
              withAnnotation("EDIT_COMMAND") { a -> editCommandMsg?.invoke("/${a.item}") }
            }
            if (hasModals) {
              withAnnotation("MODAL") { a ->
                (a.item.toIntOrNull()?.let { formattedText.getOrNull(it)?.format } as? Format.Modal)?.let { modal ->
                  if (modal.modalName == Format.Modal.Message) onReadMore?.invoke() else openMarkdownModal(modal)
                }
              }
            }
          },
          onHover = { offset ->
            val hasAnnotation: (String) -> Boolean = { tag -> annotatedText.hasStringAnnotations(tag, start = offset, end = offset) }
            val hand = hasAnnotation("WEB_URL") || hasAnnotation("SIMPLEX_URL") || hasAnnotation("OTHER_URL") || hasAnnotation("SIMPLEX_NAME") || hasAnnotation("SECRET") || hasAnnotation("COMMAND") || hasAnnotation("EDIT_COMMAND") || hasAnnotation("MODAL") || hasAnnotation("CHAIN_ADDRESS")
            icon.value = if (hand) PointerIcon.Hand else PointerIcon.Text
          },
          onHoverExit = {
            // reset icon.value too, or pointerHoverIcon re-displays a stale Hand on the next Enter
            icon.value = PointerIcon.Text
          },
          shouldConsumeEvent = { offset ->
            annotatedText.hasStringAnnotations(tag = "WEB_URL", start = offset, end = offset)
                || annotatedText.hasStringAnnotations(tag = "SIMPLEX_URL", start = offset, end = offset)
                || annotatedText.hasStringAnnotations(tag = "OTHER_URL", start = offset, end = offset)
                || annotatedText.hasStringAnnotations(tag = "MODAL", start = offset, end = offset)
                || annotatedText.hasStringAnnotations(tag = "CHAIN_ADDRESS", start = offset, end = offset)
          },
          onTextLayout = onTextLayout
        )
      } else {
        if (textSelection != null) {
          SelectableText(annotatedText, style = style, modifier = textModifier, softWrap = softWrap, maxLines = maxLines, overflow = overflow, selectionRange = clampedRange, onTextLayoutResult = onTextLayout)
        } else {
          Text(annotatedText, style = style, modifier = textModifier, softWrap = softWrap, maxLines = maxLines, overflow = overflow, inlineContent = inlineContent?.second ?: mapOf(), onTextLayout = onTextLayout)
        }
      }
    }
  }
}

private val hiddenSecretStyle = SpanStyle(color = Color.Transparent)

private const val EDIT_COMMAND_ICON = "editCommandIcon"

private val editCommandIcon = mapOf(
  EDIT_COMMAND_ICON to InlineTextContent(Placeholder(1.25.em, 1.em, PlaceholderVerticalAlign.TextCenter)) {
    Box(Modifier.fillMaxSize(), contentAlignment = Alignment.CenterEnd) {
      Icon(painterResource(MR.images.ic_edit), null, Modifier.fillMaxHeight(), tint = MaterialTheme.colors.primary)
    }
  }
)

private val secretTile: ImageBitmap? by lazy { MR.images.vertical_logo.toComposeImageBitmap() }

private fun ContentDrawScope.drawSecretPattern(ranges: List<IntRange>, layout: TextLayoutResult?) {
  val tile = secretTile ?: return
  if (layout == null) return
  val brush = ShaderBrush(ImageShader(tile, TileMode.Repeated, TileMode.Repeated))
  val tileScale = 8.dp.toPx() / tile.width
  val saturation = ColorFilter.colorMatrix(ColorMatrix().apply { setToSaturation(0.65f) })
  val textLength = layout.layoutInput.text.length
  ranges.forEach { r ->
    val path = layout.getPathForRange(r.first.coerceIn(0, textLength), (r.last + 1).coerceIn(0, textLength))
    val bounds = path.getBounds()
    val side = (bounds.width + bounds.height) / tileScale
    clipPath(path) {
      rotate(45f, bounds.center) {
        scale(tileScale, bounds.center) {
          drawRect(brush, Offset(bounds.center.x - side / 2, bounds.center.y - side / 2), Size(side, side), alpha = 0.35f, colorFilter = saturation)
        }
      }
    }
  }
}

@Composable
fun ClickableText(
  text: AnnotatedString,
  modifier: Modifier = Modifier,
  style: TextStyle = TextStyle.Default,
  selectionRange: IntRange? = null,
  softWrap: Boolean = true,
  overflow: TextOverflow = TextOverflow.Clip,
  maxLines: Int = Int.MAX_VALUE,
  inlineContent: Map<String, InlineTextContent> = mapOf(),
  onTextLayout: (TextLayoutResult) -> Unit = {},
  onClick: (Int) -> Unit,
  onLongClick: (Int) -> Unit = {},
  onHover: (Int) -> Unit = {},
  onHoverExit: () -> Unit = {},
  shouldConsumeEvent: (Int) -> Boolean
) {
  val layoutResult = remember { mutableStateOf<TextLayoutResult?>(null) }
  // pointerInput keyed on these lambdas restarts on every recomposition (they are new
  // instances each time), and a restart mid-gesture swallows the click/hover in flight;
  // key on Unit and read the latest handlers via rememberUpdatedState instead
  val currentOnClick = rememberUpdatedState(onClick)
  val currentOnLongClick = rememberUpdatedState(onLongClick)
  val currentOnHover = rememberUpdatedState(onHover)
  val currentOnHoverExit = rememberUpdatedState(onHoverExit)
  val currentShouldConsumeEvent = rememberUpdatedState(shouldConsumeEvent)
  // to tell a moved pointer from text that shifted under a stationary pointer (see waitForUpOrCancellation)
  val textCoordinates = remember { mutableStateOf<LayoutCoordinates?>(null) }
  val pressIndicator = Modifier.pointerInput(Unit) {
    detectGesture(onLongPress = { pos ->
      layoutResult.value?.let { layoutResult ->
        currentOnLongClick.value(layoutResult.characterIndexAt(pos))
      }
    }, onPress = { pos ->
      layoutResult.value?.let { layoutResult ->
        val res  = tryAwaitRelease()
        if (res) {
          currentOnClick.value(layoutResult.characterIndexAt(pos))
        }
      }
    }, positionInWindow = { textCoordinates.value?.positionInWindow() ?: Offset.Zero }, shouldConsumeEvent = { pos ->
      var consume = false
      layoutResult.value?.let { layoutResult ->
        consume = currentShouldConsumeEvent.value(layoutResult.characterIndexAt(pos))
      }
      consume
    }
    )
  }.pointerInput(Unit) {
    if (appPlatform.isDesktop) {
      detectCursorMove(onExit = { currentOnHoverExit.value() }) { pos ->
        layoutResult.value?.let { layoutResult ->
          currentOnHover.value(layoutResult.characterIndexAt(pos))
        }
      }
    }
  }

  BasicText(
    text = text,
    modifier = modifier.then(selectionHighlight(selectionRange, text.length, layoutResult)).then(pressIndicator)
      .onGloballyPositioned { textCoordinates.value = it },
    style = style,
    softWrap = softWrap,
    overflow = overflow,
    maxLines = maxLines,
    inlineContent = inlineContent,
    onTextLayout = {
      layoutResult.value = it
      onTextLayout(it)
    }
  )
}

private fun TextLayoutResult.characterIndexAt(position: Offset): Int {
  val caret = getOffsetForPosition(position)
  return if (caret > 0 && getBoundingBox(caret - 1).contains(position)) caret - 1 else caret
}

@Composable
private fun SelectableText(
  text: AnnotatedString,
  style: TextStyle,
  modifier: Modifier = Modifier,
  softWrap: Boolean = true,
  maxLines: Int = Int.MAX_VALUE,
  overflow: TextOverflow = TextOverflow.Clip,
  selectionRange: IntRange? = null,
  onTextLayoutResult: ((TextLayoutResult) -> Unit)? = null
) {
  val layoutResult = remember { mutableStateOf<TextLayoutResult?>(null) }

  BasicText(
    text = text,
    modifier = modifier.pointerHoverIcon(PointerIcon.Text).then(selectionHighlight(selectionRange, text.length, layoutResult)),
    style = style,
    softWrap = softWrap,
    maxLines = maxLines,
    overflow = overflow,
    onTextLayout = {
      layoutResult.value = it
      onTextLayoutResult?.invoke(it)
    }
  )
}

private fun selectionHighlight(selectionRange: IntRange?, textLength: Int, layoutResult: State<TextLayoutResult?>): Modifier =
  if (selectionRange != null) {
    Modifier.drawBehind {
      layoutResult.value?.let { result ->
        if (selectionRange.first <= selectionRange.last && selectionRange.last + 1 <= textLength) {
          drawPath(result.getPathForRange(selectionRange.first, selectionRange.last + 1), SelectionHighlightColor)
        }
      }
    }
  } else Modifier

fun openBrowserAlert(uri: String, uriHandler: UriHandler, clipboard: ClipboardManager) {
  val (res, err) = sanitizeUri(uri)
  if (res == null) {
    showInvalidLinkAlert(uri, err)
  } else {
    showOpenWebLinkAlert(uri, res.second, uriHandler, clipboard)
  }
}

fun showOpenWebLinkAlert(uri: String, sanitizedUri: String?, uriHandler: UriHandler, clipboard: ClipboardManager) {
  val message = shortenedUri(displayedUri(uri))
  val copy = {
    clipboard.setText(AnnotatedString(uri))
    showToast(generalGetString(MR.strings.copied))
  }
  if (sanitizedUri == null) {
    AlertManager.shared.showAlertDialog(
      generalGetString(MR.strings.privacy_chat_list_open_web_link_question),
      message,
      confirmText = generalGetString(MR.strings.open_verb),
      onConfirm = { safeOpenUri(uri, uriHandler) },
      parseHtml = false,
      onCopy = copy
    )
  } else {
    AlertManager.shared.showAlertDialogButtonsColumn(
      generalGetString(MR.strings.privacy_chat_list_open_web_link_question),
      message,
      parseHtml = false,
      onCopy = copy,
      buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          safeOpenUri(uri, uriHandler)
        }) {
          Text(generalGetString(MR.strings.privacy_chat_list_open_full_web_link), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
          safeOpenUri(sanitizedUri, uriHandler)
        }) {
          Text(generalGetString(MR.strings.privacy_chat_list_open_clean_web_link), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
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

fun showOpenWalletAlert(link: Format.ChainAddressLink, messageSigned: Boolean, uriHandler: UriHandler, clipboard: ClipboardManager) {
  val linkText = link.linkText(messageSigned)
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = generalGetString(MR.strings.open_in_wallet_question),
    text = AnnotatedString(linkText.toAddress?.let { String.format(generalGetString(MR.strings.chain_address_to_address), linkText.shown, it) } ?: linkText.shown),
    buttons = {
      Row(Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING), horizontalArrangement = Arrangement.SpaceBetween) {
        TextButton(onClick = { AlertManager.shared.hideAlert() }) { Text(generalGetString(MR.strings.cancel_verb)) }
        TextButton(onClick = {
          AlertManager.shared.hideAlert()
          try {
            uriHandler.openUri(link.walletUri)
          } catch (_: Exception) {
            showNoWalletAlert(link.walletUri, clipboard)
          }
        }) { Text(generalGetString(MR.strings.open_verb)) }
      }
    }
  )
}

fun showNoWalletAlert(walletUri: String, clipboard: ClipboardManager) {
  AlertManager.shared.showAlertDialogButtonsColumn(
    title = generalGetString(MR.strings.no_wallet_app),
    text = generalGetString(MR.strings.no_wallet_app_desc),
    belowTextContent = { QRCode(walletUri, withLogo = false) },
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          clipboard.setText(AnnotatedString(walletUri))
          showToast(generalGetString(MR.strings.copied))
        }) {
          Text(generalGetString(MR.strings.copy_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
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

fun safeOpenUri(uri: String, uriHandler: UriHandler) {
  try {
    uriHandler.openUri(uri)
  } catch (e: Exception) {
    // It can happen, for example, when you click on a text 0.00001 but don't have any app that can catch
    // `tel:` scheme in url installed on a device (no phone app or contacts, maybe)
    Log.e(TAG, "Open url: ${e.stackTraceToString()}")
    showInvalidLinkAlert(uri, error = e.message)
  }
}

fun showInvalidLinkAlert(uri: String, error: String? = null) {
  val message = if (error.isNullOrEmpty()) { displayedUri(uri) } else { error + "\n" + displayedUri(uri) }
  AlertManager.shared.showAlertMsg(generalGetString(MR.strings.error_parsing_uri_title), message)
}

fun sanitizeUri(s: String): Pair<Pair<Boolean, String?>?, String?> {
  val parsed = parseSanitizeUri(s, safe = false)
  return if (parsed?.uriInfo != null) {
    (true to parsed.uriInfo.sanitized) to null
  } else {
    null to parsed?.parseError
  }
}

private fun isRtl(s: CharSequence): Boolean {
  for (element in s) {
    val d = Character.getDirectionality(element)
    if (d == Character.DIRECTIONALITY_RIGHT_TO_LEFT || d == Character.DIRECTIONALITY_RIGHT_TO_LEFT_ARABIC || d == Character.DIRECTIONALITY_RIGHT_TO_LEFT_EMBEDDING || d == Character.DIRECTIONALITY_RIGHT_TO_LEFT_OVERRIDE) {
      return true
    }
  }
  return false
}

fun mentionText(name: String): String = if (name.contains(" @"))  "@'$name'" else "@$name"

fun stripTextLink(text: String, link: String): String =
  if (text == link) ""
  else if (text.endsWith("\n$link")) text.dropLast(link.length + 1)
  else text

fun stripFormattedTextLink(ft: List<FormattedText>?, link: String): List<FormattedText>? {
  if (ft == null || ft.isEmpty() || ft.last().text != link) return ft
  val result = ft.toMutableList()
  result.removeAt(result.lastIndex)
  val i = result.lastIndex
  if (i >= 0 && result[i].format is Format.Markup) {
    result.removeAt(i)
  } else if (i >= 0 && result[i].format == null && result[i].text.endsWith("\n")) {
    result[i] = FormattedText(result[i].text.dropLast(1), null)
    if (result[i].text.isEmpty()) result.removeAt(result.lastIndex)
  }
  return result.ifEmpty { null }
}
