package chat.simplex.common.views.chat.item

import SectionBottomSpacer
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.lazy.LazyListScope
import androidx.compose.foundation.lazy.items
import androidx.compose.foundation.text.selection.SelectionContainer
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.painter.BitmapPainter
import androidx.compose.ui.platform.ClipboardManager
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.semantics.clearAndSetSemantics
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.SpanStyle
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.withStyle
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.DEFAULT_PADDING
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.ui.theme.WarningOrange
import chat.simplex.common.views.chat.topPaddingToContent
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.usersettings.networkAndServers.documentMarkdownStyle
import chat.simplex.res.*
import com.mikepenz.markdown.compose.MarkdownElement
import com.mikepenz.markdown.m2.Markdown
import com.mikepenz.markdown.model.ImageData
import com.mikepenz.markdown.model.ImageTransformer
import com.mikepenz.markdown.model.State
import com.mikepenz.markdown.model.markdownAnnotator
import com.mikepenz.markdown.model.parseMarkdownFlow
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.flow.first
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import org.intellij.markdown.MarkdownElementTypes
import org.intellij.markdown.ast.ASTNode
import org.intellij.markdown.ast.getTextInNode
import org.intellij.markdown.flavours.gfm.GFMElementTypes
import java.io.ByteArrayInputStream
import java.io.File
import java.net.URI
import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.util.Base64

private const val DATA_IMAGE = "data:image/"
private val IMAGE_TYPES = listOf(ImageFileType.JPEG, ImageFileType.PNG)
private const val MAX_MARKDOWN_VIEW_SIZE: Long = 1_048_576
private const val MAX_MARKDOWN_COPY_SIZE = 131_072
private const val MAX_ANDROID_COPY_SIZE = 524_288
private const val MAX_MARKDOWN_LINE_LENGTH = 15_000
private const val MAX_MARKDOWN_DEPTH = 32
private const val MAX_MARKDOWN_TABLE_ROWS = 200
private const val MAX_MARKDOWN_IMAGE_PIXELS = 2160L * 4320

private val controlChar = Regex("[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F]")

private val bidiControlChar = Regex("[\\u061C\\u200E\\u200F\\u202A-\\u202E\\u2066-\\u2069]")

private val invisibleCharMarkerStyle = SpanStyle(color = WarningOrange)

internal class MarkdownLine(val text: String, val lineBreak: Boolean)

internal class MarkdownDocument(val text: String, val lines: List<MarkdownLine>, val formatted: State.Success?, val hasBidiControls: Boolean)

private val MARKDOWN_EXTENSIONS = listOf("md", "markdown")
private val PLAIN_TEXT_EXTENSIONS = listOf("txt", "log")

private fun fileExtension(file: CIFile): String = file.fileName.substringAfterLast('.', "").lowercase()

fun isTextFile(file: CIFile): Boolean =
  file.fileSize <= MAX_MARKDOWN_VIEW_SIZE && fileExtension(file) in MARKDOWN_EXTENSIONS + PLAIN_TEXT_EXTENSIONS

fun showTextFile(file: CIFile) {
  withLongRunningApi(slow = 600_000) {
    var filePath = getLoadedFilePath(file)
    if (chatModel.connectedToRemote() && filePath == null) {
      file.loadRemoteFile(true)
      filePath = getLoadedFilePath(file)
    }
    if (filePath == null) {
      AlertManager.shared.showAlertMsg(MR.strings.file_not_found)
      return@withLongRunningApi
    }
    val bytes = try {
      val cryptoArgs = file.fileSource?.cryptoArgs
      if (cryptoArgs != null) readCryptoFile(filePath, cryptoArgs) else File(filePath).readBytes()
    } catch (e: Exception) {
      AlertManager.shared.showAlertMsg(generalGetString(MR.strings.error), e.message)
      return@withLongRunningApi
    }
    val document = if (fileExtension(file) in MARKDOWN_EXTENSIONS) markdownDocument(bytes) else plainTextDocument(bytes)
    withContext(Dispatchers.Main) {
      if (appPlatform.isDesktop && ModalManager.center.isTopModalOpen(ModalViewId.MARKDOWN_FILE)) ModalManager.center.closeModal()
      ModalManager.center.showModal(id = ModalViewId.MARKDOWN_FILE, endButtons = { MarkdownFileButtons(file, bytes, document) }) {
        key(this) { MarkdownFileView(file.fileName, document) }
      }
    }
  }
}

internal suspend fun markdownDocument(bytes: ByteArray): MarkdownDocument {
  val text = decodedText(bytes)
  return textDocument(text, if (text.lines().all { it.length <= MAX_MARKDOWN_LINE_LENGTH }) formattedWithinLimits(text) else null)
}

internal fun plainTextDocument(bytes: ByteArray): MarkdownDocument = textDocument(decodedText(bytes), formatted = null)

private fun textDocument(text: String, formatted: State.Success?): MarkdownDocument {
  val lines = text.lines()
  return MarkdownDocument(
    text,
    lines.flatMapIndexed { i, line ->
      val chunks = line.chunked(MAX_MARKDOWN_LINE_LENGTH).ifEmpty { listOf("") }
      chunks.mapIndexed { j, chunk -> MarkdownLine(chunk, lineBreak = i < lines.lastIndex && j == chunks.lastIndex) }
    },
    formatted,
    bidiControlChar.containsMatchIn(text)
  )
}

private fun hasUtf16Mark(bytes: ByteArray): Boolean =
  bytes.take(2).map { it.toInt() and 0xFF }.let { it == listOf(0xFF, 0xFE) || it == listOf(0xFE, 0xFF) }

private fun decodedText(bytes: ByteArray): String =
  (if (hasUtf16Mark(bytes)) Charsets.UTF_16 else Charsets.UTF_8).newDecoder()
    .onMalformedInput(CodingErrorAction.REPLACE)
    .onUnmappableCharacter(CodingErrorAction.REPLACE)
    .replaceWith("?")
    .decode(ByteBuffer.wrap(bytes))
    .toString()
    .removePrefix("\uFEFF")
    .replace(controlChar, "?")

private suspend fun formattedWithinLimits(text: String): State.Success? =
  (parseMarkdownFlow(text).first { it !is State.Loading } as? State.Success)?.takeIf { treeWithinLimits(it.node) }

private fun treeWithinLimits(root: ASTNode): Boolean {
  val nodes = ArrayDeque(listOf(root to 1))
  while (nodes.isNotEmpty()) {
    val (node, depth) = nodes.removeLast()
    if (depth > MAX_MARKDOWN_DEPTH) return false
    if (node.type == GFMElementTypes.TABLE && node.children.count { it.type == GFMElementTypes.ROW } > MAX_MARKDOWN_TABLE_ROWS) return false
    node.children.forEach { nodes.addLast(it to depth + 1) }
  }
  return true
}

@Composable
private fun MarkdownViewSwitch() {
  val textView = remember { appPrefs.markdownFileTextView.state }
  IconButton({ appPrefs.markdownFileTextView.set(!textView.value) }) {
    Icon(
      painterResource(if (textView.value) MR.images.ic_article else MR.images.ic_code),
      stringResource(if (textView.value) MR.strings.markdown_formatted_view else MR.strings.markdown_text_view),
      tint = MaterialTheme.colors.primary
    )
  }
}

@Composable
private fun MarkdownFileButtons(file: CIFile, bytes: ByteArray, document: MarkdownDocument) {
  MarkdownFileCopyButton(document.text, bytes.size, if (appPlatform.isAndroid) MAX_ANDROID_COPY_SIZE else null)
  if (document.formatted != null) MarkdownViewSwitch()
  MarkdownFileSaveButton(file, bytes)
}

@Composable
internal fun MarkdownFileCopyButton(text: String, fileSize: Int, maxSize: Int?) {
  val clipboard = LocalClipboardManager.current
  IconButton({
    val copy = {
      clipboard.setText(AnnotatedString(text))
      showToast(generalGetString(MR.strings.copied))
    }
    when {
      maxSize != null && fileSize > maxSize -> AlertManager.shared.showAlertMsg(
        generalGetString(MR.strings.markdown_file_too_large),
        String.format(generalGetString(MR.strings.markdown_file_copy_limit), formatBytes(maxSize.toLong()))
      )
      fileSize > MAX_MARKDOWN_COPY_SIZE -> AlertManager.shared.showAlertDialog(
        title = generalGetString(MR.strings.markdown_file_too_large),
        text = String.format(generalGetString(MR.strings.markdown_file_copy_large), formatBytes(fileSize.toLong())),
        confirmText = generalGetString(MR.strings.copy_verb),
        onConfirm = copy
      )
      else -> copy()
    }
  }) {
    Icon(painterResource(MR.images.ic_content_copy), stringResource(MR.strings.copy_verb), tint = MaterialTheme.colors.primary)
  }
}

@Composable
private fun MarkdownFileSaveButton(file: CIFile, bytes: ByteArray) {
  val saveFileLauncher = rememberFileChooserLauncher(false, bytes) { to: URI? ->
    if (to != null) copyBytesToFile(ByteArrayInputStream(bytes), to) {}
  }
  IconButton({ withLongRunningApi { saveFileLauncher.launch(file.fileName) } }) {
    Icon(painterResource(MR.images.ic_download), stringResource(MR.strings.save_verb), tint = MaterialTheme.colors.primary)
  }
}

@Composable
internal fun MarkdownFileView(fileName: String, document: MarkdownDocument) {
  val textView = remember { appPrefs.markdownFileTextView.state }
  val formatted = document.formatted
  if (textView.value || formatted == null) {
    SelectionContainer {
      MarkdownFileColumn(fileName, document.hasBidiControls) {
        items(document.lines) { line ->
          Box(Modifier.padding(horizontal = DEFAULT_PADDING)) {
            Text(remember(line) { withInvisibleCharMarkers(line.text) }, fontFamily = FontFamily.Monospace)
            if (line.lineBreak) SelectableLineBreak()
          }
        }
      }
    }
  } else {
    FormattedMarkdown(fileName, formatted, document.hasBidiControls)
  }
}

@Composable
private fun BoxScope.SelectableLineBreak() {
  Text("\n", Modifier.align(Alignment.BottomEnd).height(1.dp).clearAndSetSemantics {})
}

private fun withInvisibleCharMarkers(line: String): AnnotatedString = buildAnnotatedString {
  var start = 0
  invisibleChar.findAll(line).forEach {
    append(line.substring(start, it.range.first))
    withStyle(invisibleCharMarkerStyle) { append(unicodeMarker(it.value)) }
    start = it.range.last + 1
  }
  append(line.substring(start))
}

@Composable
private fun FormattedMarkdown(fileName: String, formatted: State.Success, hasBidiControls: Boolean) {
  val style = documentMarkdownStyle(h1 = MaterialTheme.typography.h2.copy(fontSize = 26.sp, fontWeight = FontWeight.Bold))
  val codeSpanStyle = style.typography.inlineCode.toSpanStyle().copy(background = style.colors.inlineCodeBackground)
  val annotator = remember(codeSpanStyle) {
    markdownAnnotator { content, child ->
      when (child.type) {
        MarkdownElementTypes.CODE_SPAN -> {
          withStyle(codeSpanStyle) { append(" ${child.getTextInNode(content).trim('`')} ") }
          true
        }
        MarkdownElementTypes.IMAGE ->
          if (imageLink(content, child)?.startsWith(DATA_IMAGE) == true) {
            false
          } else {
            append(child.getTextInNode(content).toString())
            true
          }
        else -> false
      }
    }
  }
  val imageTransformer = remember { DataImageTransformer() }
  val parentUriHandler = LocalUriHandler.current
  val clipboard = LocalClipboardManager.current
  CompositionLocalProvider(LocalUriHandler provides remember { markdownFileUriHandler(parentUriHandler, clipboard) }) {
    Markdown(
      formatted,
      colors = style.colors,
      typography = style.typography,
      padding = style.padding,
      imageTransformer = imageTransformer,
      annotator = annotator,
      components = style.components,
      success = { state, components, _ ->
        MarkdownFileColumn(fileName, hasBidiControls) {
          items(state.node.children) { node ->
            Column(Modifier.padding(horizontal = DEFAULT_PADDING)) {
              MarkdownElement(node, components, state.content, skipLinkDefinition = state.linksLookedUp)
            }
          }
        }
      }
    )
  }
}

@Composable
private fun MarkdownFileColumn(fileName: String, hasBidiControls: Boolean, content: LazyListScope.() -> Unit) {
  val oneHandUI = remember { appPrefs.oneHandUI.state }
  LazyColumnWithScrollBar(
    contentPadding = PaddingValues(
      top = if (oneHandUI.value) WindowInsets.statusBars.asPaddingValues().calculateTopPadding() + DEFAULT_PADDING + 5.dp else topPaddingToContent(false)
    )
  ) {
    item { AppBarTitle(fileName) }
    if (hasBidiControls) {
      item {
        Text(stringResource(MR.strings.markdown_file_bidi_warning), Modifier.padding(start = DEFAULT_PADDING, end = DEFAULT_PADDING, bottom = DEFAULT_PADDING), color = WarningOrange)
      }
    }
    content()
    item { SectionBottomSpacer() }
  }
}

private fun imageLink(content: String, image: ASTNode): String? =
  image.children.firstOrNull { it.type == MarkdownElementTypes.INLINE_LINK }
    ?.children?.firstOrNull { it.type == MarkdownElementTypes.LINK_DESTINATION }
    ?.getTextInNode(content)?.toString()

private fun markdownFileUriHandler(parentUriHandler: UriHandler, clipboard: ClipboardManager): UriHandler = object: UriHandler {
  override fun openUri(uri: String) {
    val format = parseToMarkdown(uri)?.singleOrNull()?.format
    when {
      format is Format.SimplexLink -> parentUriHandler.openVerifiedSimplexUri(format.simplexUri)
      format is Format.Uri && (uri.startsWith("https://") || uri.startsWith("http://")) -> openBrowserAlert(uri, parentUriHandler, clipboard)
      else -> showInvalidLinkAlert(uri)
    }
  }
}

private class DataImageTransformer : ImageTransformer {
  private var pixels = MAX_MARKDOWN_IMAGE_PIXELS
  private val images = mutableMapOf<String, ImageBitmap?>()

  @Composable
  override fun transform(link: String): ImageData? {
    val width = with(LocalDensity.current) { LocalWindowWidth().roundToPx() }
    val bitmap by produceState<ImageBitmap?>(null, link) {
      value = withContext(Dispatchers.Default) { decodedImage(link, width) }
    }
    return remember(bitmap) { bitmap?.let { ImageData(BitmapPainter(it)) } }
  }

  private fun decodedImage(link: String, width: Int): ImageBitmap? = synchronized(this) {
    if (link !in images) images[link] = imageWithinBudget(link, width)
    images[link]
  }

  private fun imageWithinBudget(link: String, width: Int): ImageBitmap? =
    link.takeIf { it.startsWith(DATA_IMAGE) }
      ?.substringAfter("base64,")
      ?.takeIf(::hasImageSignature)
      ?.let { decodeBase64Image(it, width) }
      ?.takeIf { it.width.toLong() * it.height <= pixels }
      ?.also { pixels -= it.width.toLong() * it.height }
}

private fun hasImageSignature(base64: String): Boolean {
  val header = runCatching { Base64.getDecoder().decode(base64.take(12)) }.getOrNull() ?: return false
  return IMAGE_TYPES.any { it.matches(header) }
}

@Preview
@Composable
fun PreviewMarkdownFileView() {
  val bytes = remember { "# Release notes\n\n- markdown files in chats\n- a button to copy the file\n".encodeToByteArray() }
  val document = remember { runBlocking { markdownDocument(bytes) } }
  SimpleXTheme {
    ModalView(close = {}, endButtons = { MarkdownFileButtons(CIFile.getSample(fileName = "notes.md"), bytes, document) }) {
      MarkdownFileView("notes.md", document)
    }
  }
}
