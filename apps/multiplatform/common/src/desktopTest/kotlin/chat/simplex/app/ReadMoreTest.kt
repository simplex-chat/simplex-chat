package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.width
import androidx.compose.material.MaterialTheme
import androidx.compose.material.ModalBottomSheetValue
import androidx.compose.material.rememberModalBottomSheetState
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.luminance
import androidx.compose.ui.graphics.toPixelMap
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.semantics.SemanticsActions
import androidx.compose.ui.semantics.SemanticsNode
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.SemanticsNodeInteraction
import androidx.compose.ui.test.captureToImage
import androidx.compose.ui.test.click
import androidx.compose.ui.test.hasText
import androidx.compose.ui.test.longClick
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.onRoot
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performMouseInput
import androidx.compose.ui.test.performTouchInput
import androidx.compose.ui.test.rightClick
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.test.runSkikoComposeUiTest
import androidx.compose.ui.text.TextLayoutResult
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.*
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.helpers.AppBarHandler
import chat.simplex.common.views.helpers.AppBarHeight
import chat.simplex.common.views.helpers.AttachmentOption
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.ModalManager
import chat.simplex.common.views.helpers.ModalViewId
import chat.simplex.common.views.helpers.ParsedFormattedText
import chat.simplex.common.views.helpers.rememberAppBarHandler
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import org.junit.Rule
import org.junit.rules.Timeout
import kotlin.math.abs
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class ReadMoreTest {
  @get:Rule
  val timeout: Timeout = Timeout.seconds(60)

  @Test
  fun limitsByPriority() {
    assertEquals(listOf(24 to 16, 24 to 16, 8 to 4, 8 to 4, 24 to 16), recordedItems().map { foldLimits(it.meta).let { l -> l.maxLines to l.shownLines } })
  }

  @Test
  fun foldCandidatesByLineBreaksAndCharacters() {
    val normal = FoldLimits(maxLines = 24, shownLines = 16)
    val silent = FoldLimits(maxLines = 8, shownLines = 4)
    assertEquals(
      listOf(false, true, false, true, false, true, false, true),
      listOf(
        foldCandidate("a".repeat(384), normal), foldCandidate("a".repeat(385), normal),
        foldCandidate("\n".repeat(24), normal), foldCandidate("\n".repeat(25), normal),
        foldCandidate("a".repeat(128), silent), foldCandidate("a".repeat(129), silent),
        foldCandidate("\n".repeat(8), silent), foldCandidate("\n".repeat(9), silent)
      )
    )
  }

  @Test
  fun recordedMessagesShowTheirFirstLines() {
    val items = recordedItems().take(4)
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) runSkikoComposeUiTest(tallWindow) {
      var readMore = 0
      setContent { ItemViews(items, layout) { readMore++ } }
      assertEquals(listOf(16, 16, 4, 8), listOf("line 1", "important 1", "agent 1", "note 1").map { shownLines(it) }, "$layout")
      assertEquals(3, texts("Read more"), "$layout")
      tapReadMore()
      assertEquals(1, readMore, "$layout")
    }
  }

  @Test
  fun lastLetterOfReadMoreTakesClicks() {
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) runComposeUiTest {
      var readMore = 0
      setContent { ItemViews(listOf(recordedItems().first()), layout) { readMore++ } }
      val node = onNode(hasText("Read more", substring = true) and placed, useUnmergedTree = true)
      val e = textLayout(node.fetchSemanticsNode()).getBoundingBox("Read more".length - 1)
      val at = Offset(e.left + e.width * 0.8f, e.center.y)
      node.performMouseInput { click(at) }
      waitForIdle()
      assertEquals(1, readMore, "$layout: a click at $at, the last letter at $e")
    }
  }

  @Test
  fun hiddenPickersTakeNoClicks() {
    val events = recordedEvents()
    val info = chatInfo(events[0]) as ChatInfo.Group
    val opened = mutableListOf<String>()
    for ((picker, chatInfo, text) in listOf(Triple("commands", withCommands(info), ""), Triple("mentions", info, "draft"))) runComposeUiTest {
      showChatWithDraft(newItem(events[0]), chatInfo, draft(text), windowHeight = 600)
      val top = onNode(hasText("Read more", substring = true) and placed, useUnmergedTree = true).fetchSemanticsNode().boundsInRoot.top
      assertTrue(top > 600, "$picker: Read more at $top, above the window height of 600 dp")
      if (clickReadMore()) opened += picker
    }
    assertEquals(listOf("commands", "mentions"), opened, "a click on Read more below the window height of 600 dp")
  }

  @Test
  fun emptyPickersTakeNoClicks() {
    val events = recordedEvents()
    val info = chatInfo(events[0]) as ChatInfo.Group
    val opened = mutableListOf<String>()
    runComposeUiTest {
      val composeState = showChatWithDraft(newItem(events[0]), withCommands(info), draft(""))
      runOnIdle { composeState.value = draft("/") }
      waitForIdle()
      assertEquals(1, texts("/stop"), "the commands after /")
      runOnIdle { composeState.value = draft("/zzz") }
      waitForIdle()
      if (clickReadMore()) opened += "commands"
    }
    ChatModel.membersLoaded.value = true
    try {
      runComposeUiTest {
        showChatWithDraft(newItem(events[0]), info, draft("@zzz", listOf(FormattedText("@zzz", Format.Mention("zzz")))))
        if (clickReadMore()) opened += "mentions"
      }
    } finally {
      ChatModel.membersLoaded.value = false
    }
    assertEquals(listOf("commands", "mentions"), opened, "a click on Read more while a picker has nothing to show")
  }

  @Test
  fun linkAtLineStartTakesClicks() = runComposeUiTest {
    val email = "a@example.com"
    val fts = listOf(FormattedText("first line\n"), FormattedText(email, Format.Email()))
    val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = fts.joinToString("") { it.text }, status = CIStatus.RcvRead()).copy(formattedText = fts)
    val opened = mutableListOf<String>()
    val uriHandler = object : UriHandler { override fun openUri(uri: String) { opened += uri } }
    setContent { ItemViews(listOf(item), ChatLayoutMode.Classic, uriHandler) {} }
    val node = onNode(hasText(email, substring = true), useUnmergedTree = true)
    val layout = textLayout(node.fetchSemanticsNode())
    val a = layout.getBoundingBox(layout.layoutInput.text.text.indexOf(email))
    node.performMouseInput { click(Offset(a.left + a.width * 0.2f, a.center.y)) }
    waitForIdle()
    assertEquals(listOf("mailto:$email"), opened, "a click on the left of the first letter of $email at $a")
  }

  @Test
  fun timeIsOnTheReadMoreLine() {
    val code = "```\n" + codeLines(100..129) + "\n```"
    val parsed = recordedMarkdown().getValue(code)
    val coded = ChatItem.getSampleData(1_000_001L, CIDirection.GroupRcv(GroupMember.sampleData), text = code, status = CIStatus.RcvRead())
      .copy(formattedText = parsed.formattedText, markdownBlocks = parsed.markdownBlocks)
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) for (item in listOf(recordedItems().first(), coded)) runComposeUiTest {
      setContent { ItemViews(listOf(item), layout) {} }
      val readMoreNode = onNode(hasText("Read more", substring = true) and placed, useUnmergedTree = true).fetchSemanticsNode()
      val readMore = readMoreNode.boundsInRoot
      val time = onAllNodes(hasText(item.timestampText), useUnmergedTree = true).fetchSemanticsNodes().maxBy { it.boundsInRoot.right }.boundsInRoot
      assertTrue(time.center.y in readMore.top..readMore.bottom, "$layout, ${item.text.take(10)}: the time at $time, Read more at $readMore")
      assertEquals(1, textLayout(readMoreNode).lineCount, "$layout, ${item.text.take(10)}: Read more at $readMore")
    }
  }

  @Test
  fun foldClipsAndFadesTheLastShownLine() = runComposeUiTest {
    val text = (11..40).joinToString("\n") { "line $it " + "m".repeat(10) }
    val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = text, status = CIStatus.RcvRead())
    setContent { Box(Modifier.width(402.dp)) { ItemViews(listOf(item), ChatLayoutMode.Classic) {} } }
    val shown = onNode(hasText("line 11 ", substring = true), useUnmergedTree = true).fetchSemanticsNode()
    val layout = textLayout(shown)
    val readMore = onNode(hasText("Read more", substring = true), useUnmergedTree = true).fetchSemanticsNode()
    val readMoreEnd = readMore.boundsInRoot.left + textLayout(readMore).getBoundingBox("Read more".length - 1).right
    val time = onAllNodes(hasText(item.timestampText), useUnmergedTree = true).fetchSemanticsNodes().maxBy { it.boundsInRoot.right }.boundsInRoot
    val pixels = onRoot().captureToImage().toPixelMap()
    val background = pixels[readMoreEnd.toInt() + 8, readMore.boundsInRoot.top.toInt() + 1].luminance()
    fun ink(left: Float, top: Float, right: Float, bottom: Float): Float =
      (left.toInt() until right.toInt()).sumOf { x -> (top.toInt() until bottom.toInt()).sumOf { y -> abs(pixels[x, y].luminance() - background).toDouble() } }.toFloat()
    fun lineInk(line: Int): Float =
      ink(shown.boundsInRoot.left, shown.boundsInRoot.top + layout.getLineTop(line), shown.boundsInRoot.right, shown.boundsInRoot.top + layout.getLineBottom(line))
    val hidden = ink(readMoreEnd + 4, readMore.boundsInRoot.top, time.left - 4, readMore.boundsInRoot.bottom)
    assertEquals(16, shownLines("line 11 "))
    assertTrue(hidden < 1f, "ink of the hidden lines between Read more and the time: $hidden")
    assertTrue(lineInk(15) < lineInk(14) * 0.7f, "ink of the last shown line ${lineInk(15)}, of the line above ${lineInk(14)}")
  }

  @Test
  fun hiddenPartTakesNoTaps() = runComposeUiTest {
    val email = "a@example.com"
    val fts = listOf(FormattedText(lines(1..25) + "\n"), FormattedText(email, Format.Email()))
    val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = fts.joinToString("") { it.text }, status = CIStatus.RcvRead()).copy(formattedText = fts)
    val opened = mutableListOf<String>()
    val uriHandler = object : UriHandler { override fun openUri(uri: String) { opened += uri } }
    setContent { Box(Modifier.width(402.dp).fillMaxHeight()) { ItemViews(listOf(item), ChatLayoutMode.Classic, uriHandler) {} } }
    val node = onNode(hasText(email, substring = true), useUnmergedTree = true).fetchSemanticsNode()
    val layout = textLayout(node)
    val link = node.boundsInRoot.topLeft + layout.getBoundingBox(layout.layoutInput.text.text.indexOf(email) + 1).center
    assertTrue(link.y > node.boundsInRoot.bottom && onRoot().fetchSemanticsNode().boundsInRoot.contains(link), "the hidden link at $link, the shown text ${node.boundsInRoot}")
    onRoot().performTouchInput { click(link) }
    waitForIdle()
    assertEquals(emptyList(), opened)
  }

  @Test
  fun liveMessageFoldsAfterItGrows() = runComposeUiTest {
    val events = recordedEvents()
    val item = mutableStateOf(newItem(events[4]))
    setContent { ItemViews(listOf(item.value), ChatLayoutMode.Classic) {} }
    assertEquals(10 to 0, shownLines("live 1") to texts("Read more"))
    item.value = assertNotNull((events[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    waitForIdle()
    assertEquals(16 to 1, shownLines("live 1") to texts("Read more"))
  }

  @Test
  fun typingDotsFollowReadMore() = runComposeUiTest {
    val live = assertNotNull((recordedEvents()[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    setContent { ItemViews(listOf(live), ChatLayoutMode.Classic) {} }
    val readMore = onNode(hasText("Read more", substring = true), useUnmergedTree = true).fetchSemanticsNode().config[SemanticsProperties.Text].joinToString("") { it.text }
    assertTrue(Regex("^Read more[ .]{3}").containsMatchIn(readMore), readMore)
  }

  @Test
  fun readMoreKeepsTopAndAnotherChatFoldsAgain() = runComposeUiTest {
    val events = recordedEvents()
    val info = chatInfo(events[0]) as ChatInfo.Group
    val group = Chat.sampleData.copy(chatInfo = info)
    val chat = mutableStateOf<Chat?>(group)
    val (olders, newer) = (1..21).map { i ->
      ChatItem.getSampleData(1_000_000L + i, CIDirection.GroupRcv(GroupMember.sampleData), text = if (i <= 20) "older $i" else "newer", status = CIStatus.RcvRead())
    }.let { it.dropLast(1) to it.last() }
    showView { ChatWithItems(olders + newItem(events[0]) + newer, chat) }
    fun positions() = "window ${onRoot().fetchSemanticsNode().boundsInRoot}, 'older 20' at ${textTopOrNull("older 20")}, 'newer' at ${textTopOrNull("newer")}"
    val top = textTop("line 16")
    val before = positions()
    tapReadMore()
    assertEquals(true to 0, (shownLines("line 1") > 16) to texts("Read more"))
    assertEquals(top, textTop("line 16"), 0.5f, "before: $before; after: ${positions()}")
    chat.value = group.copy(chatInfo = info.copy(groupInfo = info.groupInfo.copy(groupId = 2)))
    waitForIdle()
    chat.value = group
    waitForIdle()
    assertEquals(16 to 1, shownLines("line 1") to texts("Read more"))
  }

  @Test
  fun readMoreInChatShorterThanWindow() = runComposeUiTest {
    val events = recordedEvents()
    val chat = mutableStateOf<Chat?>(Chat.sampleData.copy(chatInfo = chatInfo(events[0])))
    val older = ChatItem.getSampleData(1_000_001L, CIDirection.GroupRcv(GroupMember.sampleData), text = "older", status = CIStatus.RcvRead())
    showView { ChatWithItems(listOf(older, newItem(events[0])), chat) }
    val (olderTop, top) = textTop("older") to textTop("line 16")
    tapReadMore()
    val (olderMove, move) = olderTop - textTop("older") to top - textTop("line 16")
    val observed = "window ${onRoot().fetchSemanticsNode().boundsInRoot}; 'older' at $olderTop, moved up $olderMove; the message at $top, moved up $move"
    assertTrue(move > 0.5f && abs(move - olderMove) < 0.5f, observed)
  }

  @Test
  fun shortRowHasNoReadMoreLine() = runComposeUiTest {
    val events = recordedEvents()
    val chat = mutableStateOf<Chat?>(Chat.sampleData.copy(chatInfo = chatInfo(events[0])))
    val short = ChatItem.getSampleData(1_000_001L, CIDirection.GroupRcv(GroupMember.sampleData), text = "short", status = CIStatus.RcvRead())
    showView { ChatWithItems(listOf(short, newItem(events[0])), chat) }
    val readMoreLines = onAllNodes(hasText("Read more", substring = true), useUnmergedTree = true).fetchSemanticsNodes().size
    assertEquals(1 to 1, texts("short") to readMoreLines)
  }

  @Test
  fun itemInfoFoldsEachVersion() = runSkikoComposeUiTest(tallWindow) {
    val response = json.decodeFromString<API>(Json.parseToJsonElement(fixtureText("read-more-info")).jsonObject.getValue("commands").jsonObject.values.single().toString())
    val info = (response as API.Result).res as CR.ApiChatItemInfo
    val clipboard = TestClipboard()
    showView {
      CompositionLocalProvider(LocalClipboardManager provides clipboard) {
        ChatItemInfoView(null, info.chatItem.chatItem, info.chatItemInfo, false, info.chatItem.chatInfo)
      }
    }
    assertEquals(listOf(16, 16, 2), listOf(shownLines("first 1"), shownLines("second 1"), texts("Read more")))
    fun readMoreBelow(version: String): Int {
      val bottom = onNode(hasText(version, substring = true), useUnmergedTree = true).fetchSemanticsNode().boundsInRoot.bottom
      return onAllNodes(hasText("Read more", substring = true) and placed, useUnmergedTree = true).fetchSemanticsNodes().withIndex().minBy { abs(it.value.boundsInRoot.top - bottom) }.index
    }
    tapReadMore(readMoreBelow("first 1"))
    assertEquals(listOf(30, 16, 1), listOf(shownLines("first 1"), shownLines("second 1"), texts("Read more")))
    onNode(hasText("Read more", substring = true), useUnmergedTree = true).performTouchInput { longClick(Offset(4.dp.toPx(), centerY)) }
    waitForIdle()
    if (onAllNodesWithText("Copy").fetchSemanticsNodes().isEmpty()) {
      fail("no menu after a long press on Read more of the second version, shown lines ${shownLines("second 1")}")
    }
    onNodeWithText("Copy").performClick()
    assertEquals(listOf((1..30).joinToString("\n") { "second $it" }), clipboard.copied)
  }

  @Test
  fun fullMessageFollowsTheItem() {
    val events = recordedEvents()
    val live = newItem(events[4])
    val updated = assertNotNull((events[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    val deleted = updated.copy(meta = updated.meta.copy(itemDeleted = CIDeleted.Deleted(deletedTs = null)))
    assertEquals(lines(1..30).replace("line", "live"), assertIs<FullMessage.Text>(fullMessage(listOf(updated), live)).item.text)
    assertIs<FullMessage.MarkedDeleted>(fullMessage(listOf(deleted), live))
    assertIs<FullMessage.Text>(fullMessage(listOf(deleted), deleted))
    assertIs<FullMessage.Closed>(fullMessage(emptyList(), live))
  }

  @Test
  fun foldedMessageHasNoIconRightOfTheTime() {
    val item = recordedItems().first()
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) runComposeUiTest {
      var primary = Color.Unspecified
      setContent {
        SimpleXTheme { primary = MaterialTheme.colors.primary }
        ItemViews(listOf(item), layout) {}
      }
      assertEquals(1, texts("Read more"), "$layout")
      val time = onAllNodes(hasText(item.timestampText), useUnmergedTree = true).fetchSemanticsNodes().maxBy { it.boundsInRoot.right }.boundsInRoot
      val pixels = onRoot().captureToImage().toPixelMap()
      fun inksPrimary(c: Color) = c.alpha > 0.5f && abs(c.red - primary.red) < 0.1f && abs(c.green - primary.green) < 0.1f && abs(c.blue - primary.blue) < 0.1f
      val ink = (time.right.toInt() until pixels.width).filter { x -> (time.top.toInt() until time.bottom.toInt()).any { y -> inksPrimary(pixels[x, y]) } }
      assertTrue(ink.isEmpty(), "$layout: ink in the link colour right of the time $time, at x $ink")
    }
  }

  @Test
  fun fullScreenIsInTheMenuOfFoldedMessages() {
    val events = recordedEvents()
    val short = ChatItem.getSampleData(1_000_001L, CIDirection.GroupRcv(GroupMember.sampleData), text = "short", status = CIStatus.RcvRead())
    val reportText = lines(1..30).replace("line", "report")
    val report = ChatItem.getSampleData(1_000_002L, CIDirection.GroupRcv(GroupMember.sampleData), text = reportText, status = CIStatus.RcvRead())
      .copy(content = CIContent.RcvMsgContent(MsgContent.MCReport(reportText, ReportReason.Spam)))
    fun menu(item: ChatItem, nodeText: String, extended: Boolean = false): List<String> {
      var shown = emptyList<String>()
      runComposeUiTest {
        val chat = mutableStateOf<Chat?>(Chat.sampleData.copy(chatInfo = chatInfo(events[0])))
        showView { Box { ChatWithItems(listOf(short, item), chat); ModalManager.center.showInView() } }
        if (extended) tapReadMore()
        atText(nodeText, nodeText) { node, at -> node.performMouseInput { rightClick(at) } }
        shown = listOf("Copy", "Full screen", "Delete report").filter { onAllNodesWithText(it).fetchSemanticsNodes().isNotEmpty() }
        if ("Full screen" in shown) {
          try {
            val prefixed = texts("Spam: report 1")
            onNodeWithText("Full screen").performClick()
            waitForIdle()
            assertTrue(ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE), "$nodeText, extended $extended")
            if (item == report) waitUntil(timeoutMillis = 5_000) { texts("Spam: report 1") == prefixed + 1 }
          } finally {
            runOnIdle { ModalManager.center.closeModals() }
          }
        }
      }
      return shown
    }
    val agent = newItem(events[2])
    assertEquals(listOf("Copy"), menu(agent, "short"))
    assertEquals(listOf("Copy", "Full screen"), menu(agent, "agent 4"))
    assertEquals(listOf("Copy", "Full screen"), menu(agent, "agent 4", extended = true))
    assertEquals(listOf("Full screen", "Delete report"), menu(report, "report 2"))
  }

  @Test
  fun fullMessageShowsUpdatesAndClosesWhenRemoved() = runComposeUiTest {
    val events = recordedEvents()
    val live = newItem(events[4])
    val updated = assertNotNull((events[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    val chat = Chat.sampleData.copy(chatInfo = chatInfo(events[0]))
    val chatsCtx = ChatModel.ChatsContext(secondaryContextFilter = null)
    val clipboard = TestClipboard()
    runOnIdle { chatsCtx.chatItems.replaceAll(listOf(live)) }
    setContent { SimpleXTheme { CompositionLocalProvider(LocalClipboardManager provides clipboard) { ModalManager.center.showInView() } } }
    try {
      runOnIdle { showFullMessage(chatsCtx, chat, live, editCommandMsg = null) }
      waitUntil(timeoutMillis = 5_000) { texts("live 10") == 1 }
      assertEquals(0, texts("live 11"))
      runOnIdle { chatsCtx.chatItems.replaceAll(listOf(updated)) }
      waitUntil(timeoutMillis = 5_000) { texts("live 30") == 1 }
      onNodeWithContentDescription("Copy").performClick()
      assertEquals(listOf(updated.content.text), clipboard.copied)
      runOnIdle { chatsCtx.chatItems.replaceAll(emptyList()) }
      waitUntil(timeoutMillis = 5_000) { !ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE) }
    } finally {
      runOnIdle { ModalManager.center.closeModals() }
    }
  }

  private fun lines(range: IntRange): String = range.joinToString("\n") { "line $it" }

  private fun codeLines(range: IntRange): String = range.joinToString("\n") { "$it" + "x".repeat(97) }

  private fun recordedMarkdown(): Map<String, ParsedFormattedText> =
    Json.parseToJsonElement(fixtureText("read-more")).jsonObject.getValue("markdown").jsonObject
      .mapValues { (_, parsed) -> json.decodeFromString(ParsedFormattedText.serializer(), parsed.toString()) }

  private fun recordedEvents(): List<API> = json.decodeFromString(fixtureText("updates/group-read-more"))

  private fun recordedItems(): List<ChatItem> = recordedEvents().mapNotNull { (it.result as? CR.NewChatItems)?.chatItems?.single()?.chatItem }

  private fun newItem(event: API): ChatItem = (event.result as CR.NewChatItems).chatItems.single().chatItem

  private fun chatInfo(event: API): ChatInfo = (event.result as CR.NewChatItems).chatItems.single().chatInfo

  private fun ComposeUiTest.showView(content: @Composable () -> Unit) {
    setContent {
      SimpleXTheme {
        AppBarHandler.appBarMaxHeightPx = with(LocalDensity.current) { AppBarHeight.roundToPx() }
        CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler(), content = content)
      }
    }
  }

  private fun ComposeUiTest.texts(text: String): Int =
    onAllNodes(hasText(text, substring = true) and placed, useUnmergedTree = true).fetchSemanticsNodes().size

  private fun ComposeUiTest.shownLines(nodeText: String): Int {
    val node = onNode(hasText(nodeText, substring = true), useUnmergedTree = true).fetchSemanticsNode()
    val layout = textLayout(node)
    return (0 until layout.lineCount).count { layout.getLineBottom(it) <= node.boundsInRoot.height + 0.5f }
  }

  private fun textLayout(node: SemanticsNode): TextLayoutResult {
    val layouts = mutableListOf<TextLayoutResult>()
    node.config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
    return layouts.single()
  }

  private fun ComposeUiTest.textTop(nodeText: String): Float =
    onNode(hasText(nodeText, substring = true), useUnmergedTree = true).fetchSemanticsNode().boundsInRoot.top

  private fun ComposeUiTest.textTopOrNull(nodeText: String): Float? =
    onAllNodes(hasText(nodeText, substring = true), useUnmergedTree = true).fetchSemanticsNodes().firstOrNull()?.boundsInRoot?.top

  private fun withCommands(info: ChatInfo.Group): ChatInfo.Group =
    info.copy(groupInfo = info.groupInfo.copy(groupProfile = info.groupInfo.groupProfile.copy(
      groupPreferences = GroupPreferences(commands = listOf(ChatBotCommand.Command("stop", "Stop", null)))
    )))

  private fun draft(text: String, parsed: List<FormattedText> = emptyList()): ComposeState =
    ComposeState(message = ComposeMessage(text), parsedMessage = parsed, useLinkPreviews = true)

  private fun ComposeUiTest.showChatWithDraft(item: ChatItem, info: ChatInfo, draft: ComposeState, windowHeight: Int = 768): MutableState<ComposeState> {
    simplexWindowState.windowState = WindowState(size = DpSize(1024.dp, windowHeight.dp))
    val chat = mutableStateOf<Chat?>(Chat.sampleData.copy(chatInfo = info))
    val composeState = mutableStateOf(draft)
    showView { ChatWithItems(listOf(item), chat, composeState) }
    return composeState
  }

  private fun ComposeUiTest.clickReadMore(): Boolean {
    onNode(hasText("Read more", substring = true) and placed, useUnmergedTree = true).performMouseInput { click(Offset(4.dp.toPx(), centerY)) }
    waitForIdle()
    return texts("Read more") == 0
  }

  private fun ComposeUiTest.tapReadMore(index: Int = 0) {
    onAllNodes(hasText("Read more", substring = true) and placed, useUnmergedTree = true)[index].performTouchInput { click(Offset(4.dp.toPx(), centerY)) }
    waitForIdle()
  }

  private val placed = SemanticsMatcher("is placed") { it.layoutInfo.isPlaced }

  private val tallWindow = Size(1024f, 2400f)

  private fun ComposeUiTest.atText(nodeText: String, target: String, input: (SemanticsNodeInteraction, Offset) -> Unit): Offset {
    val node = onNode(hasText(nodeText, substring = true), useUnmergedTree = true)
    val layout = textLayout(node.fetchSemanticsNode())
    val box = layout.getBoundingBox(layout.layoutInput.text.text.indexOf(target) + 1)
    val bounds = node.fetchSemanticsNode().boundsInRoot
    val point = bounds.topLeft + box.center
    val root = onRoot().fetchSemanticsNode().boundsInRoot
    assertTrue(root.contains(point), "$target at $point is outside the window $root")
    assertTrue(bounds.contains(point), "$target at $point is outside the shown text $bounds")
    input(node, box.center)
    waitForIdle()
    return point
  }
}

@Composable
private fun ItemViews(items: List<ChatItem>, layout: ChatLayoutMode, uriHandler: UriHandler? = null, readMore: (() -> Unit)?) = SimpleXTheme {
  CompositionLocalProvider(LocalChatLayout provides layout, LocalItemContext provides ItemContext(readMore = readMore, longText = remember { mutableStateOf(false) })) {
    BubblePreview {
      Column {
        for (ci in items) key(ci.id) {
          FramedItemView(
            ChatModel.ChatsContext(secondaryContextFilter = null), Chat.sampleData.copy(chatInfo = ChatInfo.Group.sampleData), ci, uriHandler = uriHandler,
            linkMode = SimplexLinkMode.DESCRIPTION, showViaProxy = false, showMenu = remember { mutableStateOf(false) }, showTimestamp = true,
            receiveFile = {}, scrollToItemId = remember { mutableStateOf(null) }
          )
        }
      }
    }
  }
}

@Composable
internal fun ChatWithItems(
  chatItems: List<ChatItem>,
  chat: State<Chat?>,
  composeState: MutableState<ComposeState> = remember { mutableStateOf(ComposeState(useLinkPreviews = true)) },
  composeView: @Composable (FocusRequester?) -> Unit = { _ -> }
) = BubblePreview {
  SimpleXTheme {
    ChatLayout(
      chatsCtx = remember { ChatModel.ChatsContext(secondaryContextFilter = null).also { it.chatItems.replaceAll(chatItems) } },
      remoteHostId = remember { mutableStateOf(null) },
      chat = chat,
      unreadCount = remember { mutableStateOf(0) },
      composeState = composeState,
      composeView = composeView,
      scrollToItemId = remember { mutableStateOf(null) },
      attachmentOption = remember { mutableStateOf<AttachmentOption?>(null) },
      attachmentBottomSheetState = rememberModalBottomSheetState(initialValue = ModalBottomSheetValue.Hidden),
      remember { mutableStateOf("") },
      useLinkPreviews = true,
      linkMode = SimplexLinkMode.DESCRIPTION,
      selectedChatItems = remember { mutableStateOf(null) },
      back = {},
      info = {},
      showReports = {},
      showSupportChats = {},
      showMemberInfo = { _, _ -> },
      loadMessages = { _, _, _ -> },
      deleteMessage = { _, _ -> },
      deleteMessages = {},
      archiveReports = { _, _ -> },
      receiveFile = { _ -> },
      cancelFile = {},
      joinGroup = { _, _ -> },
      startCall = {},
      endCall = {},
      acceptCall = { _ -> },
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
      addMembers = { _ -> },
      openGroupLink = {},
      markItemsRead = { _ -> },
      markChatRead = {},
      changeNtfsState = { _ -> },
      onSearchValueChanged = {},
      closeSearch = {},
      onComposed = {},
      developerTools = false,
      showViaProxy = false,
      showSearch = remember { mutableStateOf(false) },
      showCommandsMenu = remember { mutableStateOf(false) },
      contentFilter = remember { mutableStateOf(null) },
      availableContent = remember { mutableStateOf(ContentFilter.initialList) },
      searchPlaceholder = null
    )
  }
}
