package chat.simplex.app

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.width
import androidx.compose.material.MaterialTheme
import androidx.compose.material.ModalBottomSheetValue
import androidx.compose.material.rememberModalBottomSheetState
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.luminance
import androidx.compose.ui.graphics.toPixelMap
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.SemanticsActions
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.semantics.getOrNull
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.captureToImage
import androidx.compose.ui.test.click
import androidx.compose.ui.test.hasText
import androidx.compose.ui.test.longClick
import androidx.compose.ui.test.onAllNodesWithContentDescription
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.onNodeWithTag
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.onRoot
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performMouseInput
import androidx.compose.ui.test.performScrollTo
import androidx.compose.ui.test.performTouchInput
import androidx.compose.ui.test.rightClick
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.text.TextLayoutResult
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.LayoutDirection
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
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
import org.jetbrains.skia.Bitmap
import kotlin.math.abs
import kotlin.test.*

private val phone = FoldLimits(maxLines = 24, shownLines = 16, lineChars = 32)

private val longLink = "https://example.com/" + "a".repeat(60)

@OptIn(ExperimentalTestApi::class)
class ReadMoreTest {
  @Test
  fun foldsOver24LinesTo16() {
    assertNull(fold(lines(1..24)))
    assertEquals(lines(1..16), drawn(fold(lines(1..25))))
  }

  @Test
  fun cutsLongLineAfterLastWord() {
    val words = (1..130).joinToString(" ") { "word$it" }
    assertEquals((1..74).joinToString(" ") { "word$it" } + "…", drawn(fold(words)))
  }

  @Test
  fun foldsListByEntries() {
    val f = assertNotNull(fold("# Steps\n" + (1..30).joinToString("\n") { "- step $it" }))
    assertEquals(2, f.markdownBlocks?.size)
    assertEquals(15, (f.markdownBlocks?.last() as MarkdownBlock.ItemList).items.size)
    assertTrue(drawn(f).endsWith("step 15"))
  }

  @Test
  fun foldsCodeBlockByLines() {
    assertEquals("\n" + codeLines(100..114), drawn(fold("```\n" + codeLines(100..129) + "\n```")))
  }

  @Test
  fun foldsTableByRows() {
    val f = assertNotNull(fold("| n | value |\n|---|---|\n" + (1..30).joinToString("\n") { "| $it | v$it |" }))
    val table = f.markdownBlocks?.single() as MarkdownBlock.Table
    assertEquals(2 to 14, table.header.size to table.rows.size)
  }

  @Test
  fun countsSimplexLinkAsDescription() {
    assertNull(fold(recordedMarkdown().keys.single { it.startsWith("https://simplex.chat/invitation") }))
  }

  @Test
  fun cutsBeforeLinkInsideLine() {
    assertEquals(lines(1..15) + "\nsee…", drawn(fold(linkInsideLine())))
  }

  @Test
  fun cutsAfterLineBeforeLinkAtCut() {
    assertEquals(lines(1..15), drawn(fold(lines(1..15) + "\n" + longLink + " end\n" + lines(1..10))))
  }

  @Test
  fun keepsFirstLinkWhole() {
    val link = "https://example.com/" + "a".repeat(800)
    assertEquals("$link…", drawn(fold("$link end")))
  }

  @Test
  fun desktopLinesHave80Characters() {
    val limits = recordedItems().map { foldLimits(it.meta) }
    assertEquals(listOf(24 to 16, 24 to 16, 8 to 4, 8 to 4, 24 to 16), limits.map { it.maxLines to it.shownLines })
    assertEquals(setOf(80), limits.map { it.lineChars }.toSet())
    assertNull(fold((1..130).joinToString(" ") { "word$it" }, limits.first()))
  }

  @Test
  fun recordedMessagesShowTheirFirstLines() {
    val items = recordedItems().take(4)
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) runComposeUiTest {
      var readMore = 0
      setContent { ItemViews(items, layout) { readMore++ } }
      for ((shown, hidden) in listOf("line 16" to "line 17", "important 16" to "important 17", "agent 4" to "agent 5")) {
        assertEquals(1 to 0, texts(shown) to texts(hidden), "$layout: $shown")
      }
      assertEquals(Triple(1, 3, 3), Triple(texts("note 8"), texts("Read more"), onAllNodesWithContentDescription("Full screen").fetchSemanticsNodes().size), "$layout")
      tapText("line 16", "Read more")
      assertEquals(1, readMore, "$layout")
    }
  }

  @Test
  fun chatCardIsFoldedWithoutItsLink() = runComposeUiTest {
    val (text, parsed) = recordedMarkdown().entries.single { it.key.startsWith("line 1\n") && it.key.contains("invitation") }
    val fts = assertNotNull(parsed.formattedText)
    val card = ChatItem.getSampleData(1, CIDirection.GroupRcv(GroupMember.sampleData), text = text, status = CIStatus.RcvRead())
      .copy(content = CIContent.RcvMsgContent(MsgContent.MCChat(text, MsgChatLink.Invitation(fts.last().text, Profile.sampleData))), formattedText = fts)
    val drawnText: (FormattedText) -> String = { segmentDisplayText(it, null, SimplexLinkMode.DESCRIPTION) }
    assertNotNull(foldedText(ShownText(fts, null), phone, drawnText))
    assertNull(foldedText(itemShownText(card), phone, drawnText))
    setContent { ItemViews(listOf(card), ChatLayoutMode.Classic) {} }
    assertEquals(1 to 0, texts("line 23") to texts("Read more"))
  }

  @Test
  fun liveMessageFoldsAfterItGrows() = runComposeUiTest {
    val events = recordedEvents()
    val item = mutableStateOf(newItem(events[4]))
    setContent { ItemViews(listOf(item.value), ChatLayoutMode.Classic) {} }
    assertEquals(1 to 0, texts("live 10") to texts("Read more"))
    item.value = assertNotNull((events[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    waitForIdle()
    assertEquals(Triple(1, 0, 1), Triple(texts("live 16"), texts("live 17"), texts("Read more")))
  }

  @Test
  fun liveTypingDotsEndTheLastShownLine() = runComposeUiTest {
    val live = assertNotNull((recordedEvents()[5].result as CR.ChatItemUpdated).chatItemUpdate).chatItem
    val steps = recordedMarkdown().entries.single { it.key.startsWith("# Steps") }.value
    val listed = live.copy(meta = live.meta.copy(itemId = live.meta.itemId + 1), formattedText = steps.formattedText, markdownBlocks = steps.markdownBlocks)
    val code = recordedMarkdown().getValue("```\n" + codeLines(100..129) + "\n```")
    val coded = live.copy(meta = live.meta.copy(itemId = live.meta.itemId + 2), formattedText = code.formattedText, markdownBlocks = code.markdownBlocks)
    setContent { ItemViews(listOf(live, listed, coded), ChatLayoutMode.Classic) {} }
    fun drawnText(line: String) = onNode(hasText(line, substring = true), useUnmergedTree = true).fetchSemanticsNode().config[SemanticsProperties.Text].joinToString("") { it.text }
    assertTrue(Regex("live 16[ .]{3}\nRead more").containsMatchIn(drawnText("live 16")), drawnText("live 16"))
    assertTrue(Regex("step 15[ .]{3}").matches(drawnText("step 15")), drawnText("step 15"))
    val readMores = onAllNodes(hasText("Read more", substring = true), useUnmergedTree = true).fetchSemanticsNodes().map { n -> n.config[SemanticsProperties.Text].joinToString("") { it.text } }
    assertEquals(1, readMores.count { Regex("^Read more[ .]{3}").containsMatchIn(it) }, "$readMores")
  }

  @Test
  fun selectionCopiesFoldedMessageAsDrawn() {
    val text = linkInsideLine()
    val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = text, status = CIStatus.RcvRead()).copy(formattedText = recordedMarkdown().getValue(text).formattedText)
    val items = MergedItems.create(listOf(item), mutableStateOf(0), emptySet(), ChatModel.ChatsContext(secondaryContextFilter = null).chatState, false)
    val manager = SelectionManager()
    manager.mergedItemsState = mutableStateOf(items)
    manager.startSelection(0, 0f, 0f)
    manager.setAnchorOffset(0)
    manager.updateFocusOffset(Int.MAX_VALUE)
    assertEquals(lines(1..15) + "\nsee…", manager.getSelectedCopiedText(items.items, emptySet(), emptySet(), SimplexLinkMode.DESCRIPTION))
    assertEquals(text, manager.getSelectedCopiedText(items.items, emptySet(), setOf(item.id), SimplexLinkMode.DESCRIPTION))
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
    tapText("line 16", "Read more")
    waitForIdle()
    assertEquals(1 to 0, texts("line 17") to texts("Read more"))
    assertEquals(top, textTop("line 17"), 0.5f, "before: $before; after: ${positions()}")
    chat.value = group.copy(chatInfo = info.copy(groupInfo = info.groupInfo.copy(groupId = 2)))
    waitForIdle()
    chat.value = group
    waitForIdle()
    assertEquals(0 to 1, texts("line 17") to texts("Read more"))
  }

  @Test
  fun readMoreInChatShorterThanWindow() = runComposeUiTest {
    val events = recordedEvents()
    val chat = mutableStateOf<Chat?>(Chat.sampleData.copy(chatInfo = chatInfo(events[0])))
    val older = ChatItem.getSampleData(1_000_001L, CIDirection.GroupRcv(GroupMember.sampleData), text = "older", status = CIStatus.RcvRead())
    showView { ChatWithItems(listOf(older, newItem(events[0])), chat) }
    val (olderTop, top) = textTop("older") to textTop("line 16")
    tapText("line 16", "Read more")
    waitForIdle()
    val (olderMove, move) = olderTop - textTop("older") to top - textTop("line 17")
    val observed = "window ${onRoot().fetchSemanticsNode().boundsInRoot}; 'older' at $olderTop, moved up $olderMove; the message at $top, moved up $move"
    assertTrue(move > 0.5f && abs(move - olderMove) < 0.5f, observed)
  }

  @Test
  fun itemInfoFoldsEachVersion() = runComposeUiTest {
    val response = json.decodeFromString<API>(Json.parseToJsonElement(fixtureText("read-more-info")).jsonObject.getValue("commands").jsonObject.values.single().toString())
    val info = (response as API.Result).res as CR.ApiChatItemInfo
    val clipboard = TestClipboard()
    showView {
      CompositionLocalProvider(LocalClipboardManager provides clipboard) {
        ChatItemInfoView(null, info.chatItem.chatItem, info.chatItemInfo, false, info.chatItem.chatInfo)
      }
    }
    assertEquals(listOf(1, 0, 1, 0, 2), listOf(texts("first 16"), texts("first 17"), texts("second 16"), texts("second 17"), texts("Read more")))
    onNode(hasText("first 16", substring = true), useUnmergedTree = true).performScrollTo()
    tapText("first 16", "Read more")
    waitForIdle()
    assertEquals(listOf(1, 0, 1), listOf(texts("first 30"), texts("second 17"), texts("Read more")))
    onNode(hasText("second 16", substring = true), useUnmergedTree = true).performScrollTo()
    val point = tapText("second 16", "Read more", long = true)
    if (onAllNodesWithText("Copy").fetchSemanticsNodes().isEmpty()) {
      fail("no menu after a long press at $point; second version ${texts("second 17")} extended; nodes there: ${nodesAt(point)}")
    }
    onNodeWithText("Copy").performClick()
    assertEquals(listOf((1..30).joinToString("\n") { "second $it" }), clipboard.copied)
  }

  @Test
  fun terminalMessageWithFoldKeepsHeadingDescenders() {
    fun item(entries: Int): ChatItem {
      val fts = (1..entries).flatMap {
        listOf(FormattedText("- ", Format.Markup(BlockToken.ListMark())), FormattedText("step $it"), FormattedText("\n", Format.Markup(BlockToken.LineBreak())))
      } + listOf(FormattedText("# ", Format.Markup(BlockToken.HeadingMark(1))), FormattedText("Gap"))
      val blocks = listOf(
        MarkdownBlock.ItemList((0 until entries).map { ListEntry(null, SegmentRange(3 * it + 1, 3 * it + 2), emptyList()) }),
        MarkdownBlock.Heading(1, SegmentRange(3 * entries + 1, 3 * entries + 2))
      )
      val text = (1..entries).joinToString("\n") { "- step $it" } + "\n# Gap"
      return ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = text, status = CIStatus.RcvRead()).copy(formattedText = fts, markdownBlocks = blocks)
    }
    fun inkBelowItem(ci: ChatItem): Int {
      val placed = mutableMapOf<String, Placed>()
      val bitmap = Bitmap.makeFromImage(renderScene(width = 402, height = 1200) {
        SimpleXTheme {
          Box(Modifier.fillMaxSize().background(MaterialTheme.colors.background)) {
            Box(Modifier.record(placed, "item")) { ItemViews(listOf(ci), ChatLayoutMode.Terminal, readMore = null) }
          }
        }
      })
      val bounds = placed.getValue("item")
      val background = Color(bitmap.getColor(0, 1199)).luminance()
      val inkBottom = (1199 downTo 0).first { y -> (0 until 402).any { x -> abs(Color(bitmap.getColor(x, y)).luminance() - background) > 0.03f } }
      return inkBottom + 1 - (bounds.y + bounds.height)
    }
    val folded = item(30)
    val whole = item(10)
    assertNotNull(itemFold(folded, SimplexLinkMode.DESCRIPTION))
    assertNull(itemFold(whole, SimplexLinkMode.DESCRIPTION))
    val (wholeInk, foldedInk) = inkBelowItem(whole) to inkBelowItem(folded)
    assertEquals(wholeInk, foldedInk, "ink of the last heading below the item: drawn whole $wholeInk px, with a fold $foldedInk px")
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
  fun metaReserveHoldsTheIcon() {
    val meta = recordedItems().first().meta
    fun copy(icon: Boolean) = metaReserveCopy(
      meta, null, null, null, Color.Gray, showStatus = true, showEdited = true, showViaProxy = false, showTimestamp = true,
      density = Density(1f), bodyFontSize = 16.sp, direction = LayoutDirection.Ltr, expandIcon = icon
    ).text
    assertTrue(copy(true).startsWith(copy(false)) && copy(true).length > copy(false).length)
  }

  @Test
  fun expandIconRightOfTheTimeOpensFullMessage() {
    val item = recordedItems().first()
    val bandHeights = mapOf(ChatLayoutMode.Classic to 21f..26f, ChatLayoutMode.Terminal to 14f..19f)
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) runComposeUiTest {
      var readMore = 0
      var primary = Color.Unspecified
      val showMenu = mutableStateOf(false)
      setContent {
        SimpleXTheme { primary = MaterialTheme.colors.primary }
        ItemViews(listOf(item), layout, showMenu = showMenu) { readMore++ }
      }
      val area = onNodeWithContentDescription("Full screen").fetchSemanticsNode().boundsInRoot
      val time = onAllNodes(hasText(item.timestampText), useUnmergedTree = true).fetchSemanticsNodes().maxBy { it.boundsInRoot.right }.boundsInRoot
      val pixels = onRoot().captureToImage().toPixelMap()
      fun inksPrimary(c: Color) = c.alpha > 0.5f && abs(c.red - primary.red) < 0.1f && abs(c.green - primary.green) < 0.1f && abs(c.blue - primary.blue) < 0.1f
      val iconInk = (time.right.toInt() until pixels.width).filter { x -> (time.top.toInt() until time.bottom.toInt()).any { y -> inksPrimary(pixels[x, y]) } }
      assertTrue(iconInk.isNotEmpty(), "$layout: no icon right of the time $time")
      val icon = Offset((iconInk.first() + iconInk.last()) / 2f, time.center.y)
      val itemBounds = onNodeWithTag("item").fetchSemanticsNode().boundsInRoot
      val band = area.intersect(itemBounds)
      assertTrue(band.contains(icon) && abs(band.top - time.top) < 1f && abs(band.bottom - itemBounds.bottom) < 1f && band.height in bandHeights.getValue(layout), "$layout: band $band, time $time, icon $icon, item $itemBounds")
      val below = Offset(icon.x, itemBounds.bottom + 2f)
      assertTrue(below.y < icon.y + with(density) { 24.dp.toPx() }, "$layout: $below, $area")
      onRoot().performTouchInput { click(below) }
      waitForIdle()
      assertFalse(ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE), "$layout")
      onRoot().performTouchInput { longClick(icon) }
      waitForIdle()
      assertEquals(false to true, ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE) to showMenu.value, "$layout: a long press on the icon opens the menu")
      showMenu.value = false
      onRoot().performMouseInput { rightClick(icon) }
      waitForIdle()
      assertEquals(false to true, ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE) to showMenu.value, "$layout: a right click on the icon opens the menu")
      try {
        onRoot().performTouchInput { click(icon - Offset(24.dp.toPx(), 0f)) }
        waitForIdle()
        assertTrue(ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE), "$layout")
      } finally {
        runOnIdle { ModalManager.center.closeModals() }
      }
      tapText("line 16", "Read more")
      assertEquals(1, readMore, "$layout")
    }
  }

  @Test
  fun linksBesideTheExpandIconStayTappable() {
    val email = "a".repeat(300) + "@example.com"
    val folded = lines(1..12) + "\n" to lines(13..30)
    val extended = lines(1..21) + "\n" to ""
    val failures = mutableListOf<String>()
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) for ((name, parts) in listOf("folded" to folded, "extended" to extended)) runComposeUiTest {
      val (before, after) = parts
      val fts = listOf(FormattedText(before), FormattedText(email, Format.Email())) + if (after == "") emptyList() else listOf(FormattedText("\n$after"))
      val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = fts.joinToString("") { it.text }, status = CIStatus.RcvRead()).copy(formattedText = fts)
      val opened = mutableListOf<String>()
      val uriHandler = object : UriHandler { override fun openUri(uri: String) { opened += uri } }
      setContent { Box(Modifier.width(402.dp)) { ItemViews(listOf(item), layout, readMore = if (name == "folded") ({}) else null, uriHandler = uriHandler) } }
      val time = onAllNodes(hasText(item.timestampText), useUnmergedTree = true).fetchSemanticsNodes().maxBy { it.boundsInRoot.right }.boundsInRoot
      val icon = with(density) { Offset(time.right + 10.dp.toPx(), time.center.y) }
      val node = onNode(hasText("@example.com", substring = true), useUnmergedTree = true).fetchSemanticsNode()
      val layouts = mutableListOf<TextLayoutResult>()
      node.config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
      val text = layouts.single()
      val origin = node.boundsInRoot.topLeft
      val link = text.layoutInput.text.text.indexOf(email).let { it until it + email.length }
      val timeLine = text.getLineForVerticalPosition(icon.y - origin.y)
      val above = (1..2).mapNotNull { k ->
        val o = text.getLineEnd(timeLine - k, visibleEnd = true) - 2
        if (o in link) "line ${timeLine - k}" to origin + Offset(text.getBoundingBox(o).center.x, text.getLineBottom(timeLine - k) - 3f) else null
      }
      val points = above + ("its end, line ${text.getLineForOffset(link.last)}" to origin + text.getBoundingBox(link.last - 1).center)
      if (above.none { it.first == "line ${timeLine - 2}" }) failures += "$layout $name: no link two lines above the time line $timeLine"
      val window = onRoot().fetchSemanticsNode().boundsInRoot
      for ((where, p) in points) {
        opened.clear()
        if (!window.contains(p)) { failures += "$layout $name: $where at $p is outside the window $window"; continue }
        onRoot().performTouchInput { click(p) }
        waitForIdle()
        val full = ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE)
        if (opened != listOf("mailto:$email") || full) failures += "$layout $name: a tap on the link, $where, at $p opened $opened, full screen $full; icon at $icon, area ${onNodeWithContentDescription("Full screen").fetchSemanticsNode().boundsInRoot}"
        runOnIdle { ModalManager.center.closeModals() }
      }
    }
    assertTrue(failures.isEmpty(), failures.joinToString("\n"))
  }

  @Test
  fun tapOnTheEndOfALinkIsAsWithoutTheFold() {
    val email = "a".repeat(300) + "@example.com"
    val link = FormattedText(email, Format.Email())
    val wholeLast = listOf(FormattedText(lines(1..3) + "\n"), link)
    val wholeBefore = listOf(FormattedText(lines(1..3) + "\n"), link, FormattedText(" end"))
    val folded = listOf(FormattedText(lines(1..12) + "\n"), link, FormattedText("\n" + lines(13..30)))
    val extended = listOf(FormattedText(lines(1..21) + "\n"), link)
    for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) {
      fun tap(fts: List<FormattedText>, readMore: (() -> Unit)?): String {
        var outcome = ""
        runComposeUiTest {
          val item = ChatItem.getSampleData(1, CIDirection.DirectRcv(), text = fts.joinToString("") { it.text }, status = CIStatus.RcvRead()).copy(formattedText = fts)
          val opened = mutableListOf<String>()
          val uriHandler = object : UriHandler { override fun openUri(uri: String) { opened += uri } }
          setContent { Box(Modifier.width(402.dp)) { ItemViews(listOf(item), layout, uriHandler, readMore = readMore) } }
          val node = onNode(hasText("@example.com", substring = true), useUnmergedTree = true).fetchSemanticsNode()
          val layouts = mutableListOf<TextLayoutResult>()
          node.config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
          val text = layouts.single()
          val last = text.layoutInput.text.text.indexOf(email) + email.length - 1
          onRoot().performTouchInput { click(node.boundsInRoot.topLeft + text.getBoundingBox(last).center) }
          waitForIdle()
          outcome = "fold ${itemFold(item, SimplexLinkMode.DESCRIPTION) != null}, opened $opened, full screen ${ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE)}"
          runOnIdle { ModalManager.center.closeModals() }
        }
        return outcome
      }
      val outcomes = listOf(tap(wholeBefore, {}), tap(folded, {}), tap(wholeLast, {}), tap(extended, null))
      assertEquals(
        listOf(outcomes[0], outcomes[0].replace("fold false", "fold true"), outcomes[2], outcomes[2].replace("fold false", "fold true")),
        outcomes, "$layout: text after the link, whole and folded; the link last, whole and extended"
      )
      assertTrue(outcomes[0].startsWith("fold false") && outcomes[2].startsWith("fold false"), "$layout: $outcomes")
    }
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
      runOnIdle { showFullMessage(chatsCtx, chat, live) }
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

  private fun fold(text: String, limits: FoldLimits = phone): ShownText? {
    val parsed = recordedMarkdown()[text] ?: fail("not recorded: ${text.take(40)}")
    return foldedText(ShownText(parsed.formattedText ?: FormattedText.plain(text), parsed.markdownBlocks), limits) {
      segmentDisplayText(it, null, SimplexLinkMode.DESCRIPTION)
    }
  }

  private fun drawn(text: ShownText?): String =
    assertNotNull(text).formattedText.joinToString("") { segmentDisplayText(it, null, SimplexLinkMode.DESCRIPTION) }

  private fun lines(range: IntRange): String = range.joinToString("\n") { "line $it" }

  private fun codeLines(range: IntRange): String = range.joinToString("\n") { "$it" + "x".repeat(97) }

  private fun linkInsideLine(): String = lines(1..15) + "\nsee " + longLink + "\n" + lines(1..10)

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
    onAllNodesWithText(text, substring = true, useUnmergedTree = true).fetchSemanticsNodes().size

  private fun ComposeUiTest.textTop(nodeText: String): Float =
    onNode(hasText(nodeText, substring = true), useUnmergedTree = true).fetchSemanticsNode().boundsInRoot.top

  private fun ComposeUiTest.textTopOrNull(nodeText: String): Float? =
    onAllNodes(hasText(nodeText, substring = true), useUnmergedTree = true).fetchSemanticsNodes().firstOrNull()?.boundsInRoot?.top

  private fun ComposeUiTest.nodesAt(point: Offset): String =
    onAllNodes(SemanticsMatcher("any node") { true }, useUnmergedTree = true).fetchSemanticsNodes()
      .filter { it.boundsInRoot.contains(point) }
      .joinToString("; ") { node ->
        val text = node.config.getOrNull(SemanticsProperties.Text)?.joinToString { it.text.take(20) }
        "${node.boundsInRoot} text=$text description=${node.config.getOrNull(SemanticsProperties.ContentDescription)}"
      }

  private fun ComposeUiTest.tapText(nodeText: String, target: String, long: Boolean = false): Offset {
    val node = onNode(hasText(nodeText, substring = true), useUnmergedTree = true)
    val layouts = mutableListOf<TextLayoutResult>()
    node.fetchSemanticsNode().config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
    val layout = layouts.single()
    val box = layout.getBoundingBox(layout.layoutInput.text.text.indexOf(target) + 1)
    val bounds = node.fetchSemanticsNode().boundsInRoot
    val point = bounds.topLeft + box.center
    val root = onRoot().fetchSemanticsNode().boundsInRoot
    assertTrue(root.contains(point), "$target at $point is outside the window $root")
    assertEquals(layout.size.height.toFloat(), bounds.height, 1f, "the text of $nodeText is cut to $bounds")
    node.performTouchInput { if (long) longClick(box.center) else click(box.center) }
    waitForIdle()
    return point
  }
}

@Composable
private fun ItemViews(items: List<ChatItem>, layout: ChatLayoutMode, uriHandler: UriHandler? = null, showMenu: MutableState<Boolean> = remember { mutableStateOf(false) }, readMore: (() -> Unit)?) = SimpleXTheme {
  CompositionLocalProvider(LocalChatLayout provides layout, LocalItemContext provides ItemContext(readMore = readMore)) {
    BubblePreview {
      Column {
        for (ci in items) key(ci.id) {
          Box(Modifier.testTag("item")) {
            FramedItemView(
              ChatModel.ChatsContext(secondaryContextFilter = null), Chat.sampleData.copy(chatInfo = ChatInfo.Group.sampleData), ci, uriHandler = uriHandler,
              linkMode = SimplexLinkMode.DESCRIPTION, showViaProxy = false, showMenu = showMenu, showTimestamp = true,
              receiveFile = {}, scrollToItemId = remember { mutableStateOf(null) }
            )
          }
        }
      }
    }
  }
}

@Composable
private fun ChatWithItems(chatItems: List<ChatItem>, chat: State<Chat?>) = BubblePreview {
  SimpleXTheme {
    ChatLayout(
      chatsCtx = remember { ChatModel.ChatsContext(secondaryContextFilter = null).also { it.chatItems.replaceAll(chatItems) } },
      remoteHostId = remember { mutableStateOf(null) },
      chat = chat,
      unreadCount = remember { mutableStateOf(0) },
      composeState = remember { mutableStateOf(ComposeState(useLinkPreviews = true)) },
      composeView = { _ -> },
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
