package chat.simplex.app

import androidx.compose.foundation.gestures.scrollBy
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.lazy.LazyColumn
import androidx.compose.foundation.lazy.LazyListState
import androidx.compose.foundation.lazy.itemsIndexed
import androidx.compose.material.Text
import androidx.compose.runtime.*
import androidx.compose.ui.ImageComposeScene
import androidx.compose.ui.Modifier
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.dp
import androidx.compose.ui.use
import chat.simplex.common.model.*
import chat.simplex.common.platform.ntfManager
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.item.itemFold
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.*
import kotlinx.coroutines.swing.Swing
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*

private const val LIST_HEIGHT = 200
private const val TOP_PADDING = 30
private const val ROW_WIDTH = 300

class ChatPositionTest {
  @BeforeTest
  fun setUp() {
    ntfManager = recordingNtfManager {}
    simplexWindowState.windowFocused.value = false
    ChatModel.currentUser.value = User.sampleData
    ChatModel.users.add(UserInfo(User.sampleData, 0))
  }

  @AfterTest
  fun tearDown() {
    runBlocking {
      withBGApi {}.join()
      withContext(Dispatchers.Main) {}
      withBGApi {}.join()
    }
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.chatsContext.chatItems.value.clear()
    ChatModel.chatsContext.chatState.clear()
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
    ChatModel.users.clear()
    simplexWindowState.windowFocused.value = true
  }

  @Test
  fun newRowBelowKeepsTheScreen() = chatList("priority/high") { (hello) ->
    scrollUp()
    val top = topRow()
    val y0 = y(top)
    receive(hello)
    assertEquals(y0, y(top))
  }

  @Test
  fun lowestRowGrowingKeepsTheScreen() = chatList("updates/group-live") { events ->
    receive(events[0], events[1])
    addNewerFillers()
    val live = newItem(events[0]).id
    place(live, LIST_HEIGHT - 20)
    assertTrue(height(live) > 20)
    val top = topRow()
    val y0 = y(top)
    receive(events[2])
    assertEquals(y0, y(top))
  }

  @Test
  fun rowOnTheScreenGrowingMovesOnlyTheRowsBelowIt() = chatList("updates/group-live") { events ->
    receive(events[0])
    addNewerFillers()
    val live = newItem(events[0]).id
    place(live, TOP_PADDING + 60)
    val top = topRow()
    val y0 = y(top)
    assertNotEquals(live, top)
    receive(events[1])
    assertEquals(y0, y(top))
    assertEquals(TOP_PADDING + 60, y(live))
  }

  @Test
  fun topRowGrowingKeepsItsUpperEdge() = chatList("updates/group-live") { events ->
    receive(events[0])
    addNewerFillers(20)
    val live = newItem(events[0]).id
    place(live, TOP_PADDING - 5)
    assertEquals(live, topRow())
    receive(events[1])
    assertEquals(TOP_PADDING - 5, y(live))
  }

  @Test
  fun rowTallerThanTheListGrowingKeepsItsUpperEdge() = chatList("updates/group-live") { events ->
    receive(events[0], events[1], events[2])
    addNewerFillers()
    val live = newItem(events[0]).id
    place(live, TOP_PADDING - 10)
    assertTrue(y(live) + height(live) > LIST_HEIGHT)
    receive(events[4])
    assertEquals(TOP_PADDING - 10, y(live))
  }

  @Test
  fun rowWithinTheTopContentPaddingGrowingKeepsTheScreen() = chatList("updates/group-live") { events ->
    receive(events[0])
    addNewerFillers(20)
    val live = newItem(events[0]).id
    place(live, 0)
    assertNotEquals(live, topRow())
    val top = topRow()
    val y0 = y(top)
    receive(events[1])
    assertEquals(y0, y(top))
  }

  @Test
  fun rowBelowMovedAsNewKeepsTheScreen() = chatList("updates/group-as-new") { (status, hi, moved) ->
    receive(status, hi)
    addNewerFillers()
    scrollUp()
    assertFalse(laidOut(newItem(status).id))
    val top = topRow()
    val y0 = y(top)
    receive(moved)
    assertEquals(y0, y(top))
  }

  @Test
  fun lowestVisibleRowMovedAsNewKeepsTheScreen() = chatList("updates/group-as-new") { (status, hi, moved) ->
    receive(status, hi)
    addNewerFillers()
    place(newItem(status).id, LIST_HEIGHT - 10)
    val top = topRow()
    val y0 = y(top)
    receive(moved)
    assertEquals(y0, y(top))
  }

  @Test
  fun topRowMovedAsNewGivesItsUpperEdgeToTheNextRow() = chatList("updates/group-as-new") { (status, hi, moved) ->
    receive(status, hi)
    addNewerFillers()
    place(newItem(status).id, TOP_PADDING - 5)
    assertEquals(newItem(status).id, topRow())
    receive(moved)
    assertEquals(TOP_PADDING - 5, y(newItem(hi).id))
  }

  @Test
  fun topRowRemovedGivesItsUpperEdgeToTheNextRow() = chatList("updates/group-as-new") { (status, hi) ->
    receive(status, hi)
    addNewerFillers()
    place(newItem(status).id, TOP_PADDING - 5)
    assertEquals(newItem(status).id, topRow())
    ChatModel.chatsContext.removeChatItem(null, chatInfo(status), newItem(status))
    settle()
    assertEquals(TOP_PADDING - 5, y(newItem(hi).id))
  }

  @Test
  fun tallTopRowRemovedGivesTheTopOfTheListToTheNextRow() = chatList("updates/group-live") { events ->
    receive(events[0], events[1], events[2])
    addNewerFillers(20)
    val live = newItem(events[0])
    val next = rowId(index(live.id) - 1)
    place(live.id, TOP_PADDING)
    place(live.id, LIST_HEIGHT / 2 - height(live.id))
    assertEquals(live.id, topRow())
    assertTrue(-y(live.id) > height(next))
    ChatModel.chatsContext.removeChatItem(null, chatInfo(events[0]), live)
    settle()
    assertEquals(0, y(next))
  }

  @Test
  fun tallTopRowShrinkingAboveTheListKeepsItsUpperEdge() = chatList("updates/group-live") { events ->
    receive(events[0], events[1], events[2])
    addNewerFillers(30)
    val live = newItem(events[0])
    val next = rowId(index(live.id) - 1)
    place(live.id, TOP_PADDING)
    place(live.id, LIST_HEIGHT / 2 - height(live.id))
    assertEquals(live.id, topRow())
    val top = y(live.id)
    val rowHeight = height(next)
    assertTrue(-top > rowHeight)
    ChatModel.chatsContext.updateChatItem(chatInfo(events[0]), live)
    settle()
    val shown = topRow()
    assertEquals(top + (index(live.id) - index(shown)) * rowHeight, y(shown))
  }

  @Test
  fun updateDuringAnimatedScrollToQuotedRowEndsWithTheRowAtTheTop() = chatList("updates/group-live") { events ->
    receive(events[0])
    addNewerFillers()
    scrollUp()
    val quoted = rowId(mergedItems.value.items.size - 6)
    val scroll = scope.launch { listState.animateScrollToItem(index(quoted) + 1, -(LIST_HEIGHT - TOP_PADDING)) }
    frame()
    receive(events[1])
    repeat(500) { if (scroll.isActive) frame() }
    assertFalse(scroll.isActive)
    settle()
    assertEquals(TOP_PADDING, y(quoted))
  }

  @Test
  fun newRowsAtTheBottomAreFollowed() = chatList("priority/high") { events ->
    for (event in events) {
      receive(event)
      assertEquals(LIST_HEIGHT, bottom(newItem(event).id))
    }
  }

  @Test
  fun rowMovedAsNewAtTheBottomIsFollowed() = chatList("updates/group-as-new") { (status, hi, moved) ->
    receive(status, hi)
    receive(moved)
    assertEquals(LIST_HEIGHT, bottom(newItem(status).id))
  }

  @Test
  fun threeNewRowsInOneFrameAreFollowed() = chatList("updates/group-live") { events ->
    val (cInfo, sent) = sentItem()
    process(events[0], events[3])
    ChatModel.chatsContext.addChatItem(null, cInfo, sent)
    settle()
    assertEquals(LIST_HEIGHT, bottom(sent.id))
  }

  @Test
  fun liveUpdatesAtTheBottomAreFollowed() = chatList("updates/group-live") { events ->
    receive(events[0])
    val live = newItem(events[0]).id
    for (event in events.subList(1, 3)) {
      receive(event)
      assertEquals(LIST_HEIGHT, bottom(live))
    }
    receive(events[3], events[4])
    assertEquals(LIST_HEIGHT, bottom(newItem(events[3]).id))
  }

  @Test
  fun pageLoadedBelowASplitIsNotFollowed() = chatList("priority/high") { (hello) ->
    val newest = ChatModel.chatsContext.chatItems.value.last()
    ChatModel.chatsContext.chatState.splits.value = listOf(newest.id)
    ChatModel.chatsContext.chatItems.replaceAll(ChatModel.chatsContext.chatItems.value.toList())
    settle()
    val page = Chat(remoteHostId = null, chatInfo = chatInfo(hello), chatItems = fillers(3))
    processLoadedChat(ChatModel.chatsContext, page, NavigationInfo(), ChatPagination.After(newest.id, 3), openAroundItemId = null)
    settle()
    assertEquals(LIST_HEIGHT, bottom(newest.id))
  }

  @Test
  fun selectionAtTheBottomKeepsTheScreenUntilItEnds() = chatList("updates/group-live") { events ->
    selectionKeepsTheScreen(events) { selection.endSelection() }
  }

  @Test
  fun clearedSelectionAtTheBottomKeepsTheScreenUntilItIsCleared() = chatList("updates/group-live") { events ->
    selectionKeepsTheScreen(events) { selection.clearSelection() }
  }

  @Test
  fun newRowAfterTheSelectionEndsIsFollowed() = chatList("updates/group-live") { events ->
    receive(events[0])
    startSelection()
    receive(events[1])
    selection.endSelection()
    settle()
    receive(events[3])
    assertEquals(LIST_HEIGHT, bottom(newItem(events[3]).id))
  }

  @Test
  fun selectionScrolledUpIsNotFollowedWhenItEnds() = chatList("updates/group-live") { events ->
    receive(events[0])
    startSelection()
    receive(events[1])
    listState.scrollBy(50f)
    settle()
    val top = topRow()
    val y0 = y(top)
    receive(events[3])
    selection.endSelection()
    settle()
    assertEquals(y0, y(top))
  }

  @Test
  fun selectionWithoutChangesDoesNotScroll() = chatList("updates/group-live") { events ->
    receive(events[0], events[1])
    val live = newItem(events[0]).id
    listState.scrollToItem(0, 20)
    settle()
    startSelection()
    selection.endSelection()
    settle()
    assertEquals(LIST_HEIGHT + 20, bottom(live))
  }

  @Test
  fun sentRowWhileScrolledUpScrollsBy39() = chatList("updates/group-live") { _ ->
    scrollUp()
    val top = topRow()
    val y0 = y(top)
    val (cInfo, sent) = sentItem()
    ChatModel.chatsContext.addChatItem(null, cInfo, sent)
    settle()
    assertEquals(y0 - 39, y(top))
  }

  @Test
  fun sentRowAtTheBottomIsFollowed() = chatList("updates/group-live") { _ ->
    val (cInfo, sent) = sentItem()
    ChatModel.chatsContext.addChatItem(null, cInfo, sent)
    settle()
    assertEquals(LIST_HEIGHT, bottom(sent.id))
  }

  @Test
  fun sentRowWhileSelectingAtTheBottomIsFollowed() = chatList("updates/group-live") { events ->
    receive(events[0])
    startSelection()
    val (cInfo, sent) = sentItem()
    ChatModel.chatsContext.addChatItem(null, cInfo, sent)
    settle()
    assertEquals(LIST_HEIGHT, bottom(sent.id))
  }

  @Test
  fun sentRowBelowASplitIsFollowed() = chatList("updates/group-live") { _ ->
    val newest = ChatModel.chatsContext.chatItems.value.last()
    ChatModel.chatsContext.chatState.splits.value = listOf(newest.id)
    ChatModel.chatsContext.chatItems.replaceAll(ChatModel.chatsContext.chatItems.value.toList())
    settle()
    val (cInfo, sent) = sentItem()
    ChatModel.chatsContext.addChatItem(null, cInfo, sent)
    settle()
    assertEquals(LIST_HEIGHT, bottom(sent.id))
  }

  @Test
  fun newestRowReadMoreKeepsItsTop() = chatList("updates/group-read-more") { events ->
    receive(events[0])
    val long = newItem(events[0]).id
    place(long, TOP_PADDING + 20)
    readMore(long)
    assertEquals(TOP_PADDING + 20, y(long))
  }

  @Test
  fun rowReadMoreKeepsItsTop() = chatList("updates/group-read-more") { events ->
    receive(events[0])
    addNewerFillers()
    val long = newItem(events[0]).id
    place(long, TOP_PADDING + 20)
    val height0 = height(long)
    readMore(long)
    assertEquals(TOP_PADDING + 20, y(long))
    assertTrue(height(long) > height0)
  }

  @Test
  fun oldestRowReadMoreKeepsItsTop() = chatList("updates/group-read-more") { events ->
    val long = newItem(events[0])
    ChatModel.chatsContext.chatItems.replaceAll(listOf(long) + fillers(3))
    settle()
    listState.scrollBy(100_000f)
    settle()
    val top = y(long.id)
    readMore(long.id)
    assertEquals(top, y(long.id))
  }

  private suspend fun ChatList.selectionKeepsTheScreen(events: List<API>, stop: () -> Unit) {
    receive(events[0])
    startSelection()
    val top = topRow()
    val y0 = y(top)
    receive(events[1])
    assertEquals(y0, y(top))
    receive(events[3])
    assertEquals(y0, y(top))
    stop()
    settle()
    val found = newItem(events[3]).id
    assertEquals(LIST_HEIGHT, bottom(found))
    receive(events[4])
    assertEquals(LIST_HEIGHT, bottom(found))
  }

  private fun chatList(fixture: String, test: suspend ChatList.(List<API>) -> Unit) = runBlocking(Dispatchers.Swing) {
    val events: List<API> = json.decodeFromString(fixtureText(fixture))
    val cInfo = chatInfo(events[0])
    ChatModel.chatsContext.updateChat(null, cInfo)
    ChatModel.chatId.value = cInfo.id
    val chat = ChatList()
    ChatModel.chatsContext.chatItems.replaceAll(chat.fillers(30))
    ImageComposeScene(width = ROW_WIDTH, height = LIST_HEIGHT, density = Density(1f), coroutineContext = Dispatchers.Swing) {
      chat.Content()
    }.use { scene ->
      chat.scene = scene
      chat.settle()
      chat.test(events)
    }
  }

  private class ChatList {
    val listState = LazyListState()
    val selection = SelectionManager()
    private val extended = mutableStateOf(setOf<Long>())
    lateinit var mergedItems: State<MergedItems>
    lateinit var scope: CoroutineScope
    lateinit var scene: ImageComposeScene
    private val placed = mutableMapOf<String, Placed>()
    private var time = 0L
    private var lastFillerId = 10_000L

    @Composable
    fun Content() {
      val noUnread = remember { mutableStateOf(0) }
      val items = remember { derivedStateOf { MergedItems.create(ChatModel.chatsContext.chatItems.value.asReversed(), noUnread, emptySet(), ChatModel.chatsContext.chatState, false) } }
      val state = remember { mutableStateOf(listState) }
      val topPadding = remember { mutableStateOf(TOP_PADDING) }
      mergedItems = items
      scope = rememberCoroutineScope()
      selection.listState = state
      selection.mergedItemsState = items
      KeepChatPosition(state, items, topPadding, selection)
      LazyColumn(state = listState, reverseLayout = true, contentPadding = PaddingValues(top = TOP_PADDING.dp)) {
        itemsIndexed(items.value.items, key = { _, merged -> keyForItem(merged.newest().item) }) { _, merged ->
          val item = merged.newest().item
          val fold = if (item.id in extended.value) null else itemFold(item, SimplexLinkMode.DESCRIPTION)
          Text(fold?.formattedText?.joinToString("") { it.text } ?: item.text, Modifier.width(ROW_WIDTH.dp).record(placed, item.id.toString()))
        }
      }
    }

    fun fillers(count: Int): List<ChatItem> = List(count) {
      lastFillerId++
      ChatItem.getSampleData(lastFillerId, CIDirection.GroupRcv(GroupMember.sampleData), text = "filler $lastFillerId", status = CIStatus.RcvRead())
    }

    fun frame() {
      time += 16_000_000L
      scene.render(time)
    }

    fun settle() = repeat(3) { frame() }

    suspend fun process(vararg events: API) {
      for (event in events) {
        ChatController.processReceivedMsg(event)
        val added = (event.result as? CR.NewChatItems)?.chatItems?.single()?.chatItem ?: continue
        withTimeout(5_000) { while (ChatModel.chatsContext.chatItems.value.none { it.id == added.id }) delay(10) }
      }
    }

    suspend fun receive(vararg events: API) {
      process(*events)
      settle()
    }

    suspend fun readMore(id: Long) {
      val top = listState.keepTopOfRow(id)
      extended.value += id
      settle()
      if (top != null) {
        scope.launch { listState.placeTopOfRow(id, top) }.join()
        settle()
      }
    }

    fun addNewerFillers(count: Int = 10) {
      ChatModel.chatsContext.chatItems.addAll(fillers(count))
      settle()
    }

    fun startSelection() {
      selection.startSelection(index(topRow()), 0f, 0f)
      settle()
    }

    suspend fun scrollUp() {
      place(rowId(25), TOP_PADDING)
      assertTrue(listState.firstVisibleItemIndex > 0)
    }

    suspend fun place(id: Long, top: Int) {
      listState.scrollToItem(index(id) + 1, -(LIST_HEIGHT - top))
      settle()
      assertEquals(top, y(id))
    }

    fun index(id: Long): Int = mergedItems.value.indexInParentItems[id] ?: fail("row $id is not in the list")

    fun rowId(index: Int): Long = mergedItems.value.items[index].newest().item.id

    fun laidOut(id: Long): Boolean = listState.layoutInfo.visibleItemsInfo.any { (it.key as ChatViewItemKey).first == id }

    fun y(id: Long): Int {
      assertTrue(laidOut(id), "row $id is not laid out")
      return placed.getValue(id.toString()).y
    }

    fun height(id: Long): Int {
      assertTrue(laidOut(id), "row $id is not laid out")
      return placed.getValue(id.toString()).height
    }

    fun bottom(id: Long): Int = y(id) + height(id)

    fun topRow(): Long {
      val info = listState.layoutInfo
      val top = info.visibleItemsInfo.last { it.offset < info.viewportEndOffset - TOP_PADDING }
      return (top.key as ChatViewItemKey).first
    }
  }
}

private fun newItem(event: API): ChatItem = (event.result as CR.NewChatItems).chatItems.single().chatItem

private fun chatInfo(event: API): ChatInfo = (event.result as CR.NewChatItems).chatItems.single().chatInfo

private fun sentItem(): Pair<ChatInfo, ChatItem> {
  val response = Json.parseToJsonElement(fixtureText("updates/group-live-sent")).jsonObject.getValue("commands").jsonObject.getValue("/_send #1 text Ship it")
  val item = (json.decodeFromString<API>(response.toString()).result as CR.NewChatItems).chatItems.single()
  return item.chatInfo to item.chatItem
}
