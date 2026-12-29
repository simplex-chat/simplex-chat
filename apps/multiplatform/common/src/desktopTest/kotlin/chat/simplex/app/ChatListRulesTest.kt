package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.assertCountEquals
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.ntfManager
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chatlist.*
import chat.simplex.common.views.helpers.AnimatedViewState
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.rememberAppBarHandler
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.datetime.Instant
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class ChatListRulesTest {
  private val sendCmd = chatSendCmdRetry
  private val responses = Json.parseToJsonElement(fixtureText("chat-list/chats")).jsonObject.getValue("commands").jsonObject

  @BeforeTest
  fun setUp() {
    ntfManager = recordingNtfManager {}
    simplexWindowState.windowFocused.value = false
    ChatModel.currentUser.value = User.sampleData
  }

  @AfterTest
  fun tearDown() {
    runBlocking {
      withBGApi {}.join()
      withContext(Dispatchers.Main) {
        ChatModel.chatsContext.popChatCollector.clear()
      }
    }
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.chatsContext.chatItems.value.clear()
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
    ChatModel.users.clear()
    ChatModel.userTags.value = emptyList()
    ChatModel.activeChatTagFilter.value = null
    ChatModel.presetTags.clear()
    ChatModel.unreadTags.clear()
    ChatModel.priorityTags.clear()
    simplexWindowState.windowFocused.value = true
    chatSendCmdRetry = sendCmd
  }

  @Test
  fun newItemMovesItsChatToTheTop() = recorded("chat-list/events") { (lunch) ->
    loadChats()
    val initial = labels()
    receive(lunch)
    assertEventually(moved(initial, "club")) { labels() }
  }

  @Test
  fun movesWithinTwoSecondsAreGatheredIntoOneReorderLatestFirst() = recorded("chat-list/events") { (lunch, callMe, deployDone) ->
    loadChats()
    val initial = labels()
    waitForIdleReorder()
    receive(lunch)
    val afterLunch = moved(initial, "club")
    assertEventually(afterLunch) { labels() }
    receive(callMe)
    receive(deployDone)
    assertEquals(afterLunch, labels())
    Thread.sleep(1_000)
    assertEquals(afterLunch, labels())
    assertEventually(moved(afterLunch, "ops", "cath")) { labels() }
  }

  @Test
  fun itemUpdatedAsNewMovesItsChatToTheTop() = recorded("chat-list/events") { (_, _, _, morningAgain) ->
    loadChats()
    val initial = labels()
    receive(morningAgain)
    assertEventually(moved(initial, "team")) { labels() }
    assertEquals("morning again", chat("team").chatItems.last().text)
  }

  @Test
  fun sentItemMovesItsChatAtOnceOnDesktop() = recorded("chat-list/events") { (lunch) ->
    loadChats()
    val initial = labels()
    waitForIdleReorder()
    receive(lunch)
    val afterLunch = moved(initial, "club")
    assertEventually(afterLunch) { labels() }
    val sent = sentItem()
    withContext(Dispatchers.Main) {
      ChatModel.addSentChatItem(ChatModel.chatsContext, null, sent.chatInfo, sent.chatItem)
    }
    assertEquals(moved(afterLunch, "cath"), labels())
  }

  @Test
  fun openChatMovesLikeOtherChats() = recorded("chat-list/events") { (_, callMe) ->
    loadChats()
    val initial = labels()
    ChatModel.chatId.value = id("cath")
    receive(callMe)
    assertEventually(moved(initial, "cath")) { labels() }
  }

  @Test
  fun chatAbsentFromTheListIsInsertedAtTheTop() = recorded("chat-list/events") { (lunch) ->
    loadChats()
    val initial = labels()
    withContext(Dispatchers.Main) {
      ChatModel.chatsContext.removeChat(null, id("club"))
    }
    receive(lunch)
    assertEquals(moved(initial, "club"), labels())
  }

  @Test
  fun reloadKeepsTheOpenChatFirst() = runBlocking {
    loadChats()
    val initial = labels()
    val cath = id("cath")
    ChatModel.chatId.value = cath
    val chats = ChatController.apiGetChats(null)
    withContext(Dispatchers.Main) {
      ChatModel.chatsContext.updateChats(chats, keepingChatId = cath)
    }
    assertEquals(moved(initial, "cath"), labels())
  }

  @Test
  fun listLeavesOutDeletedChatsAndContactCards() = runBlocking {
    loadChats()
    assertTrue(labels().containsAll(listOf("dan", "frank")))
    assertEquals(labels() - listOf("dan", "frank"), shown())
  }

  @Test
  fun presetFiltersShowTheirKindsOfChats() = runBlocking {
    loadChats()
    assertEquals(inListOrder(), shown(filter = ActiveFilter.PresetTag(PresetTagKind.GROUP_REPORTS)))
    assertEquals(inListOrder("bob"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.FAVORITES)))
    assertEquals(inListOrder("bob", "cath", "eve", "pending"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.CONTACTS)))
    assertEquals(inListOrder("team", "club", "ops"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.GROUPS)))
    assertEquals(inListOrder("news"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.CHANNELS)))
    assertEquals(inListOrder("biz"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.BUSINESS)))
    assertEquals(inListOrder("notes"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.NOTES)))
  }

  @Test
  fun userListFilterShowsTheChatsOfTheList() = runBlocking {
    loadChats()
    assertEquals(inListOrder("bob", "team", "ops"), shown(filter = ActiveFilter.UserTag(tag("work"))))
    assertEquals(inListOrder("club"), shown(filter = ActiveFilter.UserTag(tag("friends"))))
  }

  @Test
  fun unreadFilterFollowsTheNotificationModeOfEachChat() = runBlocking {
    loadChats()
    assertEquals(
      mapOf(
        "bob" to UnreadTag.Unread,
        "team" to UnreadTag.Unread,
        "cath" to UnreadTag.Read,
        "club" to UnreadTag.Read,
        "ops" to UnreadTag.HighPriority,
        "dan" to UnreadTag.Unread,
        "notes" to UnreadTag.Unread,
        "frank" to UnreadTag.Read,
        "eve" to UnreadTag.Read,
        "news" to UnreadTag.Read,
        "biz" to UnreadTag.Read,
        "pending" to UnreadTag.Read
      ),
      labels().associateWith { chat(it).unreadTag }
    )
    assertEquals(inListOrder("bob", "team", "ops", "notes"), shown(filter = ActiveFilter.Unread))
  }

  @Test
  fun openChatIsKeptInEveryFilterAndSearch() = runBlocking {
    loadChats()
    ChatModel.chatId.value = id("cath")
    assertEquals(inListOrder("bob", "cath"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.FAVORITES)))
    assertEquals(inListOrder("bob", "cath", "team", "ops"), shown(filter = ActiveFilter.UserTag(tag("work"))))
    assertEquals(inListOrder("cath"), shown(search = "no such name"))
    ChatModel.chatId.value = id("dan")
    assertEquals(labels() - listOf("frank"), shown())
  }

  @Test
  fun chatsFoundByLinkAreShownAloneWithoutTheOpenChat() = runBlocking {
    loadChats()
    ChatModel.chatId.value = id("cath")
    val found = setOf(id("bob"), id("team"))
    assertEquals(inListOrder("bob", "team"), shown(linkChats = found))
    assertEquals(inListOrder("bob", "team"), shown(search = "club", linkChats = found))
    assertEquals(inListOrder("bob", "team"), shown(filter = ActiveFilter.PresetTag(PresetTagKind.NOTES), linkChats = found))
  }

  @Test
  fun searchMatchesTheShownDisplayAndFullNameOfAContact() = runBlocking {
    loadChats()
    assertEquals(inListOrder("cath"), shown(search = "kitty"))
    assertEquals(inListOrder("cath"), shown(search = "cath"))
    assertEquals(inListOrder("cath"), shown(search = "smith"))
  }

  @Test
  fun searchMatchesAGroupByItsShownNameAndFullName() = runBlocking {
    loadChats()
    assertEquals(inListOrder("ops"), shown(search = "night"))
    assertEquals(inListOrder("ops"), shown(search = "operations"))
    assertEquals(inListOrder(), shown(search = "ops"))
    assertEquals(inListOrder("team"), shown(search = "team"))
  }

  @Test
  fun searchFindsChannelsBusinessesNotesRequestsAndPendingConnections() = runBlocking {
    loadChats()
    assertEquals(inListOrder("news"), shown(search = "news"))
    assertEquals(inListOrder("biz"), shown(search = "biz"))
    assertEquals(inListOrder("notes"), shown(search = "private notes"))
    assertEquals(inListOrder("eve"), shown(search = "eve"))
    assertEquals(inListOrder("pending"), shown(search = "grace"))
  }

  @Test
  fun searchLeavesOutDeletedChatsAndContactCards() = runBlocking {
    loadChats()
    assertEquals(inListOrder(), shown(search = "dan"))
    assertEquals(inListOrder(), shown(search = "frank"))
  }

  @Test
  fun searchIsTrimmedCaseInsensitiveAndIgnoresTheFilter() = runBlocking {
    loadChats()
    assertEquals(inListOrder("pending"), shown(search = "  GRACE "))
    assertEquals(inListOrder("cath"), shown(search = "kitty", filter = ActiveFilter.PresetTag(PresetTagKind.FAVORITES)))
    assertEquals(labels() - listOf("dan", "frank"), shown(search = "kitty", showingLink = true))
  }

  @Test
  fun presetCountsCountTheChatsOfEachKind() = runBlocking {
    loadChats()
    assertEquals(
      mapOf(
        PresetTagKind.GROUP_REPORTS to 0,
        PresetTagKind.FAVORITES to 1,
        PresetTagKind.CONTACTS to 4,
        PresetTagKind.GROUPS to 3,
        PresetTagKind.CHANNELS to 1,
        PresetTagKind.BUSINESS to 1,
        PresetTagKind.NOTES to 1
      ),
      PresetTagKind.entries.associateWith { ChatModel.presetTags[it] ?: 0 }
    )
  }

  @Test
  fun listCountsCountUnreadAndImportantChatsAtOnce() = recorded("chat-list/events") { (lunch) ->
    loadChats()
    assertEquals(listCounts("work", 3, 1) + listCounts("friends", 0, 0), listCounts())
    receive(lunch)
    assertEquals(listCounts("work", 3, 1) + listCounts("friends", 1, 0), listCounts())
  }

  @Test
  fun removedFavoriteClearsTheFavoritesFilter() = runBlocking {
    loadChats()
    ChatModel.activeChatTagFilter.value = ActiveFilter.PresetTag(PresetTagKind.FAVORITES)
    withContext(Dispatchers.Main) {
      ChatModel.updateChatFavorite(favorite = false, wasFavorite = true)
    }
    assertEquals(0, ChatModel.presetTags[PresetTagKind.FAVORITES])
    assertNull(ChatModel.activeChatTagFilter.value)
  }

  @Test
  fun hiddenProfileIsLeftOutOfTheUserPicker() = runComposeUiTest {
    runBlocking { loadChats() }
    val active = ChatModel.users.single { it.user.activeUser }.user
    val hidden = ChatModel.users.single { !it.user.activeUser }.user
    assertTrue(hidden.hidden)
    setContent {
      UserPicker(ChatModel, MutableStateFlow(AnimatedViewState.VISIBLE)) {}
    }
    waitForIdle()
    assertTrue(onAllNodesWithText(active.displayName).fetchSemanticsNodes().isNotEmpty())
    onAllNodesWithText(hidden.displayName).assertCountEquals(0)
  }

  @Test
  fun hiddenProfileIsLeftOutOfTheUnreadBadge() = runComposeUiTest {
    runBlocking { loadUsers() }
    val hidden = ChatModel.users.single { !it.user.activeUser }
    assertTrue(hidden.user.hidden)
    assertTrue(hidden.unreadCount > 0)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        ChatListView(ChatModel, MutableStateFlow(AnimatedViewState.GONE), {}, false)
      }
    }
    waitForIdle()
    val emptyTexts = onAllNodesWithText("", useUnmergedTree = true).fetchSemanticsNodes().size
    ChatModel.users[ChatModel.users.indexOf(hidden)] = hidden.copy(user = hidden.user.copy(viewPwdHash = null))
    waitForIdle()
    onAllNodesWithText("", useUnmergedTree = true).assertCountEquals(emptyTexts + 1)
  }

  @Test
  fun rowShowsTheTimeOfItsLastItem() = runComposeUiTest {
    runBlocking { loadChats() }
    val bob = chat("bob")
    val item = bob.chatItems.last()
    val row = bob.copy(
      chatInfo = ChatInfo.Direct((bob.chatInfo as ChatInfo.Direct).contact.copy(chatTs = chatTime)),
      chatItems = listOf(item.copy(meta = item.meta.copy(itemTs = itemTime)))
    )
    setContent { ChatRow(row) }
    onNodeWithText(getTimestampText(itemTime)).assertExists()
    onAllNodesWithText(getTimestampText(chatTime)).assertCountEquals(0)
  }

  @Test
  fun rowWithoutItemsOrWithTheChatBannerShowsTheChatTime() = runComposeUiTest {
    runBlocking { loadChats() }
    val frank = chat("frank")
    assertEquals(listOf(), frank.chatItems)
    val bob = chat("bob")
    val item = bob.chatItems.last()
    val noItems = frank.copy(chatInfo = ChatInfo.Direct((frank.chatInfo as ChatInfo.Direct).contact.copy(chatTs = chatTime)))
    val banner = bob.copy(
      chatInfo = ChatInfo.Direct((bob.chatInfo as ChatInfo.Direct).contact.copy(chatTs = chatTime)),
      chatItems = listOf(item.copy(content = CIContent.ChatBanner, meta = item.meta.copy(itemTs = itemTime)))
    )
    setContent {
      ChatRow(noItems)
      ChatRow(banner)
    }
    onAllNodesWithText(getTimestampText(chatTime)).assertCountEquals(2)
    onAllNodesWithText(getTimestampText(itemTime)).assertCountEquals(0)
  }

  private suspend fun loadChats() {
    loadUsers()
    val chats = ChatController.apiGetChats(null)
    val tags = (json.decodeFromString<API>(responses.getValue("/_get tags 1").toString()).result as CR.ChatTags).userTags
    withContext(Dispatchers.Main) {
      ChatModel.chatsContext.updateChats(chats)
      ChatModel.userTags.value = tags
      ChatModel.updateChatTags(null)
    }
  }

  private suspend fun loadUsers() {
    chatSendCmdRetry = { _, cmd, _ -> responses.getValue(cmd).toString() }
    val users = ChatController.listUsers(null)
    withContext(Dispatchers.Main) {
      ChatModel.currentUser.value = users.single { it.user.activeUser }.user
      ChatModel.users.clear()
      ChatModel.users.addAll(users)
    }
  }

  private suspend fun receive(event: API) = ChatController.processReceivedMsg(event)

  private fun sentItem(): AChatItem {
    val response = Json.parseToJsonElement(fixtureText("chat-list/sent")).jsonObject.getValue("commands").jsonObject.values.single().toString()
    return (json.decodeFromString<API>(response).result as CR.NewChatItems).chatItems.single()
  }

  private fun waitForIdleReorder() = Thread.sleep(2_100)

  private fun label(chat: Chat): String = when (chat.chatInfo) {
    is ChatInfo.Local -> "notes"
    is ChatInfo.ContactConnection -> "pending"
    else -> chat.chatInfo.localDisplayName
  }

  private fun labels(chats: List<Chat> = ChatModel.chats.value.toList()): List<String> = chats.map(::label)

  private fun chat(name: String): Chat = ChatModel.chats.value.toList().single { label(it) == name }

  private fun id(name: String): String = chat(name).id

  private fun tag(text: String): ChatTag = ChatModel.userTags.value.single { it.chatTagText == text }

  private fun moved(order: List<String>, vararg names: String): List<String> = names.toList() + order.filter { it !in names }

  private fun inListOrder(vararg names: String): List<String> = labels().filter { it in names }

  private fun shown(search: String = "", filter: ActiveFilter? = null, linkChats: Set<String> = emptySet(), showingLink: Boolean = false): List<String> =
    labels(filteredChats(mutableStateOf(showingLink), mutableStateOf(linkChats), search, ChatModel.chats.value.toList(), filter))

  private fun listCounts(text: String, unread: Int, priority: Int): Map<String, Pair<Int, Int>> = mapOf(text to (unread to priority))

  private fun listCounts(): Map<String, Pair<Int, Int>> =
    ChatModel.userTags.value.associate { it.chatTagText to ((ChatModel.unreadTags[it.chatTagId] ?: 0) to (ChatModel.priorityTags[it.chatTagId] ?: 0)) }

  @androidx.compose.runtime.Composable
  private fun ChatRow(chat: Chat) =
    ChatPreviewView(chat, true, null, null, null, disabled = false, linkMode = SimplexLinkMode.DESCRIPTION, inProgress = false, progressByTimeout = false) {}

  private companion object {
    val chatTime: Instant = Instant.parse("2001-02-03T10:00:00Z")
    val itemTime: Instant = Instant.parse("2002-04-05T10:00:00Z")
  }
}
