package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.ntfManager
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.datetime.Instant
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*
import kotlin.time.Duration.Companion.seconds

class PinnedItemsTest {
  private val sendCmd = chatSendCmdRetry
  private val notifications = mutableListOf<String>()

  @BeforeTest
  fun setUp() {
    ntfManager = recordingNtfManager { synchronized(notifications) { notifications += it } }
    simplexWindowState.windowFocused.value = false
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.chatsContext.chatItems.value.clear()
    ChatModel.chatsContext.pinnedItems.value = emptyList()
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
    ChatModel.chatsContext.pinnedItems.value = emptyList()
    ChatModel.secondaryChatsContext.value = null
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
    ChatModel.users.clear()
    simplexWindowState.windowFocused.value = true
    chatSendCmdRetry = sendCmd
  }

  @Test
  fun pinAndUnpinUpdateLoadedItemAndPinnedList() = recorded("pins/group-pinned") { (pinned, pinEvent) ->
    val (unpinned, unpinEvent) = json.decodeFromString<List<API>>(fixtureText("pins/group-unpinned"))
    val aci = pinnedItem(pinned)
    listChat(aci)
    loadUnpinned(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    assertNotNull(loadedItem(aci.chatItem.id).meta.pinnedAt)
    assertEquals(listOf("agenda"), ChatModel.chatsContext.pinnedItems.value.map { it.text })
    receive(pinEvent)
    assertEventually(listOf("agenda", "pinned a message")) { loadedTexts() }
    assertEquals(aci.chatItem.id, (ChatModel.chatsContext.chatItems.value.last().content as CIContent.RcvMsgPin).msgPin.pinnedItemId)
    receive(unpinned)
    assertNull(loadedItem(aci.chatItem.id).meta.pinnedAt)
    assertEquals(listOf(), ChatModel.chatsContext.pinnedItems.value)
    receive(unpinEvent)
    assertEventually(listOf("agenda", "pinned a message", "unpinned a message")) { loadedTexts() }
    withBGApi {}.join()
    withContext(Dispatchers.Main) {}
    withBGApi {}.join()
    assertEquals(listOf(), synchronized(notifications) { notifications.toList() })
  }

  @Test
  fun directPinKeepsReactions() = recorded("pins/direct-pinned") { (pinned, pinEvent) ->
    val aci = pinnedItem(pinned)
    listChat(aci)
    loadUnpinned(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    assertNotNull(loadedItem(aci.chatItem.id).meta.pinnedAt)
    assertEquals(1, loadedItem(aci.chatItem.id).reactions.size)
    receive(pinEvent)
    assertEventually(listOf("hello", "pinned a message")) { loadedTexts() }
  }

  @Test
  fun editOfPinnedItemUpdatesPinnedList() = recorded("pins/group-pinned") { (pinned) ->
    val (edited) = json.decodeFromString<List<API>>(fixtureText("pins/group-pinned-edited"))
    val aci = pinnedItem(pinned)
    listChat(aci)
    loadUnpinned(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    receive(edited)
    assertEquals(listOf("agenda 2"), ChatModel.chatsContext.pinnedItems.value.map { it.text })
  }

  @Test
  fun deletedPinnedItemLeavesPinnedList() = recorded("pins/group-pinned") { (pinned) ->
    val (deleted) = json.decodeFromString<List<API>>(fixtureText("pins/group-deleted"))
    val aci = pinnedItem(pinned)
    listChat(aci)
    loadUnpinned(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    assertEquals(listOf("agenda"), ChatModel.chatsContext.pinnedItems.value.map { it.text })
    receive(deleted)
    assertEventually(listOf<Long>()) { ChatModel.chatsContext.pinnedItems.value.map { it.id } }
  }

  @Test
  fun removedMemberItemsLeavePinnedList() = recorded("pins/group-pinned") { (pinned) ->
    val aci = pinnedItem(pinned)
    val groupInfo = (aci.chatInfo as ChatInfo.Group).groupInfo
    val member = (aci.chatItem.chatDir as CIDirection.GroupRcv).groupMember
    listChat(aci)
    loadUnpinned(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    withContext(Dispatchers.Main) {
      ChatModel.chatsContext.removeMemberItems(null, member, groupInfo.membership, groupInfo)
    }
    assertEquals(listOf(), ChatModel.chatsContext.pinnedItems.value)
    assertNull(loadedItem(aci.chatItem.id).meta.pinnedAt)
  }

  @Test
  fun messageArrivingAfterItsPinIsListed() = recorded("pins/group-pending") { (received, pinEvent) ->
    val aci = (received.result as CR.NewChatItems).chatItems.single()
    listChat(aci)
    ChatModel.chatId.value = aci.chatInfo.id
    receive(received)
    assertEventually(listOf("agenda")) { ChatModel.chatsContext.pinnedItems.value.map { it.text } }
    receive(pinEvent)
    assertEventually(listOf("agenda", "pinned a message")) { loadedTexts() }
  }

  @Test
  fun supportChatPinUpdatesItsContext() = recorded("pins/support-pinned") { (pinned, pinEvent) ->
    val aci = pinnedItem(pinned)
    val scopeInfo = assertNotNull((aci.chatInfo as ChatInfo.Group).groupChatScope)
    val supportCtx = ChatModel.ChatsContext(SecondaryContextFilter.GroupChatScopeContext(scopeInfo))
    ChatModel.secondaryChatsContext.value = supportCtx
    withContext(Dispatchers.Main) {
      supportCtx.addToChatItems(aci.chatItem.copy(meta = aci.chatItem.meta.copy(pinnedAt = null)))
    }
    ChatModel.chatId.value = aci.chatInfo.id
    receive(pinned)
    assertEquals(listOf("help"), supportCtx.pinnedItems.value.map { it.text })
    assertEquals(listOf(), ChatModel.chatsContext.pinnedItems.value)
    receive(pinEvent)
    assertEventually(listOf("help", "pinned a message")) { supportCtx.chatItems.value.map { it.text } }
  }

  @Test
  fun pinOfAnotherChatChangesNothing() = recorded("pins/group-pinned") { (pinned) ->
    val aci = pinnedItem(pinned)
    loadUnpinned(aci)
    ChatModel.chatId.value = "#999"
    receive(pinned)
    assertNull(loadedItem(aci.chatItem.id).meta.pinnedAt)
    assertEquals(listOf(), ChatModel.chatsContext.pinnedItems.value)
  }

  @Test
  fun pinnedListIsOrderedByPinTimeThenItemId() {
    val t = Instant.fromEpochSeconds(1_000_000)
    fun item(id: Long, pinnedAt: Instant?) = ChatItem.getSampleData(id, ts = t).let { it.copy(meta = it.meta.copy(pinnedAt = pinnedAt)) }
    val ctx = ChatModel.chatsContext
    ctx.setPinnedItem(item(1, t))
    ctx.setPinnedItem(item(3, t + 1.seconds))
    ctx.setPinnedItem(item(2, t))
    ctx.setPinnedItem(item(4, t))
    assertEquals(listOf(3L, 4L, 2L, 1L), ctx.pinnedItems.value.map { it.id })
    ctx.setPinnedItem(item(1, t + 2.seconds))
    assertEquals(listOf(1L, 3L, 4L, 2L), ctx.pinnedItems.value.map { it.id })
    ctx.setPinnedItem(item(4, null))
    ctx.setPinnedItem(item(5, null))
    assertEquals(listOf(1L, 3L, 2L), ctx.pinnedItems.value.map { it.id })
  }

  @Test
  fun commandsSendItemIdsAndDecodeResponses() = runBlocking {
    val responses = Json.parseToJsonElement(fixtureText("pins/commands")).jsonObject.getValue("commands").jsonObject
    val sent = mutableListOf<String>()
    chatSendCmdRetry = { _, cmd, _ -> sent += cmd; responses.getValue(cmd).toString() }
    val pinnedItems = ChatController.apiPinChatItems(null, ChatType.Group, 1, null, listOf(22L), true)
    assertEquals("/_pin #1 22 on", sent.last())
    assertEquals(listOf("agenda"), pinnedItems?.map { it.chatItem.text })
    assertNotNull(pinnedItems?.single()?.chatItem?.meta?.pinnedAt)
    val listed = ChatController.apiGetPinnedChatItems(null, ChatType.Group, 1, null)
    assertEquals("/_get pinned #1", sent.last())
    assertEquals(listOf(22L), listed?.map { it.id })
  }

  private suspend fun listChat(aci: AChatItem) = withContext(Dispatchers.Main) {
    ChatModel.chatsContext.updateChat(null, aci.chatInfo)
  }

  private suspend fun loadUnpinned(aci: AChatItem) = withContext(Dispatchers.Main) {
    ChatModel.chatsContext.addToChatItems(aci.chatItem.copy(meta = aci.chatItem.meta.copy(pinnedAt = null)))
  }

  private suspend fun receive(event: API) = ChatController.processReceivedMsg(event)

  private fun pinnedItem(event: API): AChatItem = (event.result as CR.ChatItemsPinned).chatItems.single()

  private fun loadedItem(itemId: Long): ChatItem = ChatModel.chatsContext.chatItems.value.first { it.id == itemId }

  private fun loadedTexts(): List<String> = ChatModel.chatsContext.chatItems.value.map { it.text }
}
