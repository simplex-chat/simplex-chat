package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.ntfManager
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.helpers.withBGApi
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import org.jetbrains.skia.Image
import java.util.Base64
import kotlin.test.*

class MediaSizeTest {
  private val acceptImages = appPrefs.privacyAcceptImages.get()
  private val uprightPhoto = CIMedia(720, 1280, CIMediaSize.File)

  @BeforeTest
  fun setUp() {
    appPrefs.privacyAcceptImages.set(false)
    ntfManager = recordingNtfManager {}
    simplexWindowState.windowFocused.value = false
    ChatModel.currentUser.value = User.sampleData
    ChatModel.users.add(UserInfo(User.sampleData, 0))
  }

  @AfterTest
  fun tearDown() {
    runBlocking { applyHandled() }
    appPrefs.privacyAcceptImages.set(acceptImages)
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.chatsContext.chatItems.value.clear()
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
    ChatModel.users.clear()
    simplexWindowState.windowFocused.value = true
  }

  @Test
  fun receivedItemsHaveTheirPreviewsSizeAndAPictureItsUprightFilesSizeOnceItArrives() = recorded("media/receive") { events ->
    val received = events.mapNotNull { (it.result as? CR.NewChatItems)?.chatItems?.single() }
    assertEquals(listOf("image", "video", "link"), received.map { kind(it.chatItem) })
    received.forEach { assertEquals(previewMedia(it.chatItem), it.chatItem.media) }
    assertEquals(uprightPhoto, events.mapNotNull { (it.result as? CR.RcvFileComplete)?.chatItem?.chatItem?.media }.single())
    val chatInfo = received.first().chatInfo
    withContext(Dispatchers.Main) { ChatModel.chatsContext.updateChat(null, chatInfo) }
    ChatModel.chatId.value = chatInfo.id
    events.forEach { event ->
      ChatController.processReceivedMsg(event)
      applyHandled()
    }
    val loaded = withContext(Dispatchers.Main) { ChatModel.chatsContext.chatItems.value.toList() }
    assertEquals(listOf(uprightPhoto) + received.drop(1).map { previewMedia(it.chatItem) }, loaded.map { it.media })
  }

  @Test
  fun sentItemsHaveTheirSizeAtOnceAPictureItsUprightFilesSize() {
    val responses = Json.parseToJsonElement(fixtureText("media/send")).jsonObject.getValue("commands").jsonObject.values
    val sent = responses.flatMap { (json.decodeFromString<API>(it.toString()).result as CR.NewChatItems).chatItems.map { item -> item.chatItem } }
    assertTrue(sent.isNotEmpty())
    sent.forEach { assertEquals(if (kind(it) == "image") uprightPhoto else previewMedia(it), it.media) }
  }

  private suspend fun applyHandled() {
    withBGApi {}.join()
    withContext(Dispatchers.Main) {}
  }

  private fun kind(item: ChatItem): String = when (item.content.msgContent) {
    is MsgContent.MCImage -> "image"
    is MsgContent.MCVideo -> "video"
    is MsgContent.MCLink -> "link"
    else -> fail("not a media item: ${item.content}")
  }

  private fun previewMedia(item: ChatItem): CIMedia {
    val uri = when (val mc = item.content.msgContent) {
      is MsgContent.MCImage -> mc.image
      is MsgContent.MCVideo -> mc.image
      is MsgContent.MCLink -> mc.preview.image
      else -> fail("not a media item: ${item.content}")
    }
    val preview = Image.makeFromEncoded(Base64.getDecoder().decode(uri.substringAfter(";base64,")))
    return CIMedia(preview.width, preview.height, CIMediaSize.Preview)
  }
}
