package chat.simplex.app

import androidx.compose.runtime.MutableState
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onAllNodesWithContentDescription
import androidx.compose.ui.test.onFirst
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatParseMarkdown
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.getAppFilePath
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.ComposeMessage
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.ComposeView
import chat.simplex.common.views.chat.showSendTextAsFileAlert
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.UploadContent
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import java.io.File
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class LongMessageAlertTest : RecordedApiTest() {
  private val olderRelayResponse = Json.parseToJsonElement(fixtureText("long-messages/older-relay")).jsonObject.getValue("commands").jsonObject.values.single().toString()
  private val textOverLimit = "a".repeat(16_001)

  @Test
  fun sendWithOlderRelay() = recordedAlerts("long-messages/older-relay") {
    chatSendCmdRetry = { _, _, _ -> olderRelayResponse }
    runBlocking { ChatController.apiSendMessages(null, ChatType.Group, 1, null, sendAsGroup = true, composedMessages = listOf(ComposedMessage(null, null, MsgContent.MCText("long"), mapOf()))) }
    assertTexts("Long message not sent", "Relay bob of this channel uses an older version.", "OK")
  }

  @Test
  fun editWithOlderRelay() = recordedAlerts("long-messages/older-relay") {
    chatSendCmdRetry = { _, _, _ -> olderRelayResponse }
    runBlocking { ChatController.apiUpdateChatItem(null, ChatType.Group, 1, null, 1, UpdatedMessage(MsgContent.MCText("long"), mapOf())) }
    assertTexts("Long message not sent", "Relay bob of this channel uses an older version.", "OK")
  }

  @Test
  fun imageWithTextOverLimit() = runComposeUiTest {
    setContent { AlertManager.shared.showInView() }
    var sentAsFile = false
    showSendTextAsFileAlert(ComposePreview.MediaPreview(listOf(""), listOf())) { sentAsFile = true }
    assertTexts("Message is too long", "Over 16,000 characters. Send the image, and the text as a file?", "Cancel", "Send as file")
    press("Send as file")
    assertTrue(sentAsFile)
  }

  @Test
  fun imageWithTextOverLimitSentAsFile() = sendImageWithTextOverLimit {
    press("Send as file")
    runCatching { waitUntil(timeoutMillis = 5_000) { synchronized(unrecorded) { unrecorded.size == 2 } } }
    val requests = synchronized(unrecorded) { unrecorded.toList().also { unrecorded.clear() } }
    assertEquals(2, requests.size, requests.toString())
    assertTrue(requests.all { it.startsWith("/_send @1 ") }, requests.toString())
    val sent = requests.map { Json.parseToJsonElement(it.substringAfter(" json ")).jsonArray.single().jsonObject }
    val contents = sent.map { it.getValue("msgContent").jsonObject }
    assertEquals(listOf("image", "file"), contents.map { it.getValue("type").jsonPrimitive.content })
    assertEquals(listOf("", ""), contents.map { it.getValue("text").jsonPrimitive.content })
    assertTrue(sent[1].getValue("fileSource").jsonObject.getValue("filePath").jsonPrimitive.content.endsWith(".md"), sent[1].toString())
  }

  @Test
  fun imageWithTextOverLimitCancelled() = sendImageWithTextOverLimit { composeState ->
    press("Cancel")
    assertEquals(textOverLimit, composeState.value.message.text)
    assertIs<ComposePreview.MediaPreview>(composeState.value.preview)
    assertEquals(listOf(), synchronized(unrecorded) { unrecorded.toList() })
  }

  private fun sendImageWithTextOverLimit(test: ComposeUiTest.(MutableState<ComposeState>) -> Unit) = recorded("long-messages/older-relay") {
    chatParseMarkdown = { _ -> "{}" }
    val encryptFiles = ChatController.appPrefs.privacyEncryptLocalFiles.get()
    ChatController.appPrefs.privacyEncryptLocalFiles.set(false)
    try {
      File(getAppFilePath("")).mkdirs()
      val image = File.createTempFile("image", ".gif").apply { writeBytes("GIF89a".toByteArray()); deleteOnExit() }
      val chat = Chat(remoteHostId = null, chatInfo = ChatInfo.Direct.sampleData, chatItems = emptyList())
      runBlocking { withContext(Dispatchers.Main) { ChatModel.chatsContext.addChat(chat) } }
      ChatModel.chatId.value = chat.id
      val preview = ComposePreview.MediaPreview(listOf(""), listOf(UploadContent.AnimatedImage(image.toURI())))
      val composeState = mutableStateOf(ComposeState(message = ComposeMessage(textOverLimit), preview = preview, useLinkPreviews = false))
      setContent {
        SimpleXTheme {
          ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, {}, remember { FocusRequester() })
          AlertManager.shared.showInView()
        }
      }
      onAllNodesWithContentDescription("Send Message").onFirst().performClick()
      waitUntil(timeoutMillis = 5_000) { shownTexts().containsAll(listOf("Message is too long", "Over 16,000 characters. Send the image, and the text as a file?", "Send as file")) }
      test(composeState)
    } finally {
      ChatController.appPrefs.privacyEncryptLocalFiles.set(encryptFiles)
    }
  }
}
