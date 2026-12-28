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
import chat.simplex.common.platform.getAppFilePath
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.ComposeContextItem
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
class SendTextAsFileTest : RecordedApiTest() {
  private val largeText = "a".repeat(16_001)
  private val largeTextSend = "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"$largeText\"}}]"

  @Test
  fun sendTextAsFileAlert() = runComposeUiTest {
    setContent { AlertManager.shared.showInView() }
    var sentAsFile = false
    showSendTextAsFileAlert { sentAsFile = true }
    assertTexts("Message is too large!", "Send the text as a file?", "Cancel", "Send as file")
    press("Send as file")
    assertTrue(sentAsFile)
  }

  @Test
  fun sendTextAsFileAlertUnencrypted() = runComposeUiTest {
    val encryptFiles = ChatController.appPrefs.privacyEncryptLocalFiles.get()
    ChatController.appPrefs.privacyEncryptLocalFiles.set(false)
    try {
      setContent { AlertManager.shared.showInView() }
      showSendTextAsFileAlert {}
      assertTexts("Message is too large!", "Send the text as a file?\nIt will be saved unencrypted: Encrypt local files is off.", "Cancel", "Send as file")
      press("Send as file")
    } finally {
      ChatController.appPrefs.privacyEncryptLocalFiles.set(encryptFiles)
    }
  }

  @Test
  fun sendTextAsFileAlertLinkedPhoneEncrypts() = linkedPhone(encryptFiles = true) {
    assertTexts("Message is too large!", "Send the text as a file?", "Cancel", "Send as file")
  }

  @Test
  fun sendTextAsFileAlertLinkedPhoneUnencrypted() = linkedPhone(encryptFiles = false) {
    assertTexts("Message is too large!", "Send the text as a file?\nIt will be saved unencrypted: Encrypt local files is off.", "Cancel", "Send as file")
  }

  private fun linkedPhone(encryptFiles: Boolean, test: ComposeUiTest.() -> Unit) = runComposeUiTest {
    val localEncrypt = ChatController.appPrefs.privacyEncryptLocalFiles.get()
    ChatController.appPrefs.privacyEncryptLocalFiles.set(!encryptFiles)
    ChatModel.currentRemoteHost.value = RemoteHostInfo(1, "Phone", "phone", null, null, RemoteHostSessionState.Connected("", encryptFiles))
    try {
      setContent { AlertManager.shared.showInView() }
      showSendTextAsFileAlert {}
      test()
      press("Send as file")
    } finally {
      ChatModel.currentRemoteHost.value = null
      ChatController.appPrefs.privacyEncryptLocalFiles.set(localEncrypt)
    }
  }

  @Test
  fun linkWithLargeTextSentAsFile() = sendLargeText({ ComposePreview.CLinkPreview(LinkPreview.sampleData) }) {
    press("Send as file")
    runCatching { waitUntil(timeoutMillis = 5_000) { synchronized(unrecorded) { unrecorded.isNotEmpty() } } }
    val requests = synchronized(unrecorded) { unrecorded.toList().also { unrecorded.clear() } }
    val sent = requests.map { Json.parseToJsonElement(it.substringAfter(" json ")).jsonArray.single().jsonObject }
    assertEquals(listOf("file"), sent.map { it.getValue("msgContent").jsonObject.getValue("type").jsonPrimitive.content })
  }

  @Test
  fun imageWithLargeTextSentAsFile() = sendLargeText(::imagePreview) {
    press("Send as file")
    runCatching { waitUntil(timeoutMillis = 5_000) { synchronized(unrecorded) { unrecorded.size == 2 } } }
    val requests = synchronized(unrecorded) { unrecorded.toList().also { unrecorded.clear() } }
    assertEquals(2, requests.size, requests.toString())
    assertTrue(requests.all { it.startsWith("/_send @1 ") }, requests.toString())
    val sent = requests.map { Json.parseToJsonElement(it.substringAfter(" json ")).jsonArray.single().jsonObject }
    val contents = sent.map { it.getValue("msgContent").jsonObject }
    assertEquals(listOf("image", "file"), contents.map { it.getValue("type").jsonPrimitive.content })
    assertEquals(listOf("", ""), contents.map { it.getValue("text").jsonPrimitive.content })
    assertTrue(sent[1].getValue("fileSource").jsonObject.getValue("filePath").jsonPrimitive.content.matches(Regex("message_\\d{8}_\\d{6}(_\\d+)?\\.md")), sent[1].toString())
  }

  @Test
  fun replyWithLargeTextSentAsFileWithoutQuoteWhenTooLarge() = sendLargeText(
    { ComposePreview.NoPreview },
    contextItem = ComposeContextItem.QuotedItem(ChatItem.getSampleData(id = 5)),
    recordedKey = { if (it.contains(largeText) || it.contains("\"quotedItemId\":")) largeTextSend else it }
  ) {
    press("Send as file")
    runCatching { waitUntil(timeoutMillis = 5_000) { synchronized(unrecorded) { unrecorded.isNotEmpty() } } }
    val requests = synchronized(unrecorded) { unrecorded.toList().also { unrecorded.clear() } }
    val sent = requests.map { Json.parseToJsonElement(it.substringAfter(" json ")).jsonArray.single().jsonObject }
    assertEquals(listOf("file"), sent.map { it.getValue("msgContent").jsonObject.getValue("type").jsonPrimitive.content })
    assertFalse(sent.single().containsKey("quotedItemId"))
    assertFalse(shownTexts().contains("Message is too large!"))
  }

  @Test
  fun groupWithoutFilesKeepsTooLargeAlert() = sendLargeText({ ComposePreview.NoPreview }, groupWithoutFiles, listOf("Message is too large!", "Please reduce the message size and send again.")) { composeState ->
    assertEquals(largeText, composeState.value.message.text)
    assertFalse(shownTexts().contains("Send as file"))
  }

  @Test
  fun imageWithLargeTextCancelled() = sendLargeText(::imagePreview) { composeState ->
    press("Cancel")
    assertEquals(largeText, composeState.value.message.text)
    assertIs<ComposePreview.MediaPreview>(composeState.value.preview)
    assertEquals(listOf(), synchronized(unrecorded) { unrecorded.toList() })
  }

  private fun imagePreview(): ComposePreview {
    val image = File.createTempFile("image", ".gif").apply { writeBytes("GIF89a".toByteArray()); deleteOnExit() }
    return ComposePreview.MediaPreview(listOf(""), listOf(UploadContent.AnimatedImage(image.toURI())))
  }

  private val groupWithoutFiles = ChatInfo.Group(
    GroupInfo.sampleData.copy(fullGroupPreferences = FullGroupPreferences.sampleData.copy(files = RoleGroupPreference(GroupFeatureEnabled.OFF))),
    groupChatScope = null
  )

  private fun sendLargeText(
    preview: () -> ComposePreview,
    chatInfo: ChatInfo = ChatInfo.Direct.sampleData,
    alert: List<String> = listOf("Message is too large!", "Send the text as a file?\nIt will be saved unencrypted: Encrypt local files is off.", "Send as file"),
    contextItem: ComposeContextItem = ComposeContextItem.NoContextItem,
    recordedKey: (String) -> String = { if (it.contains(largeText)) largeTextSend else it },
    test: ComposeUiTest.(MutableState<ComposeState>) -> Unit
  ) =
    recorded("files/send-large-text", recordedKey = recordedKey) {
      chatParseMarkdown = { _ -> "{}" }
      val encryptFiles = ChatController.appPrefs.privacyEncryptLocalFiles.get()
      ChatController.appPrefs.privacyEncryptLocalFiles.set(false)
      try {
        File(getAppFilePath("")).mkdirs()
        val chat = Chat(remoteHostId = null, chatInfo = chatInfo, chatItems = emptyList())
        runBlocking { withContext(Dispatchers.Main) { ChatModel.chatsContext.addChat(chat) } }
        ChatModel.chatId.value = chat.id
        val composeState = mutableStateOf(ComposeState(message = ComposeMessage(largeText), preview = preview(), contextItem = contextItem, useLinkPreviews = false))
        setContent {
          SimpleXTheme {
            ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, {}, remember { FocusRequester() })
            AlertManager.shared.showInView()
          }
        }
        onAllNodesWithContentDescription("Send Message").onFirst().performClick()
        waitUntil(timeoutMillis = 5_000) { shownTexts().containsAll(alert) }
        test(composeState)
      } finally {
        ChatController.appPrefs.privacyEncryptLocalFiles.set(encryptFiles)
      }
    }
}
