package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.Chat
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.User
import chat.simplex.common.platform.RecorderInterface
import chat.simplex.common.platform.appFilesDir
import chat.simplex.common.platform.chatParseMarkdown
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.tmpDir
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.ComposeView
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import java.io.File
import java.util.Collections
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class VoiceDraftTest {
  private val sendCmd = chatSendCmdRetry
  private val parseMarkdown = chatParseMarkdown
  private val encryptFiles = ChatController.appPrefs.privacyEncryptLocalFiles.get()
  private val saveDraft = ChatController.appPrefs.privacySaveLastDraft.get()
  private val requests: MutableList<String> = Collections.synchronizedList(mutableListOf())
  private val chat = Chat.sampleData

  @BeforeTest
  fun setUp() {
    ChatModel.currentUser.value = User.sampleData
    ChatModel.chatId.value = chat.id
    ChatController.appPrefs.privacyEncryptLocalFiles.set(false)
    ChatController.appPrefs.privacySaveLastDraft.set(true)
    chatParseMarkdown = { _ -> "{}" }
    chatSendCmdRetry = { _, cmd, _ -> requests += cmd; "{}" }
    appFilesDir.mkdirs()
    tmpDir.mkdirs()
  }

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
    chatParseMarkdown = parseMarkdown
    ChatController.appPrefs.privacyEncryptLocalFiles.set(encryptFiles)
    ChatController.appPrefs.privacySaveLastDraft.set(saveDraft)
    ChatModel.filesToDelete.forEach { it.delete() }
    ChatModel.filesToDelete.clear()
    ChatModel.draft.value = null
    ChatModel.draftChatId.value = null
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
  }

  @Test
  fun aVoiceMessageOfADraftIsSentAfterTwoOtherChatsAreOpened() = runComposeUiTest {
    val voice = File.createTempFile("voice-${System.nanoTime()}.${RecorderInterface.extension}_", ".tmp", tmpDir).apply { writeBytes(ByteArray(16)) }
    ChatModel.filesToDelete.add(voice)
    val composeState = mutableStateOf(ComposeState(preview = ComposePreview.VoicePreview(voice.absolutePath, 3000, finished = true), useLinkPreviews = false))
    setContent {
      SimpleXTheme {
        ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, {}, remember { FocusRequester() })
      }
    }
    for (chatId in listOf("@2", "@3", chat.id)) {
      runOnIdle { ChatModel.chatId.value = chatId }
      waitForIdle()
    }
    assertTrue(voice.exists())
    onNodeWithContentDescription("Send Message").performClick()
    waitUntil(timeoutMillis = 5_000) { requests.size == 1 }
    val message = Json.parseToJsonElement(requests.single().substringAfter(" json ")).jsonArray.single().jsonObject
    assertEquals("voice", message.getValue("msgContent").jsonObject.getValue("type").jsonPrimitive.content)
    assertEquals(voice.name.replaceAfter(RecorderInterface.extension, ""), message.getValue("fileSource").jsonObject.getValue("filePath").jsonPrimitive.content)
  }
}
