package chat.simplex.app

import androidx.compose.runtime.MutableState
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.Chat
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.User
import chat.simplex.common.platform.chatParseMarkdown
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.toFile
import chat.simplex.common.platform.transferredPictureFile
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.ComposeMessage
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.ComposeView
import chat.simplex.common.views.helpers.UploadContent
import chat.simplex.common.views.helpers.savePreparedImageInTmp
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.Transferable
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.File
import java.net.URI
import java.util.Base64
import java.util.Collections
import javax.imageio.ImageIO
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNotNull
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class ComposedPicturesTest {
  private val sendCmd = chatSendCmdRetry
  private val parseMarkdown = chatParseMarkdown
  private val encryptFiles = ChatController.appPrefs.privacyEncryptLocalFiles.get()
  private val saveDraft = ChatController.appPrefs.privacySaveLastDraft.get()
  private val pictures = FakePictures()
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
  }

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
    chatParseMarkdown = parseMarkdown
    ChatController.appPrefs.privacyEncryptLocalFiles.set(encryptFiles)
    ChatController.appPrefs.privacySaveLastDraft.set(saveDraft)
    pictures.close()
    ChatModel.filesToDelete.forEach { it.delete() }
    ChatModel.filesToDelete.clear()
    ChatModel.draft.value = null
    ChatModel.draftChatId.value = null
    ChatModel.chatId.value = null
    ChatModel.currentUser.value = null
  }

  @Test
  fun aPictureOfADraftIsSentAfterTwoOtherChatsAreOpened() = runComposeUiTest {
    val picture = preparedPicture()
    val composeState = showCompose(UploadContent.PreparedImage(picture))
    openTwoOtherChatsAndReturn()
    assertTrue(picture.toFile().exists())
    assertEquals(listOf<UploadContent>(UploadContent.PreparedImage(picture)), (composeState.value.preview as ComposePreview.MediaPreview).content)
    send(requested = 1)
    assertSentPicture(requests.single())
  }

  @Test
  fun aPastedAnimationOfADraftIsSentAfterTwoOtherChatsAreOpened() = runComposeUiTest {
    val animation = pastedAnimation()
    showCompose(UploadContent.AnimatedImage(animation))
    openTwoOtherChatsAndReturn()
    assertTrue(animation.toFile().exists())
    send(requested = 1)
    assertSentPicture(requests.single())
  }

  @Test
  fun aPictureOfAFailedSendIsSentAgain() = runComposeUiTest {
    val picture = preparedPicture()
    val composeState = showCompose(UploadContent.PreparedImage(picture))
    send(requested = 1)
    waitUntil(timeoutMillis = 5_000) { !composeState.value.inProgress }
    assertTrue(picture.toFile().exists())
    send(requested = 2)
    requests.forEach(::assertSentPicture)
  }

  private fun preparedPicture(): URI = assertNotNull(savePreparedImageInTmp(Base64.getEncoder().encodeToString(png())))

  private fun pastedAnimation(): URI {
    val gif = File("../../../tests/fixtures/gif/animated.gif").readBytes()
    val flavor = DataFlavor("image/gif; class=java.io.InputStream")
    val pasted = object : Transferable {
      override fun getTransferDataFlavors(): Array<DataFlavor> = arrayOf(flavor)
      override fun isDataFlavorSupported(offered: DataFlavor): Boolean = offered == flavor
      override fun getTransferData(offered: DataFlavor): Any = ByteArrayInputStream(gif)
    }
    return assertNotNull(transferredPictureFile(pasted)).toURI()
  }

  private fun ComposeUiTest.openTwoOtherChatsAndReturn() {
    for (chatId in listOf("@2", "@3", chat.id)) {
      runOnIdle { ChatModel.chatId.value = chatId }
      waitForIdle()
    }
  }

  private fun ComposeUiTest.showCompose(content: UploadContent): MutableState<ComposeState> {
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png())
    val composeState = mutableStateOf(
      ComposeState(
        message = ComposeMessage("caption"),
        preview = ComposePreview.MediaPreview(listOf(preview), listOf(content)),
        useLinkPreviews = false
      )
    )
    setContent {
      SimpleXTheme {
        ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, {}, remember { FocusRequester() })
      }
    }
    return composeState
  }

  private fun ComposeUiTest.send(requested: Int) {
    onNodeWithContentDescription("Send Message").performClick()
    waitUntil(timeoutMillis = 5_000) { requests.size == requested }
  }

  private fun assertSentPicture(request: String) {
    val message = Json.parseToJsonElement(request.substringAfter(" json ")).jsonArray.single().jsonObject
    val content = message.getValue("msgContent").jsonObject
    assertEquals("image", content.getValue("type").jsonPrimitive.content)
    assertEquals("caption", content.getValue("text").jsonPrimitive.content)
    assertTrue(message.getValue("fileSource").jsonObject.getValue("filePath").jsonPrimitive.content.isNotEmpty())
  }

  private fun png(): ByteArray =
    ByteArrayOutputStream().also { ImageIO.write(BufferedImage(2, 2, BufferedImage.TYPE_INT_RGB), "png", it) }.toByteArray()
}
