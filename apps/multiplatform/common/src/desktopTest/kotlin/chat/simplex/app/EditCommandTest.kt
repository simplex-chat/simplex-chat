package chat.simplex.app

import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.MutableState
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.platform.LocalCursorBlinkEnabled
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.semantics.SemanticsActions
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.assertIsFocused
import androidx.compose.ui.test.click
import androidx.compose.ui.test.hasSetTextAction
import androidx.compose.ui.test.hasText
import androidx.compose.ui.test.performMouseInput
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.text.TextLayoutResult
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatParseMarkdown
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.ComposeContextItem
import chat.simplex.common.views.chat.ComposeMessage
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.ComposeView
import chat.simplex.common.views.chat.LiveMessage
import chat.simplex.common.views.chat.item.PreviewChatItemView
import chat.simplex.common.views.chat.item.itemDisplay
import chat.simplex.common.views.chat.item.previewDate
import chat.simplex.common.views.chat.item.showFullMessage
import chat.simplex.common.views.helpers.AppBarHandler
import chat.simplex.common.views.helpers.AppBarHeight
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.ModalManager
import chat.simplex.common.views.helpers.ModalViewId
import chat.simplex.common.views.helpers.rememberAppBarHandler
import kotlin.test.*

private const val MESSAGE = "Change /filter 2\u2060✎ or keep /filter 1"

@OptIn(ExperimentalTestApi::class)
class EditCommandTest {
  private val sendCmd = chatSendCmdRetry
  private val parseMarkdown = chatParseMarkdown
  private val sent = mutableListOf<String>()

  @BeforeTest
  fun setUp() {
    chatSendCmdRetry = { _, cmd, _ -> synchronized(sent) { sent += cmd }; "{}" }
    chatParseMarkdown = { _ -> "{}" }
  }

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
    chatParseMarkdown = parseMarkdown
  }

  @Test
  fun editCommandGoesToTheMessageBox() = runComposeUiTest {
    val composeState = showChat(ComposeState(useLinkPreviews = true))
    tap("/filter 2")
    assertEquals(editedDraft(), composeState.value)
    assertEquals(emptyList(), synchronized(sent) { sent.toList() })
  }

  @Test
  fun editCommandReplacesTheDraft() = runComposeUiTest {
    val composeState = showChat(replyDraft(recordedItem()))
    tap("/filter 2")
    assertEquals(editedDraft(), composeState.value)
  }

  @Test
  fun editCommandKeepsALiveMessageARecordingAndASend() = runComposeUiTest {
    val live = ComposeState(message = ComposeMessage("Which"), liveMessage = LiveMessage(recordedItem(), typedMsg = "Which", sentMsg = "Which", sent = true), useLinkPreviews = true)
    val recording = ComposeState(preview = ComposePreview.VoicePreview("voice.m4a", durationMs = 1000, finished = false), useLinkPreviews = true)
    val sending = ComposeState(message = ComposeMessage("Which one is faster?"), inProgress = true, useLinkPreviews = true)
    val composeState = showChat(live)
    tap("/filter 2")
    assertEquals(live, composeState.value)
    runOnIdle { composeState.value = recording }
    tap("/filter 2")
    assertEquals(recording, composeState.value)
    runOnIdle { composeState.value = sending }
    tap("/filter 2")
    assertEquals(sending, composeState.value)
  }

  @Test
  fun editCommandFocusesTheMessageBox() = runComposeUiTest {
    val composeState = showChat(ComposeState(useLinkPreviews = true), messageBox = true)
    tap("/filter 2")
    assertEquals("/filter 2", composeState.value.message.text)
    onNode(hasSetTextAction()).assertIsFocused()
  }

  @Test
  fun selectionTextIsTheDrawnText() {
    val parts = itemDisplay(recordedItem(), SimplexLinkMode.DESCRIPTION, commands = true)!!.parts
    assertEquals(MESSAGE, parts.joinToString("") { it.first })
    assertEquals(recordedItem().text, parts.joinToString("") { it.second })
  }

  @Test
  fun editCommandClosesTheFullScreenView() = runComposeUiTest {
    val item = recordedItem()
    val chatsCtx = ChatModel.ChatsContext(secondaryContextFilter = null)
    val edited = mutableListOf<String>()
    runOnIdle { chatsCtx.chatItems.replaceAll(listOf(item)) }
    setContent { SimpleXTheme { ModalManager.center.showInView() } }
    try {
      runOnIdle { showFullMessage(chatsCtx, recordedChat(), item, editCommandMsg = { edited += it }) }
      waitUntil(timeoutMillis = 5_000) { onAllNodes(hasText(MESSAGE, substring = true), useUnmergedTree = true).fetchSemanticsNodes().isNotEmpty() }
      tap("/filter 2")
      assertEquals(listOf("/filter 2"), edited)
      waitUntil(timeoutMillis = 5_000) { !ModalManager.center.isTopModalOpen(ModalViewId.FULL_MESSAGE) }
      assertEquals(emptyList(), synchronized(sent) { sent.toList() })
    } finally {
      runOnIdle { ModalManager.center.closeModals() }
    }
  }

  private fun ComposeUiTest.showChat(draft: ComposeState, messageBox: Boolean = false): MutableState<ComposeState> {
    simplexWindowState.windowState = WindowState(size = DpSize(1024.dp, 768.dp))
    val composeState = mutableStateOf(draft)
    setContent {
      SimpleXTheme {
        AppBarHandler.appBarMaxHeightPx = with(LocalDensity.current) { AppBarHeight.roundToPx() }
        CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
          val chat = remember { recordedChat() }
          ChatWithItems(listOf(recordedItem()), remember { mutableStateOf(chat) }, composeState) { focusRequester ->
            if (messageBox) {
              ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, showChooseAttachment = {}, focusRequester = focusRequester)
            }
          }
        }
      }
    }
    return composeState
  }

  private fun ComposeUiTest.tap(command: String) {
    val node = onNode(hasText(MESSAGE, substring = true), useUnmergedTree = true)
    val layouts = mutableListOf<TextLayoutResult>()
    node.fetchSemanticsNode().config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
    val layout = layouts.single()
    val box = layout.getBoundingBox(layout.layoutInput.text.text.indexOf(command) + 1)
    node.performMouseInput { click(box.center) }
    waitForIdle()
  }
}

private fun recordedEvent(): CR.NewChatItems = json.decodeFromString<List<API>>(fixtureText("commands/edit-flag")).single().result as CR.NewChatItems

private fun recordedItem(): ChatItem = recordedEvent().chatItems.single().chatItem

private fun recordedChat(): Chat = Chat.sampleData.copy(chatInfo = recordedEvent().chatItems.single().chatInfo)

private fun editedDraft(): ComposeState = ComposeState(message = ComposeMessage("/filter 2"), useLinkPreviews = true)

private fun replyDraft(item: ChatItem): ComposeState =
  ComposeState(message = ComposeMessage("Which one is faster?"), contextItem = ComposeContextItem.QuotedItem(item), useLinkPreviews = true)

@Composable
fun EditCommandMessage() = SimpleXTheme {
  PreviewChatItemView(recordedItem(), chat = recordedChat())
}

@Composable
fun EditCommandChat(focused: Boolean = false, draft: (ChatItem) -> ComposeState) {
  val item = remember { recordedItem().let { it.copy(meta = it.meta.copy(itemTs = previewDate, itemStatus = CIStatus.RcvRead(), createdAt = previewDate, updatedAt = previewDate)) } }
  val chat = remember { recordedChat() }
  val composeState = remember { mutableStateOf(draft(item)) }
  CompositionLocalProvider(LocalCursorBlinkEnabled provides false) {
    ChatWithItems(listOf(item), remember { mutableStateOf(chat) }, composeState) { focusRequester ->
      ComposeView(null, ChatModel, ChatModel.chatsContext, chat, composeState, remember { mutableStateOf(false) }, remember { mutableStateOf(null) }, showChooseAttachment = {}, focusRequester = focusRequester)
      if (focused) LaunchedEffect(Unit) { focusRequester?.requestFocus() }
    }
  }
}

@Composable
fun EditCommandChatEmpty() = EditCommandChat { ComposeState(useLinkPreviews = true) }

@Composable
fun EditCommandChatEdited() = EditCommandChat(focused = true) { editedDraft() }

@Composable
fun EditCommandChatReply() = EditCommandChat(draft = ::replyDraft)
