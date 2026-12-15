package chat.simplex.app

import androidx.compose.foundation.focusable
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.size
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.focus.focusRequester
import androidx.compose.ui.focus.onFocusChanged
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.dp
import chat.simplex.common.model.*
import chat.simplex.common.views.chatlist.LocalChatListHidden
import chat.simplex.common.views.chatlist.chatsShownInList
import chat.simplex.common.views.helpers.unfocusableWhile
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class ChatListHiddenTest {
  private fun contactChat(contactId: Long) = Chat.sampleData.copy(chatInfo = ChatInfo.Direct(Contact.sampleData.copy(contactId = contactId)))

  @AfterTest
  fun tearDown() {
    ChatModel.chatsContext.chats.value.clear()
  }

  @Test
  fun hiddenChatListIsNotComposedAgainWhenChatsChange() = runComposeUiTest {
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.chatsContext.chats.value.add(contactChat(1))
    val hidden = mutableStateOf(false)
    var compositions = 0
    var shown = emptyList<Chat>()
    setContent {
      CompositionLocalProvider(LocalChatListHidden provides hidden.value) {
        compositions++
        shown = chatsShownInList().toList()
      }
    }
    waitForIdle()
    ChatModel.chatsContext.chats.value.add(contactChat(2))
    waitForIdle()
    assertEquals(2, shown.size, "shown list follows the chats")
    hidden.value = true
    waitForIdle()
    val composed = compositions
    ChatModel.chatsContext.chats.value.add(contactChat(3))
    waitForIdle()
    assertEquals(composed, compositions, "hidden list composed again")
    assertEquals(2, shown.size)
    hidden.value = false
    waitForIdle()
    assertEquals(3, shown.size, "shown list after the list shows again")
  }

  @Test
  fun hiddenChatListTakesNoKeyboardFocus() = runComposeUiTest {
    val hidden = mutableStateOf(false)
    val row = FocusRequester()
    var rowFocused = false
    setContent {
      Box(Modifier.unfocusableWhile(hidden.value)) {
        Box(Modifier.size(10.dp).focusRequester(row).onFocusChanged { rowFocused = it.isFocused }.focusable())
      }
    }
    runOnIdle { row.requestFocus() }
    waitForIdle()
    assertTrue(rowFocused, "shown list takes focus")
    hidden.value = true
    waitForIdle()
    assertFalse(rowFocused, "focus leaves the list when it hides")
    runOnIdle { row.requestFocus() }
    waitForIdle()
    assertFalse(rowFocused, "hidden list takes focus")
    hidden.value = false
    waitForIdle()
    runOnIdle { row.requestFocus() }
    waitForIdle()
    assertTrue(rowFocused, "list takes focus again when shown")
  }
}
