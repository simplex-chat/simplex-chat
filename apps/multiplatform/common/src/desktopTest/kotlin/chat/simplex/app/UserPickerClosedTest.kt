package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.views.chatlist.UserPicker
import chat.simplex.common.views.helpers.AnimatedViewState
import kotlinx.coroutines.flow.MutableStateFlow
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class UserPickerClosedTest {
  private val sendCmd = chatSendCmdRetry

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
    ChatModel.users.clear()
  }

  @Test
  fun closingPickerKeepsTheUsersItHadWhenItStartedClosing() = runComposeUiTest {
    chatSendCmdRetry = { _, _, _ -> throw Exception("no core") }
    val bob = User.sampleData.copy(userId = 2, localDisplayName = "bob", activeUser = false, activeOrder = 1)
    ChatModel.users.clear()
    ChatModel.users.addAll(listOf(UserInfo(User.sampleData, 0), UserInfo(bob, 3)))
    val picker = MutableStateFlow(AnimatedViewState.VISIBLE)
    setContent {
      UserPicker(ChatModel, picker) {}
    }
    onNodeWithText("3").assertExists("open picker shows the users")
    mainClock.autoAdvance = false
    picker.value = AnimatedViewState.HIDING
    mainClock.advanceTimeByFrame()
    ChatModel.users[1] = UserInfo(bob, 7)
    mainClock.advanceTimeByFrame()
    onNodeWithText("3").assertExists("closing picker keeps the users it had")
    onNodeWithText("7").assertDoesNotExist()
    mainClock.autoAdvance = true
    picker.value = AnimatedViewState.VISIBLE
    waitForIdle()
    onNodeWithText("7").assertExists("picker shows the current users when it opens")
  }
}
