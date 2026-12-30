package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.chatModelSwap
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.chatSendRemoteCmdRetry
import chat.simplex.common.views.chatlist.SubscriptionStatusIndicator
import java.util.concurrent.CopyOnWriteArrayList
import kotlin.test.*

private const val CMD_OK = """{"result":{"type":"cmdOk"}}"""

@OptIn(ExperimentalTestApi::class)
class SubscriptionIndicatorTest {
  private val fixture = SubsTotalFixture()
  private val swap = chatModelSwap
  private val sendCmd = chatSendCmdRetry
  private val sendRemoteCmd = chatSendRemoteCmdRetry
  private val chatCtrl = ChatController.getChatCtrl()
  private val showPercentage = appPrefs.networkShowSubscriptionPercentage.get()
  private val currentUser = ChatModel.currentUser.value
  private val chatRunning = ChatModel.chatRunning.value
  private val sent = CopyOnWriteArrayList<String>()

  @BeforeTest
  fun setUp() {
    appPrefs.networkShowSubscriptionPercentage.set(true)
    ChatModel.currentUser.value = User.sampleData
    ChatModel.chatRunning.value = true
    ChatController.setChatCtrl(1006)
    chatSendCmdRetry = { _, cmd, _ -> sent += cmd; CMD_OK }
    chatSendRemoteCmdRetry = { _, rhId, cmd, _ -> sent += "$rhId $cmd"; CMD_OK }
    chatModelSwap = { _, _, _ -> swapResult(1, 0, fixture.chunks.mapIndexed { i, c -> (i + 1) to c }, listOf(ModelLayout.TYPE_SUBS_TOTAL to 0L)) }
    onMain { ModelStore.attach() }
  }

  @AfterTest
  fun tearDown() {
    ChatModel.currentRemoteHost.value = null
    ChatController.setChatCtrl(chatCtrl)
    ChatModel.chatRunning.value = chatRunning
    ChatModel.currentUser.value = currentUser
    appPrefs.networkShowSubscriptionPercentage.set(showPercentage)
    chatSendCmdRetry = sendCmd
    chatSendRemoteCmdRetry = sendRemoteCmd
    chatModelSwap = swap
    clearModelStore()
  }

  @Test
  fun showsModelTotalsWithoutRequests() = runComposeUiTest {
    setContent { SubscriptionStatusIndicator {} }
    waitForIdle()
    onNodeWithText("75%").assertExists()
    assertEquals(listOf(), sent.toList())
  }

  @Test
  fun requestsTotalsFromControlledPhone() = runComposeUiTest {
    ChatModel.currentRemoteHost.value = RemoteHostInfo(7, "phone", "phone", null, null, null)
    setContent { SubscriptionStatusIndicator {} }
    waitUntil(timeoutMillis = 5_000) { sent.isNotEmpty() }
    assertEquals(listOf("7 /get subs total ${User.sampleData.userId}"), sent.toList())
    onNodeWithText("75%").assertDoesNotExist()
    onNodeWithText("%").assertExists()
  }
}
