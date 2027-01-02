package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.chatModelObserve
import chat.simplex.common.platform.chatModelPassBegin
import chat.simplex.common.platform.chatModelPassEnd
import chat.simplex.common.platform.chatModelUnobserve
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.chatSendRemoteCmdRetry
import chat.simplex.common.views.chatlist.SubscriptionStatusIndicator
import java.util.concurrent.CopyOnWriteArrayList
import kotlin.test.*

private const val CMD_OK = """{"result":{"type":"cmdOk"}}"""

@OptIn(ExperimentalTestApi::class)
class SubscriptionIndicatorTest {
  private val fixture = SubsTotalFixture()
  private val observe = chatModelObserve
  private val unobserve = chatModelUnobserve
  private val passBegin = chatModelPassBegin
  private val passEnd = chatModelPassEnd
  private val sendCmd = chatSendCmdRetry
  private val sendRemoteCmd = chatSendRemoteCmdRetry
  private val chatCtrl = ChatController.getChatCtrl()
  private val showPercentage = appPrefs.networkShowSubscriptionPercentage.get()
  private val currentUser = ChatModel.currentUser.value
  private val chatRunning = ChatModel.chatRunning.value
  private val sent = CopyOnWriteArrayList<String>()
  private val observed = CopyOnWriteArrayList<String>()

  @BeforeTest
  fun setUp() {
    appPrefs.networkShowSubscriptionPercentage.set(true)
    ChatModel.currentUser.value = User.sampleData
    ChatModel.chatRunning.value = true
    ChatController.setChatCtrl(1006)
    chatSendCmdRetry = { _, cmd, _ -> sent += cmd; CMD_OK }
    chatSendRemoteCmdRetry = { _, rhId, cmd, _ -> sent += "$rhId $cmd"; CMD_OK }
    chatModelObserve = { type, id, known -> observed += "observe $type $id"; readsResult(0, known, listOf(type to fixture.values[0].second)) }
    chatModelUnobserve = { type, id -> observed += "unobserve $type $id"; 0 }
    chatModelPassEnd = {}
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
    chatModelObserve = observe
    chatModelUnobserve = unobserve
    chatModelPassBegin = passBegin
    chatModelPassEnd = passEnd
    clearModelStore()
  }

  @Test
  fun showsModelTotalsWithoutRequests() {
    runComposeUiTest {
      setContent { SubscriptionStatusIndicator {} }
      waitForIdle()
      onNodeWithText("75%").assertExists()
      assertEquals(listOf(), sent.toList())
    }
    assertEquals(listOf("observe ${ModelLayout.TYPE_SUBS_TOTAL} 0", "unobserve ${ModelLayout.TYPE_SUBS_TOTAL} 0"), observed.toList())
  }

  @Test
  fun showsControlledPhoneTotalsFromTheCell() {
    chatModelObserve = { type, id, known -> observed += "observe $type $id"; readsResult(0, known, listOf(type to fixture.values[0].second), zone = 7) }
    ChatModel.currentRemoteHost.value = RemoteHostInfo(7, "phone", "phone", null, null, null)
    runComposeUiTest {
      setContent { SubscriptionStatusIndicator {} }
      waitForIdle()
      onNodeWithText("75%").assertExists()
      assertEquals(listOf(), sent.toList())
    }
    assertEquals(listOf("observe ${ModelLayout.TYPE_SUBS_TOTAL} 0", "unobserve ${ModelLayout.TYPE_SUBS_TOTAL} 0"), observed.toList())
  }

  @Test
  fun showsOnlyTheTotalsOfTheShownZone() = runComposeUiTest {
    setContent { SubscriptionStatusIndicator {} }
    waitForIdle()
    onNodeWithText("75%").assertExists()
    ChatModel.currentRemoteHost.value = RemoteHostInfo(7, "phone", "phone", null, null, null)
    waitForIdle()
    onNodeWithText("75%").assertDoesNotExist()
    onNodeWithText("%").assertExists()
    chatModelPassBegin = { known -> readsResult(0, known, listOf(SubsTotalModel.type to fixture.values[2].second), zone = 7) }
    runOnIdle { ModelStore.pass() }
    waitForIdle()
    onNodeWithText("0%").assertExists()
    ChatModel.currentRemoteHost.value = null
    waitForIdle()
    onNodeWithText("0%").assertDoesNotExist()
    onNodeWithText("%").assertExists()
    assertEquals(listOf(), sent.toList())
  }
}
