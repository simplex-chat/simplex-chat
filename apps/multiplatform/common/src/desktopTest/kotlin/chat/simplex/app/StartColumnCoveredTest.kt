package chat.simplex.app

import androidx.compose.material.Text
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.AppLock
import chat.simplex.common.model.*
import chat.simplex.common.views.call.*
import chat.simplex.common.views.chatlist.startColumnCovered
import chat.simplex.common.views.helpers.*
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.datetime.Instant
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class StartColumnCoveredTest {
  private val authorized = AppLock.userAuthorized.value
  private var covered: Boolean? = null

  @AfterTest
  fun tearDown() {
    AppLock.userAuthorized.value = authorized
    ModalManager.start.closeModals()
    ModalManager.fullscreen.closeModals()
    AlertManager.shared.hideAllAlerts()
    AlertManager.privacySensitive.hideAllAlerts()
    ChatModel.activeCallInvitation.value = null
    ChatModel.switchingUsersAndHosts.value = false
  }

  @Test
  fun eachOverlayCoversTheStartColumn() = runComposeUiTest {
    val userPicker = MutableStateFlow(AnimatedViewState.GONE)
    val menu = mutableStateOf(false)
    val call = RcvCallInvitation(
      remoteHostId = null,
      user = User.sampleData,
      contact = Contact.sampleData,
      callType = CallType(CallMediaType.Audio, CallCapabilities(encryption = false)),
      callUUID = "",
      callTs = Instant.fromEpochSeconds(0)
    )
    AppLock.userAuthorized.value = true
    setContent {
      covered = startColumnCovered(userPicker)
      DefaultDropdownMenu(menu) { Text("Menu item") }
    }
    assertCovers("the user picker", show = { userPicker.value = AnimatedViewState.VISIBLE }, hide = { userPicker.value = AnimatedViewState.GONE })
    assertCovers("a modal of the start column", show = { ModalManager.start.showModal {} }, hide = { ModalManager.start.closeModals() })
    assertCovers("a full-screen modal", show = { ModalManager.fullscreen.showModal {} }, hide = { ModalManager.fullscreen.closeModals() })
    assertCovers("an alert", show = { AlertManager.shared.showAlertMsg("Alert") }, hide = { AlertManager.shared.hideAllAlerts() })
    assertCovers("a privacy alert", show = { AlertManager.privacySensitive.showAlertMsg("Alert") }, hide = { AlertManager.privacySensitive.hideAllAlerts() })
    assertCovers("a menu", show = { menu.value = true }, hide = { menu.value = false })
    assertCovers("the lock screen", show = { AppLock.userAuthorized.value = false }, hide = { AppLock.userAuthorized.value = true })
    assertCovers("an incoming call", show = { ChatModel.activeCallInvitation.value = call }, hide = { ChatModel.activeCallInvitation.value = null })
    assertCovers("a profile switch", show = { ChatModel.switchingUsersAndHosts.value = true }, hide = { ChatModel.switchingUsersAndHosts.value = false })
    waitForIdle()
    assertEquals(false, covered, "nothing covers the start column after the last overlay closes")
  }

  private fun ComposeUiTest.assertCovers(overlay: String, show: () -> Unit, hide: () -> Unit) {
    waitForIdle()
    assertEquals(false, covered, "nothing covers the start column before $overlay is shown")
    show()
    waitForIdle()
    assertEquals(true, covered, "$overlay covers the start column")
    hide()
  }
}
