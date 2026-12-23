package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.isToggleable
import androidx.compose.ui.test.onLast
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performScrollTo
import chat.simplex.common.model.*
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.VerifyCodeView
import chat.simplex.common.views.chat.syncContactConnection
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.AppBarHandler
import chat.simplex.common.views.helpers.AppBarHeight
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.rememberAppBarHandler
import chat.simplex.common.views.helpers.withBGApi
import chat.simplex.common.views.usersettings.DeveloperView
import kotlinx.coroutines.runBlocking
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class SecurityCodeTest : RecordedApiTest() {
  private val developerTools = ChatController.appPrefs.developerTools.get()
  private val e2eVersion4 = ChatController.appPrefs.e2eVersion4.get()

  @AfterTest
  fun restorePrefs() {
    ChatController.appPrefs.developerTools.set(developerTools)
    ChatController.appPrefs.e2eVersion4.set(e2eVersion4)
  }

  @Test
  fun upgradeSecurityCode() = recorded("codes/contact-upgrade") {
    val (contact, code, codeUpgrade) = assertNotNull(runBlocking { ChatModel.controller.apiGetContactCode(null, 2) })
    assertTrue(codeUpgrade)
    showVerifyCodeView(contact, code, codeUpgrade)
    onNodeWithText("Upgrade security code").performScrollTo().performClick()
    waitForIdle()
    press("Upgrade")
    assertRequested("/_sync @2 force=on")
  }

  @Test
  fun noUpgradeForVersion4() = recorded("codes/contact-version4") {
    val (contact, code, codeUpgrade) = assertNotNull(runBlocking { ChatModel.controller.apiGetContactCode(null, 2) })
    assertFalse(codeUpgrade)
    showVerifyCodeView(contact, code, codeUpgrade)
    val texts = shownTexts()
    assertTrue("Mark verified" in texts, texts.toString())
    assertFalse("Upgrade security code" in texts, texts.toString())
  }

  @Test
  fun e2eVersion4Option() = recorded("codes/e2e-version4", unanswered = setOf("/_e2e_v4 on")) {
    ChatController.appPrefs.developerTools.set(true)
    ChatController.appPrefs.e2eVersion4.set(false)
    setContent {
      SimpleXTheme {
        CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
          DeveloperView { _, _, block -> block() }
        }
        AlertManager.shared.showInView()
      }
    }
    waitForIdle()
    val texts = shownTexts()
    assertTrue(texts.indexOf("Developer options") in 0 until texts.indexOf("Use encryption version 4"), texts.toString())
    assertTrue(texts.indexOf("Use encryption version 4") < texts.indexOf("Deprecated options"), texts.toString())
    onAllNodes(isToggleable()).onLast().performScrollTo().performClick()
    assertRequested("/_e2e_v4 on")
    assertTrue(ChatController.appPrefs.e2eVersion4.get())
  }

  private fun ComposeUiTest.showVerifyCodeView(contact: Contact, code: String, codeUpgrade: Boolean) {
    setContent {
      SimpleXTheme {
        AppBarHandler.appBarMaxHeightPx = with(LocalDensity.current) { AppBarHeight.roundToPx() }
        CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
          VerifyCodeView(
            contact.displayName,
            code,
            contact.verified,
            verify = { null },
            close = {},
            upgrade = if (codeUpgrade) ({ withBGApi { syncContactConnection(null, contact, mutableStateOf(null), force = true) } }) else null
          )
        }
        AlertManager.shared.showInView()
      }
    }
    waitForIdle()
  }
}
