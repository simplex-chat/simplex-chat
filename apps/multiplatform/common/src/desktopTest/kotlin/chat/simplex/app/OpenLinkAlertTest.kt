package chat.simplex.app

import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chat.item.showOpenWebLinkAlert
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.AlertPreview
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals

private const val LINK = "https://simplex.chat/blog"
private const val TRACKED_LINK = "https://simplex.chat/blog?utm_source=newsletter"

@OptIn(ExperimentalTestApi::class)
class OpenLinkAlertTest {
  @AfterTest
  fun tearDown() {
    AlertManager.shared.hideAllAlerts()
    simplexWindowState.toasts.clear()
  }

  @Test
  fun copyIconCopiesTheLinkAndKeepsTheAlert() = copiesLink(LINK, sanitizedUri = null)

  @Test
  fun copyIconBesideCleanLinkCopiesTheFullLink() = copiesLink(TRACKED_LINK, sanitizedUri = LINK)

  private fun copiesLink(uri: String, sanitizedUri: String?) = runComposeUiTest {
    val clipboard = TestClipboard()
    val browser = TestBrowser()
    setContent {
      CompositionLocalProvider(LocalClipboardManager provides clipboard) {
        AlertManager.shared.showInView()
      }
    }
    showOpenWebLinkAlert(uri, sanitizedUri, browser)
    onNodeWithContentDescription("Copy").performClick()
    waitForIdle()
    assertEquals(listOf(uri), clipboard.copied)
    assertEquals(listOf("Copied to clipboard"), simplexWindowState.toasts.map { it.first })
    assertEquals(listOf(), browser.opened)
    onNodeWithText("Open web link?").assertExists()
  }
}

private class TestBrowser : UriHandler {
  val opened = mutableListOf<String>()

  override fun openUri(uri: String) { opened += uri }
}

@Composable
fun OpenWebLinkAlertPreview() = AlertPreview { showOpenWebLinkAlert(LINK, null, TestBrowser()) }

@Composable
fun OpenCleanWebLinkAlertPreview() = AlertPreview { showOpenWebLinkAlert(TRACKED_LINK, LINK, TestBrowser()) }
