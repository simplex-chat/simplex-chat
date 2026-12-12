package chat.simplex.app

import androidx.compose.runtime.Composable
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.SemanticsNodeInteraction
import androidx.compose.ui.test.click
import androidx.compose.ui.test.onNodeWithContentDescription
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performMouseInput
import androidx.compose.ui.test.performTouchInput
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.dp
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chat.item.showOpenWebLinkAlert
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.AlertPreview
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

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
  fun copyIconOfTrackedLinkCopiesTheFullLink() = copiesLink(TRACKED_LINK, sanitizedUri = LINK)

  @Test
  fun touchBelowCopyIconCopiesTheLink() = copiesLink(LINK, sanitizedUri = null) {
    performTouchInput { click(Offset(centerX, bottom + 12.dp.toPx())) }
  }

  @Test
  fun mouseClickOnCopyIconCopiesTheLink() = copiesLink(LINK, sanitizedUri = null) { performMouseInput { click() } }

  private fun copiesLink(uri: String, sanitizedUri: String?, tap: SemanticsNodeInteraction.() -> Unit = { performClick() }) = runComposeUiTest {
    val clipboard = TestClipboard()
    val browser = TestBrowser()
    setContent { AlertManager.shared.showInView() }
    showOpenWebLinkAlert(uri, sanitizedUri, browser, clipboard)
    val texts = onAllNodes(SemanticsMatcher.keyIsDefined(SemanticsProperties.Text), useUnmergedTree = true)
      .fetchSemanticsNodes()
      .flatMap { node -> node.config[SemanticsProperties.Text].map { it.text } }
    assertTrue(texts.none { '\uFFFD' in it }, texts.toString())
    onNodeWithContentDescription("Copy").tap()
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
fun OpenWebLinkAlertPreview() = AlertPreview { showOpenWebLinkAlert(LINK, null, TestBrowser(), TestClipboard()) }

@Composable
fun OpenCleanWebLinkAlertPreview() = AlertPreview { showOpenWebLinkAlert(TRACKED_LINK, LINK, TestBrowser(), TestClipboard()) }
