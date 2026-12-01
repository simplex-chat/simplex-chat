package chat.simplex.app

import androidx.compose.foundation.clickable
import androidx.compose.material.ExposedDropdownMenuBox
import androidx.compose.material.Text
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.MAX_LINK_BYTES
import chat.simplex.common.linkFromArgs
import chat.simplex.common.isAcceptedLink
import chat.simplex.common.macUriHandler
import chat.simplex.common.views.chat.item.contentModerationPostLink
import chat.simplex.common.views.chat.item.showContentBlockedAlert
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.DefaultDropdownMenu
import chat.simplex.common.views.helpers.DefaultExposedDropdownMenu
import java.io.IOException
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFailsWith
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class AppLinksTest {
  @Test
  fun acceptsTheOnlyArgumentWhenItIsAnAppLink() {
    assertEquals(BADGE_LINK, linkFromArgs(arrayOf(BADGE_LINK)))
  }

  @Test
  fun acceptsTheSchemeInAnyCase() {
    val link = "SimplexChat:/badge/code/SB0000000000000000000"
    assertEquals(link, linkFromArgs(arrayOf(link)))
  }

  @Test
  fun ignoresNoArguments() {
    assertNull(linkFromArgs(arrayOf()))
  }

  @Test
  fun acceptsAConnectionLink() {
    assertEquals(SHORT_CONNECTION_LINK, linkFromArgs(arrayOf(SHORT_CONNECTION_LINK)), "short link")
    val oneTimeLink = oneTimeLinkWithKemKey()
    assertEquals(oneTimeLink, linkFromArgs(arrayOf(oneTimeLink)), "one-time link of ${oneTimeLink.length} bytes with its post-quantum key")
    val upperCase = "SimpleX:/a#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw?h=smp6.simplex.im"
    assertEquals(upperCase, linkFromArgs(arrayOf(upperCase)), "scheme in another case")
  }

  @Test
  fun ignoresWebAndOtherLinks() {
    assertNull(linkFromArgs(arrayOf("https://simplex.chat/contact#/?v=2-7")), "web link")
    assertNull(linkFromArgs(arrayOf("simplexfile:/x")), "another scheme sharing the prefix")
    assertNull(linkFromArgs(arrayOf("/home/user/simplex:/a")), "path")
  }

  @Test
  fun ignoresALinkThatIsNotTheOnlyArgument() {
    // a URL split by quotes in a handler command arrives as several arguments
    assertNull(linkFromArgs(arrayOf("--flag", BADGE_LINK)), "flag before link")
    assertNull(linkFromArgs(arrayOf(BADGE_LINK, "extra")), "argument after link")
  }

  @Test
  fun ignoresAnEmptyArgument() {
    assertNull(linkFromArgs(arrayOf("")))
  }

  @Test
  fun lengthBoundIsInclusive() {
    val atLimit = badgeLinkOfBytes(MAX_LINK_BYTES)
    val overLimit = atLimit + "A"
    assertTrue(isAcceptedLink(atLimit), "link of exactly $MAX_LINK_BYTES bytes")
    assertFalse(isAcceptedLink(overLimit), "link of ${overLimit.length} bytes")
    assertNull(linkFromArgs(arrayOf(overLimit)))
  }

  @Test
  fun lengthBoundCountsUtf8Bytes() {
    // The link has 4213 characters but 8413 bytes, so a bound counted in characters would accept it.
    assertNull(linkFromArgs(arrayOf("simplexchat:/" + "é".repeat(4200))))
  }

  @Test
  fun macOpensWebLinksInTheBrowserAndOtherLinksWithOpen() {
    val opened = mutableListOf<String>()
    val handler = recordingMacHandler(opened)
    listOf("https://simplex.chat", "http://example.com", "HTTPS://simplex.chat", "mailto:alice@example.com", "tel:+447700900123", "bitcoin:$BTC").forEach(handler::openUri)
    assertEquals(
      listOf("browser https://simplex.chat", "browser http://example.com", "browser HTTPS://simplex.chat", "open mailto:alice@example.com", "open tel:+447700900123", "open bitcoin:$BTC"),
      opened
    )
  }

  @Test
  fun macThrowsWhenOpenFails() {
    val browser = object : UriHandler {
      override fun openUri(uri: String) {}
    }
    assertFailsWith<IOException> { macUriHandler(browser) { null }.openUri("mailto:alice@example.com") }
  }

  @Test
  fun macHandlerOpensLinksOfAlerts() = runComposeUiTest {
    val opened = openedWithMacHandler { AlertManager.shared.showInView() }
    showContentBlockedAlert("Blocked", "Not allowed")
    onNodeWithText("How it works").performClick()
    assertEquals(listOf("browser $contentModerationPostLink"), opened)
  }

  @Test
  fun macHandlerOpensLinksOfMenus() = runComposeUiTest {
    val opened = openedWithMacHandler { DefaultDropdownMenu(remember { mutableStateOf(true) }) { MailLink() } }
    onNodeWithText("Mail").performClick()
    assertEquals(listOf("open mailto:alice@example.com"), opened)
  }

  @Test
  fun macHandlerOpensLinksOfExposedMenus() = runComposeUiTest {
    val opened = openedWithMacHandler {
      ExposedDropdownMenuBox(expanded = true, onExpandedChange = {}) {
        DefaultExposedDropdownMenu(remember { mutableStateOf(true) }) { MailLink() }
      }
    }
    onNodeWithText("Mail").performClick()
    assertEquals(listOf("open mailto:alice@example.com"), opened)
  }

  private fun ComposeUiTest.openedWithMacHandler(content: @Composable () -> Unit): List<String> {
    val opened = mutableListOf<String>()
    val handler = recordingMacHandler(opened)
    setContent { CompositionLocalProvider(LocalUriHandler provides handler, content = content) }
    return opened
  }
}

private fun recordingMacHandler(opened: MutableList<String>): UriHandler {
  val browser = object : UriHandler {
    override fun openUri(uri: String) { opened += "browser $uri" }
  }
  return macUriHandler(browser) { command -> opened += command.joinToString(" "); "" }
}

@Composable
private fun MailLink() {
  val uriHandler = LocalUriHandler.current
  Text("Mail", Modifier.clickable { uriHandler.openUri("mailto:alice@example.com") })
}

private const val BTC = "bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
