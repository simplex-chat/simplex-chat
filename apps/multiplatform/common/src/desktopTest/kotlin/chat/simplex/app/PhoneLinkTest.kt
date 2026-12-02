package chat.simplex.app

import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.test.ExperimentalTestApi
import chat.simplex.common.model.SimplexLinkMode
import chat.simplex.common.views.chat.item.MarkdownText
import chat.simplex.common.views.helpers.parseToMarkdown
import kotlin.test.Test
import kotlin.test.assertEquals

@OptIn(ExperimentalTestApi::class)
class PhoneLinkTest : RecordedApiTest() {
  @Test
  fun phoneLinkOpensWithoutSpaces() = recorded("links/phone") {
    val opened = mutableListOf<String>()
    val uriHandler = object : UriHandler {
      override fun openUri(uri: String) { opened += uri }
    }
    val phone = "+44 7700 900123"
    val formattedText = parseToMarkdown(phone)
    setContent { MarkdownText(phone, formattedText, toggleSecrets = false, linkMode = SimplexLinkMode.DESCRIPTION, uriHandler = uriHandler) }
    press(phone)
    assertEquals(listOf("tel:+447700900123"), opened)
  }
}
