package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals

class TerminalItemsTest {
  private val developerTools = appPrefs.developerTools.get()
  private val terminalsVisible = ChatModel.terminalsVisible
  private val terminalItems = ChatModel.terminalItems.value

  @AfterTest
  fun tearDown() {
    appPrefs.developerTools.set(developerTools)
    ChatModel.terminalsVisible = terminalsVisible
    ChatModel.terminalItems.value = terminalItems
  }

  @Test
  fun lastItemsAreShownInOrderUpToTheLimit() {
    ChatModel.terminalsVisible = setOf()
    ChatModel.terminalItems.value = listOf()
    var expected = listOf<TerminalItem>()
    var n = 0
    fun add(count: Int) = repeat(count) {
      val item = TerminalItem.cmd(null, CC.Console("${n++}"))
      val maxItems = if (appPrefs.developerTools.get()) 500 else 200
      if (expected.size >= maxItems) expected = expected.subList(1, expected.size)
      expected = expected + item
      ChatModel.addTerminalItem(item)
      assertEquals(expected, ChatModel.terminalItems.value)
    }
    appPrefs.developerTools.set(false)
    add(700)
    appPrefs.developerTools.set(true)
    add(700)
    appPrefs.developerTools.set(false)
    add(300)
    assertEquals(500, ChatModel.terminalItems.value.size)
    ChatModel.terminalItems.value = listOf()
    expected = listOf()
    add(10)
    assertEquals((1700 until 1710).map { "> $it" }, ChatModel.terminalItems.value.map { it.label })
  }
}
