package chat.simplex.app

import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import java.io.ByteArrayOutputStream
import java.io.PrintStream
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertContains
import kotlin.test.assertEquals

class DebugLogTest {
  private val developerTools = appPrefs.developerTools.get()
  private val logLevel = appPrefs.logLevel.get()
  private val out = System.out

  @AfterTest
  fun tearDown() {
    System.setOut(out)
    appPrefs.developerTools.set(developerTools)
    appPrefs.logLevel.set(logLevel)
  }

  @Test
  fun textIsBuiltOnlyWhenDebugMessagesAreLogged() {
    val printed = ByteArrayOutputStream()
    System.setOut(PrintStream(printed, true))
    var built = 0
    fun log(devTools: Boolean, level: LogLevel) {
      appPrefs.developerTools.set(devTools)
      appPrefs.logLevel.set(level)
      Log.d(TAG) { "text ${++built}" }
    }
    log(devTools = false, LogLevel.DEBUG)
    log(devTools = true, LogLevel.INFO)
    assertEquals(0, built)
    log(devTools = true, LogLevel.DEBUG)
    assertEquals(1, built)
    assertContains(printed.toString().lines(), "D: text 1")
  }
}
