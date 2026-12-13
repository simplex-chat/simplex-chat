package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.TerminalView
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.rememberAppBarHandler
import java.util.Collections
import java.util.IdentityHashMap
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withContext
import kotlin.concurrent.thread
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertEquals

@OptIn(ExperimentalTestApi::class)
class TerminalViewTest {
  private val developerTools = appPrefs.developerTools.get()
  private val terminalsVisible = ChatModel.terminalsVisible
  private val terminalItems = ChatModel.terminalItems.value
  private val exceptionHandler = Thread.getDefaultUncaughtExceptionHandler()

  @AfterTest
  fun tearDown() {
    Thread.setDefaultUncaughtExceptionHandler(exceptionHandler)
    appPrefs.developerTools.set(developerTools)
    ChatModel.terminalsVisible = terminalsVisible
    ChatModel.terminalItems.value = terminalItems
  }

  @Test
  fun consoleOpensAndClosesWhileItemsArrive() = runComposeUiTest {
    val failures = ConcurrentLinkedQueue<Throwable>()
    Thread.setDefaultUncaughtExceptionHandler { _, e -> failures += e }
    appPrefs.developerTools.set(true)
    ChatModel.terminalItems.value = listOf()
    val shown = mutableStateOf(false)
    setContent {
      SimpleXTheme {
        CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
          if (shown.value) TerminalView()
        }
      }
    }
    val running = AtomicBoolean(true)
    val writers = (0 until 4).map { w ->
      thread {
        var n = 0
        try {
          while (running.get()) {
            ChatModel.addTerminalItem(TerminalItem.cmd(null, CC.Console("$w ${n++}")))
            Thread.sleep(0, 200_000)
          }
        } catch (e: Throwable) {
          failures += e
        }
      }
    }
    mainClock.autoAdvance = false
    try {
      repeat(600) { frame ->
        shown.value = frame % 60 < 45
        mainClock.advanceTimeByFrame()
      }
    } finally {
      running.set(false)
      writers.forEach { it.join() }
      runBlocking { withContext(Dispatchers.Main) {} }
    }
    assertEquals(listOf(), failures.map { it.stackTraceToString() })
  }

  @Test
  fun itemsMadeOnSeveralThreadsHaveDistinctKeys() {
    val items = (0 until 4).map { w ->
      val made = ArrayList<TerminalItem>(100_000)
      thread { repeat(100_000) { n -> made += TerminalItem.cmd(null, CC.Console("$w $n")) } } to made
    }.flatMap { (writer, made) -> writer.join(); made }
    val keys = items.groupBy { it.key }.filterValues { it.size > 1 }
    assertEquals(0, keys.size, "keys shared by different items, first: ${keys.entries.take(3).map { (k, v) -> "$k ${v.map { it.label }}" }}")
  }

  @Test
  fun itemsReadOnAnotherThreadAreWholeWhileItemsArrive() {
    appPrefs.developerTools.set(true)
    ChatModel.terminalsVisible = setOf()
    ChatModel.terminalItems.value = listOf()
    val failures = ConcurrentLinkedQueue<Throwable>()
    val keyCollisions = AtomicInteger()
    val running = AtomicBoolean(true)
    val reader = thread {
      try {
        while (running.get()) {
          val items = ChatModel.terminalItems.value.asReversed().toList()
          if (items.size > 500) throw AssertionError("size ${items.size}")
          val distinct = Collections.newSetFromMap(IdentityHashMap<TerminalItem, Boolean>()).apply { addAll(items) }
          if (distinct.size != items.size) throw AssertionError("an item twice in ${items.size}")
          val keys = items.map { it.key }.toSet()
          if (keys.size != items.size) keyCollisions.incrementAndGet()
        }
      } catch (e: Throwable) {
        failures += e
      }
    }
    val writers = (0 until 8).map { w ->
      thread {
        try {
          repeat(5000) { n -> ChatModel.addTerminalItem(TerminalItem.cmd(null, CC.Console("$w $n"))) }
        } catch (e: Throwable) {
          failures += e
        }
      }
    }
    writers.forEach { it.join() }
    running.set(false)
    reader.join()
    assertEquals(listOf(), failures.map { it.stackTraceToString() })
    assertEquals(0, keyCollisions.get(), "reads with equal keys of different items")
    assertEquals(500, ChatModel.terminalItems.value.size)
  }
}
