package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.*
import chat.simplex.common.platform.ModelPasses
import chat.simplex.common.platform.chatModelObserve
import chat.simplex.common.platform.chatModelPassBegin
import chat.simplex.common.platform.chatModelPassEnd
import chat.simplex.common.platform.chatModelSetRendering
import chat.simplex.common.platform.chatModelUnobserve
import chat.simplex.common.platform.chatModelWait
import chat.simplex.common.platform.chatModelWaitCancel
import chat.simplex.common.platform.modelPassRequests
import chat.simplex.common.platform.startModelWake
import chat.simplex.common.platform.stopModelWake
import chat.simplex.common.simplexWindowState
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import kotlin.test.*

private object SlowRoot : ModelRoot<Long>(1, 8) {
  override fun decode(b: ModelBlock): Long {
    Thread.sleep(ModelStore.PASS_BUDGET_NS / 1_000_000 + 1)
    return b.long(0)
  }
}

class ModelStoreTest {
  private val fixture = SubsTotalFixture()
  private val observe = chatModelObserve
  private val unobserve = chatModelUnobserve
  private val passBegin = chatModelPassBegin
  private val passEnd = chatModelPassEnd
  private val setRendering = chatModelSetRendering
  private val wait = chatModelWait
  private val waitCancel = chatModelWaitCancel
  private val ended = CopyOnWriteArrayList<Int>()
  private val type = SubsTotalModel.type

  @BeforeTest
  fun setUp() {
    chatModelPassEnd = { ended += it }
    while (modelPassRequests.tryReceive().isSuccess) {}
  }

  @AfterTest
  fun tearDown() {
    chatModelObserve = observe
    chatModelUnobserve = unobserve
    chatModelPassBegin = passBegin
    chatModelPassEnd = passEnd
    chatModelSetRendering = setRendering
    chatModelWait = wait
    chatModelWaitCancel = waitCancel
    simplexWindowState.windowVisible.value = true
    clearModelStore()
  }

  private fun passReads(vararg reads: Pair<Int, ByteArray?>) {
    chatModelPassBegin = { known -> readsResult(0, known, reads.toList()) }
  }

  @Test
  fun observeDecodesTheValueAtOnceAndEndsTheRead() {
    val (value, block) = fixture.values[0]
    chatModelObserve = { t, _, known -> readsResult(0, known, listOf(t to block)) }
    onMain { ModelStore.observe(type) }
    assertEquals(value, onMain { SubsTotalModel.value })
    assertEquals(listOf(1), ended.toList())
    assertFalse(modelPassRequests.tryReceive().isSuccess)
  }

  @Test
  fun observeOfACellBeingWrittenRequestsAPass() {
    chatModelObserve = { _, _, known -> readsResult(1, known, listOf()) }
    onMain { ModelStore.observe(type) }
    assertEquals(listOf(0), ended.toList())
    assertTrue(modelPassRequests.tryReceive().isSuccess)
  }

  @Test
  fun passKeepsChunkBuffersAndSendsTheirCounts() {
    val (first, firstBlock) = fixture.values[0]
    val (second, secondBlock) = fixture.values[1]
    val chunk = ByteArray(64)
    firstBlock.copyInto(chunk, 0)
    secondBlock.copyInto(chunk, 32)
    val counts = CopyOnWriteArrayList<Int>()
    chatModelPassBegin = { known ->
      counts += known[type]
      passResult(0, known, listOf(type to chunk), listOf(longArrayOf(type.toLong(), known[type].toLong(), 0, firstBlock.size.toLong(), 0)))
    }
    assertFalse(onMain { ModelStore.pass() })
    assertEquals(first, onMain { SubsTotalModel.value })
    chatModelPassBegin = { known ->
      counts += known[type]
      passResult(0, known, listOf(), listOf(longArrayOf(type.toLong(), known[type] - 1L, 32, secondBlock.size.toLong(), 0)))
    }
    assertFalse(onMain { ModelStore.pass() })
    assertEquals(second, onMain { SubsTotalModel.value })
    assertEquals(counts[0] + 1, counts[1])
    assertEquals(listOf(1, 1), ended.toList())
  }

  @Test
  fun absentAndShortBlocksReadAsNull() {
    val (value, block) = fixture.values[0]
    passReads(type to block)
    onMain { ModelStore.pass() }
    assertEquals(value, onMain { SubsTotalModel.value })
    passReads(type to block.copyOf(ModelLayout.SUBS_TOTAL_SIZE - 8))
    onMain { ModelStore.pass() }
    assertNull(onMain { SubsTotalModel.value })
    passReads(type to block)
    onMain { ModelStore.pass() }
    assertEquals(value, onMain { SubsTotalModel.value })
    passReads(type to null)
    onMain { ModelStore.pass() }
    assertNull(onMain { SubsTotalModel.value })
  }

  @Test
  fun aCellOfAnotherZoneReadsAsAbsent() {
    val (value, block) = fixture.values[0]
    chatModelPassBegin = { known -> readsResult(0, known, listOf(type to block), zone = 7) }
    onMain { ModelStore.pass() }
    try {
      assertNull(onMain { SubsTotalModel.value })
      ChatModel.currentRemoteHost.value = RemoteHostInfo(7, "phone", "phone", null, null, null)
      assertEquals(value, onMain { SubsTotalModel.value })
    } finally {
      ChatModel.currentRemoteHost.value = null
    }
    assertNull(onMain { SubsTotalModel.value })
  }

  @Test
  fun passStopsDecodingAtItsBudgetAndEndsTheRest() {
    val slow = SlowRoot.type
    val (first, firstBlock) = fixture.values[0]
    val (second, secondBlock) = fixture.values[1]
    passReads(type to secondBlock)
    onMain { ModelStore.pass() }
    passReads(slow to ByteArray(8), slow to ByteArray(8), type to firstBlock)
    assertTrue(onMain { ModelStore.pass() })
    assertEquals(listOf(1, 1), ended.toList())
    assertEquals(second, onMain { SubsTotalModel.value })
    passReads(type to firstBlock)
    assertFalse(onMain { ModelStore.pass() })
    assertEquals(first, onMain { SubsTotalModel.value })
  }

  @Test
  fun passEndsItsReadsAfterAFailedDecode() {
    chatModelPassBegin = { known ->
      passResult(0, known, listOf(type to ByteArray(8)), listOf(longArrayOf(type.toLong(), known[type].toLong(), 0, ModelLayout.SUBS_TOTAL_SIZE.toLong(), 0)))
    }
    assertFailsWith<IndexOutOfBoundsException> { onMain { ModelStore.pass() } }
    assertEquals(listOf(0), ended.toList())
  }

  @Test
  fun theLastStopOfObservingDropsTheValue() {
    val (value, block) = fixture.values[0]
    val left = AtomicInteger(2)
    chatModelObserve = { t, _, known -> readsResult(0, known, listOf(t to block)) }
    chatModelUnobserve = { _, _ -> left.decrementAndGet() }
    onMain { ModelStore.observe(type) }
    onMain { ModelStore.observe(type) }
    onMain { ModelStore.unobserve(type) }
    assertEquals(value, onMain { SubsTotalModel.value })
    onMain { ModelStore.unobserve(type) }
    assertNull(onMain { SubsTotalModel.value })
  }

  @Test
  fun passOffMainThreadFailsItsAssertion() {
    assertFailsWith<AssertionError> { ModelStore.pass() }
  }

  @OptIn(ExperimentalTestApi::class)
  @Test
  fun hiddenOrMinimizedWindowStopsRendering() = runComposeUiTest {
    val rendering = CopyOnWriteArrayList<Boolean>()
    chatModelSetRendering = { rendering += it }
    simplexWindowState.windowState = WindowState()
    setContent { ModelPasses() }
    waitForIdle()
    for (change in listOf<() -> Unit>(
      { simplexWindowState.windowVisible.value = false },
      { simplexWindowState.windowVisible.value = true },
      { simplexWindowState.windowState.isMinimized = true },
      { simplexWindowState.windowState.isMinimized = false },
    )) {
      runOnIdle(change)
      waitForIdle()
    }
    assertEquals(listOf(true, false, true, false, true), rendering.toList())
  }

  @Test
  fun wakeRequestsAPassUntilStopped() {
    val waits = AtomicInteger()
    val blocked = CountDownLatch(1)
    val release = CountDownLatch(1)
    chatModelWait = { _ -> if (waits.incrementAndGet() == 1) 1 else { blocked.countDown(); release.await(); 0 } }
    chatModelWaitCancel = { release.countDown() }
    startModelWake()
    assertTrue(blocked.await(5, TimeUnit.SECONDS))
    assertTrue(modelPassRequests.tryReceive().isSuccess)
    stopModelWake()
    Thread.sleep(200)
    assertEquals(2, waits.get())
    assertFalse(modelPassRequests.tryReceive().isSuccess)
  }
}
