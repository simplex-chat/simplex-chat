package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatModelSwap
import chat.simplex.common.platform.chatModelWait
import chat.simplex.common.platform.chatModelWaitCancel
import chat.simplex.common.platform.startModelWake
import chat.simplex.common.platform.stopModelWake
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import kotlin.test.*

class ModelStoreTest {
  private val fixture = SubsTotalFixture()
  private val swap = chatModelSwap
  private val wait = chatModelWait
  private val waitCancel = chatModelWaitCancel
  private val known = CopyOnWriteArrayList<Pair<List<Int>, List<Int>>>()

  @AfterTest
  fun tearDown() {
    chatModelSwap = swap
    chatModelWait = wait
    chatModelWaitCancel = waitCancel
    clearModelStore()
  }

  private fun swapTo(r: Long, ids: List<Int>, newIds: Set<Int>, notified: List<Pair<Int, Long>>, chunks: List<ByteArray> = fixture.chunks) {
    chatModelSwap = { known0, known1, _ ->
      known += known0.toList() to known1.toList()
      swapResult(r, 0, ids.mapIndexed { i, id -> id to chunks[i].takeIf { id in newIds } }, notified)
    }
  }

  @Test
  fun passesKnownChunkIdsAndKeepsTheirBuffers() {
    val ids = fixture.chunks.indices.map { it + 1 }
    swapTo(1, ids, ids.toSet(), listOf())
    onMain { ModelStore.attach() }
    swapTo(1, ids, setOf(), listOf(ModelLayout.TYPE_SUBS_TOTAL to 0L))
    onMain { ModelStore.swap() }
    assertEquals(listOf(listOf<Int>() to listOf<Int>(), ids to listOf<Int>()), known.toList())
    assertEquals(fixture.values.first().second, onMain { SubsTotalModel.value })
  }

  @Test
  fun raisesVersionOnlyWhenItsKeyIsNotified() {
    val ids = fixture.chunks.indices.map { it + 1 }
    swapTo(1, ids, ids.toSet(), listOf())
    onMain { ModelStore.attach() }
    val attached = SubsTotalModel.version.intValue
    swapTo(1, ids, setOf(), listOf())
    onMain { ModelStore.swap() }
    assertEquals(attached, SubsTotalModel.version.intValue)
    swapTo(1, ids, setOf(), listOf(ModelLayout.TYPE_SUBS_TOTAL to 0L))
    onMain { ModelStore.swap() }
    assertEquals(attached + 1, SubsTotalModel.version.intValue)
  }

  @Test
  fun decodesValueOncePerVersion() {
    val ids = fixture.chunks.indices.map { it + 1 }
    swapTo(1, ids, ids.toSet(), listOf())
    onMain { ModelStore.attach() }
    val first = onMain { SubsTotalModel.value }
    assertSame(first, onMain { SubsTotalModel.value })
    swapTo(1, ids, setOf(), listOf(ModelLayout.TYPE_SUBS_TOTAL to 0L))
    onMain { ModelStore.swap() }
    val second = onMain { SubsTotalModel.value }
    assertNotSame(first, second)
    assertEquals(first, second)
  }

  @Test
  fun readsNewBufferOfChunkNumberGivenNewId() {
    swapTo(1, listOf(1), setOf(1), listOf())
    onMain { ModelStore.attach() }
    val (_, _, first) = fixture.values[0]
    val (_, second, secondBlock) = fixture.values[1]
    val chunk = fixture.chunks[0].copyOf()
    val off = (0..chunk.size - first.size).first { i -> first.indices.all { chunk[i + it] == first[it] } }
    secondBlock.copyInto(chunk, off)
    swapTo(1, listOf(3), setOf(3), listOf(ModelLayout.TYPE_SUBS_TOTAL to 0L), listOf(chunk))
    onMain { ModelStore.swap() }
    assertEquals(second, onMain { SubsTotalModel.value })
  }

  @Test
  fun shortBlockReadsAsAbsent() {
    val chunk = fixture.chunks[0].copyOf()
    val b = ByteBuffer.wrap(chunk).order(ByteOrder.nativeOrder())
    val entry = b.getInt(ModelLayout.DIR_TABLES + ModelLayout.TABLE_OFF)
    b.putInt(entry + ModelLayout.ENTRY_BLOCK_SIZE, 16)
    swapTo(1, listOf(1), setOf(1), listOf(), listOf(chunk))
    onMain { ModelStore.attach() }
    assertNull(onMain { SubsTotalModel.value })
  }

  @Test
  fun swapOffMainThreadFailsItsAssertion() {
    assertFailsWith<AssertionError> { ModelStore.swap() }
  }

  @Test
  fun wakeAfterStopSwapsNothing() {
    val waiting = CountDownLatch(1)
    val release = CountDownLatch(1)
    val swaps = AtomicInteger()
    chatModelSwap = { _, _, _ -> swaps.incrementAndGet(); null }
    chatModelWait = { _ -> waiting.countDown(); release.await(); 1 }
    chatModelWaitCancel = { release.countDown() }
    startModelWake()
    assertTrue(waiting.await(5, TimeUnit.SECONDS))
    onMain {}
    assertEquals(1, swaps.get())
    stopModelWake()
    Thread.sleep(200)
    onMain {}
    assertEquals(1, swaps.get())
  }
}
