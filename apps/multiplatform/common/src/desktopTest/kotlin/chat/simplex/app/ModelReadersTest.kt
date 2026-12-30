package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatModelSwap
import kotlinx.serialization.json.*
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.Base64
import javax.swing.SwingUtilities
import kotlin.test.*

internal class SubsTotalFixture {
  private val fixture = Json.parseToJsonElement(fixtureText("model/subs-total")).jsonObject
  val values: List<Triple<Long, SubsTotal, ByteArray>> = fixture.getValue("values").jsonArray.map {
    val v = it.jsonObject
    Triple(v.getValue("id").jsonPrimitive.long, json.decodeFromJsonElement<SubsTotal>(v.getValue("json")), base64(v.getValue("block")))
  }
  val chunks: List<ByteArray> = fixture.getValue("chunks").jsonArray.map {
    val c = it.jsonObject
    base64(c.getValue("bytes")).copyOf(c.getValue("size").jsonPrimitive.int)
  }

  private fun base64(e: JsonElement): ByteArray = Base64.getDecoder().decode(e.jsonPrimitive.content)
}

internal fun swapResult(r: Long, front: Int, chunks: List<Pair<Int, ByteArray?>>, notified: List<Pair<Int, Long>>): Array<Any?> {
  val n = chunks.size
  val head = LongArray(4 + n + 2 * notified.size)
  head[0] = r
  head[1] = front.toLong()
  head[2] = n.toLong()
  chunks.forEachIndexed { i, (id, _) -> head[3 + i] = id.toLong() }
  head[3 + n] = notified.size.toLong()
  notified.forEachIndexed { j, (type, id) ->
    head[4 + n + 2 * j] = type.toLong()
    head[5 + n + 2 * j] = id
  }
  return arrayOf<Any?>(head, *chunks.map { (_, bytes) -> bytes?.let { ByteBuffer.allocateDirect(it.size).put(it) } }.toTypedArray())
}

internal fun <T> onMain(f: () -> T): T {
  var r: Result<T>? = null
  SwingUtilities.invokeAndWait { r = runCatching(f) }
  return r!!.getOrThrow()
}

internal fun clearModelStore() {
  val swap = chatModelSwap
  for (front in 0..1) {
    chatModelSwap = { _, _, _ -> swapResult(0, front, listOf(), listOf()) }
    onMain { ModelStore.attach() }
  }
  chatModelSwap = swap
}

class ModelReadersTest {
  private val fixture = SubsTotalFixture()
  private val swap = chatModelSwap

  @AfterTest
  fun tearDown() {
    chatModelSwap = swap
    clearModelStore()
  }

  @Test
  fun subsTotalReaderDecodesEachRecordedBlock() {
    for ((_, value, block) in fixture.values) {
      assertEquals(value, SubsTotalModel.decode(ModelBlock(ByteBuffer.wrap(block).order(ByteOrder.nativeOrder()), 0, block.size)))
    }
  }

  @Test
  fun storeFindsEachRecordedBlockByItsId() {
    chatModelSwap = { _, _, _ -> swapResult(1, 0, fixture.chunks.mapIndexed { i, c -> (i + 1) to c }, listOf()) }
    onMain { ModelStore.attach() }
    for ((id, value, _) in fixture.values) {
      val b = assertNotNull(onMain { ModelStore.block(ModelLayout.TYPE_SUBS_TOTAL, id) }, "block $id")
      assertEquals(value, SubsTotalModel.decode(b))
    }
  }
}
