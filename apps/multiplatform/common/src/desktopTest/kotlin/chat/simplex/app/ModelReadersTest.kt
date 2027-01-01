package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatModelPassBegin
import chat.simplex.common.platform.chatModelPassEnd
import kotlinx.serialization.json.*
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.Base64
import javax.swing.SwingUtilities
import kotlin.test.*

internal class SubsTotalFixture {
  private val fixture = Json.parseToJsonElement(fixtureText("model/subs-total")).jsonObject
  val values: List<Pair<SubsTotal, ByteArray>> = fixture.getValue("values").jsonArray.map {
    val v = it.jsonObject
    json.decodeFromJsonElement<SubsTotal>(v.getValue("json")) to base64(v.getValue("block"))
  }

  private fun base64(e: JsonElement): ByteArray = Base64.getDecoder().decode(e.jsonPrimitive.content)
}

internal fun passResult(r: Long, known: IntArray, newChunks: List<Pair<Int, ByteArray>>, reads: List<LongArray>): Array<Any?> {
  val head = LongArray(2 + known.size + 5 * reads.size)
  head[0] = r
  head[1] = reads.size.toLong()
  known.forEachIndexed { t, n -> head[2 + t] = (n + newChunks.count { it.first == t }).toLong() }
  reads.forEachIndexed { i, read -> read.copyInto(head, 2 + known.size + 5 * i) }
  val buffers = known.indices.flatMap { t -> newChunks.filter { it.first == t }.map { ByteBuffer.allocateDirect(it.second.size).put(it.second) } }
  return arrayOf<Any?>(head, *buffers.toTypedArray())
}

internal fun readsResult(r: Long, known: IntArray, reads: List<Pair<Int, ByteArray?>>, zone: Long = 0): Array<Any?> {
  val newChunks = ArrayList<Pair<Int, ByteArray>>()
  val rs = reads.map { (type, block) ->
    if (block == null) {
      longArrayOf(type.toLong(), 0, 0, 0, zone)
    } else {
      val chunk = known[type] + newChunks.count { it.first == type }
      newChunks += type to ByteArray(16 + block.size).also { block.copyInto(it, 16) }
      longArrayOf(type.toLong(), chunk.toLong(), 16, block.size.toLong(), zone)
    }
  }
  return passResult(r, known, newChunks, rs)
}

internal fun <T> onMain(f: () -> T): T {
  var r: Result<T>? = null
  SwingUtilities.invokeAndWait { r = runCatching(f) }
  return r!!.getOrThrow()
}

internal fun clearModelStore() {
  val passBegin = chatModelPassBegin
  val passEnd = chatModelPassEnd
  val type = SubsTotalModel.type
  chatModelPassBegin = { known -> readsResult(0, known, listOf(type to null)) }
  chatModelPassEnd = {}
  onMain { ModelStore.pass() }
  chatModelPassBegin = passBegin
  chatModelPassEnd = passEnd
}

class ModelReadersTest {
  private val fixture = SubsTotalFixture()

  @Test
  fun subsTotalReaderDecodesEachRecordedBlock() {
    for ((value, block) in fixture.values) {
      assertEquals(value, SubsTotalModel.decode(ModelBlock(ByteBuffer.wrap(block).order(ByteOrder.nativeOrder()), 0, block.size)))
    }
  }
}
