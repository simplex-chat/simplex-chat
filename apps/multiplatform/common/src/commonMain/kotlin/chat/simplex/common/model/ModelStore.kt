package chat.simplex.common.model

import androidx.compose.runtime.Composable
import androidx.compose.runtime.DisposableEffect
import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.chatModelObserve
import chat.simplex.common.platform.chatModelPassBegin
import chat.simplex.common.platform.chatModelPassEnd
import chat.simplex.common.platform.chatModelSetRendering
import chat.simplex.common.platform.chatModelUnobserve
import chat.simplex.common.platform.isMainThread
import chat.simplex.common.platform.requestModelPass
import chat.simplex.common.platform.startModelWake
import java.nio.ByteBuffer
import java.nio.ByteOrder

var startModelWaiter: () -> Unit = ::startModelWake

class ModelBlock(private val buffer: ByteBuffer, private val base: Int, val size: Int) {
  fun long(off: Int): Long = buffer.getLong(base + off)
  fun byte(off: Int): Byte = buffer.get(base + off)
}

abstract class ModelRoot<T : Any>(val type: Int, private val recordSize: Int) {
  private val state = mutableStateOf<T?>(null)
  private val zone = mutableStateOf(0L)
  val value: T? get() = if (zone.value == (ChatModel.remoteHostId() ?: 0L)) state.value else null
  init { ModelStore.roots[type] = this }

  abstract fun decode(b: ModelBlock): T

  @Composable
  fun observe(): T? {
    DisposableEffect(Unit) {
      ModelStore.observe(type)
      onDispose { ModelStore.unobserve(type) }
    }
    return value
  }

  internal fun update(b: ModelBlock?, cellZone: Long) {
    state.value = if (b != null && b.size >= recordSize) decode(b) else null
    zone.value = cellZone
  }
}

object SubsTotalModel : ModelRoot<SubsTotal>(ModelLayout.TYPE_SUBS_TOTAL, ModelLayout.SUBS_TOTAL_SIZE) {
  override fun decode(b: ModelBlock) = SubsTotal(
    subs = SMPServerSubs(ssActive = b.long(ModelLayout.SUBS_ACTIVE).toInt(), ssPending = b.long(ModelLayout.SUBS_PENDING).toInt()),
    hasSession = b.byte(ModelLayout.HAS_SESSION) != 0.toByte(),
  )
}

object ModelStore {
  const val PASS_BUDGET_NS = 4_000_000L
  internal val roots = HashMap<Int, ModelRoot<*>>()
  private val chunks = ArrayList<ArrayList<ByteBuffer>>()

  fun observe(type: Int) {
    assert(isMainThread())
    if (read(chatModelObserve(type, 0, known()))) requestModelPass()
  }

  fun unobserve(type: Int) {
    assert(isMainThread())
    if (chatModelUnobserve(type, 0) == 0) roots[type]?.update(null, 0)
  }

  fun pass(): Boolean {
    assert(isMainThread())
    return read(chatModelPassBegin(known()))
  }

  fun setRendering(rendering: Boolean) {
    assert(isMainThread())
    chatModelSetRendering(rendering)
  }

  private fun known(): IntArray {
    while (chunks.size <= (roots.keys.maxOrNull() ?: -1)) chunks.add(ArrayList())
    return IntArray(chunks.size) { chunks[it].size }
  }

  private fun read(r: Array<Any?>): Boolean {
    val head = r[0] as LongArray
    val count = head[1].toInt()
    val types = chunks.size
    var b = 1
    for (t in 0 until types) {
      while (chunks[t].size < head[2 + t]) chunks[t].add((r[b++] as ByteBuffer).order(ByteOrder.nativeOrder()))
    }
    val start = System.nanoTime()
    var decoded = 0
    try {
      while (decoded < count && (decoded == 0 || System.nanoTime() - start < PASS_BUDGET_NS)) {
        val i = 2 + types + 5 * decoded
        val type = head[i].toInt()
        val size = head[i + 3].toInt()
        roots[type]?.update(if (size > 0) ModelBlock(chunks[type][head[i + 1].toInt()], head[i + 2].toInt(), size) else null, head[i + 4])
        decoded++
      }
    } finally {
      chatModelPassEnd(decoded)
    }
    return head[0] == 1L || decoded < count
  }
}
