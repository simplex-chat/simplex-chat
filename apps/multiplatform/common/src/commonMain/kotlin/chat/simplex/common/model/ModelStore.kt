package chat.simplex.common.model

import androidx.compose.runtime.mutableIntStateOf
import androidx.compose.runtime.snapshots.Snapshot
import chat.simplex.common.platform.chatModelSwap
import chat.simplex.common.platform.isMainThread
import chat.simplex.common.platform.startModelWake
import java.nio.ByteBuffer
import java.nio.ByteOrder

var startModelWaiter: () -> Unit = ::startModelWake

class ModelBlock(private val buffer: ByteBuffer, private val base: Int, val size: Int) {
  fun long(off: Int): Long = buffer.getLong(base + off)
  fun byte(off: Int): Byte = buffer.get(base + off)
}

abstract class ModelRoot<T : Any>(val type: Int, private val recordSize: Int) {
  internal val version = mutableIntStateOf(0)
  private var cachedVersion = -1
  private var cached: T? = null
  init { ModelStore.roots[type] = this }
  protected fun read(decode: (ModelBlock) -> T): T? {
    assert(isMainThread())
    val v = version.intValue
    if (v != cachedVersion) {
      cached = ModelStore.block(type, 0)?.takeIf { it.size >= recordSize }?.let(decode)
      cachedVersion = v
    }
    return cached
  }
}

object SubsTotalModel : ModelRoot<SubsTotal>(ModelLayout.TYPE_SUBS_TOTAL, ModelLayout.SUBS_TOTAL_SIZE) {
  val value: SubsTotal? get() = read { decode(it) }

  fun decode(b: ModelBlock) = SubsTotal(
    subs = SMPServerSubs(ssActive = b.long(ModelLayout.SUBS_ACTIVE).toInt(), ssPending = b.long(ModelLayout.SUBS_PENDING).toInt()),
    hasSession = b.byte(ModelLayout.HAS_SESSION) != 0.toByte(),
  )
}

object ModelStore {
  internal val roots = HashMap<Int, ModelRoot<*>>()
  private class Chunk(val id: Int, val buffer: ByteBuffer)
  private val chunks = arrayOf(ArrayList<Chunk?>(), ArrayList<Chunk?>())
  private var front = -1

  fun attach() = swap(attach = true)

  fun swap(attach: Boolean = false) {
    assert(isMainThread())
    val r = chatModelSwap(ids(0), ids(1), attach) ?: return
    val head = r[0] as LongArray
    front = head[1].toInt()
    val n = head[2].toInt()
    val cs = chunks[front]
    while (cs.size > n) cs.removeAt(cs.size - 1)
    for (i in 0 until n) {
      val id = head[3 + i].toInt()
      val chunk = if (id == 0) null else (r[1 + i] as ByteBuffer?)?.let { Chunk(id, it.order(ByteOrder.nativeOrder())) } ?: cs.getOrNull(i)
      if (i < cs.size) cs[i] = chunk else cs.add(chunk)
    }
    val count = head[3 + n].toInt()
    Snapshot.withMutableSnapshot {
      if (attach) roots.values.forEach { it.version.intValue++ }
      for (j in 0 until count) roots[head[4 + n + 2 * j].toInt()]?.let { it.version.intValue++ }
    }
  }

  private fun ids(v: Int) = IntArray(chunks[v].size) { chunks[v][it]?.id ?: 0 }

  fun block(type: Int, id: Long): ModelBlock? {
    val cs = chunks.getOrNull(front) ?: return null
    val dir = cs.getOrNull(0)?.buffer ?: return null
    if (type >= dir.getInt(0)) return null
    val t = ModelLayout.DIR_TABLES + type * ModelLayout.TABLE_SIZE
    val index = cs.getOrNull(dir.getInt(t))?.buffer ?: return null
    val base = dir.getInt(t + ModelLayout.TABLE_OFF)
    val mask = dir.getInt(t + ModelLayout.TABLE_MASK)
    var slot = ((id * -7046029254386353131L) ushr 32).toInt() and mask
    while (true) {
      val e = base + slot * ModelLayout.ENTRY_SIZE
      if (index.getInt(e + ModelLayout.ENTRY_USED) == 0) return null
      if (index.getLong(e) == id) {
        val b = cs.getOrNull(index.getInt(e + ModelLayout.ENTRY_CHUNK))?.buffer ?: return null
        return ModelBlock(b, index.getInt(e + ModelLayout.ENTRY_OFF), index.getInt(e + ModelLayout.ENTRY_BLOCK_SIZE))
      }
      slot = (slot + 1) and mask
    }
  }
}
