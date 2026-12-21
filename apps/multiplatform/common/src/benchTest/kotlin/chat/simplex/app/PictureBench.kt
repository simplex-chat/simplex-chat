package chat.simplex.app

import androidx.compose.runtime.*
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.platform.*
import kotlinx.coroutines.*
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean

const val BENCH_ANIMATION_WIDTH = 480
const val BENCH_ANIMATION_HEIGHT = 360
const val BENCH_ANIMATION_FRAMES = 30
const val BENCH_SECONDS = 5

fun benchGif(): ByteArray {
  val (width, height) = BENCH_ANIMATION_WIDTH to BENCH_ANIMATION_HEIGHT
  val out = ByteArrayOutputStream()
  fun short(v: Int) { out.write(v and 0xFF); out.write(v shr 8 and 0xFF) }
  out.write("GIF89a".toByteArray())
  short(width)
  short(height)
  out.write(byteArrayOf(0xF7.toByte(), 0, 0))
  for (i in 0 until 256) out.write(byteArrayOf((i * 7).toByte(), (255 - i).toByte(), (i * 3).toByte()))
  out.write(byteArrayOf(0x21, 0xFF.toByte(), 11) + "NETSCAPE2.0".toByteArray() + byteArrayOf(3, 1, 0, 0, 0))
  repeat(BENCH_ANIMATION_FRAMES) { frame ->
    out.write(byteArrayOf(0x21, 0xF9.toByte(), 4, 0))
    short(4)
    out.write(byteArrayOf(0, 0, 0x2C))
    short(0)
    short(0)
    short(width)
    short(height)
    out.write(byteArrayOf(0, 8))
    val pixels = IntArray(width * height) { i -> ((i % width + frame * 8) / 24 + (i / width) / 24 + (if ((i % width - frame * 12) * (i % width - frame * 12) + (i / width - 180) * (i / width - 180) < 1600) 128 else 0)) and 0xFF }
    val data = lzw(pixels)
    for (start in data.indices step 255) {
      val end = minOf(start + 255, data.size)
      out.write(end - start)
      out.write(data, start, end - start)
    }
    out.write(0)
  }
  out.write(0x3B)
  return out.toByteArray()
}

private fun lzw(pixels: IntArray): ByteArray {
  val clear = 256
  val end = 257
  val out = ByteArrayOutputStream()
  var bits = 9
  var maxCode = 1 shl bits
  var next = end + 1
  var buffer = 0
  var buffered = 0
  val codes = HashMap<Int, Int>()
  fun output(code: Int) {
    buffer = buffer or (code shl buffered)
    buffered += bits
    while (buffered >= 8) {
      out.write(buffer and 0xFF)
      buffer = buffer ushr 8
      buffered -= 8
    }
    if (next >= maxCode && bits < 12) {
      bits++
      maxCode = 1 shl bits
    }
  }
  output(clear)
  var prefix = pixels[0]
  for (i in 1 until pixels.size) {
    val pixel = pixels[i]
    val key = prefix shl 8 or pixel
    val code = codes[key]
    if (code != null) {
      prefix = code
    } else {
      output(prefix)
      prefix = pixel
      if (next >= 4095) {
        output(clear)
        codes.clear()
        next = end + 1
        bits = 9
        maxCode = 1 shl bits
      } else {
        codes[key] = next++
      }
    }
  }
  output(prefix)
  output(end)
  if (buffered > 0) out.write(buffer and 0xFF)
  return out.toByteArray()
}

fun coreDecode(source: String, box: IntSize): ImageBitmap =
  (decodePicture(source, null, if (source.startsWith("data:")) PictureOrigin.OthersPreview else PictureOrigin.Others, box) as PictureResult.Opened).value.first

fun previewWaits(preview: String, threads: Int, load: (() -> Unit)?): String {
  val running = AtomicBoolean(true)
  val pool = Executors.newFixedThreadPool(maxOf(threads, 1))
  if (load != null) repeat(threads) { pool.submit { while (running.get()) load() } }
  Thread.sleep(500)
  return try {
    val ms = List(40) {
      Thread.sleep(30)
      val start = System.nanoTime()
      coreDecode(preview, pictureBox)
      (System.nanoTime() - start) / 1e6
    }.sorted()
    "%.1f | %.1f | %.1f".format(ms[ms.size / 2], ms[ms.size * 95 / 100], ms.last())
  } finally {
    running.set(false)
    pool.shutdown()
    pool.awaitTermination(60, TimeUnit.SECONDS)
  }
}

fun playedFrames(gif: String) {
  val picture = openPicture(gif, null, PictureOrigin.Others, pictureBox) as PictureResult.Opened
  picture.value.use { player ->
    val frame = player.newFrame()
    repeat(BENCH_ANIMATION_FRAMES) { player.nextFrame(frame) }
  }
}

fun playAnimations(files: List<CryptoFile>, box: IntSize) {
  val stills = files.map { coreDecode(it.filePath, box) }
  val thread = Executors.newSingleThreadExecutor()
  val dispatcher = thread.asCoroutineDispatcher()
  val clock = BroadcastFrameClock()
  val scope = CoroutineScope(dispatcher + clock)
  val recomposer = Recomposer(scope.coroutineContext)
  scope.launch { recomposer.runRecomposeAndApplyChanges() }
  val composition = runBlocking(dispatcher) {
    Composition(UnitApplier(), recomposer).apply {
      setContent { files.forEachIndexed { i, file -> key(i) { rememberAnimatedImage(file, stills[i]) } } }
    }
  }
  val end = System.nanoTime() + BENCH_SECONDS * 1_000_000_000L
  while (System.nanoTime() < end) {
    Snapshot.sendApplyNotifications()
    clock.sendFrame(System.nanoTime())
    Thread.sleep(16)
  }
  runBlocking(dispatcher) { composition.dispose() }
  recomposer.cancel()
  scope.cancel()
  thread.shutdown()
}

private class UnitApplier : AbstractApplier<Unit>(Unit) {
  override fun insertTopDown(index: Int, instance: Unit) {}
  override fun insertBottomUp(index: Int, instance: Unit) {}
  override fun remove(index: Int, count: Int) {}
  override fun move(from: Int, to: Int, count: Int) {}
  override fun onClear() {}
}

fun residentMB(field: String): Long =
  File("/proc/self/status").readLines().first { it.startsWith("$field:") }.split(Regex("\\s+"))[1].toLong() / 1024
