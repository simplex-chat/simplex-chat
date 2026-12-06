package chat.simplex.app

import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.BlendMode
import androidx.compose.ui.graphics.Canvas
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.Paint
import androidx.compose.ui.graphics.asSkiaBitmap
import androidx.compose.ui.graphics.toComposeImageBitmap
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.clearImageCaches
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.int
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import org.jetbrains.skia.ColorType
import java.awt.Color
import java.awt.RenderingHints
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicLong
import javax.imageio.ImageIO
import kotlin.test.assertEquals

class FakeFrame(val color: Color, val durationMs: Int, val decodeMs: Long = 0, val fails: Boolean = false)

class FakeCoreImages {
  val opened: MutableList<PictureKey> = Collections.synchronizedList(mutableListOf())
  private val unrecorded: MutableList<PictureKey> = Collections.synchronizedList(mutableListOf())
  private val animations = ConcurrentHashMap<PictureSource, Pair<List<FakeFrame>, Int>>()
  private val displayP3Sources = ConcurrentHashMap.newKeySet<PictureSource>()
  private val refused = ConcurrentHashMap.newKeySet<PictureKey>()
  private val refusedOnce = ConcurrentHashMap.newKeySet<PictureKey>()
  private val held = ConcurrentHashMap<PictureSource, CountDownLatch>()
  private val frameErrors = ConcurrentLinkedQueue<Throwable>()
  private val handles = ConcurrentHashMap<Long, Session>()
  private val nextHandle = AtomicLong(1)
  private val open = chatImageOpen
  private val nextFrame = chatImageNextFrame
  private val close = chatImageClose

  private sealed class Session {
    class Still(val frame: BufferedImage) : Session()
    class Animation(val frames: List<FakeFrame>) : Session() {
      var next = 0
      var stopped = false
    }
    class Recorded(val frames: List<RecordedFrame>) : Session() {
      var next = 0
    }
  }

  fun install(): FakeCoreImages {
    chatImageOpen = ::openPicture
    chatImageNextFrame = ::writeFrame
    chatImageClose = { handles.remove(it) }
    clearImageCaches()
    return this
  }

  fun restore() {
    held.values.forEach { it.countDown() }
    chatImageOpen = open
    chatImageNextFrame = nextFrame
    chatImageClose = close
    clearImageCaches()
    assertEquals(listOf(), unrecorded.toList(), "recorded pictures opened within a size without a recording")
  }

  fun animate(source: PictureSource, frames: List<FakeFrame>, loopCount: Int = 0) {
    animations[source] = frames to loopCount
  }

  fun tagDisplayP3(source: PictureSource) {
    displayP3Sources += source
  }

  fun refuseOpen(key: PictureKey) {
    refused += key
  }

  fun refuseNextOpen(key: PictureKey) {
    refusedOnce += key
  }

  fun hold(source: PictureSource): CountDownLatch = CountDownLatch(1).also { held[source] = it }

  fun throwOnNextFrame(error: Throwable) {
    frameErrors += error
  }

  fun openHandles(): Int = handles.size

  private fun openPicture(source: PictureSource, maxSize: IntSize, info: IntArray): Long {
    val key = PictureKey(source, maxSize)
    opened += key
    held[source]?.await()
    if (key in refused || refusedOnce.remove(key)) return refuse(info, 2)
    val animation = animations[source]
    val recorded = if (animation == null) recordedOpens(source) else null
    val (session, fields) = when {
      animation != null -> Session.Animation(animation.first) to listOf(4, 4, animation.first.size, animation.second, 1, 0, colourProfile(source))
      recorded != null -> {
        val result = recorded["${maxSize.width}x${maxSize.height}"] ?: return refuse(info, 2).also { unrecorded += key }
        if (result.info[5] == 1 || result.info[5] == 2) return refuse(info, result.info[5])
        Session.Recorded(result.frames) to result.info
      }
      else -> {
        val data = bytes(source) ?: return refuse(info, 2)
        if (ImageFileType.entries.none { it.matches(data) }) return refuse(info, 1)
        val image = try {
          ImageIO.read(ByteArrayInputStream(data))
        } catch (e: Exception) {
          null
        } ?: return refuse(info, 2)
        val limit = if (source is PictureSource.PickedFile) 1L shl 28 else 4320L * 4320
        if (image.width.toLong() * image.height > limit) return refuse(info, 2)
        val frame = scaled(image, fitWithin(maxSize, IntSize(image.width, image.height)))
        Session.Still(frame) to listOf(frame.width, frame.height, 1, 1, if (frame.colorModel.hasAlpha()) 1 else 0, 0, colourProfile(source))
      }
    }
    val handle = nextHandle.getAndIncrement()
    handles[handle] = session
    fields.forEachIndexed { i, v -> info[i] = v }
    return handle
  }

  private fun colourProfile(source: PictureSource): Int = if (source in displayP3Sources) 1 else 0

  private fun recordedOpens(source: PictureSource): Map<String, RecordedOpen>? {
    val pictures = recording.getValue(source.recordedFunction)
    return if (source is PictureSource.DataUri) pictures[source.uri]
    else bytes(source)?.let { data -> recordedFiles.firstOrNull { it.second.contentEquals(data) } }?.let { pictures[it.first] }
  }

  private fun refuse(info: IntArray, status: Int): Long {
    info.fill(0)
    info[5] = status
    return 0
  }

  private fun writeFrame(handle: Long, bitmap: ImageBitmap): Int {
    frameErrors.poll()?.let { throw it }
    val paint = Paint().apply { blendMode = BlendMode.Src }
    return when (val session = handles[handle]) {
      is Session.Still -> {
        Canvas(bitmap).drawImage(session.frame.toComposeImageBitmap(), Offset.Zero, paint)
        0
      }
      is Session.Animation -> {
        if (session.stopped) return -1
        val frame = session.frames[session.next]
        session.next = (session.next + 1) % session.frames.size
        if (frame.decodeMs > 0) Thread.sleep(frame.decodeMs)
        if (frame.fails) {
          session.stopped = true
          return -1
        }
        paint.color = androidx.compose.ui.graphics.Color(frame.color.rgb)
        Canvas(bitmap).drawRect(0f, 0f, bitmap.width.toFloat(), bitmap.height.toFloat(), paint)
        frame.durationMs
      }
      is Session.Recorded -> {
        val frame = session.frames[session.next]
        session.next = (session.next + 1) % session.frames.size
        frame.writeInto(bitmap)
      }
      null -> -1
    }
  }

  private fun bytes(source: PictureSource): ByteArray? = when (source) {
    is PictureSource.ChatFile -> if (source.cryptoArgs == null) File(source.path).readBytes() else null
    is PictureSource.PickedFile -> source.file.readBytes()
    is PictureSource.DataUri ->
      if (source.uri.startsWith("data:image/") && source.uri.contains(";base64,")) Base64.getDecoder().decode(source.uri.substringAfter(";base64,"))
      else null
  }

  private fun scaled(image: BufferedImage, size: IntSize): BufferedImage {
    if (size.width == image.width && size.height == image.height) return image
    val type = if (image.colorModel.hasAlpha()) BufferedImage.TYPE_INT_ARGB else BufferedImage.TYPE_INT_RGB
    return BufferedImage(size.width, size.height, type).also {
      val graphics = it.createGraphics()
      graphics.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BILINEAR)
      graphics.drawImage(image, 0, 0, size.width, size.height, null)
      graphics.dispose()
    }
  }
}

class RecordedFrame(val durationMs: Int, val rgba: ByteArray?, val bgra: ByteArray?) {
  fun writeInto(frame: ImageBitmap): Int {
    val bitmap = frame.asSkiaBitmap()
    val pixels = when (bitmap.colorType) {
      ColorType.RGBA_8888 -> rgba
      ColorType.BGRA_8888 -> bgra
      else -> return -1
    }
    if (pixels != null) bitmap.installPixels(bitmap.imageInfo, pixels, frame.width * 4)
    return durationMs
  }
}

class RecordedOpen(val info: List<Int>, val frames: List<RecordedFrame>)

private val recording: Map<String, Map<String, Map<String, RecordedOpen>>> by lazy {
  Json.parseToJsonElement(fixtureText("images/open-frames")).jsonObject.mapValues { (_, pictures) ->
    pictures.jsonObject.mapValues { (_, boxes) -> boxes.jsonObject.mapValues { (_, open) -> recordedOpen(open.jsonObject) } }
  }
}

private fun recordedOpen(open: JsonObject): RecordedOpen =
  RecordedOpen(
    open.getValue("info").jsonArray.map { it.jsonPrimitive.int },
    open.getValue("frames").jsonArray.map { it.jsonObject }.map { RecordedFrame(it.getValue("duration").jsonPrimitive.int, it.base64("rgba"), it.base64("bgra")) }
  )

private fun JsonObject.base64(name: String): ByteArray? = get(name)?.jsonPrimitive?.content?.let { Base64.getDecoder().decode(it) }

private val recordedFiles: List<Pair<String, ByteArray>> by lazy {
  recording.getValue("chat_image_open_file").keys.map { it to fixtureFile(it) }.filter { it.second.exists() }.map { it.first to it.second.readBytes() }
}

private val PictureSource.recordedFunction: String
  get() = when (this) {
    is PictureSource.ChatFile -> "chat_image_open_file"
    is PictureSource.PickedFile -> "chat_image_open_picked_file"
    is PictureSource.DataUri -> "chat_image_open_data_uri"
  }

private val recordedDataUris: Set<String> get() = recording.getValue("chat_image_open_data_uri").keys

val recordedGifUri: String get() = recordedDataUris.single { it.startsWith("data:image/gif") }

fun recordedDataUri(format: String): String = recordedDataUris.single { it.startsWith("data:image/$format;") }

val recordedRotatedJpegUri: String get() = recordedDataUris.filter { it.startsWith("data:image/jpg") }.maxBy { it.length }

fun fixtureFile(name: String): File = File("../../../tests/fixtures/$name").canonicalFile

fun <T> withFakeCoreImages(block: (FakeCoreImages) -> T): T {
  val fake = FakeCoreImages().install()
  try {
    return block(fake)
  } finally {
    fake.restore()
  }
}

fun pngDataUri(png: ByteArray): String = "data:image/png;base64," + Base64.getEncoder().encodeToString(png)

fun loadedPicture(png: ByteArray, maxSize: IntSize = MAX_PICTURE_SIZE): LoadedPicture =
  loadedPicture(PictureKey(PictureSource.DataUri(pngDataUri(png)), maxSize))

fun loadedPicture(key: PictureKey): LoadedPicture {
  val decoded = decodePicture(key)
  check(decoded is PictureResult.Opened) { "picture not decoded" }
  return LoadedPicture(key, decoded.value)
}
