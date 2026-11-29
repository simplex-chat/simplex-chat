package chat.simplex.app

import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.BlendMode
import androidx.compose.ui.graphics.Canvas
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.Paint
import androidx.compose.ui.graphics.toComposeImageBitmap
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.clearImageCaches
import java.awt.Color
import java.awt.RenderingHints
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicLong
import javax.imageio.ImageIO

class FakeFrame(val color: Color, val durationMs: Int, val decodeMs: Long = 0, val fails: Boolean = false)

class FakeCoreImages {
  val opened: MutableList<PictureKey> = Collections.synchronizedList(mutableListOf())
  private val animations = ConcurrentHashMap<PictureSource, Pair<List<FakeFrame>, Int>>()
  private val displayP3Sources = ConcurrentHashMap.newKeySet<PictureSource>()
  private val held = ConcurrentHashMap<PictureSource, CountDownLatch>()
  private val handles = ConcurrentHashMap<Long, Session>()
  private val nextHandle = AtomicLong(1)
  private val open = chatImageOpen
  private val nextFrame = chatImageNextFrame
  private val rewind = chatImageRewind
  private val close = chatImageClose

  private sealed class Session {
    class Still(val frame: BufferedImage) : Session()
    class Animation(val frames: List<FakeFrame>) : Session() {
      var next = 0
      var stopped = false
    }
  }

  fun install(): FakeCoreImages {
    chatImageOpen = ::openPicture
    chatImageNextFrame = ::writeFrame
    chatImageRewind = { (handles[it] as? Session.Animation)?.next = 0 }
    chatImageClose = { handles.remove(it) }
    clearImageCaches()
    return this
  }

  fun restore() {
    held.values.forEach { it.countDown() }
    chatImageOpen = open
    chatImageNextFrame = nextFrame
    chatImageRewind = rewind
    chatImageClose = close
    clearImageCaches()
  }

  fun animate(source: PictureSource, frames: List<FakeFrame>, loopCount: Int = 0) {
    animations[source] = frames to loopCount
  }

  fun tagDisplayP3(source: PictureSource) {
    displayP3Sources += source
  }

  fun hold(source: PictureSource): CountDownLatch = CountDownLatch(1).also { held[source] = it }

  fun openHandles(): Int = handles.size

  private fun openPicture(source: PictureSource, maxSize: IntSize, info: IntArray): Long {
    opened += PictureKey(source, maxSize)
    held[source]?.await()
    val animation = animations[source]
    val (session, fields) = if (animation != null) {
      Session.Animation(animation.first) to listOf(4, 4, animation.first.size, animation.second, 1)
    } else {
      val data = bytes(source) ?: return refuse(info, 2)
      if (CORE_FORMATS.none { it.matches(data) }) return refuse(info, 1)
      val image = try {
        ImageIO.read(ByteArrayInputStream(data))
      } catch (e: Exception) {
        null
      } ?: return refuse(info, 2)
      val limit = if (source is PictureSource.PickedFile) 1L shl 28 else 4320L * 4320
      if (image.width.toLong() * image.height > limit) return refuse(info, 2)
      val frame = scaled(image, fitWithin(maxSize, IntSize(image.width, image.height)))
      Session.Still(frame) to listOf(frame.width, frame.height, 1, 1, if (frame.colorModel.hasAlpha()) 1 else 0)
    }
    val handle = nextHandle.getAndIncrement()
    handles[handle] = session
    (fields + listOf(0, if (source in displayP3Sources) 1 else 0)).forEachIndexed { i, v -> info[i] = v }
    return handle
  }

  private fun refuse(info: IntArray, status: Int): Long {
    info.fill(0)
    info[5] = status
    return 0
  }

  private fun writeFrame(handle: Long, bitmap: ImageBitmap): Int {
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
      null -> -1
    }
  }

  private fun bytes(source: PictureSource): ByteArray? = when (source) {
    is PictureSource.ChatFile -> if (source.cryptoArgs == null) File(source.path).readBytes() else null
    is PictureSource.PickedFile -> File(source.uri).readBytes()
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

private val CORE_FORMATS = listOf(ImageFileType.JPEG, ImageFileType.PNG, ImageFileType.GIF, ImageFileType.WEBP)

fun <T> withFakeCoreImages(block: (FakeCoreImages) -> T): T {
  val fake = FakeCoreImages().install()
  try {
    return block(fake)
  } finally {
    fake.restore()
  }
}

fun pngDataUri(png: ByteArray): String = "data:image/png;base64," + Base64.getEncoder().encodeToString(png)

fun loadedPicture(png: ByteArray, maxSize: IntSize = MAX_PICTURE_SIZE): LoadedPicture {
  val key = PictureKey(PictureSource.DataUri(pngDataUri(png)), maxSize)
  val decoded = decodePicture(key)
  check(decoded is PictureResult.Opened) { "picture not decoded" }
  return LoadedPicture(key, decoded.value)
}
