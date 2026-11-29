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
import java.util.concurrent.atomic.AtomicLong
import javax.imageio.ImageIO

class FakeFrame(val color: Color, val durationMs: Int, val decodeMs: Long = 0, val fails: Boolean = false)

class FakeCoreImages {
  val opened: MutableList<PictureKey> = Collections.synchronizedList(mutableListOf())
  private val animations = ConcurrentHashMap<PictureSource, Pair<List<FakeFrame>, Int>>()
  private val displayP3Sources = ConcurrentHashMap.newKeySet<PictureSource>()
  private val handles = ConcurrentHashMap<Long, Session>()
  private val nextHandle = AtomicLong(1)
  private val open = chatImageOpen
  private val nextFrame = chatImageNextFrame
  private val rewind = chatImageRewind
  private val close = chatImageClose

  private class Session(val frames: List<BufferedImage>, val animation: List<FakeFrame>?) {
    var next = 0
  }

  fun install(): FakeCoreImages {
    chatImageOpen = ::openPicture
    chatImageNextFrame = ::writeFrame
    chatImageRewind = { handles[it]?.next = 0 }
    chatImageClose = { handles.remove(it) }
    clearImageCaches()
    return this
  }

  fun restore() {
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

  fun openHandles(): Int = handles.size

  private fun openPicture(source: PictureSource, maxSize: IntSize, info: IntArray): Long {
    opened += PictureKey(source, maxSize)
    val animation = animations[source]
    val (frames, loopCount) = if (animation != null) {
      List(animation.first.size) { BufferedImage(4, 4, BufferedImage.TYPE_INT_RGB) } to animation.second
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
      listOf(scaled(image, fitWithin(maxSize, IntSize(image.width, image.height)))) to 0
    }
    val handle = nextHandle.getAndIncrement()
    handles[handle] = Session(frames, animation?.first)
    val frame = frames.first()
    listOf(frame.width, frame.height, frames.size, loopCount, if (frame.colorModel.hasAlpha()) 1 else 0, 0, if (source in displayP3Sources) 1 else 0).forEachIndexed { i, v -> info[i] = v }
    return handle
  }

  private fun refuse(info: IntArray, status: Int): Long {
    info.fill(0)
    info[5] = status
    return 0
  }

  private fun writeFrame(handle: Long, bitmap: ImageBitmap): Int {
    val session = handles[handle] ?: return -1
    if (session.next >= session.frames.size) return -1
    val index = session.next++
    val canvas = Canvas(bitmap)
    val paint = Paint().apply { blendMode = BlendMode.Src }
    val animation = session.animation
    if (animation == null) {
      canvas.drawImage(session.frames[index].toComposeImageBitmap(), Offset.Zero, paint)
      return 0
    }
    val frame = animation[index]
    if (frame.decodeMs > 0) Thread.sleep(frame.decodeMs)
    if (frame.fails) return -1
    paint.color = androidx.compose.ui.graphics.Color(frame.color.rgb)
    canvas.drawRect(0f, 0f, bitmap.width.toFloat(), bitmap.height.toFloat(), paint)
    return frame.durationMs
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
