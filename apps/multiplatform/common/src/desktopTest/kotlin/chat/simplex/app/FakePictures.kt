package chat.simplex.app

import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.platform.chatImageClose
import chat.simplex.common.platform.chatImageNextFrame
import chat.simplex.common.platform.chatImageOpen
import org.jetbrains.skia.Bitmap
import org.jetbrains.skia.Codec
import org.jetbrains.skia.ColorAlphaType
import org.jetbrains.skia.Data
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicLong
import kotlin.math.roundToInt

class FakePictures(private val status: (String) -> Int? = { null }) : AutoCloseable {
  val opened: MutableList<String> = Collections.synchronizedList(mutableListOf())
  val frames: MutableList<Long> = Collections.synchronizedList(mutableListOf())
  var frameDelayMs = 0L
  private val pictures = ConcurrentHashMap<Long, Picture>()
  private val handles = AtomicLong()
  private val open = chatImageOpen
  private val nextFrame = chatImageNextFrame
  private val closePicture = chatImageClose

  private class Picture(val codec: Codec, var frame: Int)

  init {
    chatImageOpen = { source, _, _, _, maxWidth, maxHeight, info -> openPicture(source, maxWidth, maxHeight, info) }
    chatImageNextFrame = ::writeFrame
    chatImageClose = { pictures.remove(it)?.codec?.close() }
  }

  val openPictures: Int get() = pictures.size

  private fun openPicture(source: String, maxWidth: Int, maxHeight: Int, info: IntArray): Long {
    opened += source
    val refusal = status(source)
    if (refusal != null && refusal !in listOf(0, 3, 4)) {
      info[0] = refusal
      return 0
    }
    val bytes = if (source.startsWith("data:")) Base64.getDecoder().decode(source.substringAfter(";base64,")) else File(source).readBytes()
    val codec = Codec.makeFromData(Data.makeFromBytes(bytes))
    if (maxWidth == 0 && maxHeight == 0) {
      intArrayOf(refusal ?: if (codec.frameCount > 1) 4 else 0, codec.width, codec.height, codec.frameCount, 0, 0, 0).copyInto(info)
      codec.close()
      return 0
    }
    val scale = minOf(1.0, maxWidth.toDouble() / codec.width, maxHeight.toDouble() / codec.height)
    val handle = handles.incrementAndGet()
    pictures[handle] = Picture(codec, 0)
    val shownAs = refusal ?: if (codec.frameCount > 1) 4 else 0
    intArrayOf(shownAs, maxOf(1, (codec.width * scale).roundToInt()), maxOf(1, (codec.height * scale).roundToInt()), codec.frameCount, 0, 1, 0).copyInto(info)
    return handle
  }

  private fun writeFrame(image: Long, frame: ImageBitmap): Int {
    val picture = pictures[image] ?: return -1
    frames += image
    Thread.sleep(frameDelayMs)
    val index = picture.frame
    val bitmap = Bitmap().apply { allocPixels(picture.codec.imageInfo.withColorAlphaType(ColorAlphaType.PREMUL)) }
    picture.codec.readPixels(bitmap, index)
    picture.frame = (index + 1) % picture.codec.frameCount
    Canvas(frame).drawImageRect(bitmap.asComposeImageBitmap(), dstSize = IntSize(frame.width, frame.height), paint = Paint())
    frame.asSkiaBitmap().notifyPixelsChanged()
    return if (picture.codec.frameCount > 1) picture.codec.getFrameInfo(index).duration else 0
  }

  override fun close() {
    chatImageOpen = open
    chatImageNextFrame = nextFrame
    chatImageClose = closePicture
  }
}
