package chat.simplex.common.platform

import android.app.ActivityManager
import android.content.Context
import android.graphics.Bitmap
import android.os.Build
import android.util.LruCache
import android.webkit.MimeTypeMap
import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntSize
import androidx.core.graphics.applyCanvas
import androidx.core.graphics.drawable.toBitmap
import androidx.core.graphics.scale
import boofcv.android.ConvertBitmap
import boofcv.struct.image.GrayU8
import chat.simplex.common.R
import chat.simplex.common.helpers.toUri
import chat.simplex.common.views.helpers.errorBitmap
import chat.simplex.common.views.helpers.getFileName
import java.io.ByteArrayOutputStream
import java.net.URI
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.Base64
import kotlin.concurrent.thread
import kotlin.math.min

internal actual val transientFailuresRecur: Boolean = !android.os.Process.is64Bit()

private const val MAX_OPENGL_PIPELINE_SIDE = 4096

internal actual val maxDrawnSide: Int = if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.P) MAX_SOURCE_SIDE else MAX_OPENGL_PIPELINE_SIDE

private const val WARM_UP_DECODES = 5

private const val WARM_DECODE_NANOS = 20_000_000L

private val warmsUpPreviews = !android.os.Process.is64Bit() && Build.SUPPORTED_ABIS.firstOrNull()?.startsWith("x86") == true

private val previewWarmUp: Unit by lazy {
  if (warmsUpPreviews) {
    try {
      previewWarmUpInputs().forEach { input -> (1..WARM_UP_DECODES).any { decodeNanos(input) < WARM_DECODE_NANOS } }
    } catch (e: Throwable) {
      Log.e(TAG, "previewWarmUp error: $e")
    }
  }
}

internal actual fun awaitPreviewWarmUp() = previewWarmUp

fun startPreviewWarmUp() {
  if (warmsUpPreviews) thread(name = "preview warm-up") { previewWarmUp }
}

fun previewWarmUpInputs(): List<String> {
  val bitmap = Bitmap.createBitmap(8, 8, Bitmap.Config.ARGB_8888).apply { for (y in 0 until 8) for (x in 0 until 8) setPixel(x, y, android.graphics.Color.rgb(x * 32, y * 32, 128)) }
  @Suppress("DEPRECATION") val webp = if (Build.VERSION.SDK_INT >= 30) Bitmap.CompressFormat.WEBP_LOSSY else Bitmap.CompressFormat.WEBP
  val encoded = listOf("jpeg" to Bitmap.CompressFormat.JPEG, "png" to Bitmap.CompressFormat.PNG, "webp" to webp).map { (type, format) ->
    type to ByteArrayOutputStream().also { bitmap.compress(format, 90, it) }.toByteArray()
  }
  val gif = ByteBuffer.allocate(35).order(ByteOrder.LITTLE_ENDIAN).put("GIF89a".toByteArray()).putShort(1).putShort(1)
    .put(byteArrayOf(0x80.toByte(), 0, 0, 0, 0, 0, -1, -1, -1, 0x2C)).putInt(0).putShort(1).putShort(1).put(byteArrayOf(0, 2, 2, 0x44, 1, 0, 0x3B)).array()
  val bmp = ByteBuffer.allocate(58).order(ByteOrder.LITTLE_ENDIAN).put("BM".toByteArray()).putInt(58).putInt(0).putInt(54).putInt(40).putInt(1).putInt(1).putShort(1).putShort(24)
    .putInt(0).putInt(4).putInt(0).putInt(0).putInt(0).putInt(0).put(byteArrayOf(0x40, 0x80.toByte(), 0xC0.toByte(), 0)).array()
  val tiff = ByteBuffer.allocate(125).order(ByteOrder.LITTLE_ENDIAN).put("II*\u0000".toByteArray()).putInt(8).putShort(9).apply {
    listOf(256 to 1, 257 to 1, 258 to 8, 259 to 1, 262 to 2, 273 to 122, 277 to 3, 278 to 1, 279 to 3).forEach { (tag, value) ->
      putShort(tag.toShort()).putShort((if (tag == 273 || tag == 279) 4 else 3).toShort()).putInt(1).putInt(value)
    }
  }.putInt(0).put(byteArrayOf(0xC0.toByte(), 0x80.toByte(), 0x40)).array()
  return (encoded + listOf("gif" to gif, "bmp" to bmp, "tiff" to tiff)).map { (type, bytes) -> "data:image/$type;base64," + Base64.getEncoder().encodeToString(bytes) }
}

private fun decodeNanos(dataUri: String): Long {
  val start = System.nanoTime()
  (openPicture(dataUri, null, PictureOrigin.Others, pictureBox) as? PictureResult.Opened)?.value?.use { it.nextFrame(it.newFrame()) }
  return System.nanoTime() - start
}

internal actual val errorPicture: ImageBitmap by lazy { errorBitmap.asImageBitmap() }

private val base64BitmapCache by lazy {
  val memoryClassMB = (androidAppContext.getSystemService(Context.ACTIVITY_SERVICE) as ActivityManager).memoryClass
  object : LruCache<PreviewKey, ImageBitmap>(memoryClassMB * 1024 * 1024 / 8) {
    override fun sizeOf(key: PreviewKey, value: ImageBitmap): Int = value.asAndroidBitmap().allocationByteCount
  }
}

actual fun cachedBase64Bitmap(base64ImageString: String, box: IntSize): ImageBitmap? = base64BitmapCache[PreviewKey(base64ImageString, box)]

actual fun cachedBase64Bitmaps(base64ImageString: String): List<Pair<IntSize, ImageBitmap>> =
  base64BitmapCache.snapshot().mapNotNull { (key, preview) -> if (key.dataUri == base64ImageString) key.box to preview else null }

actual fun base64ToBitmap(base64ImageString: String, scope: PictureScope, box: IntSize): ImageBitmap {
  val key = PreviewKey(base64ImageString, box)
  base64BitmapCache[key]?.let { return it }
  return try {
    decodeReceivedPicture(base64ImageString, base64ImageString, null, PictureOrigin.OthersPreview, box, scope)?.first?.also {
      if (it.asAndroidBitmap().allocationByteCount <= base64BitmapCache.maxSize() / 8) base64BitmapCache.put(key, it)
    } ?: errorPicture
  } catch (e: Exception) {
    Log.e(TAG, "base64ToBitmap error: $e")
    errorPicture
  }
}

// Inspired by https://github.com/MakeItEasyDev/Jetpack-Compose-Capture-Image-Or-Choose-from-Gallery
actual fun cropToSquare(image: ImageBitmap): ImageBitmap {
  var xOffset = 0
  var yOffset = 0
  val side = min(image.height, image.width)
  if (image.height < image.width) {
    xOffset = (image.width - side) / 2
  } else {
    yOffset = (image.height - side) / 2
  }
  return Bitmap.createBitmap(image.asAndroidBitmap(), xOffset, yOffset, side, side).asImageBitmap()
}

fun Bitmap.clipToCircle(): Bitmap {
  val circle = Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888)
  val path = android.graphics.Path()
  path.addCircle(width / 2f, height / 2f, min(width, height) / 2f, android.graphics.Path.Direction.CCW)
  val canvas = android.graphics.Canvas(circle)
  canvas.clipPath(path)
  canvas.drawBitmap(this, 0f, 0f, null)
  return circle
}

actual fun compressImageData(bitmap: ImageBitmap, usePng: Boolean): ByteArrayOutputStream {
  val stream = ByteArrayOutputStream()
  bitmap.asAndroidBitmap().compress(if (!usePng) Bitmap.CompressFormat.JPEG else Bitmap.CompressFormat.PNG, 85, stream)
  return stream
}

actual fun GrayU8.toImageBitmap(): ImageBitmap = ConvertBitmap.grayToBitmap(this, Bitmap.Config.RGB_565).asImageBitmap()

actual fun ImageBitmap.hasAlpha(): Boolean = hasAlpha

actual fun ImageBitmap.addLogo(size: Float): ImageBitmap = asAndroidBitmap().applyCanvas {
  val radius = (width * size) / 2
  val paint = android.graphics.Paint()
  paint.color = android.graphics.Color.WHITE
  drawCircle(width / 2f, height / 2f, radius, paint)
  val logo = androidAppContext.resources.getDrawable(R.drawable.icon_foreground_android_common, null).toBitmap()
  val logoSize = (width * size * 1.5).toInt()
  translate((width - logoSize) / 2f, (height - logoSize) / 2f)
  drawBitmap(logo, null, android.graphics.Rect(0, 0, logoSize, logoSize), null)
}.asImageBitmap()

actual fun ImageBitmap.scale(width: Int, height: Int): ImageBitmap = asAndroidBitmap().scale(width, height).asImageBitmap()

actual fun isImage(uri: URI): Boolean =
  MimeTypeMap.getSingleton().getMimeTypeFromExtension(getFileName(uri)?.split(".")?.last())?.contains("image/") == true

internal actual fun writeFrame(image: Long, frame: ImageBitmap): Int = chatImageNextFrameBitmap(image, frame.asAndroidBitmap())

actual fun prepareImageFile(uri: URI, options: PrepareImageOptions): PreparedPicture =
  imageFileDescriptor(uri)?.let { prepareImage(null, it, options) } ?: PreparedPicture.Transient("unable to open the file")

private fun imageFileDescriptor(uri: URI): Int? =
  try {
    androidAppContext.contentResolver.openFileDescriptor(uri.toUri(), "r")?.detachFd()
  } catch (e: Exception) {
    Log.e(TAG, "imageFileDescriptor error: ${e.stackTraceToString()}")
    null
  }
