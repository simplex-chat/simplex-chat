package chat.simplex.common.platform

import android.app.ActivityManager
import android.content.Context
import android.graphics.Bitmap
import android.util.LruCache
import android.webkit.MimeTypeMap
import androidx.compose.ui.graphics.*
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
import kotlin.math.min

internal actual val transientFailuresRecur: Boolean = !android.os.Process.is64Bit()

internal actual val errorPicture: ImageBitmap by lazy { errorBitmap.asImageBitmap() }

private val base64BitmapCache by lazy {
  val memoryClassMB = (androidAppContext.getSystemService(Context.ACTIVITY_SERVICE) as ActivityManager).memoryClass
  object : LruCache<String, ImageBitmap>(memoryClassMB * 1024 * 1024 / 8) {
    override fun sizeOf(key: String, value: ImageBitmap): Int = value.asAndroidBitmap().allocationByteCount
  }
}

actual fun cachedBase64Bitmap(base64ImageString: String): ImageBitmap? = base64BitmapCache[base64ImageString]

actual fun base64ToBitmap(base64ImageString: String, scope: PictureScope): ImageBitmap {
  base64BitmapCache[base64ImageString]?.let { return it }
  return try {
    decodeReceivedPicture(base64ImageString, base64ImageString, null, PictureOrigin.OthersPreview, pictureBox, scope)?.first?.also {
      if (it.asAndroidBitmap().allocationByteCount <= base64BitmapCache.maxSize() / 8) base64BitmapCache.put(base64ImageString, it)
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

actual fun resizeImageFileUri(uri: URI, maxSize: Int): String =
  imageFileDescriptor(uri)?.let { chatResizeImageFdUri(it, maxSize) } ?: ""

actual fun resizeImageFileData(uri: URI, maxSize: Int): String =
  imageFileDescriptor(uri)?.let { chatResizeImageFd(it, maxSize, -1) } ?: ""

actual fun prepareImageFile(uri: URI, options: PrepareImageOptions): PreparedPicture =
  imageFileDescriptor(uri)?.let { prepareImage(null, it, options) } ?: PreparedPicture.Transient("unable to open the file")

private fun imageFileDescriptor(uri: URI): Int? =
  try {
    androidAppContext.contentResolver.openFileDescriptor(uri.toUri(), "r")?.detachFd()
  } catch (e: Exception) {
    Log.e(TAG, "imageFileDescriptor error: ${e.stackTraceToString()}")
    null
  }
