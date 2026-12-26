package chat.simplex.common.platform

import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntOffset
import androidx.compose.ui.unit.IntSize
import boofcv.io.image.ConvertBufferedImage
import boofcv.struct.image.GrayU8
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.MAX_FILE_SIZE_XFTP
import chat.simplex.common.views.helpers.copyInputStreamToFile
import chat.simplex.common.views.helpers.generalGetString
import chat.simplex.res.*
import org.jetbrains.skia.ColorType
import java.awt.RenderingHints
import java.awt.Toolkit
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.SystemFlavorMap
import java.awt.datatransfer.Transferable
import java.awt.geom.AffineTransform
import java.awt.image.AffineTransformOp
import java.awt.image.BufferedImage
import java.io.*
import java.net.URI
import java.util.*
import javax.imageio.*
import javax.imageio.stream.MemoryCacheImageOutputStream

internal actual val errorPicture: ImageBitmap by lazy {
  ImageIO.read(ByteArrayInputStream(Base64.getMimeDecoder().decode("iVBORw0KGgoAAAANSUhEUgAAAEAAAABACAYAAACqaXHeAAAAAXNSR0IArs4c6QAAAKVJREFUeF7t1kENACEUQ0FQhnVQ9lfGO+xggITQdvbMzArPey+8fa3tAfwAEdABZQspQStgBssEcgAIkSAJkiAJljtEgiRIgmUCSZAESZAESZAEyx0iQRIkwTKBJEiCv5fgvTd1wDmn7QAP4AeIgA4oW0gJWgEzWCZwbQ7gAA7ggLKFOIADOKBMIAeAEAmSIAmSYLlDJEiCJFgmkARJkARJ8N8S/ADTZUewBvnTOQAAAABJRU5ErkJggg=="))).toComposeImageBitmap()
}

internal class BitmapCache<K, V>(private val maxBytes: Long, private val bitmap: (V) -> ImageBitmap) {
  private val entries = LinkedHashMap<K, V>(16, 0.75f, true)
  private var bytes = 0L

  @Synchronized
  operator fun get(key: K): V? = entries[key]

  @Synchronized
  operator fun set(key: K, value: V) {
    entries.put(key, value)?.let { bytes -= bytesOf(it) }
    bytes += bytesOf(value)
    val eldest = entries.values.iterator()
    while (bytes > maxBytes && eldest.hasNext()) {
      bytes -= bytesOf(eldest.next())
      eldest.remove()
    }
  }

  @Synchronized
  fun <R> mapNotNull(transform: (K, V) -> R?): List<R> = entries.mapNotNull { (key, value) -> transform(key, value) }

  @Synchronized
  fun clear() {
    entries.clear()
    bytes = 0
  }

  private fun bytesOf(value: V): Long = bitmap(value).let { it.width.toLong() * it.height * 4 }
}

internal actual val transientFailuresRecur: Boolean = false

internal actual val maxDrawnSide: Int = MAX_SOURCE_SIDE

internal actual fun awaitPreviewWarmUp() {}

private val base64BitmapCache = BitmapCache<PreviewKey, ImageBitmap>(64L shl 20) { it }

actual fun cachedBase64Bitmap(base64ImageString: String, box: IntSize): ImageBitmap? = base64BitmapCache[PreviewKey(base64ImageString, box)]

actual fun cachedBase64Bitmaps(base64ImageString: String): List<Pair<IntSize, ImageBitmap>> =
  base64BitmapCache.mapNotNull { key, preview -> if (key.dataUri == base64ImageString) key.box to preview else null }

actual fun base64ToBitmap(base64ImageString: String, scope: PictureScope, box: IntSize): ImageBitmap {
  val key = PreviewKey(base64ImageString, box)
  base64BitmapCache[key]?.let { return it }
  return try {
    decodeReceivedPicture(base64ImageString, base64ImageString, null, PictureOrigin.OthersPreview, box, scope)?.first?.also {
      base64BitmapCache[key] = it
    } ?: errorPicture
  } catch (e: Throwable) {
    Log.e(TAG, "base64ToBitmap error: $e")
    errorPicture
  }
}

actual fun cropToSquare(image: ImageBitmap): ImageBitmap {
  var xOffset = 0
  var yOffset = 0
  val side = kotlin.math.min(image.height, image.width)
  if (image.height < image.width) {
    xOffset = (image.width - side) / 2
  } else {
    yOffset = (image.height - side) / 2
  }
  val croppedImage = ImageBitmap(side, side)
  val canvas = Canvas(croppedImage)
  canvas.drawImageRect(
    image,
    srcOffset = IntOffset(xOffset, yOffset),
    srcSize = IntSize(side, side),
    dstSize = IntSize(side, side),
    paint = Paint()
  )
  return croppedImage
}

actual fun compressImageData(bitmap: ImageBitmap, usePng: Boolean): ByteArrayOutputStream {
  val writer = ImageIO.getImageWritersByFormatName(if (usePng) "png" else "jpg").next()
  val writeParam = writer.defaultWriteParam
  writeParam.compressionMode = ImageWriteParam.MODE_EXPLICIT
  writeParam.compressionQuality = 0.85f
  val stream = ByteArrayOutputStream()
  writer.output = MemoryCacheImageOutputStream(stream)
  val outputImage = IIOImage(if (usePng) bitmap.toAwtImage() else removeAlphaChannel(bitmap.toAwtImage()), null, null)
  writer.write(null, outputImage, writeParam)
  writer.dispose()
  stream.flush()
  return stream
}

private fun removeAlphaChannel(img: BufferedImage): BufferedImage {
  if (!img.colorModel.hasAlpha()) return img
  val target = BufferedImage(img.width, img.height, BufferedImage.TYPE_INT_RGB)
  val g = target.createGraphics()
  g.fillRect(0, 0, img.width, img.height)
  g.drawImage(img, 0, 0, null)
  g.dispose()
  return target
}

actual fun GrayU8.toImageBitmap(): ImageBitmap = ConvertBufferedImage.extractBuffered(this).toComposeImageBitmap()

actual fun ImageBitmap.hasAlpha(): Boolean {
  val map = toPixelMap()
  var y = 0
  while (y < height) {
    var x = 0
    while (x < width) {
      if (map[x, y].alpha < 1f) return true
      x++
    }
    y++
  }
  return false
}

actual fun ImageBitmap.addLogo(size: Float): ImageBitmap {
  val radius = (width * size).toInt()
  val logoSize = (width * size * 1.5).toInt()
  val logo: BufferedImage = MR.images.icon_foreground_common.image
  val original = toAwtImage()
  val withLogo = BufferedImage(width, height, original.type)
  val g = withLogo.createGraphics()
  g.setRenderingHint(
    RenderingHints.KEY_INTERPOLATION,
    RenderingHints.VALUE_INTERPOLATION_BILINEAR
  )
  g.drawImage(original, 0, 0, width, height, 0, 0, original.width, original.height, null)
  g.fillRoundRect(width / 2 - radius / 2, height / 2 - radius / 2, radius, radius, radius, radius)
  g.drawImage(logo, (width - logoSize) / 2, (height - logoSize) / 2, logoSize, logoSize, null)
  g.dispose()

  return withLogo.toComposeImageBitmap()
}

actual fun ImageBitmap.scale(width: Int, height: Int): ImageBitmap {
  val original = toAwtImage()
  val resized = BufferedImage(width, height, original.type)
  val g = resized.createGraphics()
  g.setRenderingHint(
    RenderingHints.KEY_INTERPOLATION,
    RenderingHints.VALUE_INTERPOLATION_BILINEAR
  )
  g.drawImage(original, 0, 0, width, height, 0, 0, original.width, original.height, null)
  g.dispose()
  return resized.toComposeImageBitmap()
}

// LALAL
actual fun isImage(uri: URI): Boolean {
  val path = uri.toFile().path.lowercase()
  return path.endsWith(".gif") ||
      path.endsWith(".webp") ||
      path.endsWith(".png") ||
      path.endsWith(".jpg") ||
      path.endsWith(".jpeg") ||
      path.endsWith(".tif") ||
      path.endsWith(".tiff") ||
      path.endsWith(".bmp")
}

internal actual fun writeFrame(image: Long, frame: ImageBitmap): Int {
  val bitmap = frame.asSkiaBitmap()
  val pixels = bitmap.peekPixels() ?: return -1
  return try {
    chatImageNextFramePixels(image, pixels.addr, pixels.rowBytes, bitmap.height, if (bitmap.imageInfo.colorType == ColorType.BGRA_8888) 1 else 0)
  } finally {
    pixels.close()
    bitmap.notifyPixelsChanged()
  }
}

actual fun prepareImageFile(uri: URI, options: PrepareImageOptions): PreparedPicture = prepareImage(uri.toFile().absolutePath, -1, options)

private val transferredPictureTypes = listOf("image/png" to "png", "image/jpeg" to "jpg", "image/gif" to "gif", "image/webp" to "webp", "image/bmp" to "bmp", "image/tiff" to "tiff")

private val windowsBitmapFlavor = DataFlavor("image/x-dib; class=java.io.InputStream")

fun mapPictureFormatsToBytes() {
  (SystemFlavorMap.getDefaultFlavorMap() as SystemFlavorMap).run {
    addFlavorForUnencodedNative("PNG", DataFlavor("image/png; class=java.io.InputStream"))
    addFlavorForUnencodedNative("JFIF", DataFlavor("image/jpeg; class=java.io.InputStream"))
    addFlavorForUnencodedNative("DIB", windowsBitmapFlavor)
    addFlavorForUnencodedNative("TIFF", DataFlavor("image/tiff; class=java.io.InputStream"))
  }
}

fun clipboardPictureFile(): File? = transferredPictureFile(Toolkit.getDefaultToolkit().systemClipboard.getContents(null))

fun clipboardOffersPictureWithoutText(): Boolean = offersPictureWithoutText(Toolkit.getDefaultToolkit().systemClipboard.getContents(null))

fun offersPicture(transferable: Transferable?): Boolean = transferable?.transferDataFlavors?.any { it.primaryType == "image" } == true

internal fun offersPictureWithoutText(transferable: Transferable?): Boolean =
  offersPicture(transferable) && transferable?.transferDataFlavors?.none { it.isFlavorTextType } == true

fun showPictureFormatAlert() =
  AlertManager.shared.showAlertMsg(generalGetString(MR.strings.picture_format_cannot_be_added), generalGetString(MR.strings.picture_format_cannot_be_added_desc))

fun transferredPictureFile(transferable: Transferable?): File? {
  if (transferable == null) return null
  val bytes = transferredPictureTypes.firstNotNullOfOrNull { (mimeType, ext) ->
    transferable.transferDataFlavors.firstOrNull { it.isMimeTypeEqual(mimeType) && InputStream::class.java.isAssignableFrom(it.representationClass) }?.let { it to ext }
  }
  return try {
    when {
      bytes != null -> transferredFile(bytes.second).also { file -> (transferable.getTransferData(bytes.first) as InputStream).use { copyInputStreamToFile(it, file, MAX_FILE_SIZE_XFTP) } }
      transferable.isDataFlavorSupported(windowsBitmapFlavor) -> transferredFile(DIB_EXTENSION).also { file ->
        file.writeBytes((transferable.getTransferData(windowsBitmapFlavor) as InputStream).use(::dibAfterPalette))
      }
      else -> null
    }
  } catch (e: Exception) {
    Log.e(TAG, "Unable to read the transferred picture: ${e.stackTraceToString()}")
    null
  }
}

private fun transferredFile(ext: String): File {
  tmpDir.mkdirs()
  return File.createTempFile("image", ".$ext", tmpDir).also {
    it.deleteOnExit()
    chatModel.filesToDelete.add(it)
  }
}

private fun dibAfterPalette(stream: InputStream): ByteArray {
  val palette = stream.readNBytes(8)
  stream.skipNBytes(4L * ((palette[2].toInt() and 0xFF) or ((palette[3].toInt() and 0xFF) shl 8)))
  return stream.readBytes()
}

// https://stackoverflow.com/a/68926993
fun BufferedImage.rotate(angle: Double): BufferedImage {
  val sin = Math.abs(Math.sin(Math.toRadians(angle)))
  val cos = Math.abs(Math.cos(Math.toRadians(angle)))
  val w = width
  val h = height
  val neww = Math.floor(w * cos + h * sin).toInt()
  val newh = Math.floor(h * cos + w * sin).toInt()
  val rotated = BufferedImage(neww, newh, type)
  val graphic = rotated.createGraphics()
  graphic.translate((neww - w) / 2, (newh - h) / 2)
  graphic.rotate(Math.toRadians(angle), (w / 2).toDouble(), (h / 2).toDouble())
  graphic.drawRenderedImage(this, null)
  graphic.dispose()
  return rotated
}

// https://stackoverflow.com/a/9559043
fun BufferedImage.flip(vertically: Boolean, horizontally: Boolean): BufferedImage {
  if (!vertically && !horizontally) return this
  val tx: AffineTransform
  if (vertically && horizontally) {
    tx = AffineTransform.getScaleInstance(-1.0, -1.0)
    tx.translate(-width.toDouble(), -height.toDouble())
  } else if (vertically) {
    tx = AffineTransform.getScaleInstance(1.0, -1.0)
    tx.translate(0.0, -height.toDouble())
  } else {
    tx = AffineTransform.getScaleInstance(-1.0, 1.0)
    tx.translate(-width.toDouble(), 0.0)
  }
  return AffineTransformOp(tx, AffineTransformOp.TYPE_NEAREST_NEIGHBOR).filter(this, null)
}
