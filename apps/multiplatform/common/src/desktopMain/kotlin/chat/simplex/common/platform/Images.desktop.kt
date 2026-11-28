package chat.simplex.common.platform

import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntOffset
import androidx.compose.ui.unit.IntSize
import boofcv.io.image.ConvertBufferedImage
import boofcv.struct.image.GrayU8
import chat.simplex.common.views.helpers.decodeBoundedBufferedImage
import chat.simplex.common.views.helpers.imageSampleSize
import chat.simplex.res.*
import org.jetbrains.skia.Image
import java.awt.RenderingHints
import java.awt.geom.AffineTransform
import java.awt.image.AffineTransformOp
import java.awt.image.BufferedImage
import java.io.*
import java.net.URI
import java.util.*
import javax.imageio.*
import javax.imageio.stream.ImageInputStream
import javax.imageio.stream.MemoryCacheImageInputStream
import javax.imageio.stream.MemoryCacheImageOutputStream

internal actual val errorImageBitmap: ImageBitmap by lazy {
  ImageIO.read(MemoryCacheImageInputStream(ByteArrayInputStream(Base64.getMimeDecoder().decode("iVBORw0KGgoAAAANSUhEUgAAAEAAAABACAYAAACqaXHeAAAAAXNSR0IArs4c6QAAAKVJREFUeF7t1kENACEUQ0FQhnVQ9lfGO+xggITQdvbMzArPey+8fa3tAfwAEdABZQspQStgBssEcgAIkSAJkiAJljtEgiRIgmUCSZAESZAESZAEyx0iQRIkwTKBJEiCv5fgvTd1wDmn7QAP4AeIgA4oW0gJWgEzWCZwbQ7gAA7ggLKFOIADOKBMIAeAEAmSIAmSYLlDJEiCJFgmkARJkARJ8N8S/ADTZUewBvnTOQAAAABJRU5ErkJggg==")))).toComposeImageBitmap()
}

private const val MAX_IMAGE_DIMENSION = 4320
private const val MAX_PREVIEW_DIMENSION = 512
private const val MAX_PROGRESSIVE_PASSES = 16

private val receivedImageFormats = setOf("png", "jpeg", "gif")

internal fun receivedImageReader(stream: ImageInputStream): ImageReader =
  ImageIO.getImageReaders(stream).asSequence().firstOrNull { it.formatName.lowercase() in receivedImageFormats }
    ?: throw IOException("Unsupported image format")

internal fun receivedImageReadParam(reader: ImageReader, sampleSize: Int): ImageReadParam =
  reader.defaultReadParam.apply {
    if (reader.formatName.lowercase() == "jpeg") setSourceProgressivePasses(0, MAX_PROGRESSIVE_PASSES)
    if (sampleSize > 1) setSourceSubsampling(sampleSize, sampleSize, 0, 0)
  }

internal fun ByteArray.byteAt(pos: Int): Int = if (pos < size) this[pos].toInt() and 0xFF else 0

actual fun base64ToBitmap(base64ImageString: String): ImageBitmap =
  try {
    base64BitmapCache.getOrPut(base64ImageString) {
      try {
        readBase64Image(base64ImageString) { reader, sampleSize, _ ->
          reader.read(0, receivedImageReadParam(reader, sampleSize)).toComposeImageBitmap()
        } ?: errorImageBitmap
      } catch (e: Exception) {
        Log.e(TAG, "base64ToBitmap error: $e")
        errorImageBitmap
      }
    }
  } catch (e: Error) {
    Log.e(TAG, "base64ToBitmap error: $e")
    errorImageBitmap
  }

actual fun base64BitmapSize(base64ImageString: String): IntSize? =
  try {
    readBase64Image(base64ImageString) { _, _, size -> size }
  } catch (e: Throwable) {
    null
  }

private fun <T : Any> readBase64Image(base64ImageString: String, read: (reader: ImageReader, sampleSize: Int, size: IntSize) -> T): T? {
  val imageString = base64ImageString
    .removePrefix("data:image/png;base64,")
    .removePrefix("data:image/jpg;base64,")
  val bytes = Base64.getMimeDecoder().decode(imageString)
  if (!isJpegOrPng(bytes)) return null
  return MemoryCacheImageInputStream(ByteArrayInputStream(bytes)).use { stream ->
    val reader = receivedImageReader(stream)
    try {
      reader.setInput(stream)
      val width = reader.getWidth(0)
      val height = reader.getHeight(0)
      if (width <= 0 || height <= 0 || width > MAX_IMAGE_DIMENSION || height > MAX_IMAGE_DIMENSION || height > width * 256) return null
      val sampleSize = imageSampleSize(width, height, MAX_PREVIEW_DIMENSION)
      read(reader, sampleSize, IntSize((width + sampleSize - 1) / sampleSize, (height + sampleSize - 1) / sampleSize))
    } finally {
      reader.dispose()
    }
  }
}

actual fun decodeBase64Image(base64: String, width: Int): ImageBitmap? =
  try {
    decodeBoundedBufferedImage(Base64.getMimeDecoder().decode(base64), width).toComposeImageBitmap()
  } catch (e: Throwable) {
    Log.e(TAG, "decodeBase64Image error: $e")
    null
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

actual fun ImageBitmap.byteCount(): Long = width.toLong() * height * 4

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
      path.endsWith(".jpeg")
}

actual fun isAnimImage(uri: URI, drawable: Any?): Boolean {
  val path = uri.toFile().path.lowercase()
  return path.endsWith(".gif") || (path.endsWith(".webp") && isAnimatedWebp(uri))
}

private fun isAnimatedWebp(uri: URI): Boolean =
  readFileHeader(uri, 21)?.let { header ->
    ImageFileType.WEBP.matches(header) && String(header, 12, 4, Charsets.US_ASCII) == "VP8X" && (header[20].toInt() and 0x02) != 0
  } ?: false

actual fun loadImageBitmap(inputStream: InputStream): ImageBitmap =
  Image.makeFromEncoded(inputStream.readBytes()).toComposeImageBitmap()

actual fun resizeImageFileUri(uri: URI, maxSize: Int): String = chatResizeImageFileUri(uri.toFile().absolutePath, maxSize)

actual fun resizeImageFileData(uri: URI, maxSize: Int): String = chatResizeImageFile(uri.toFile().absolutePath, maxSize, -1)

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

fun BufferedImage.saveInTmpFile(): File? {
  val formats = arrayOf("jpg", "png")
  for (format in formats) {
    val tmpFile = File.createTempFile("image", ".$format", tmpDir)
    try {
      // May fail on JPG, using PNG as an alternative
      val success = ImageIO.write(this, format, tmpFile)
      if (success) {
        tmpFile.deleteOnExit()
        chatModel.filesToDelete.add(tmpFile)
        return tmpFile
      } else {
        tmpFile.delete()
      }
    } catch (e: Exception) {
      Log.e(TAG, e.stackTraceToString())
      tmpFile.delete()
      return null
    }
  }
  return null
}

fun BufferedImage.hasAlpha(): Boolean {
  for (x in 0 until width) {
    for (y in 0 until height) {
      if (getRGB(x, y) == 0) return true
    }
  }
  return false
}
