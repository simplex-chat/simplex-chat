package chat.simplex.common.platform

import androidx.compose.foundation.Image
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.Stable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.setValue
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.colorspace.ColorSpace
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import androidx.compose.ui.graphics.drawscope.DrawScope
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.unit.IntSize
import androidx.compose.ui.unit.toSize
import boofcv.struct.image.GrayU8
import chat.simplex.common.model.CryptoFileArgs
import chat.simplex.common.model.json
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.withContext
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import java.io.ByteArrayOutputStream
import java.io.DataInputStream
import java.io.File
import java.net.URI
import java.nio.ByteOrder
import java.nio.ByteOrder.BIG_ENDIAN
import java.nio.ByteOrder.LITTLE_ENDIAN
import java.util.Base64
import java.util.Collections
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger
import kotlin.math.abs
import kotlin.math.roundToInt

internal expect val errorImageBitmap: ImageBitmap
expect fun cropToSquare(image: ImageBitmap): ImageBitmap
expect fun compressImageData(bitmap: ImageBitmap, usePng: Boolean): ByteArrayOutputStream

expect fun GrayU8.toImageBitmap(): ImageBitmap

expect fun ImageBitmap.hasAlpha(): Boolean
expect fun ImageBitmap.byteCount(): Long
expect fun ImageBitmap.addLogo(size: Float): ImageBitmap
expect fun ImageBitmap.scale(width: Int, height: Int): ImageBitmap

expect fun isImage(uri: URI): Boolean

internal expect fun writeNativeFrame(image: Long, frame: ImageBitmap): Int
internal expect fun <T> withPickedFile(uri: URI, read: (File) -> T): T

var chatImageOpen: (PictureSource, IntSize, IntArray) -> Long = ::openNativePicture
var chatImageNextFrame: (Long, ImageBitmap) -> Int = ::writeNativeFrame
var chatImageClose: (Long) -> Unit = ::nativeChatImageClose

private fun openNativePicture(source: PictureSource, maxSize: IntSize, info: IntArray): Long = when (source) {
  is PictureSource.ChatFile -> nativeChatImageOpenFile(source.path, source.cryptoArgs?.fileKey, source.cryptoArgs?.fileNonce, maxSize.width, maxSize.height, info)
  is PictureSource.PickedFile -> nativeChatImageOpenPickedFile(source.file.absolutePath, maxSize.width, maxSize.height, info)
  is PictureSource.DataUri -> nativeChatImageOpenDataUri(source.uri, maxSize.width, maxSize.height, info)
}

const val MAX_PICTURE_SIDE = 4320
val PREVIEW_PICTURE_SIZE = IntSize(1024, 1024)
val MAX_PICTURE_SIZE = IntSize(MAX_PICTURE_SIDE, MAX_PICTURE_SIDE)

sealed class PictureSource {
  data class ChatFile(val path: String, val cryptoArgs: CryptoFileArgs?, val length: Long, val modified: Long) : PictureSource() {
    constructor(path: String, cryptoArgs: CryptoFileArgs?) : this(path, cryptoArgs, File(path).length(), File(path).lastModified())
  }
  data class PickedFile(val file: File) : PictureSource()
  data class DataUri(val uri: String) : PictureSource()
}

data class PictureKey(val source: PictureSource, val maxSize: IntSize)

class PictureInfo(val width: Int, val height: Int, val frameCount: Int, val loopCount: Int, val hasAlpha: Boolean, val colorSpace: ColorSpace, val shownFrames: ShownFrames)

enum class ShownFrames { AllFrames, FirstFrame, FirstFrameBeyondReceivedLimits }

class DecodedPicture(val bitmap: ImageBitmap, val info: PictureInfo)

data class LoadedPicture(val key: PictureKey, val decoded: DecodedPicture)

sealed class PictureResult<out T> {
  class Opened<out T>(val value: T) : PictureResult<T>()
  data object Unsupported : PictureResult<Nothing>()
  data object Refused : PictureResult<Nothing>()
}

inline fun <T, R> PictureResult<T>.flatMap(f: (T) -> PictureResult<R>): PictureResult<R> = when (this) {
  is PictureResult.Opened -> f(value)
  PictureResult.Unsupported -> PictureResult.Unsupported
  PictureResult.Refused -> PictureResult.Refused
}

val PictureResult<DecodedPicture>.bitmap: ImageBitmap?
  get() = if (this is PictureResult.Opened) value.bitmap else null

class OpenedPicture(private val handle: Long, val info: PictureInfo) : AutoCloseable {
  val frame: ImageBitmap by lazy { ImageBitmap(info.width, info.height, hasAlpha = info.hasAlpha, colorSpace = info.colorSpace) }
  fun nextFrame(): Int = chatImageNextFrame(handle, frame)
  override fun close() = chatImageClose(handle)
}

fun openPicture(key: PictureKey): PictureResult<OpenedPicture> {
  val info = IntArray(7)
  val handle = chatImageOpen(key.source, key.maxSize, info)
  return when {
    handle != 0L -> PictureResult.Opened(OpenedPicture(handle, PictureInfo(info[0], info[1], info[2], info[3], info[4] != 0, if (info[6] == 1) ColorSpaces.DisplayP3 else ColorSpaces.Srgb, shownFrames(info[5]))))
    info[5] == 1 -> PictureResult.Unsupported
    else -> PictureResult.Refused
  }
}

private fun shownFrames(status: Int): ShownFrames = when (status) {
  3 -> ShownFrames.FirstFrame
  4 -> ShownFrames.FirstFrameBeyondReceivedLimits
  else -> ShownFrames.AllFrames
}

fun decodePicture(key: PictureKey): PictureResult<DecodedPicture> = refusedOnError { decodeFirstFrame(key) }

fun readPictureInfo(key: PictureKey): PictureResult<PictureInfo> = refusedOnError { openPicture(key).flatMap { opened -> opened.use { PictureResult.Opened(it.info) } } }

private fun decodeFirstFrame(key: PictureKey): PictureResult<DecodedPicture> = openPicture(key).flatMap { opened -> opened.use { it.firstFrame() } }

private inline fun <T> refusedOnError(read: () -> PictureResult<T>): PictureResult<T> =
  try {
    read()
  } catch (e: Throwable) {
    Log.e(TAG, "Unable to read the picture: $e")
    PictureResult.Refused
  }

private fun OpenedPicture.firstFrame(): PictureResult<DecodedPicture> =
  if (nextFrame() < 0) PictureResult.Refused else PictureResult.Opened(DecodedPicture(frame, info))

enum class ImageFileType(val signatures: List<List<Int?>>) {
  JPEG(listOf(listOf(0xFF, 0xD8))),
  PNG(listOf(listOf(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))),
  GIF(listOf(ascii("GIF87a"), ascii("GIF89a"))),
  WEBP(listOf(ascii("RIFF") + List(4) { null } + ascii("WEBP"))),
  BMP(listOf(ascii("BM"))),
  TIFF(listOf(ascii("II*\u0000"), ascii("MM\u0000*")));

  fun matches(data: ByteArray): Boolean = signatures.any { signature ->
    data.size >= signature.size && signature.withIndex().all { (i, b) -> b == null || b == data[i].toInt() and 0xFF }
  }
}

fun isJpegOrPng(data: ByteArray): Boolean = ImageFileType.JPEG.matches(data) || ImageFileType.PNG.matches(data)

fun pickedAnimation(uri: URI): ShownFrames? =
  if (isJpegOrPngFile(uri)) null
  else (readPickedPictureInfo(uri) as? PictureResult.Opened)?.value
    ?.takeIf { it.frameCount > 1 || it.shownFrames != ShownFrames.AllFrames }?.shownFrames

fun readPickedPictureInfo(uri: URI): PictureResult<PictureInfo> =
  refusedOnError { withPickedFile(uri) { readPictureInfo(PictureKey(PictureSource.PickedFile(it), PREVIEW_PICTURE_SIZE)) } }

private fun isJpegOrPngFile(uri: URI): Boolean = fileHeader(uri)?.let(::isJpegOrPng) == true

private fun fileHeader(uri: URI): ByteArray? =
  try {
    uri.inputStream()?.use { stream -> ByteArray(12).also { DataInputStream(stream).readFully(it) } }
  } catch (e: Exception) {
    null
  }

private fun ascii(s: String): List<Int?> = s.map { it.code }

expect fun resizeImageFileUri(uri: URI, maxSize: Int): String
expect fun resizeImageFileData(uri: URI, maxSize: Int): String
expect fun prepareImageFileJson(uri: URI, maxSize: Int, previewMaxSize: Int): String

class PreparedImage(val data: ByteArray, val preview: String)

@Serializable
sealed class PreparedImageResult {
  @Serializable @SerialName("result") class Result(val preparedImage: String, val preparedPreview: String): PreparedImageResult()
  @Serializable @SerialName("error") class Error(val prepareError: String): PreparedImageResult()
}

fun prepareImageFile(uri: URI, maxDataSize: Long, previewMaxSize: Long): PreparedImage? =
  try {
    when (val r = json.decodeFromString(PreparedImageResult.serializer(), prepareImageFileJson(uri, maxDataSize.toInt(), previewMaxSize.toInt()))) {
      is PreparedImageResult.Result -> PreparedImage(Base64.getDecoder().decode(r.preparedImage), r.preparedPreview)
      is PreparedImageResult.Error -> {
        Log.d(TAG, "prepareImageFile: ${r.prepareError}")
        null
      }
    }
  } catch (e: Exception) {
    Log.d(TAG, "prepareImageFile: ${e.message}")
    null
  }

fun resizeImageFileToStrSize(uri: URI, maxDataSize: Long): String? =
  resizeImageFileUri(uri, maxDataSize.toInt()).ifEmpty {
    Log.d(TAG, "resizeImageFileToStrSize: core returned no image")
    null
  }

fun resizeImageFileToDataSize(uri: URI, maxDataSize: Long): ByteArray? =
  resizeImageFileData(uri, maxDataSize.toInt()).ifEmpty {
    Log.d(TAG, "resizeImageFileToDataSize: core returned no image")
    null
  }?.let { Base64.getDecoder().decode(it) }

fun resizeImageToStrSize(image: ImageBitmap, maxDataSize: Long): String {
  val str = chatResizeImageUri(compressImageData(image, image.hasAlpha()).toByteArray().toDirectBuffer(), maxDataSize.toInt())
  if (str.isEmpty()) throw Exception("Image resize failed")
  return str
}

fun resizeImageToDataSize(image: ImageBitmap, usePng: Boolean, maxDataSize: Long): ByteArrayOutputStream {
  val str = chatResizeImage(compressImageData(image, usePng).toByteArray().toDirectBuffer(), maxDataSize.toInt(), if (usePng) 1 else 0)
  if (str.isEmpty()) throw Exception("Image resize failed")
  val stream = ByteArrayOutputStream()
  stream.write(Base64.getDecoder().decode(str))
  return stream
}

internal val decodedPictures = Collections.synchronizedMap(object : LinkedHashMap<PictureKey, PictureResult<DecodedPicture>>(200, 0.75f, true) {
  override fun removeEldestEntry(eldest: Map.Entry<PictureKey, PictureResult<DecodedPicture>>): Boolean {
    var bytes = entries.sumOf { it.bytes() }
    val cached = entries.iterator()
    while (size > 1 && (size > MAX_DECODED_PICTURES_COUNT || bytes > MAX_DECODED_PICTURES_BYTES)) {
      bytes -= cached.next().bytes()
      cached.remove()
    }
    return false
  }
})

private fun Map.Entry<PictureKey, PictureResult<DecodedPicture>>.bytes(): Long =
  ((key.source as? PictureSource.DataUri)?.uri?.length ?: 0) + (value.bitmap?.byteCount() ?: 0)

private const val MAX_DECODED_PICTURES_COUNT = 1000
private const val MAX_DECODED_PICTURES_BYTES = 64L * 1024 * 1024

internal expect val pictureDecoderThreads: Int

@OptIn(ExperimentalCoroutinesApi::class)
internal val pictureDecoder = Dispatchers.IO.limitedParallelism(pictureDecoderThreads)

private val decodingPictures = ConcurrentHashMap<PictureKey, Lazy<PictureResult<DecodedPicture>>>()

private val systemWakes = AtomicInteger()

fun systemAwoke() {
  systemWakes.incrementAndGet()
  decodedPictures.values.removeIf { it is PictureResult.Refused }
}

fun loadPicture(key: PictureKey): PictureResult<DecodedPicture> =
  decodedPictures[key] ?: refusedOnError {
    try {
      decodingPictures.computeIfAbsent(key) { lazy { decodedPictures.getOrPut(key) { decodeFirstFrameAcrossSleep(key) } } }.value
    } finally {
      decodingPictures.remove(key)
    }
  }

private tailrec fun decodeFirstFrameAcrossSleep(key: PictureKey): PictureResult<DecodedPicture> {
  val wakes = systemWakes.get()
  val decoded = decodeFirstFrame(key)
  return if (decoded is PictureResult.Refused && systemWakes.get() != wakes) decodeFirstFrameAcrossSleep(key) else decoded
}

suspend fun loadPictureInBackground(key: PictureKey): PictureResult<DecodedPicture> =
  decodedPictures[key] ?: withContext(pictureDecoder) { loadPicture(key) }

fun base64ToBitmap(base64ImageString: String): ImageBitmap =
  loadPicture(previewKey(base64ImageString)).bitmap ?: errorImageBitmap

fun base64BitmapSize(base64ImageString: String): IntSize? =
  dataUriBytes(base64ImageString)
    ?.let(::pictureHeaderSize)
    ?.takeIf { it.width in 1..MAX_PICTURE_SIDE && it.height in 1..MAX_PICTURE_SIDE && it.height <= it.width * 256 }
    ?.let { fitWithin(PREVIEW_PICTURE_SIZE, it) }

fun cachedBase64Bitmap(base64ImageString: String): ImageBitmap? =
  decodedPictures[previewKey(base64ImageString)]?.let { it.bitmap ?: errorImageBitmap }

suspend fun base64ToBitmapInBackground(base64ImageString: String): ImageBitmap =
  withContext(pictureDecoder) { base64ToBitmap(base64ImageString) }

fun decodeBase64Image(dataUri: String, maxSize: IntSize): ImageBitmap? =
  decodePicture(PictureKey(PictureSource.DataUri(dataUri), maxSize)).bitmap

private fun previewKey(base64ImageString: String): PictureKey = PictureKey(PictureSource.DataUri(base64ImageString), PREVIEW_PICTURE_SIZE)

private fun dataUriBytes(uri: String): ByteArray? =
  if (!uri.startsWith("data:image/")) null
  else try {
    Base64.getDecoder().decode(uri.substringAfter(";base64,", ""))
  } catch (e: IllegalArgumentException) {
    null
  }

internal fun pictureHeaderSize(data: ByteArray): IntSize? = when {
  ImageFileType.PNG.matches(data) && data.asciiAt(12, 4) == "IHDR" -> sizeOf(data.uintAt(16, 4, BIG_ENDIAN), data.uintAt(20, 4, BIG_ENDIAN))
  ImageFileType.JPEG.matches(data) -> jpegFrameSize(data)
  ImageFileType.GIF.matches(data) -> sizeOf(data.uintAt(6, 2, LITTLE_ENDIAN), data.uintAt(8, 2, LITTLE_ENDIAN))
  ImageFileType.WEBP.matches(data) -> webpCanvasSize(data)
  ImageFileType.BMP.matches(data) -> bmpSize(data)
  ImageFileType.TIFF.matches(data) -> tiffSize(data)
  else -> null
}

private fun webpCanvasSize(data: ByteArray): IntSize? = when (data.asciiAt(12, 4)) {
  "VP8 " -> sizeOf(data.uintAt(26, 2, LITTLE_ENDIAN)?.and(0x3FFF), data.uintAt(28, 2, LITTLE_ENDIAN)?.and(0x3FFF))
  "VP8L" -> data.uintAt(21, 4, LITTLE_ENDIAN)?.let { IntSize((it and 0x3FFF) + 1, (it ushr 14 and 0x3FFF) + 1) }
  "VP8X" -> sizeOf(data.uintAt(24, 3, LITTLE_ENDIAN)?.plus(1), data.uintAt(27, 3, LITTLE_ENDIAN)?.plus(1))
  else -> null
}

private fun bmpSize(data: ByteArray): IntSize? =
  if (data.uintAt(14, 4, LITTLE_ENDIAN) == BMP_CORE_HEADER_SIZE) sizeOf(data.uintAt(18, 2, LITTLE_ENDIAN), data.uintAt(20, 2, LITTLE_ENDIAN))
  else sizeOf(data.uintAt(18, 4, LITTLE_ENDIAN), data.uintAt(22, 4, LITTLE_ENDIAN)?.let { abs(it) })

private fun tiffSize(data: ByteArray): IntSize? {
  val byteOrder = if (data[0] == 'I'.code.toByte()) LITTLE_ENDIAN else BIG_ENDIAN
  val directory = data.uintAt(4, 4, byteOrder) ?: return null
  val entries = data.uintAt(directory, 2, byteOrder) ?: return null
  val values = (0 until entries).associate { i ->
    val entry = directory + 2 + 12 * i
    data.uintAt(entry, 2, byteOrder) to when (data.uintAt(entry + 2, 2, byteOrder)) {
      TIFF_SHORT -> data.uintAt(entry + 8, 2, byteOrder)
      TIFF_LONG -> data.uintAt(entry + 8, 4, byteOrder)
      else -> null
    }
  }
  return if (values[TIFF_ORIENTATION] in 5..8) sizeOf(values[TIFF_IMAGE_LENGTH], values[TIFF_IMAGE_WIDTH])
  else sizeOf(values[TIFF_IMAGE_WIDTH], values[TIFF_IMAGE_LENGTH])
}

private fun sizeOf(width: Int?, height: Int?): IntSize? = if (width != null && height != null) IntSize(width, height) else null

private fun ByteArray.uintAt(pos: Int, bytes: Int, byteOrder: ByteOrder): Int? =
  if (pos < 0 || pos > size - bytes) null
  else (0 until bytes).fold(0) { value, i -> value shl 8 or uint8At(pos + if (byteOrder == LITTLE_ENDIAN) bytes - 1 - i else i) }

private fun ByteArray.asciiAt(pos: Int, length: Int): String? =
  if (pos < 0 || pos > size - length) null else String(this, pos, length, Charsets.US_ASCII)

private const val BMP_CORE_HEADER_SIZE = 12
private const val TIFF_SHORT = 3
private const val TIFF_LONG = 4
private const val TIFF_IMAGE_WIDTH = 256
private const val TIFF_IMAGE_LENGTH = 257
private const val TIFF_ORIENTATION = 274

private fun jpegFrameSize(data: ByteArray): IntSize? {
  var pos = 2
  while (pos + 8 < data.size) {
    if (data.uint8At(pos) != 0xFF) return null
    val marker = data.uint8At(pos + 1)
    when {
      marker == 0xFF -> pos++
      marker in 0xC0..0xCF && marker != 0xC4 && marker != 0xC8 && marker != 0xCC -> return sizeOf(data.uintAt(pos + 7, 2, BIG_ENDIAN), data.uintAt(pos + 5, 2, BIG_ENDIAN))
      marker in 0xD0..0xD7 || marker == 0x01 -> pos += 2
      else -> pos += 2 + (data.uintAt(pos + 2, 2, BIG_ENDIAN) ?: return null)
    }
  }
  return null
}

private fun ByteArray.uint8At(pos: Int): Int = this[pos].toInt() and 0xFF

internal fun fitWithin(box: IntSize, size: IntSize): IntSize {
  val scale = minOf(1.0, box.width.toDouble() / size.width, box.height.toDouble() / size.height)
  return IntSize(maxOf(1, Math.rint(size.width * scale).toInt()), maxOf(1, Math.rint(size.height * scale).toInt()))
}

@Stable
class Base64ImagePainter internal constructor(private val pictureSize: IntSize?, bitmap: ImageBitmap?) : Painter() {
  internal constructor(bitmap: ImageBitmap) : this(IntSize(bitmap.width, bitmap.height), bitmap)

  var bitmap: ImageBitmap? by mutableStateOf(bitmap)
    internal set

  override val intrinsicSize: Size
    get() = (bitmap?.takeIf { it !== errorImageBitmap }?.let { IntSize(it.width, it.height) } ?: pictureSize ?: IntSize(errorImageBitmap.width, errorImageBitmap.height)).toSize()

  override fun DrawScope.onDraw() {
    bitmap?.let { drawImage(it, dstSize = IntSize(size.width.roundToInt(), size.height.roundToInt())) }
  }
}

@Composable
fun rememberBase64ImagePainter(base64ImageString: String): Base64ImagePainter {
  val painter = remember(base64ImageString) {
    val decoded = cachedBase64Bitmap(base64ImageString)
    if (decoded != null && decoded !== errorImageBitmap) {
      Base64ImagePainter(decoded)
    } else {
      Base64ImagePainter(base64BitmapSize(base64ImageString), decoded)
    }
  }
  LaunchedEffect(painter) {
    if (painter.bitmap == null) painter.bitmap = base64ToBitmapInBackground(base64ImageString)
  }
  return painter
}

@Composable
fun Base64AsyncImage(
  base64ImageString: String,
  contentDescription: String?,
  contentScale: ContentScale,
  modifier: Modifier = Modifier
) {
  Image(
    painter = rememberBase64ImagePainter(base64ImageString),
    contentDescription = contentDescription,
    contentScale = contentScale,
    modifier = modifier
  )
}
