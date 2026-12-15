package chat.simplex.common.platform

import androidx.compose.foundation.Image
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.produceState
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.unit.IntSize
import boofcv.struct.image.GrayU8
import chat.simplex.common.model.CryptoFileArgs
import chat.simplex.common.model.json
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import java.io.ByteArrayOutputStream
import java.net.URI
import java.util.Base64
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger

expect fun base64ToBitmap(base64ImageString: String): ImageBitmap
expect fun cropToSquare(image: ImageBitmap): ImageBitmap
expect fun compressImageData(bitmap: ImageBitmap, usePng: Boolean): ByteArrayOutputStream

expect fun GrayU8.toImageBitmap(): ImageBitmap

expect fun ImageBitmap.hasAlpha(): Boolean
expect fun ImageBitmap.addLogo(size: Float): ImageBitmap
expect fun ImageBitmap.scale(width: Int, height: Int): ImageBitmap

expect fun isImage(uri: URI): Boolean

enum class ImageFileType(val signatures: List<List<Int?>>) {
  JPEG(listOf(listOf(0xFF, 0xD8, 0xFF))),
  PNG(listOf(listOf(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)));

  fun matches(data: ByteArray): Boolean = signatures.any { signature ->
    data.size >= signature.size && signature.withIndex().all { (i, b) -> b == null || b == data[i].toInt() and 0xFF }
  }
}

const val MAX_PICTURE_SIDE = 4320

private const val MAX_SOURCE_SIDE = 16384

val pictureBox = IntSize(MAX_PICTURE_SIDE, MAX_PICTURE_SIDE)

val sourceBox = IntSize(MAX_SOURCE_SIDE, MAX_SOURCE_SIDE)

fun coverBox(side: Int, shown: ImageBitmap): IntSize =
  if (shown.width >= shown.height) IntSize(MAX_SOURCE_SIDE, side) else IntSize(side, MAX_SOURCE_SIDE)

internal expect fun writeFrame(image: Long, frame: ImageBitmap): Int

var chatImageNextFrame: (Long, ImageBitmap) -> Int = ::writeFrame

sealed class PictureResult<out T> {
  class Opened<out T>(val value: T) : PictureResult<T>()
  object Unsupported : PictureResult<Nothing>()
  object Refused : PictureResult<Nothing>()
  object Failed : PictureResult<Nothing>()
}

inline fun <T, R> PictureResult<T>.flatMap(f: (T) -> PictureResult<R>): PictureResult<R> = when (this) {
  is PictureResult.Opened -> f(value)
  PictureResult.Unsupported -> PictureResult.Unsupported
  PictureResult.Refused -> PictureResult.Refused
  PictureResult.Failed -> PictureResult.Failed
}

class PictureFrames(private val image: Long, info: IntArray) : AutoCloseable {
  val animated = info[0] == 4
  val frameCount = info[3]
  val loopCount = info[4]
  private val width = info[1]
  private val height = info[2]
  private val hasAlpha = info[5] != 0
  private val colorSpace = if (info[6] == 1) ColorSpaces.DisplayP3 else ColorSpaces.Srgb

  fun newFrame(): ImageBitmap = ImageBitmap(width, height, hasAlpha = hasAlpha, colorSpace = colorSpace)

  fun nextFrame(frame: ImageBitmap): Int = chatImageNextFrame(image, frame)

  override fun close() = chatImageClose(image)
}

fun openPicture(source: String, cryptoArgs: CryptoFileArgs?, picked: Boolean, box: IntSize): PictureResult<PictureFrames> =
  try {
    val info = IntArray(7)
    val image = chatImageOpen(source, cryptoArgs?.fileKey, cryptoArgs?.fileNonce, if (picked) 1 else 0, box.width, box.height, info)
    when (info[0]) {
      0, 3, 4 -> PictureResult.Opened(PictureFrames(image, info))
      1 -> PictureResult.Unsupported
      5 -> PictureResult.Failed
      else -> PictureResult.Refused
    }
  } catch (e: Throwable) {
    Log.e(TAG, "openPicture error: $e")
    PictureResult.Failed
  }

fun decodePicture(source: String, cryptoArgs: CryptoFileArgs?, picked: Boolean, box: IntSize): PictureResult<Pair<ImageBitmap, Boolean>> =
  openPicture(source, cryptoArgs, picked, box).flatMap { frames ->
    frames.use {
      val frame = it.newFrame()
      if (it.nextFrame(frame) < 0) PictureResult.Refused else PictureResult.Opened(frame to it.animated)
    }
  }

private val refusedPictures: MutableSet<String> = ConcurrentHashMap.newKeySet()

private val pictureWakes = AtomicInteger()

fun clearRefusedPictures() {
  pictureWakes.incrementAndGet()
  refusedPictures.clear()
}

fun decodeReceivedPicture(key: String, source: String, cryptoArgs: CryptoFileArgs?, box: IntSize): Pair<ImageBitmap, Boolean>? {
  val refusal = "$key $box"
  if (refusal in refusedPictures) return null
  val wakes = pictureWakes.get()
  return when (val picture = decodePicture(source, cryptoArgs, picked = false, box)) {
    is PictureResult.Opened -> picture.value
    PictureResult.Failed -> null
    else -> null.also { if (pictureWakes.get() == wakes) refusedPictures.add(refusal) }
  }
}

fun decodeBase64Image(dataUri: String, width: Int): ImageBitmap? =
  (decodePicture(dataUri, null, picked = false, IntSize(width, MAX_PICTURE_SIDE)) as? PictureResult.Opened)?.value?.first

const val DIB_EXTENSION = "dib"

@Serializable
class PrepareImageOptions(val picked: Boolean, val square: Boolean, val picture: PictureOptions? = null, val previewMaxSize: Int, val dib: Boolean? = null)

@Serializable
class PictureOptions(val maxSize: Int, val format: String)

@Serializable
sealed class PreparedPicture {
  @Serializable @SerialName("prepared") class Prepared(val picture: String? = null, val preview: String): PreparedPicture()
  @Serializable @SerialName("animation") class Animation(val preview: String): PreparedPicture()
  @Serializable @SerialName("animationBeyondOthers") class AnimationBeyondOthers(val preview: String): PreparedPicture()
  @Serializable @SerialName("unsupported") object Unsupported: PreparedPicture()
  @Serializable @SerialName("tooLarge") object TooLarge: PreparedPicture()
  @Serializable @SerialName("refused") class Refused(val refusal: String): PreparedPicture()
  @Serializable @SerialName("transient") class Transient(val failure: String): PreparedPicture()
}

fun prepareImage(path: String?, fd: Int, options: PrepareImageOptions): PreparedPicture =
  json.decodeFromString(PreparedPicture.serializer(), chatPrepareImage(path, fd, json.encodeToString(PrepareImageOptions.serializer(), options)))

expect fun resizeImageFileUri(uri: URI, maxSize: Int): String
expect fun resizeImageFileData(uri: URI, maxSize: Int): String
expect fun prepareImageFile(uri: URI, options: PrepareImageOptions): PreparedPicture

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

@Composable
fun Base64AsyncImage(
  base64ImageString: String,
  contentDescription: String?,
  contentScale: ContentScale,
  modifier: Modifier = Modifier
) {
  val imageBitmap by produceState<ImageBitmap?>(initialValue = null, base64ImageString) {
    value = withContext(Dispatchers.IO) { base64ToBitmap(base64ImageString) }
  }
  imageBitmap?.let {
    Image(
      bitmap = it,
      contentDescription = contentDescription,
      contentScale = contentScale,
      modifier = modifier
    )
  }
}
