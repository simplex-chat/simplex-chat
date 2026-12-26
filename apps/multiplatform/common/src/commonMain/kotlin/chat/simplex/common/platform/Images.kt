package chat.simplex.common.platform

import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.staticCompositionLocalOf
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.IntSize
import boofcv.struct.image.GrayU8
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIMedia
import chat.simplex.common.model.CIMediaSize
import chat.simplex.common.model.CryptoFileArgs
import chat.simplex.common.model.json
import chat.simplex.common.views.helpers.withApi
import chat.simplex.common.views.helpers.withLongRunningApi
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.ExperimentalCoroutinesApi
import kotlinx.coroutines.asContextElement
import kotlinx.coroutines.async
import kotlinx.coroutines.channels.Channel
import kotlinx.coroutines.launch
import kotlinx.coroutines.suspendCancellableCoroutine
import kotlinx.coroutines.withContext
import kotlinx.coroutines.withTimeoutOrNull
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import java.io.ByteArrayOutputStream
import java.net.URI
import java.util.Base64
import java.util.Collections
import java.util.concurrent.atomic.AtomicInteger
import kotlin.coroutines.resume

expect fun base64ToBitmap(base64ImageString: String, scope: PictureScope, box: IntSize): ImageBitmap
expect fun cachedBase64Bitmap(base64ImageString: String, box: IntSize = pictureBox): ImageBitmap?
expect fun cachedBase64Bitmaps(base64ImageString: String): List<Pair<IntSize, ImageBitmap>>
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

internal const val MAX_SOURCE_SIDE = 16384

internal expect val maxDrawnSide: Int

private const val NOTIFICATION_ICON_SIDE = 256

private const val PREVIEW_RETRY_PAUSE_MS = 300L

private const val PREVIEW_RETRY_PAUSE_STEP_MS = 10L

private const val MAX_PREVIEW_BYTES = 65536

private val pictureBoxSide = minOf(MAX_PICTURE_SIDE, maxDrawnSide)

val pictureBox = IntSize(pictureBoxSide, pictureBoxSide)

val sourceBox = IntSize(maxDrawnSide, maxDrawnSide)

private val iconBox = IntSize(NOTIFICATION_ICON_SIDE, NOTIFICATION_ICON_SIDE)

fun chatPictureBox(shownWidth: Int): IntSize = IntSize(shownWidth.coerceIn(1, pictureBoxSide), maxDrawnSide)

fun pictureCovers(picture: ImageBitmap, box: IntSize): Boolean =
  picture.width >= minOf(box.width.toLong(), box.height.toLong() * picture.width / picture.height)

fun squarePictureBox(side: Int, picture: IntSize): IntSize {
  fun covering(long: Int, short: Int): Int = ((side.toLong() * long + short - 1) / short).toInt()
  val width = if (picture.width > picture.height && picture.height > 0) covering(picture.width, picture.height) else side
  val height = if (picture.height > picture.width && picture.width > 0) covering(picture.height, picture.width) else side
  return IntSize(width.coerceIn(1, pictureBoxSide), height.coerceIn(1, pictureBoxSide))
}

internal expect fun writeFrame(image: Long, frame: ImageBitmap): Int

var chatImageNextFrame: (Long, ImageBitmap) -> Int = ::writeFrame

sealed class PictureResult<out T> {
  class Opened<out T>(val value: T) : PictureResult<T>()
  object Unsupported : PictureResult<Nothing>()
  object Refused : PictureResult<Nothing>()
  object Failed : PictureResult<Nothing>()
  object Cancelled : PictureResult<Nothing>()
}

inline fun <T, R> PictureResult<T>.flatMap(f: (T) -> PictureResult<R>): PictureResult<R> = when (this) {
  is PictureResult.Opened -> f(value)
  PictureResult.Unsupported -> PictureResult.Unsupported
  PictureResult.Refused -> PictureResult.Refused
  PictureResult.Failed -> PictureResult.Failed
  PictureResult.Cancelled -> PictureResult.Cancelled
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

enum class PictureOrigin(val code: Int) {
  Others(0),
  Own(1),
  OthersPreview(2)
}

fun openPicture(source: String, cryptoArgs: CryptoFileArgs?, origin: PictureOrigin, box: IntSize): PictureResult<PictureFrames> =
  try {
    val info = IntArray(7)
    val image = chatImageOpen(source, cryptoArgs?.fileKey, cryptoArgs?.fileNonce, origin.code, box.width, box.height, info)
    pictureResult(info[0]) { PictureFrames(image, info) }
  } catch (e: Throwable) {
    Log.e(TAG, "openPicture error: $e")
    PictureResult.Failed
  }

fun pictureSize(source: String, cryptoArgs: CryptoFileArgs?): IntSize? =
  (readPictureSize(source, cryptoArgs, PictureOrigin.Others) as? PictureResult.Opened)?.value

fun filePictureSize(media: CIMedia?, path: String, cryptoArgs: CryptoFileArgs?): IntSize? =
  if (media == null) pictureSize(path, cryptoArgs) else media.size.takeIf { media.sizeFrom == CIMediaSize.File }

private fun readPictureSize(source: String, cryptoArgs: CryptoFileArgs?, origin: PictureOrigin): PictureResult<IntSize> =
  try {
    val info = IntArray(7)
    chatImageOpen(source, cryptoArgs?.fileKey, cryptoArgs?.fileNonce, origin.code, 0, 0, info)
    pictureResult(info[0]) { IntSize(info[1], info[2]) }
  } catch (e: Throwable) {
    Log.e(TAG, "pictureSize error: $e")
    PictureResult.Failed
  }

private inline fun <T> pictureResult(status: Int, opened: () -> T): PictureResult<T> = when (status) {
  0, 3, 4 -> PictureResult.Opened(opened())
  1 -> PictureResult.Unsupported
  5 -> PictureResult.Failed
  else -> PictureResult.Refused
}

fun decodePicture(source: String, cryptoArgs: CryptoFileArgs?, origin: PictureOrigin, box: IntSize, pauseBeforeRetry: () -> Boolean = ::pauseBeforePreviewRetry): PictureResult<Pair<ImageBitmap, Boolean>> {
  if (origin == PictureOrigin.OthersPreview) awaitPreviewWarmUp()
  return decodeOnce(source, cryptoArgs, origin, box).let { picture ->
    if (picture === PictureResult.Refused && origin == PictureOrigin.OthersPreview && dataUriBytes(source) <= MAX_PREVIEW_BYTES) {
      if (pauseBeforeRetry()) decodeOnce(source, cryptoArgs, origin, box) else PictureResult.Cancelled
    } else picture
  }
}

fun pauseBeforePreviewRetry(): Boolean {
  val end = System.nanoTime() + PREVIEW_RETRY_PAUSE_MS * 1_000_000
  while (System.nanoTime() < end) {
    if (pictureRequestCancelled()) return false
    Thread.sleep(PREVIEW_RETRY_PAUSE_STEP_MS)
  }
  return true
}

private fun dataUriBytes(dataUri: String): Long =
  dataUri.substringAfter(";base64,", "").let { it.length / 4 * 3L - it.takeLast(2).count { c -> c == '=' } }

private fun decodeOnce(source: String, cryptoArgs: CryptoFileArgs?, origin: PictureOrigin, box: IntSize): PictureResult<Pair<ImageBitmap, Boolean>> =
  openPicture(source, cryptoArgs, origin, box).flatMap { frames ->
    frames.use {
      val frame = it.newFrame()
      when (it.nextFrame(frame)) {
        -2 -> PictureResult.Failed
        in Int.MIN_VALUE..-1 -> PictureResult.Refused
        else -> PictureResult.Opened(frame to it.animated)
      }
    }
  }

private val pictureWakes = AtomicInteger()

internal expect val transientFailuresRecur: Boolean

internal expect fun awaitPreviewWarmUp()

class PictureScope(private val failuresRecur: Boolean = transientFailuresRecur) {
  private val refused = HashSet<String>()
  private val failed = HashSet<String>()
  private var wakes = pictureWakes.get()

  @Synchronized
  fun isRefused(refusal: String): Boolean = refusal in current()

  @Synchronized
  fun refuse(refusal: String, wakesBefore: Int) {
    val current = current()
    if (wakes == wakesBefore) current.add(refusal)
  }

  @Synchronized
  fun fail(refusal: String, wakesBefore: Int) {
    val current = current()
    if (failuresRecur && wakes == wakesBefore && !failed.add(refusal)) current.add(refusal)
  }

  private fun current(): MutableSet<String> {
    val now = pictureWakes.get()
    if (now != wakes) {
      refused.clear()
      failed.clear()
      wakes = now
    }
    return refused
  }
}

val appPictureScope = PictureScope()

val LocalPictureScope = staticCompositionLocalOf { appPictureScope }

fun clearRefusedPictures() {
  pictureWakes.incrementAndGet()
}

fun currentPictureWakes(): Int = pictureWakes.get()

fun decodeReceivedPicture(key: String, source: String, cryptoArgs: CryptoFileArgs?, origin: PictureOrigin, box: IntSize, scope: PictureScope): Pair<ImageBitmap, Boolean>? {
  val refusal = "$key $box"
  if (scope.isRefused(refusal)) return null
  val wakes = pictureWakes.get()
  return when (val picture = decodePicture(source, cryptoArgs, origin, box)) {
    is PictureResult.Opened -> picture.value
    PictureResult.Failed -> null.also { scope.fail(refusal, wakes) }
    PictureResult.Cancelled -> null
    else -> null.also { scope.refuse(refusal, wakes) }
  }
}

fun decodeBase64Image(dataUri: String, width: Int, pauseBeforeRetry: () -> Boolean): ImageBitmap? =
  (decodePicture(dataUri, null, PictureOrigin.OthersPreview, IntSize(minOf(width, maxDrawnSide), pictureBoxSide), pauseBeforeRetry) as? PictureResult.Opened)?.value?.first

fun decodeThemeImage(dataUri: String): ImageBitmap? =
  (decodePicture(dataUri, null, PictureOrigin.Others, pictureBox) as? PictureResult.Opened)?.value?.first

data class PictureKey(val picture: Any, val scope: PictureScope)

data class PreviewKey(val dataUri: String, val box: IntSize)

class PictureLane<T> {
  internal val waiting = ArrayDeque<PictureRequest<T>>()
  internal val requests = HashMap<PictureKey, PictureRequest<T>>()
}

class PictureRequest<T> internal constructor(internal val key: PictureKey, private val decode: suspend (PictureScope) -> T) {
  internal val result = CompletableDeferred<T>()
  internal var requesters = 1
  internal var started = false
  internal var cancelled = false

  internal suspend fun run() {
    try {
      result.complete(withContext(runningPictureRequest.asContextElement(this)) { decode(key.scope) })
    } catch (e: Throwable) {
      result.completeExceptionally(e)
    }
  }
}

private val runningPictureRequest = ThreadLocal<PictureRequest<*>?>()

private fun pictureRequestCancelled(): Boolean =
  runningPictureRequest.get()?.let { synchronized(PictureDecoder) { if (it.requesters == 0) it.cancelled = true; it.cancelled } } ?: false

object PictureDecoder {
  private const val SLOTS = 2
  val previews = PictureLane<ImageBitmap>()
  val pictures = PictureLane<Pair<ImageBitmap, Boolean>?>()
  private val queued = Channel<Unit>(Channel.UNLIMITED)

  init {
    repeat(SLOTS) {
      CoroutineScope(Dispatchers.IO).launch {
        while (true) {
          queued.receive()
          val (lane, request) = synchronized(this@PictureDecoder) {
            listOf(previews, pictures).firstNotNullOfOrNull { lane -> lane.waiting.removeFirstOrNull()?.let { lane to it } }?.also { it.second.started = true }
          } ?: continue
          request.run()
          synchronized(this@PictureDecoder) { if (lane.requests[request.key] === request) lane.requests.remove(request.key) }
        }
      }
    }
  }

  suspend fun <T> decoded(lane: PictureLane<T>, picture: Any, scope: PictureScope, decode: suspend (PictureScope) -> T): T {
    val key = PictureKey(picture, scope)
    val request = synchronized(this) {
      lane.requests[key]?.takeUnless { it.cancelled }?.also { it.requesters++ } ?: PictureRequest(key, decode).also {
        lane.requests[key] = it
        lane.waiting.addLast(it)
        queued.trySend(Unit)
      }
    }
    suspendCancellableCoroutine<Unit> { waiter ->
      val completion = request.result.invokeOnCompletion { waiter.resume(Unit) }
      waiter.invokeOnCancellation {
        completion.dispose()
        synchronized(this) {
          if (--request.requesters == 0 && !request.started) {
            lane.waiting.remove(request)
            lane.requests.remove(key)
          }
        }
      }
    }
    return request.result.await()
  }
}

val emptyPicture: ImageBitmap by lazy { ImageBitmap(1, 1) }

internal expect val errorPicture: ImageBitmap

@Composable
fun rememberPreview(dataUri: String, box: IntSize = pictureBox): ImageBitmap? {
  val preview = remember(dataUri, box) { mutableStateOf(cachedBase64Bitmap(dataUri, box)) }
  if (preview.value == null) {
    val scope = LocalPictureScope.current
    LaunchedEffect(dataUri, box) {
      preview.value = PictureDecoder.decoded(PictureDecoder.previews, PreviewKey(dataUri, box), scope) { base64ToBitmap(dataUri, it, box) }
    }
  }
  return preview.value
}

@Composable
fun previewCoverBox(side: Dp, dataUri: String, media: CIMedia? = null): IntSize {
  val scope = LocalPictureScope.current
  val pixels = with(LocalDensity.current) { side.roundToPx() }
  return remember(dataUri, pixels, media) { squarePictureBox(pixels, media?.size ?: previewSize(dataUri, scope)) }
}

@Composable
fun previewFitBox(width: Dp, height: Dp): IntSize =
  with(LocalDensity.current) { IntSize(width.roundToPx().coerceIn(1, MAX_PICTURE_SIDE), height.roundToPx().coerceIn(1, MAX_PICTURE_SIDE)) }

private fun cachedIconPreview(dataUri: String): ImageBitmap? =
  cachedBase64Bitmaps(dataUri).firstOrNull { (box, preview) -> pictureCovers(preview, iconBox) || !pictureCovers(preview, box) }?.second

fun cachedNotificationIconOrDecode(dataUri: String, scope: PictureScope, onDecoded: () -> Unit): ImageBitmap? =
  cachedNotificationIcon(dataUri) ?: null.also {
    withApi {
      if (notificationIcon(dataUri, scope) != null) onDecoded()
    }
  }

private val notificationIcons: MutableMap<String, ImageBitmap> = Collections.synchronizedMap(object : LinkedHashMap<String, ImageBitmap>(16, 0.75f, true) {
  override fun removeEldestEntry(eldest: Map.Entry<String, ImageBitmap>): Boolean = size > 16
})

fun cachedNotificationIcon(dataUri: String): ImageBitmap? = cachedIconPreview(dataUri) ?: notificationIcons[dataUri]

suspend fun notificationIcon(dataUri: String, scope: PictureScope): ImageBitmap? =
  cachedNotificationIcon(dataUri) ?: PictureDecoder.decoded(PictureDecoder.pictures, "icon $dataUri", scope) {
    try {
      decodeReceivedPicture(dataUri, dataUri, null, PictureOrigin.OthersPreview, iconBox, it)?.also { (icon) -> notificationIcons[dataUri] = icon }
    } catch (e: Throwable) {
      Log.e(TAG, "notificationIcon error: $e")
      null
    }
  }?.first

fun withNotificationIcon(dataUri: String?, waitMs: Long, show: (ImageBitmap?) -> Unit) {
  val cached = dataUri?.let(::cachedNotificationIcon)
  if (dataUri == null || cached != null) {
    show(cached)
  } else {
    withLongRunningApi {
      val icon = async { notificationIcon(dataUri, appPictureScope) }
      show(withTimeoutOrNull(waitMs) { icon.await() })
    }
  }
}

private val previewSizes: MutableMap<String, IntSize> = Collections.synchronizedMap(object : LinkedHashMap<String, IntSize>(1000, 0.75f, true) {
  override fun removeEldestEntry(eldest: Map.Entry<String, IntSize>): Boolean = size > 1000
})

private val unknownPreviewSize = IntSize(16, 9)

fun previewSize(dataUri: String, scope: PictureScope): IntSize {
  cachedBase64Bitmap(dataUri)?.let { return IntSize(it.width, it.height) }
  previewSizes[dataUri]?.let { return it }
  val refusal = "size $dataUri"
  if (scope.isRefused(refusal)) return unknownPreviewSize
  val wakes = pictureWakes.get()
  return when (val size = readPictureSize(dataUri, null, PictureOrigin.OthersPreview)) {
    is PictureResult.Opened -> size.value.also { previewSizes[dataUri] = it }
    PictureResult.Unsupported -> unknownPreviewSize.also { previewSizes[dataUri] = it }
    PictureResult.Refused -> unknownPreviewSize.also { scope.refuse(refusal, wakes) }
    PictureResult.Failed, PictureResult.Cancelled -> unknownPreviewSize
  }
}

@Composable
fun rememberPreviewSize(dataUri: String, preview: ImageBitmap?): IntSize {
  val scope = LocalPictureScope.current
  val read = remember(dataUri) { previewSize(dataUri, scope) }
  return if (preview == null || preview === errorPicture) read else IntSize(preview.width, preview.height)
}

private val loadedPictureSizes: MutableMap<String, IntSize> = Collections.synchronizedMap(object : LinkedHashMap<String, IntSize>(1000, 0.75f, true) {
  override fun removeEldestEntry(eldest: Map.Entry<String, IntSize>): Boolean = size > 1000
})

@OptIn(ExperimentalCoroutinesApi::class)
private val loadedPictureSizeReader = Dispatchers.IO.limitedParallelism(1)

private fun loadedPictureSize(path: String, cryptoArgs: CryptoFileArgs?, scope: PictureScope): IntSize? {
  loadedPictureSizes[path]?.let { return it }
  val refusal = "size $path"
  if (scope.isRefused(refusal)) return null
  val wakes = pictureWakes.get()
  return when (val size = readPictureSize(path, cryptoArgs, PictureOrigin.Others)) {
    is PictureResult.Opened -> size.value.also { loadedPictureSizes[path] = it }
    PictureResult.Unsupported, PictureResult.Refused -> null.also { scope.refuse(refusal, wakes) }
    PictureResult.Failed, PictureResult.Cancelled -> null
  }
}

@Composable
fun rememberMediaSize(media: CIMedia?, dataUri: String, preview: ImageBitmap?, file: CIFile? = null): IntSize {
  val scope = LocalPictureScope.current
  val path = remember(file, media?.sizeFrom, CIFile.cachedRemoteFileRequests.toList()) { if (media?.sizeFrom == CIMediaSize.File) null else getLoadedFilePath(file) }
  val loaded = remember(path) { mutableStateOf(path?.let { loadedPictureSizes[it] }) }
  if (path != null && loaded.value == null) {
    LaunchedEffect(path) {
      loaded.value = withContext(loadedPictureSizeReader) { loadedPictureSize(path, file?.fileSource?.cryptoArgs, scope) }
    }
  }
  return media?.takeIf { it.sizeFrom == CIMediaSize.File }?.size ?: loaded.value ?: media?.size ?: rememberPreviewSize(dataUri, preview)
}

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
  @Serializable @SerialName("unknownFormat") object UnknownFormat: PreparedPicture()
  @Serializable @SerialName("tooLarge") object TooLarge: PreparedPicture()
  @Serializable @SerialName("refused") class Refused(val refusal: String): PreparedPicture()
  @Serializable @SerialName("transient") class Transient(val failure: String): PreparedPicture()
}

fun prepareImage(path: String?, fd: Int, options: PrepareImageOptions): PreparedPicture =
  json.decodeFromString(PreparedPicture.serializer(), chatPrepareImage(path, fd, json.encodeToString(PrepareImageOptions.serializer(), options)))

expect fun prepareImageFile(uri: URI, options: PrepareImageOptions): PreparedPicture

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
