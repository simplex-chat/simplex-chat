package chat.simplex.common.platform

import androidx.compose.runtime.*
import androidx.compose.ui.graphics.ImageBitmap
import kotlinx.coroutines.*
import kotlinx.coroutines.flow.first

private const val MAX_UNSPECIFIED_FRAME_DURATION_MS = 10
private const val DEFAULT_FRAME_DURATION_MS = 100L
private const val MIN_FRAME_DURATION_MS = 20L
private const val MAX_FRAME_DECODE_MS = 100L
private const val MAX_WAITED_FRAME_COST_MS = 10 * MAX_FRAME_DECODE_MS
private const val SLOW_FRAME_COST = 2
internal const val MAX_SLOW_FRAME_DEBT = 4

@Composable
fun rememberAnimatedImage(picture: LoadedPicture, hidden: () -> Boolean = { false }): ImageBitmap {
  val frame = remember(picture) { mutableStateOf(picture.decoded.bitmap, neverEqualPolicy()) }
  LaunchedEffect(picture) {
    if (picture.decoded.info.frameCount > 1) withContext(animationDecoder) {
      playAnimation(picture.key, hidden) { frame.value = it }
    }
  }
  return frame.value
}

@OptIn(ExperimentalCoroutinesApi::class)
private val animationDecoder = Dispatchers.Default.limitedParallelism(2)

internal suspend fun playAnimation(key: PictureKey, hidden: () -> Boolean, showFrame: (ImageBitmap) -> Unit) {
  try {
    val opened = openPicture(key)
    if (opened is PictureResult.Opened) opened.value.use { playFrames(it, hidden, showFrame) }
  } catch (e: CancellationException) {
    throw e
  } catch (e: Throwable) {
    Log.e(TAG, "Unable to play animated image: $e")
  }
}

private suspend fun playFrames(picture: OpenedPicture, hidden: () -> Boolean, showFrame: (ImageBitmap) -> Unit) {
  val bitmap = ImageBitmap(picture.info.width, picture.info.height, hasAlpha = picture.info.hasAlpha)
  var playsLeft = picture.info.loopCount
  var debt = 0
  while (true) {
    repeat(picture.info.frameCount) {
      awaitFramesAreSeen(hidden)
      val startedDecoding = System.nanoTime()
      val duration = picture.nextFrame(bitmap)
      val decodedIn = (System.nanoTime() - startedDecoding) / 1_000_000
      if (duration < 0) {
        Log.d(TAG, "Animation frame not decoded, stopping on the previous frame")
        return
      }
      debt = slowFrameDebt(debt, decodedIn > MAX_FRAME_DECODE_MS)
      showFrame(bitmap.rewrapped())
      if (debt >= MAX_SLOW_FRAME_DEBT || !frameCostWithinBounds(decodedIn)) {
        Log.d(TAG, "Animation too expensive to decode, stopping on this frame")
        return
      }
      delay(frameWait(frameDuration(duration), decodedIn))
    }
    if (playsLeft == 1) return
    if (playsLeft > 1) playsLeft--
    picture.rewind()
  }
}

internal expect fun windowShowsPictures(): Boolean

internal expect fun ImageBitmap.rewrapped(): ImageBitmap

private suspend fun awaitFramesAreSeen(hidden: () -> Boolean) {
  if (!framesAreSeen(hidden)) snapshotFlow { framesAreSeen(hidden) }.first { it }
  withFrameNanos {}
}

private fun framesAreSeen(hidden: () -> Boolean): Boolean = windowShowsPictures() && !hidden()

internal fun frameWait(delayMs: Long, costMs: Long): Long =
  maxOf(delayMs, costMs)

internal fun frameCostWithinBounds(costMs: Long): Boolean = costMs <= MAX_WAITED_FRAME_COST_MS

internal fun slowFrameDebt(debt: Int, tooSlow: Boolean): Int =
  (debt + if (tooSlow) SLOW_FRAME_COST else -1).coerceAtLeast(0)

internal fun frameDuration(declaredMs: Int): Long =
  if (declaredMs <= MAX_UNSPECIFIED_FRAME_DURATION_MS) DEFAULT_FRAME_DURATION_MS
  else declaredMs.toLong().coerceAtLeast(MIN_FRAME_DURATION_MS)
