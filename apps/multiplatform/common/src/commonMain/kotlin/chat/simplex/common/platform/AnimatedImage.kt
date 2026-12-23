package chat.simplex.common.platform

import androidx.compose.runtime.*
import androidx.compose.ui.graphics.ImageBitmap
import chat.simplex.common.model.CryptoFile
import kotlinx.coroutines.*
import kotlinx.coroutines.flow.first
import kotlinx.coroutines.sync.Semaphore
import kotlinx.coroutines.sync.withPermit

internal const val MAX_PLAYING_ANIMATIONS = 5
// 10ms or less is how "as fast as possible" is written, and browsers substitute 100ms for it
private const val MAX_UNSPECIFIED_FRAME_DURATION_MS = 10
private const val DEFAULT_FRAME_DURATION_MS = 100L
private const val MIN_FRAME_DURATION_MS = 20L
// A frame costing more than this holds most of a core to show under 10 frames a second
private const val MAX_FRAME_DECODE_MS = 100L
// Far above what a frame of a played animation can cost, so only a stall reaches it
private const val MAX_WAITED_FRAME_COST_MS = 10 * MAX_FRAME_DECODE_MS
private const val SLOW_FRAME_COST = 2
internal const val MAX_SLOW_FRAME_DEBT = 4

private val playingAnimations = Semaphore(MAX_PLAYING_ANIMATIONS)

/**
 * The current frame of the animation in [file], or [still] until it plays or when it fails before showing a frame;
 * after that it stops on the frame it reached. Decoding runs off the UI thread.
 */
@Composable
fun rememberAnimatedImage(file: CryptoFile, still: ImageBitmap, hidden: () -> Boolean = { false }): ImageBitmap {
  // Keyed as the decoding is, so frames are not written into a replaced state, and hidden is not a key so it
  // pauses instead of restarting. Every frame is a new wrapper, and only its identity says the image changed.
  val frame = remember(file, still) { mutableStateOf(still, neverEqualPolicy()) }
  val composed = remember(file, still) { mutableStateOf<ImageBitmap?>(null, referentialEqualityPolicy()) }
  val scope = LocalPictureScope.current
  LaunchedEffect(file, still) {
    val refusal = "animation ${file.filePath}"
    do {
      awaitFramesAreSeen(hidden)
      val wakes = currentPictureWakes()
      val ended = scope.isRefused(refusal) || playingAnimations.withPermit {
        withContext(animationDecoder) {
          val played = openPicture(file.filePath, file.cryptoArgs, PictureOrigin.Others, pictureBox).flatMap { picture ->
            picture.use { frames -> if (frames.animated) playFrames(frames, hidden, { composed.value }) { frame.value = it } else PictureResult.Refused }
          }
          when (played) {
            is PictureResult.Opened -> played.value
            PictureResult.Failed -> true.also { scope.fail(refusal, wakes) }
            else -> true.also { scope.refuse(refusal, wakes) }
          }
        }
      }
    } while (!ended)
  }
  val shown = frame.value
  SideEffect { composed.value = shown }
  return shown
}

// Decoding several large animations must not starve the long running calls that share this pool
@OptIn(ExperimentalCoroutinesApi::class)
private val animationDecoder = Dispatchers.Default.limitedParallelism(2)

private suspend fun playFrames(frames: PictureFrames, hidden: () -> Boolean, composed: () -> ImageBitmap?, showFrame: (ImageBitmap) -> Unit): PictureResult<Boolean> {
  try {
    val bitmaps = arrayOf(frames.newFrame(), frames.newFrame())
    var shown = 0
    var loops = 0
    var debt = 0
    while (true) {
      repeat(frames.frameCount) {
        if (shown > 0) awaitComposedOrUnseen(bitmaps[(shown - 1) % 2], composed, hidden)
        if (!framesAreSeen(hidden)) return PictureResult.Opened(false)
        val bitmap = bitmaps[shown++ % 2]
        val startedDecoding = System.nanoTime()
        val duration = frames.nextFrame(bitmap)
        // Wall time, so a frame can overrun by being descheduled rather than by being expensive
        val decodedIn = (System.nanoTime() - startedDecoding) / 1_000_000
        if (duration < 0) return if (duration == -2) PictureResult.Failed else PictureResult.Refused
        showFrame(bitmap)
        debt = slowFrameDebt(debt, decodedIn > MAX_FRAME_DECODE_MS)
        if (debt >= MAX_SLOW_FRAME_DEBT || decodedIn > MAX_WAITED_FRAME_COST_MS) {
          Log.d(TAG, "Animation too expensive to decode, stopping on this frame")
          return PictureResult.Opened(true)
        }
        if (unseenWithin(frameWait(frameDuration(duration), decodedIn), hidden)) return PictureResult.Opened(false)
      }
      loops++
      if (frames.loopCount in 1..loops) return PictureResult.Opened(true)
    }
  } catch (e: CancellationException) {
    throw e // the view is gone, not a decoding failure
  } catch (e: Throwable) {
    Log.e(TAG, "Unable to play animated image: $e")
    return PictureResult.Opened(true)
  }
}

// Composition survives the window being minimized or hidden, and the caller knows when its image cannot be seen
private suspend fun awaitFramesAreSeen(hidden: () -> Boolean) {
  if (framesAreSeen(hidden)) return
  snapshotFlow { framesAreSeen(hidden) }.first { it }
}

private fun framesAreSeen(hidden: () -> Boolean): Boolean = isAppVisible() && !hidden()

private suspend fun awaitComposedOrUnseen(last: ImageBitmap, composed: () -> ImageBitmap?, hidden: () -> Boolean) {
  snapshotFlow { composed() === last || !framesAreSeen(hidden) }.first { it }
}

private suspend fun unseenWithin(timeMs: Long, hidden: () -> Boolean): Boolean =
  withTimeoutOrNull(timeMs) { snapshotFlow { framesAreSeen(hidden) }.first { !it } } != null

// Waiting out the cost as well as the delay leaves an animation about half a decoder thread. The cost is
// wall time, so a stall is only waited out so far.
internal fun frameWait(delayMs: Long, costMs: Long): Long =
  maxOf(delayMs, costMs.coerceAtMost(MAX_WAITED_FRAME_COST_MS))

// Two expensive frames in a row reach the debt, and so do frames that alternate with cheap ones, which a
// count that reset would miss
internal fun slowFrameDebt(debt: Int, tooSlow: Boolean): Int =
  (debt + if (tooSlow) SLOW_FRAME_COST else -1).coerceAtLeast(0)

internal fun frameDuration(declaredMs: Int): Long =
  if (declaredMs <= MAX_UNSPECIFIED_FRAME_DURATION_MS) DEFAULT_FRAME_DURATION_MS
  else declaredMs.toLong().coerceAtLeast(MIN_FRAME_DURATION_MS)
