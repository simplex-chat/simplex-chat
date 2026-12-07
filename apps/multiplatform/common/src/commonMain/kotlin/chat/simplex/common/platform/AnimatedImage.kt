package chat.simplex.common.platform

import androidx.compose.runtime.*
import androidx.compose.ui.graphics.ImageBitmap
import kotlinx.coroutines.*
import kotlinx.coroutines.flow.first
import kotlinx.coroutines.sync.Semaphore
import kotlinx.coroutines.sync.withPermit
import java.util.concurrent.ConcurrentHashMap

private const val MAX_UNSPECIFIED_FRAME_DURATION_MS = 10
private const val DEFAULT_FRAME_DURATION_MS = 100L
private const val MIN_FRAME_DURATION_MS = 20L
private const val MAX_FRAME_DECODE_MS = 100L
private const val MAX_WAITED_FRAME_COST_MS = 10 * MAX_FRAME_DECODE_MS
private const val SLOW_FRAME_COST = 2
internal const val MAX_SLOW_FRAME_DEBT = 4
private const val MAX_PLAYING_ANIMATIONS = 5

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

private val playingAnimations = Semaphore(MAX_PLAYING_ANIMATIONS)

internal val stoppedAnimations: MutableSet<PictureKey> = ConcurrentHashMap.newKeySet()

internal suspend fun playAnimation(key: PictureKey, hidden: () -> Boolean, showFrame: (ImageBitmap) -> Unit) {
  if (key in stoppedAnimations) return
  try {
    var playback: Playback? = null
    while (true) {
      awaitFramesAreSeen(hidden)
      val end = playingAnimations.withPermit {
        var played: PlaybackEnd
        do {
          if (!framesAreSeen(hidden)) return@withPermit PlaybackEnd.Hidden
          val opened = openPicture(key)
          if (opened !is PictureResult.Opened) return
          played = opened.value.use { picture -> playFrames(picture, playback ?: Playback(picture.info).also { playback = it }, hidden, showFrame) }
        } while (played == PlaybackEnd.FrameFailed)
        played
      }
      if (end == PlaybackEnd.Stopped) stoppedAnimations += key
      if (end != PlaybackEnd.Hidden) return
    }
  } catch (e: CancellationException) {
    throw e
  } catch (e: Throwable) {
    Log.e(TAG, "Unable to play animated image: $e")
  }
}

private class Playback(info: PictureInfo) {
  var frames = info.frameCount
  var playsLeft = info.loopCount
  var debt = 0
}

private enum class PlaybackEnd { Finished, Stopped, FrameFailed, Hidden }

private suspend fun playFrames(picture: OpenedPicture, playback: Playback, hidden: () -> Boolean, showFrame: (ImageBitmap) -> Unit): PlaybackEnd {
  while (true) {
    for (index in 0 until playback.frames) {
      if (!framesAreSeen(hidden)) return PlaybackEnd.Hidden
      val awaitingFrame = System.nanoTime()
      withFrameNanos {}
      val startedDecoding = System.nanoTime()
      val duration = picture.nextFrame()
      val decodedIn = (System.nanoTime() - startedDecoding) / 1_000_000
      if (duration < 0) {
        if (index == 0) {
          Log.d(TAG, "Animation frame not decoded, stopping")
          return PlaybackEnd.Stopped
        }
        Log.d(TAG, "Animation frame not decoded, playing the frames before it")
        playback.frames = index
        break
      }
      playback.debt = slowFrameDebt(playback.debt, decodedIn > MAX_FRAME_DECODE_MS)
      showFrame(picture.frame.rewrapped())
      if (playback.debt >= MAX_SLOW_FRAME_DEBT || !frameCostWithinBounds(decodedIn)) {
        Log.d(TAG, "Animation too expensive to decode, stopping on this frame")
        return PlaybackEnd.Stopped
      }
      if (framesHiddenWithin(frameWait(frameDuration(duration), decodedIn) - (startedDecoding - awaitingFrame) / 1_000_000, hidden)) return PlaybackEnd.Hidden
    }
    if (playback.playsLeft == 1) return PlaybackEnd.Finished
    if (playback.playsLeft > 1) playback.playsLeft--
    if (playback.frames < picture.info.frameCount) return PlaybackEnd.FrameFailed
  }
}

internal expect fun windowShowsPictures(): Boolean

internal expect fun ImageBitmap.rewrapped(): ImageBitmap

private suspend fun awaitFramesAreSeen(hidden: () -> Boolean) {
  if (!framesAreSeen(hidden)) snapshotFlow { framesAreSeen(hidden) }.first { it }
}

private suspend fun framesHiddenWithin(waitMs: Long, hidden: () -> Boolean): Boolean =
  withTimeoutOrNull(waitMs) { snapshotFlow { framesAreSeen(hidden) }.first { !it } } != null

private fun framesAreSeen(hidden: () -> Boolean): Boolean = windowShowsPictures() && !hidden()

internal fun frameWait(delayMs: Long, costMs: Long): Long =
  maxOf(delayMs, costMs)

internal fun frameCostWithinBounds(costMs: Long): Boolean = costMs <= MAX_WAITED_FRAME_COST_MS

internal fun slowFrameDebt(debt: Int, tooSlow: Boolean): Int =
  (debt + if (tooSlow) SLOW_FRAME_COST else -1).coerceAtLeast(0)

internal fun frameDuration(declaredMs: Int): Long =
  if (declaredMs <= MAX_UNSPECIFIED_FRAME_DURATION_MS) DEFAULT_FRAME_DURATION_MS
  else declaredMs.toLong().coerceAtLeast(MIN_FRAME_DURATION_MS)
