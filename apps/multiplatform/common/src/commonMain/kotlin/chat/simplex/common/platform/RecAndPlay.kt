package chat.simplex.common.platform

import androidx.compose.runtime.MutableState
import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.model.*
import kotlinx.coroutines.CoroutineScope
import java.text.NumberFormat
import kotlin.math.pow
import kotlin.math.roundToInt

interface RecorderInterface {
  companion object {
    // Allows to stop the recorder from outside without having the recorder in a variable
    var stopRecording: (() -> Unit)? = null
    val extension: String = "m4a"
  }
  fun start(onProgressUpdate: (position: Int?, finished: Boolean) -> Unit): String
  fun stop(): Int
}

expect class RecorderNative(): RecorderInterface

enum class TrackState {
  PLAYING, PAUSED, REPLACED
}

enum class PlaybackSpeed(private val step: Int) {
  X0_5(-4), X0_6(-3), X0_7(-2), X0_85(-1), X1(0), X1_2(1), X1_4(2), X1_7(3), X2(4);

  val rate: Float get() = 2f.pow(step / 4f)

  val next: PlaybackSpeed get() = when (this) {
    X1 -> X1_4
    X1_4 -> X0_7
    else -> X1
  }

  val text: String get() = NumberFormat.getNumberInstance().apply { maximumFractionDigits = 2 }.format((rate * 20).roundToInt() / 20.0) + "×"

  companion object {
    val main = listOf(X0_5, X0_7, X1, X1_4, X2)
  }
}

data class CurrentlyPlayingState(
  val fileSource: CryptoFile,
  val onProgressUpdate: (position: Int?, state: TrackState) -> Unit,
  val smallView: Boolean,
)

interface AudioPlayerInterface {
  val currentlyPlaying: MutableState<CurrentlyPlayingState?>
  fun play(
    fileSource: CryptoFile,
    audioPlaying: MutableState<Boolean>,
    progress: MutableState<Int>,
    duration: MutableState<Int>,
    speed: MutableState<PlaybackSpeed> = mutableStateOf(PlaybackSpeed.X1),
    resetOnEnd: Boolean,
    smallView: Boolean,
  )
  fun stop()
  fun stop(item: ChatItem)
  fun stop(fileName: String?)
  fun pause(audioPlaying: MutableState<Boolean>, pro: MutableState<Int>)
  fun seekTo(ms: Int, pro: MutableState<Int>, filePath: String?)
  fun setSpeed(speed: PlaybackSpeed, state: MutableState<PlaybackSpeed>, filePath: String?)
  fun duration(unencryptedFilePath: String): Int?
}

expect object AudioPlayer: AudioPlayerInterface

interface SoundPlayerInterface {
  fun start(scope: CoroutineScope, sound: Boolean)
  fun stop()
}

interface CallSoundsPlayerInterface {
  fun startConnectingCallSound(scope: CoroutineScope)
  fun startInCallSound(scope: CoroutineScope)
  fun stop()
  fun vibrate(times: Int = 1)
}

expect object SoundPlayer: SoundPlayerInterface

expect object CallSoundsPlayer: CallSoundsPlayerInterface
