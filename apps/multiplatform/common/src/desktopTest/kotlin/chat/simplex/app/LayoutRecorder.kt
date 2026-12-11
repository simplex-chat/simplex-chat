package chat.simplex.app

import androidx.compose.runtime.Composable
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.ImageComposeScene
import androidx.compose.ui.Modifier
import androidx.compose.ui.MotionDurationScale
import androidx.compose.ui.layout.FirstBaseline
import androidx.compose.ui.layout.LastBaseline
import androidx.compose.ui.layout.layout
import androidx.compose.ui.layout.onGloballyPositioned
import androidx.compose.ui.layout.positionInRoot
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.LayoutDirection
import androidx.compose.ui.use
import chat.simplex.common.platform.pictureDecoder
import chat.simplex.common.platform.pictureDecoderThreads
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import org.jetbrains.skia.Image
import java.util.concurrent.CountDownLatch
import java.util.concurrent.CyclicBarrier
import kotlin.math.roundToInt

data class Placed(val x: Int, val y: Int, val width: Int, val height: Int)

fun Modifier.record(into: MutableMap<String, Placed>, name: String): Modifier = onGloballyPositioned {
  val p = it.positionInRoot()
  into[name] = Placed(p.x.roundToInt(), p.y.roundToInt(), it.size.width, it.size.height)
}

fun Modifier.fixed(width: Int, height: Int, baseline: Int?): Modifier = layout { measurable, _ ->
  val placeable = measurable.measure(Constraints.fixed(width, height))
  layout(width, height, if (baseline == null) emptyMap() else mapOf(FirstBaseline to baseline, LastBaseline to baseline)) { placeable.place(0, 0) }
}

private object InstantMotion : MotionDurationScale {
  override val scaleFactor = 0f
}

fun renderScene(direction: LayoutDirection = LayoutDirection.Ltr, width: Int = 400, height: Int = 400, frames: Int = 1, content: @Composable () -> Unit): Image =
  ImageComposeScene(width = width, height = height, density = Density(1f), layoutDirection = direction, coroutineContext = Dispatchers.Unconfined + InstantMotion, content = content).use { scene ->
    repeat(frames) {
      scene.render(it * 1_000_000_000L)
      awaitDecodedPictures()
    }
    scene.render((frames - 1) * 1_000_000_000L)
  }

fun awaitDecodedPictures() {
  val decoders = CyclicBarrier(pictureDecoderThreads)
  runBlocking { repeat(pictureDecoderThreads) { launch(pictureDecoder) { decoders.await() } } }
  Snapshot.sendApplyNotifications()
}

fun <T> whileDecoderIsBusy(block: (release: () -> Unit) -> T): T {
  val busy = CountDownLatch(pictureDecoderThreads)
  val released = CountDownLatch(1)
  repeat(pictureDecoderThreads) {
    CoroutineScope(pictureDecoder).launch {
      busy.countDown()
      released.await()
    }
  }
  busy.await()
  try {
    return block { released.countDown() }
  } finally {
    released.countDown()
  }
}

fun Placed.relativeTo(origin: Placed) = Placed(x - origin.x, y - origin.y, width, height)
