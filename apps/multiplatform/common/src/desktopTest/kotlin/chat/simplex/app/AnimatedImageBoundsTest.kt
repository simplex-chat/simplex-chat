package chat.simplex.app

import androidx.compose.runtime.MonotonicFrameClock
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.colorspace.ColorSpace
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import androidx.compose.ui.graphics.toAwtImage
import androidx.compose.ui.unit.IntSize
import androidx.compose.ui.window.WindowState
import chat.simplex.common.platform.MAX_SLOW_FRAME_DEBT
import chat.simplex.common.platform.PictureKey
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.frameWait
import chat.simplex.common.platform.frameCostWithinBounds
import chat.simplex.common.platform.frameDuration
import chat.simplex.common.platform.playAnimation
import chat.simplex.common.platform.slowFrameDebt
import chat.simplex.common.simplexWindowState
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import java.awt.Color
import java.util.Collections
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

class AnimatedImageBoundsTest {
  private lateinit var core: FakeCoreImages
  private val animation = PictureKey(PictureSource.DataUri("data:image/gif;base64,R0lGODlh"), IntSize(4, 4))
  private val recordedGif = PictureKey(PictureSource.DataUri(recordedGifUri), IntSize(16, 16))

  @BeforeTest
  fun setUp() {
    simplexWindowState.windowState = WindowState()
    core = FakeCoreImages().install()
  }

  @AfterTest
  fun tearDown() {
    core.restore()
  }

  @Test
  fun testAnimationShowsItsFramesInOrderForItsLoopCount() {
    assertEquals(List(3) { listOf(Color.RED, Color.GREEN, Color.BLUE) }.flatten(), shownFrames(recordedGif))
    assertEquals(listOf(recordedGif), core.opened)
    assertEquals(0, core.openHandles())
  }

  @Test
  fun testFramesBeforeAFrameThatIsNotDecodedKeepPlaying() {
    core.animate(animation.source, listOf(FakeFrame(Color.RED, 20), FakeFrame(Color.GREEN, 20), FakeFrame(Color.BLUE, 20, fails = true)), loopCount = 2)
    assertEquals(listOf(Color.RED, Color.GREEN, Color.RED, Color.GREEN), shownFrames())
    assertEquals(listOf(animation, animation), core.opened.toList())
    assertEquals(0, core.openHandles())
  }

  @Test
  fun testAnimationWhoseFirstFrameIsNotDecodedIsNotOpenedAgain() {
    core.animate(animation.source, listOf(FakeFrame(Color.RED, 20, fails = true), FakeFrame(Color.GREEN, 20)))
    assertEquals(listOf(), shownFrames())
    assertEquals(listOf(), shownFrames())
    assertEquals(listOf(animation), core.opened.toList())
    assertEquals(0, core.openHandles())
  }

  @Test
  fun testAnimationStopsAfterTwoFramesDecodedInOver100Ms() {
    core.animate(animation.source, List(4) { FakeFrame(Color.RED, 20, decodeMs = 120) })
    assertEquals(2, shownFrames().size)
  }

  @Test
  fun testAnimationStoppedForItsCostIsNotOpenedAgain() {
    core.animate(animation.source, List(4) { FakeFrame(Color.RED, 20, decodeMs = 120) })
    assertEquals(2, shownFrames().size)
    assertEquals(listOf(), shownFrames())
    assertEquals(listOf(animation), core.opened.toList())
  }

  @Test
  fun testAnimationStopsOnAFrameDecodedInOverASecond() {
    core.animate(animation.source, listOf(FakeFrame(Color.RED, 20), FakeFrame(Color.GREEN, 20, decodeMs = 1100), FakeFrame(Color.BLUE, 20)))
    assertEquals(listOf(Color.RED, Color.GREEN), shownFrames())
  }

  @Test
  fun testFramesOfADisplayP3AnimationAreShownInItsColourSpace() {
    core.animate(animation.source, listOf(FakeFrame(Color.RED, 20), FakeFrame(Color.GREEN, 20)), loopCount = 1)
    core.tagDisplayP3(animation.source)
    val shown = mutableListOf<ColorSpace>()
    runBlocking(frameClock) { playAnimation(animation, { false }) { shown += it.colorSpace } }
    assertEquals(listOf<ColorSpace>(ColorSpaces.DisplayP3, ColorSpaces.DisplayP3), shown)
  }

  @Test
  fun testAnimationWaitsWhileItIsHidden() {
    val hidden = mutableStateOf(true)
    val shown = Collections.synchronizedList(mutableListOf<Color>())
    runBlocking(frameClock) {
      val playing = launch(Dispatchers.Default) { playAnimation(recordedGif, { hidden.value }) { shown += it.color() } }
      delay(200)
      assertEquals(listOf(), shown.toList())
      assertEquals(listOf(), core.opened.toList())
      hidden.value = false
      Snapshot.sendApplyNotifications()
      playing.join()
    }
    assertEquals(List(3) { listOf(Color.RED, Color.GREEN, Color.BLUE) }.flatten(), shown)
  }

  @Test
  fun testAtMostFiveAnimationsPlayAtOnce() {
    val keys = (1..6).map(::playingAnimation)
    runBlocking(frameClock) {
      val playing = keys.associateWith { key -> launch(Dispatchers.Default) { playAnimation(key, { false }) {} } }
      awaitOpened(5)
      delay(300)
      assertEquals(5, core.opened.size)
      assertEquals(5, core.openHandles())
      playing.getValue(core.opened.first()).cancel()
      awaitOpened(6)
      delay(100)
      assertEquals(5, core.openHandles())
      playing.values.forEach { it.cancel() }
    }
    assertEquals(0, core.openHandles())
  }

  @Test
  fun testAnimationOpenedAgainAfterAFrameThatFailsKeepsPlaying() {
    val reopened = playingAnimation(1)
    core.animate(reopened.source, listOf(FakeFrame(Color.RED, 20), FakeFrame(Color.GREEN, 20), FakeFrame(Color.BLUE, 20, fails = true)))
    val waiting = playingAnimation(6)
    runBlocking(frameClock) {
      val playing = (listOf(reopened) + (2..5).map(::playingAnimation)).map { key -> launch(Dispatchers.Default) { playAnimation(key, { false }) {} } }
      awaitOpened(5)
      val playingWaiting = launch(Dispatchers.Default) { playAnimation(waiting, { false }) {} }
      withTimeout(10_000) { while (core.opened.toList().count { it == reopened } < 3) delay(10) }
      assertFalse(waiting in core.opened)
      (playing + playingWaiting).forEach { it.cancel() }
    }
  }

  @Test
  fun testAnimationOpensWhenFivePlayingAnimationsAreHidden() {
    val hidden = mutableStateOf(false)
    val shown = playingAnimation(6)
    runBlocking(frameClock) {
      val playing = (1..5).map { playingAnimation(it, frameMs = 10_000) }.map { key -> launch(Dispatchers.Default) { playAnimation(key, { hidden.value }) {} } }
      awaitOpened(5)
      hidden.value = true
      Snapshot.sendApplyNotifications()
      val playingShown = launch(Dispatchers.Default) { playAnimation(shown, { false }) {} }
      withTimeout(2_000) { while (shown !in core.opened) delay(10) }
      delay(300)
      assertEquals(1, core.openHandles())
      (playing + playingShown).forEach { it.cancel() }
    }
  }

  @Test
  fun testFramesShownAtTheFrameClockKeepTheirDuration() {
    core.animate(animation.source, List(20) { FakeFrame(Color.RED, 20) }, loopCount = 1)
    val started = System.nanoTime()
    runBlocking(displayFrameClock) { playAnimation(animation, { false }) {} }
    assertTrue((System.nanoTime() - started) / 1_000_000 < 20 * 30)
  }

  private fun playingAnimation(index: Int, frameMs: Int = 20): PictureKey =
    PictureKey(PictureSource.DataUri("data:image/gif;base64,R0lGODlh$index"), IntSize(4, 4)).also {
      core.animate(it.source, listOf(FakeFrame(Color.RED, frameMs), FakeFrame(Color.GREEN, frameMs)))
    }

  private suspend fun awaitOpened(count: Int) = withTimeout(10_000) {
    while (core.opened.size < count) delay(10)
  }

  private fun shownFrames(key: PictureKey = animation): List<Color> {
    val shown = mutableListOf<Color>()
    runBlocking(frameClock) { playAnimation(key, { false }) { shown += it.color() } }
    return shown
  }

  private val frameClock = object : MonotonicFrameClock {
    override suspend fun <R> withFrameNanos(onFrame: (Long) -> R): R = onFrame(System.nanoTime())
  }

  private val displayFrameClock = object : MonotonicFrameClock {
    override suspend fun <R> withFrameNanos(onFrame: (Long) -> R): R {
      delay(16)
      return onFrame(System.nanoTime())
    }
  }

  private fun ImageBitmap.color(): Color = Color(toAwtImage().getRGB(0, 0) and 0xFFFFFF)

  @Test
  fun testAFrameCheaperThanItsDelayWaitsAsItAlwaysDid() {
    assertEquals(70, frameWait(70, 0))
    assertEquals(70, frameWait(70, 2))
    assertEquals(70, frameWait(70, 70))
  }

  @Test
  fun testAFrameDearerThanItsDelayIsWaitedOut() {
    assertEquals(85, frameWait(20, 85))
    assertEquals(500, frameWait(20, 500))
    assertEquals(1000, frameWait(20, 1000))
  }

  @Test
  fun testAFrameCostOverTheStopBoundIsWaitedOutInFull() {
    assertEquals(1001, frameWait(20, 1001))
    assertEquals(5500, frameWait(20, 5500))
  }

  @Test
  fun testAFrameCostingUpToTheBoundIsWaitedOut() {
    assertTrue(frameCostWithinBounds(0))
    assertTrue(frameCostWithinBounds(85))
    assertTrue(frameCostWithinBounds(1000))
  }

  @Test
  fun testAFrameCostingMoreThanTheBoundStopsTheAnimation() {
    assertFalse(frameCostWithinBounds(1001))
    assertFalse(frameCostWithinBounds(5500))
    assertFalse(frameCostWithinBounds(8L * 60 * 60 * 1000))
  }

  @Test
  fun testTwoExpensiveFramesInARowStopTheAnimation() {
    var debt = slowFrameDebt(0, tooSlow = true)
    assertTrue(debt < MAX_SLOW_FRAME_DEBT)
    debt = slowFrameDebt(debt, tooSlow = true)
    assertTrue(debt >= MAX_SLOW_FRAME_DEBT)
  }

  @Test
  fun testAFrameThatOnlyOverranIsPaidOff() {
    var debt = slowFrameDebt(0, tooSlow = true)
    repeat(4) { debt = slowFrameDebt(debt, tooSlow = false) }
    assertEquals(0, debt)
  }

  @Test
  fun testAlternatingExpensiveFramesStillStopTheAnimation() {
    var debt = 0
    var frames = 0
    while (debt < MAX_SLOW_FRAME_DEBT && frames < 100) {
      debt = slowFrameDebt(debt, tooSlow = frames % 2 == 0)
      frames++
    }
    assertEquals(5, frames)
  }

  @Test
  fun testCheapFramesEarnNoCreditAgainstLaterExpensiveOnes() {
    var debt = 0
    repeat(1000) { debt = slowFrameDebt(debt, tooSlow = false) }
    assertEquals(0, debt)
    debt = slowFrameDebt(debt, tooSlow = true)
    debt = slowFrameDebt(debt, tooSlow = true)
    assertTrue(debt >= MAX_SLOW_FRAME_DEBT)
  }

  @Test
  fun testFrameDurationSubstitutesTheDefaultForFramesInAHurry() {
    assertEquals(100, frameDuration(0))
    assertEquals(100, frameDuration(10))
    assertEquals(100, frameDuration(-1))
  }

  @Test
  fun testFrameDurationKeepsAuthoredDelays() {
    assertEquals(70, frameDuration(70))
    assertEquals(600, frameDuration(600))
    assertEquals(Int.MAX_VALUE.toLong(), frameDuration(Int.MAX_VALUE))
  }

  @Test
  fun testFrameDurationRaisesDelaysBelowTheFloor() {
    assertEquals(20, frameDuration(11))
    assertEquals(20, frameDuration(19))
    assertEquals(20, frameDuration(20))
    assertEquals(21, frameDuration(21))
  }
}
