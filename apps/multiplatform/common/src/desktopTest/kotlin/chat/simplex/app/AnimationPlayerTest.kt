package chat.simplex.app

import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.platform.MAX_PLAYING_ANIMATIONS
import chat.simplex.common.platform.rememberAnimatedImage
import chat.simplex.common.simplexWindowState
import java.io.File
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNotSame
import kotlin.test.assertSame
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class AnimationPlayerTest {
  private val gif = CryptoFile(File("../../../tests/fixtures/gif/animated.gif").absolutePath, null)

  @BeforeTest
  fun showWindow() {
    simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
  }

  @Test
  fun aSixthAnimationShowsItsFirstFrameUntilAPlayingOneLeaves() = runComposeUiTest {
    FakePictures().use { pictures ->
      val stills = List(MAX_PLAYING_ANIMATIONS + 1) { ImageBitmap(1, 1) }
      val shown = arrayOfNulls<ImageBitmap>(stills.size)
      val visible = mutableStateOf(stills.indices.toList())
      setContent {
        for (i in visible.value) key(i) { shown[i] = rememberAnimatedImage(gif, stills[i]) }
      }
      waitUntil(timeoutMillis = 10_000) { stills.indices.count { shown[it] !== stills[it] } == MAX_PLAYING_ANIMATIONS }
      Thread.sleep(1_500)
      waitForIdle()
      assertEquals(MAX_PLAYING_ANIMATIONS, pictures.openPictures)
      val waiting = stills.indices.single { shown[it] === stills[it] }
      val playing = stills.indices.first { it != waiting }
      visible.value = stills.indices.filter { it != playing }
      waitUntil(timeoutMillis = 10_000) { shown[waiting] !== stills[waiting] }
      assertEquals(MAX_PLAYING_ANIMATIONS, pictures.openPictures)
    }
  }

  @Test
  fun anAnimationStopsAfterAFrameDecodedInMoreThanASecond() = runComposeUiTest {
    FakePictures().use { pictures ->
      pictures.frameDelayMs = 1_100
      val still = ImageBitmap(1, 1)
      var shown: ImageBitmap? = null
      setContent { shown = rememberAnimatedImage(gif, still) }
      waitUntil(timeoutMillis = 10_000) { pictures.frames.size == 1 && pictures.openPictures == 0 }
      Thread.sleep(1_500)
      waitForIdle()
      assertEquals(1, pictures.frames.size)
      assertNotSame(still, shown)
    }
  }

  @Test
  fun anAnimationStopsWhenTwoFramesInARowAreSlow() = runComposeUiTest {
    FakePictures().use { pictures ->
      pictures.frameDelayMs = 150
      val still = ImageBitmap(1, 1)
      setContent { rememberAnimatedImage(gif, still) }
      waitUntil(timeoutMillis = 10_000) { pictures.frames.size == 2 && pictures.openPictures == 0 }
      Thread.sleep(1_500)
      assertEquals(2, pictures.frames.size)
    }
  }

  @Test
  fun aFrameBitmapIsRewrittenOnlyAfterTheNextFrameIsComposed() = runComposeUiTest {
    FakePictures().use { pictures ->
      val still = ImageBitmap(1, 1)
      setContent { rememberAnimatedImage(gif, still) }
      waitUntil(timeoutMillis = 10_000) { pictures.frames.size == 2 }
      mainClock.autoAdvance = false
      val written = pictures.frames.size
      Thread.sleep(1_600)
      assertTrue(pictures.frames.size <= written + 1, "${pictures.frames.size - written} frames written without a composition")
    }
  }

  @Test
  fun aRefusedAnimationKeepsItsFirstFrame() = runComposeUiTest {
    FakePictures { 2 }.use { pictures ->
      val still = ImageBitmap(1, 1)
      var shown: ImageBitmap? = null
      setContent { shown = rememberAnimatedImage(gif, still) }
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 1 }
      Thread.sleep(500)
      waitForIdle()
      assertSame(still, shown)
      assertEquals(1, pictures.opened.size)
    }
  }
}
