package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.key
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.platform.LocalPictureScope
import chat.simplex.common.platform.PictureScope
import chat.simplex.common.platform.chatImageNextFrame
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
      val stills = List(6) { ImageBitmap(1, 1) }
      val shown = arrayOfNulls<ImageBitmap>(stills.size)
      val visible = mutableStateOf(stills.indices.toList())
      setContent {
        for (i in visible.value) key(i) { shown[i] = rememberAnimatedImage(gif, stills[i]) }
      }
      waitUntil(timeoutMillis = 10_000) { stills.indices.count { shown[it] !== stills[it] } == 5 }
      Thread.sleep(1_500)
      waitForIdle()
      assertEquals(5, pictures.openPictures)
      val waiting = stills.indices.single { shown[it] === stills[it] }
      val playing = stills.indices.first { it != waiting }
      visible.value = stills.indices.filter { it != playing }
      waitUntil(timeoutMillis = 10_000) { shown[waiting] !== stills[waiting] }
      assertEquals(5, pictures.openPictures)
    }
  }

  @Test
  fun aHiddenAnimationGivesItsPlaceAtOnceDuringALongFrame() = runComposeUiTest {
    FakePictures().use {
      val fakeFrame = chatImageNextFrame
      chatImageNextFrame = { image, frame -> fakeFrame(image, frame).let { if (it < 0) it else 60_000 } }
      val stills = List(6) { ImageBitmap(1, 1) }
      val shown = arrayOfNulls<ImageBitmap>(stills.size)
      val hidden = mutableStateOf(-1)
      setContent {
        for (i in stills.indices) key(i) { shown[i] = rememberAnimatedImage(gif, stills[i]) { hidden.value == i } }
      }
      waitUntil(timeoutMillis = 10_000) { stills.indices.count { shown[it] !== stills[it] } == 5 }
      val waiting = stills.indices.single { shown[it] === stills[it] }
      hidden.value = stills.indices.first { it != waiting }
      waitUntil(timeoutMillis = 5_000) { shown[waiting] !== stills[waiting] }
    }
  }

  @Test
  fun anAnimationThatPlayedShowsItsFirstFrameWhileItWaitsForASlot() = runComposeUiTest {
    FakePictures().use { pictures ->
      val stills = List(6) { ImageBitmap(1, 1) }
      val shown = arrayOfNulls<ImageBitmap>(stills.size)
      val hidden = mutableStateOf(-1)
      setContent {
        for (i in stills.indices) key(i) { shown[i] = rememberAnimatedImage(gif, stills[i]) { hidden.value == i } }
      }
      waitUntil(timeoutMillis = 10_000) { stills.indices.count { shown[it] !== stills[it] } == 5 }
      val waiting = stills.indices.single { shown[it] === stills[it] }
      val played = stills.indices.first { it != waiting }
      hidden.value = played
      waitUntil(timeoutMillis = 10_000) { shown[waiting] !== stills[waiting] }
      hidden.value = -1
      Thread.sleep(1_500)
      waitForIdle()
      assertEquals(5, pictures.openPictures)
      assertSame(stills[played], shown[played])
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
      setContent { CompositionLocalProvider(LocalPictureScope provides PictureScope()) { shown = rememberAnimatedImage(gif, still) } }
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 1 }
      Thread.sleep(500)
      waitForIdle()
      assertSame(still, shown)
      assertEquals(1, pictures.opened.size)
    }
  }

  @Test
  fun aRefusedAnimationIsOpenedAgainOnlyInAnotherScope() = runComposeUiTest {
    FakePictures { 2 }.use { pictures ->
      val shown = showAgain(PictureScope())
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 1 }
      shown(null)
      assertEquals(1, pictures.opened.size, "opened again in its scope")
      shown(PictureScope())
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 2 }
    }
  }

  @Test
  fun anAnimationWhoseFrameIsRefusedIsNotOpenedAgainInItsScope() = runComposeUiTest {
    FakePictures().use { pictures ->
      chatImageNextFrame = { _, _ -> -1 }
      val shown = showAgain(PictureScope())
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 1 && pictures.openPictures == 0 }
      shown(null)
      assertEquals(1, pictures.opened.size, "opened again in its scope")
    }
  }

  @Test
  fun anAnimationThatFailsTwiceIsNotOpenedAgainWhereFailuresRecur() = runComposeUiTest {
    FakePictures { 5 }.use { pictures ->
      val shown = showAgain(PictureScope(failuresRecur = true))
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 1 }
      shown(null)
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 2 }
      shown(null)
      assertEquals(2, pictures.opened.size, "opened after its second failure")
      shown(PictureScope(failuresRecur = false))
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 3 }
      shown(null)
      waitUntil(timeoutMillis = 10_000) { pictures.opened.size == 4 }
    }
  }

  private fun ComposeUiTest.showAgain(first: PictureScope): (PictureScope?) -> Unit {
    val still = ImageBitmap(1, 1)
    val scope = mutableStateOf(first)
    val visible = mutableStateOf(true)
    setContent { CompositionLocalProvider(LocalPictureScope provides scope.value) { if (visible.value) rememberAnimatedImage(gif, still) } }
    return { next ->
      visible.value = false
      waitForIdle()
      if (next != null) scope.value = next
      visible.value = true
      waitForIdle()
      Thread.sleep(500)
      waitForIdle()
    }
  }
}
