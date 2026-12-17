package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.size
import androidx.compose.material.MaterialTheme
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.drawWithCache
import androidx.compose.ui.draw.drawWithContent
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.dp
import chat.simplex.common.platform.wallpapersDir
import chat.simplex.common.ui.theme.AppWallpaper
import chat.simplex.common.views.chat.chatViewBackgroundModifier
import chat.simplex.common.views.helpers.PresetWallpaper
import chat.simplex.common.views.helpers.WallpaperType
import java.awt.image.BufferedImage
import java.io.File
import javax.imageio.ImageIO
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertSame
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class ChatWallpaperTest {
  private fun Modifier.cacheBlockOfEachCall(onBuild: () -> Unit): Modifier = drawWithCache { onBuild(); onDrawBehind {} }

  @Test
  fun wallpaperIsDrawnAgainOnlyWhenItsInputsChange() = runComposeUiTest {
    val wallpaper = mutableStateOf(AppWallpaper(tint = Color.Red, type = WallpaperType.Preset(PresetWallpaper.CATS.filename, null)))
    val unrelated = mutableStateOf(0)
    var compositions = 0
    var draws = 0
    var builds = 0
    val countDraws = Modifier.drawWithContent { draws++; drawContent() }
    setContent {
      compositions++
      unrelated.value
      Column {
        Box(Modifier.size(200.dp).graphicsLayer().chatViewBackgroundModifier(MaterialTheme.colors, wallpaper.value, null, null, drawWallpaper = true, drawWallpaperImage = true).then(countDraws))
        Box(Modifier.size(10.dp).graphicsLayer().cacheBlockOfEachCall { builds++ })
      }
    }
    waitForIdle()
    val drawn = draws
    val built = builds
    assertTrue(drawn > 0)
    mainClock.advanceTimeBy(1_000)
    waitForIdle()
    assertEquals(drawn, draws, "frames without changes")
    assertEquals(built, builds, "frames without changes")
    val composed = compositions
    unrelated.value++
    waitForIdle()
    assertTrue(compositions > composed)
    assertTrue(builds > built, "a new cache block builds the cache again")
    assertEquals(drawn, draws, "recomposition for an unrelated change")
    wallpaper.value = wallpaper.value.copy(tint = Color.Blue)
    waitForIdle()
    assertTrue(draws > drawn, "tint change")
  }

  @Test
  fun aPickedWallpaperIsDecodedOffTheUiThread() = runComposeUiTest {
    val file = File(wallpapersDir, "test-wallpaper-${System.nanoTime()}.png").apply { ImageIO.write(BufferedImage(4, 3, BufferedImage.TYPE_INT_RGB), "png", this) }
    FakePictures().use {
      val type = WallpaperType.Image(file.name, null, null)
      val shown = mutableListOf<ImageBitmap?>()
      setContent { shown += type.loadedImage() }
      waitUntil(timeoutMillis = 5_000) { shown.last() != null }
      assertEquals(null, shown.first(), "the first composition shows the background colour")
      assertEquals(4 to 3, shown.last()!!.let { it.width to it.height })
    }
    file.delete()
  }

  @Test
  fun aCachedWallpaperIsShownInTheFirstComposition() = runComposeUiTest {
    val filename = "test-wallpaper-${System.nanoTime()}.png"
    val cached = ImageBitmap(4, 3)
    WallpaperType.cachedImages[filename] = cached
    try {
      val type = WallpaperType.Image(filename, null, null)
      val shown = mutableListOf<ImageBitmap?>()
      setContent { shown += type.loadedImage() }
      waitForIdle()
      assertSame(cached, shown.first(), "the first composition shows the cached bitmap")
    } finally {
      WallpaperType.cachedImages.remove(filename)
    }
  }
}
