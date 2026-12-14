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
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.dp
import chat.simplex.common.ui.theme.AppWallpaper
import chat.simplex.common.views.chat.chatViewBackgroundModifier
import chat.simplex.common.views.helpers.PresetWallpaper
import chat.simplex.common.views.helpers.WallpaperType
import kotlin.test.Test
import kotlin.test.assertEquals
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
}
