package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.size
import androidx.compose.material.MaterialTheme
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.drawWithCache
import androidx.compose.ui.draw.drawWithContent
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.graphicsLayer
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.hasClickAction
import androidx.compose.ui.test.hasParent
import androidx.compose.ui.test.onLast
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.dp
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.chatPrepareImage
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.wallpapersDir
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.AppWallpaper
import chat.simplex.common.ui.theme.CurrentColors
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.ui.theme.ThemeManager
import chat.simplex.common.views.chat.chatViewBackgroundModifier
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.PresetWallpaper
import chat.simplex.common.views.helpers.WallpaperType
import chat.simplex.common.views.helpers.rememberAppBarHandler
import chat.simplex.common.views.helpers.removeWallpaperFile
import chat.simplex.common.views.usersettings.AppearanceScope
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.Base64
import java.util.Collections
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
  fun anUncachedWallpaperShowsTheBackgroundColourUntilDecoded() = runComposeUiTest {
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
  fun removingNoWallpaperFileKeepsTheCache() {
    val filename = "test-wallpaper-${System.nanoTime()}.png"
    val cached = ImageBitmap(4, 3)
    WallpaperType.cachedImages[filename] = cached
    try {
      removeWallpaperFile(null)
      assertSame(cached, WallpaperType.cachedImages[filename])
    } finally {
      WallpaperType.cachedImages.remove(filename)
    }
  }

  @Test
  fun aWallpaperPickedOverThePresetIsAppliedAndSaved() = runComposeUiTest {
    val prepare = chatPrepareImage
    val sendCmd = chatSendCmdRetry
    val requests: MutableList<String> = Collections.synchronizedList(mutableListOf())
    val overrides = appPrefs.themeOverrides.get()
    val themeIds = appPrefs.currentThemeIds.get()
    val colors = CurrentColors.value
    val png = ByteArrayOutputStream().also { ImageIO.write(BufferedImage(4, 3, BufferedImage.TYPE_INT_RGB), "png", it) }.toByteArray()
    val picked = File.createTempFile("picked", ".png").apply { writeBytes(png) }
    FakePictures().use {
      try {
        chatPrepareImage = { _, _, _ -> """{"type": "prepared", "picture": "${Base64.getEncoder().encodeToString(png)}", "preview": "data:image/png;base64,AA=="}""" }
        chatSendCmdRetry = { _, cmd, _ -> requests += cmd; """{"result": {"type": "cmdOk"}}""" }
        ThemeManager.saveAndApplyWallpaper(colors.base, PresetWallpaper.SCHOOL.toType(colors.base))
        setContent {
          SimpleXTheme {
            CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) { AppearanceScope.ThemesSection(appPrefs.systemDarkTheme) }
          }
        }
        onAllNodes(hasClickAction() and hasParent(SemanticsMatcher.keyIsDefined(SemanticsProperties.CollectionInfo))).onLast().performClick()
        waitUntil(timeoutMillis = 5_000) { simplexWindowState.openDialog.isAwaiting }
        simplexWindowState.openDialog.onResult(picked)
        waitUntil(timeoutMillis = 5_000) { CurrentColors.value.wallpaper.type is WallpaperType.Image }
        waitUntil(timeoutMillis = 5_000) { requests.any { it.startsWith("/_save app settings ") } }
      } finally {
        chatPrepareImage = prepare
        chatSendCmdRetry = sendCmd
        removeWallpaperFile((CurrentColors.value.wallpaper.type as? WallpaperType.Image)?.filename)
        appPrefs.themeOverrides.set(overrides)
        appPrefs.currentThemeIds.set(themeIds)
        CurrentColors.value = colors
        picked.delete()
      }
    }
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
