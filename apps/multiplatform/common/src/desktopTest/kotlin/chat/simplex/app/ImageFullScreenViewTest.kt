package chat.simplex.app

import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.runtime.Composable
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.ImageComposeScene
import androidx.compose.ui.Modifier
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.use
import androidx.compose.ui.window.WindowState
import chat.simplex.common.platform.*
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chat.ProviderMedia
import chat.simplex.common.views.chat.item.FullScreenImageView
import chat.simplex.common.views.chat.item.ImageFullScreenView
import chat.simplex.common.views.chat.item.ImageGalleryProvider
import kotlinx.coroutines.Dispatchers
import org.jetbrains.skia.Bitmap
import org.jetbrains.skia.Image
import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.util.UUID
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import javax.imageio.ImageIO
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNotEquals
import kotlin.test.assertTrue

class ImageFullScreenViewTest {
  private lateinit var core: FakeCoreImages

  @BeforeTest
  fun setUp() {
    simplexWindowState.windowState = WindowState(size = DpSize(SCENE_SIZE.dp, SCENE_SIZE.dp))
    core = FakeCoreImages().install()
  }

  @AfterTest
  fun tearDown() {
    core.restore()
  }

  @Test
  fun testFullScreenPictureIsShown() {
    val picture = loadedPicture(encodePng(3000, 3000, Color.RED))
    scene { FullScreenImageView(Modifier.fillMaxSize(), picture) }.use { scene ->
      assertEquals(Color.RED.rgb, scene.render().centerColor())
    }
  }

  @Test
  fun testFullScreenAnimationShowsItsFrames() {
    val picture = animatedPicture(FakeFrame(Color.GREEN, 20), FakeFrame(Color.YELLOW, 20))
    scene { FullScreenImageView(Modifier.fillMaxSize(), picture) }.use { scene ->
      assertEquals(Color.GREEN.rgb, scene.render().centerColor())
      assertTrue(scene.renderUntil { it.centerColor() == Color.YELLOW.rgb })
    }
  }

  @Test
  fun testFullScreenAnimationStopsOnAFrameDecodedInOverASecond() {
    val picture = animatedPicture(FakeFrame(Color.WHITE, 20), FakeFrame(Color.WHITE, 20), FakeFrame(Color.BLACK, 20, decodeMs = 1100), FakeFrame(Color.WHITE, 20))
    scene { FullScreenImageView(Modifier.fillMaxSize(), picture) }.use { scene ->
      assertTrue(scene.renderUntil { it.centerColor() == Color.BLACK.rgb })
      assertFalse(scene.renderUntil(timeoutMs = 3_000) { it.centerColor() == Color.WHITE.rgb })
    }
  }

  @Test
  fun testFullScreenAnimationIsClosedWhenTheViewIsGone() {
    val picture = animatedPicture(FakeFrame(Color.GREEN, 20), FakeFrame(Color.YELLOW, 20))
    val shown = mutableStateOf(true)
    scene { if (shown.value) FullScreenImageView(Modifier.fillMaxSize(), picture) }.use { scene ->
      assertTrue(scene.renderUntil { it.centerColor() == Color.YELLOW.rgb })
      shown.value = false
      assertTrue(scene.renderUntil { core.openHandles() == 0 })
    }
  }

  @Test
  fun testGalleryLoadsImagesOffTheUiThread() {
    val image = ProviderMedia.Image(loadedPicture(encodePng(2, 2, Color.RED)))
    val loadedOn = ConcurrentLinkedQueue<Thread>()
    val scrolledToStart = AtomicBoolean(false)
    val provider = object : ImageGalleryProvider {
      override val initialIndex = 5000
      override val totalMediaSize = mutableStateOf(10000)
      override fun getMedia(index: Int): ProviderMedia? {
        loadedOn += Thread.currentThread()
        return if (index == initialIndex - 1) null else image
      }
      override fun currentPageChanged(index: Int) {}
      override fun scrollToStart() = scrolledToStart.set(true)
      override fun onDismiss(index: Int) {}
    }
    scene { ImageFullScreenView({ provider }, close = {}) }.use { scene ->
      assertTrue(scene.renderUntil { scrolledToStart.get() && it.centerColor() == Color.RED.rgb })
    }
    assertTrue(loadedOn.isNotEmpty())
    assertTrue(loadedOn.none { it == Thread.currentThread() })
  }

  @Test
  fun testGalleryShowsNothingUntilTheImageIsLoaded() {
    val image = ProviderMedia.Image(loadedPicture(encodePng(2, 2, Color.RED)))
    val imageLoaded = CountDownLatch(1)
    val closed = AtomicBoolean(false)
    val provider = object : ImageGalleryProvider {
      override val initialIndex = 5000
      override val totalMediaSize = mutableStateOf(10000)
      override fun getMedia(index: Int): ProviderMedia? {
        if (index == initialIndex) imageLoaded.await(3, TimeUnit.SECONDS)
        return image
      }
      override fun currentPageChanged(index: Int) {}
      override fun scrollToStart() {}
      override fun onDismiss(index: Int) {}
    }
    scene { ImageFullScreenView({ provider }, close = { closed.set(true) }) }.use { scene ->
      repeat(3) { assertNotEquals(Color.RED.rgb, scene.render().centerColor()) }
      imageLoaded.countDown()
      assertTrue(scene.renderUntil { it.centerColor() == Color.RED.rgb })
    }
    assertFalse(closed.get())
  }

  private fun animatedPicture(vararg frames: FakeFrame): LoadedPicture {
    val key = PictureKey(PictureSource.DataUri("data:image/gif;base64,${UUID.randomUUID()}"), FULL_SCREEN_PICTURE_SIZE)
    core.animate(key.source, frames.toList())
    val decoded = decodePicture(key)
    check(decoded is PictureResult.Opened)
    return LoadedPicture(key, decoded.value)
  }

  private fun scene(content: @Composable () -> Unit): ImageComposeScene =
    ImageComposeScene(width = SCENE_SIZE, height = SCENE_SIZE, density = Density(1f), coroutineContext = Dispatchers.Unconfined, content = content)

  private fun ImageComposeScene.renderUntil(timeoutMs: Long = 30_000, rendered: (Image) -> Boolean): Boolean {
    val deadline = System.nanoTime() + timeoutMs * 1_000_000
    while (System.nanoTime() < deadline) {
      Snapshot.sendApplyNotifications()
      if (rendered(render(System.nanoTime()))) return true
      Thread.sleep(20)
    }
    return false
  }

  private fun Image.centerColor(): Int = Bitmap.makeFromImage(this).getColor(SCENE_SIZE / 2, SCENE_SIZE / 2)

  private fun encodePng(width: Int, height: Int, color: Color): ByteArray =
    ByteArrayOutputStream().use { out ->
      val image = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
      image.createGraphics().apply { this.color = color; fillRect(0, 0, width, height); dispose() }
      ImageIO.write(image, "png", out)
      out.toByteArray()
    }

  private companion object {
    const val SCENE_SIZE = 100
  }
}
