package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.width
import androidx.compose.runtime.Composable
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.ExperimentalComposeUiApi
import androidx.compose.ui.ImageComposeScene
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.input.pointer.PointerButton
import androidx.compose.ui.input.pointer.PointerButtons
import androidx.compose.ui.input.pointer.PointerEventType
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.IntSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.use
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.platform.PictureScope
import chat.simplex.common.platform.chatImageOpen
import chat.simplex.common.platform.chatPictureBox
import chat.simplex.common.platform.getAppFilePath
import chat.simplex.common.platform.pictureBox
import chat.simplex.common.platform.sourceBox
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.chat.ProviderMedia
import chat.simplex.common.views.chat.item.CIImageView
import chat.simplex.common.views.chat.item.ImageFullScreenView
import chat.simplex.common.views.chat.item.ImageGalleryProvider
import chat.simplex.common.views.chat.item.WHEEL_ZOOM_PAUSE_MS
import chat.simplex.common.views.chat.item.pinchZooms
import chat.simplex.common.views.helpers.ModalManager
import chat.simplex.common.views.helpers.cachedLoadedImage
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.getLoadedImage
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import org.jetbrains.skia.Bitmap
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import javax.imageio.ImageIO
import kotlin.math.pow
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

@OptIn(ExperimentalComposeUiApi::class)
class ImageFullScreenZoomTest {
  private fun quadrants(width: Int, height: Int, colors: List<java.awt.Color> = listOf(java.awt.Color.RED, java.awt.Color.BLUE, java.awt.Color.GREEN, java.awt.Color.YELLOW)): ByteArray {
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    image.createGraphics().apply {
      color = colors[0]
      fillRect(0, 0, width / 2, height / 2)
      color = colors[1]
      fillRect(width / 2, 0, width / 2, height / 2)
      color = colors[2]
      fillRect(0, height / 2, width / 2, height / 2)
      color = colors[3]
      fillRect(width / 2, height / 2, width / 2, height / 2)
      dispose()
    }
    return ByteArrayOutputStream().also { ImageIO.write(image, "png", it) }.toByteArray()
  }

  private fun gallery(image: ByteArray, data: () -> ByteArray = { image }) = object : ImageGalleryProvider {
    private val files = mutableMapOf<ByteArray, CryptoFile>()
    override val initialIndex = 0
    override val totalMediaSize = mutableStateOf(1)
    override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(file(data()), null, "data:image/png;base64," + Base64.getEncoder().encodeToString(image), null) else null
    private fun file(bytes: ByteArray) = files.getOrPut(bytes) {
      CryptoFile(File.createTempFile("gallery", ".png").apply { writeBytes(bytes); deleteOnExit() }.absolutePath, null)
    }
    override fun currentPageChanged(index: Int) {}
    override fun scrollToStart() {}
    override fun onDismiss(index: Int) {}
  }

  private enum class Shown { RED, BLUE, GREEN, YELLOW, BACKGROUND }

  private fun ImageComposeScene.shownAt(x: Int, y: Int = 200): Shown? {
    val color = Color(Bitmap.makeFromImage(render()).getColor(x, y))
    fun high(c: Float) = c > 0.8f
    fun low(c: Float) = c < 0.2f
    return when {
      high(color.red) && low(color.green) && low(color.blue) -> Shown.RED
      low(color.red) && low(color.green) && high(color.blue) -> Shown.BLUE
      low(color.red) && high(color.green) && low(color.blue) -> Shown.GREEN
      high(color.red) && high(color.green) && low(color.blue) -> Shown.YELLOW
      color.red < 0.1f && color.green < 0.1f && color.blue < 0.1f -> Shown.BACKGROUND
      else -> null
    }
  }

  private fun ImageComposeScene.wheel(x: Float, notches: Float) {
    sendPointerEvent(PointerEventType.Scroll, Offset(x, 300f), scrollDelta = Offset(0f, notches))
    render()
  }

  private fun ImageComposeScene.drag(from: Offset, to: Offset, steps: Int = 1, beforeEachMove: () -> Unit = {}) {
    sendPointerEvent(PointerEventType.Press, from, buttons = PointerButtons(isPrimaryPressed = true), button = PointerButton.Primary)
    for (step in 1..steps) {
      beforeEachMove()
      sendPointerEvent(PointerEventType.Move, from + (to - from) * (step.toFloat() / steps), buttons = PointerButtons(isPrimaryPressed = true))
      render()
    }
    sendPointerEvent(PointerEventType.Release, to, buttons = PointerButtons(), button = PointerButton.Primary)
  }

  private fun ImageComposeScene.click(x: Float) {
    sendPointerEvent(PointerEventType.Press, Offset(x, 300f), buttons = PointerButtons(isPrimaryPressed = true), button = PointerButton.Primary)
    sendPointerEvent(PointerEventType.Release, Offset(x, 300f), buttons = PointerButtons(), button = PointerButton.Primary)
  }

  private fun fullScreen(
    provider: ImageGalleryProvider = gallery(quadrants(400, 200)),
    wrapper: @Composable (@Composable () -> Unit) -> Unit = { it() },
    test: ImageComposeScene.(closed: () -> Boolean) -> Unit
  ) {
    var closed = false
    simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
    FakePictures().use {
      runBlocking(Dispatchers.Swing) {
        ImageComposeScene(800, 600, Density(1f), coroutineContext = Dispatchers.Unconfined) {
          wrapper { ImageFullScreenView({ provider }) { closed = true } }
        }.use { scene ->
          scene.renderDecoded(0)
          pauseScrolls()
          scene.test { closed }
          awaitDecodes()
        }
      }
    }
  }

  private fun pauseScrolls() = Thread.sleep(WHEEL_ZOOM_PAUSE_MS + 100)

  private fun ImageComposeScene.assertFits(topLeft: Shown, bottomRight: Shown) =
    assertEquals(listOf(Shown.BACKGROUND, topLeft, bottomRight, Shown.BACKGROUND), listOf(shownAt(10, 95), shownAt(10, 105), shownAt(790, 495), shownAt(790, 505)))

  private fun chatPictureThenFull(test: ImageComposeScene.(arrive: () -> Unit) -> Unit) {
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(quadrants(2400, 1200)) }
    val ciFile = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(quadrants(40, 20))
    val provider = object : ImageGalleryProvider {
      override val initialIndex = 0
      override val totalMediaSize = mutableStateOf(1)
      override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(CryptoFile(path, null), ciFile, preview, null) else null
      override fun currentPageChanged(index: Int) {}
      override fun scrollToStart() {}
      override fun onDismiss(index: Int) {}
    }
    val started = CountDownLatch(1)
    val full = CountDownLatch(1)
    simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
    try {
      FakePictures().use {
        runBlocking { getLoadedImage(ciFile, chatPictureBox(400), PictureScope()) }
        assertEquals(400 to 200, cachedLoadedImage(ciFile)?.first?.let { it.width to it.height })
        picture.writeBytes(quadrants(2400, 1200, listOf(java.awt.Color.BLUE, java.awt.Color.RED, java.awt.Color.YELLOW, java.awt.Color.GREEN)))
        val open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
          if (source == path && IntSize(maxWidth, maxHeight) == IntSize(800, 600)) {
            started.countDown()
            full.await(10, TimeUnit.SECONDS)
          }
          open(source, key, nonce, origin, maxWidth, maxHeight, info)
        }
        runBlocking(Dispatchers.Swing) {
          ImageComposeScene(800, 600, Density(1f), coroutineContext = Dispatchers.Unconfined) {
            ImageFullScreenView({ provider }) {}
          }.use { scene ->
            scene.render()
            pauseScrolls()
            scene.test {
              assertTrue(started.await(10, TimeUnit.SECONDS))
              full.countDown()
              scene.renderDecoded(0)
            }
          }
        }
      }
    } finally {
      full.countDown()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun testTheFullPictureFitsAsTheChatsSmallerPictureDidAndAfterAZoomAndItsReset() = chatPictureThenFull { arrive ->
    assertFits(Shown.RED, Shown.YELLOW)
    arrive()
    assertFits(Shown.BLUE, Shown.GREEN)
    wheel(400f, -3f)
    wheel(400f, 10f)
    assertFits(Shown.BLUE, Shown.GREEN)
  }

  @Test
  fun testAPictureOpensAtTheScreensSizeAndAZoomPastItsResolutionDecodesItWhole() = fullScreen(gallery(quadrants(2400, 1200))) { _ ->
    val open = chatImageOpen
    val boxes = Collections.synchronizedList(mutableListOf<IntSize>())
    chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
      boxes += IntSize(maxWidth, maxHeight)
      open(source, key, nonce, origin, maxWidth, maxHeight, info)
    }
    try {
      assertFits(Shown.RED, Shown.YELLOW)
      assertEquals(emptyList(), boxes.filter { it == sourceBox })
      wheel(400f, -3f)
      renderDecoded(0)
      assertEquals(listOf(sourceBox), boxes.filter { it == sourceBox })
    } finally {
      chatImageOpen = open
    }
  }

  private fun recordOpens(): Pair<MutableList<IntSize>, () -> Unit> {
    val open = chatImageOpen
    val boxes = Collections.synchronizedList(mutableListOf<IntSize>())
    chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
      if (!source.startsWith("data:") && (maxWidth != 0 || maxHeight != 0)) boxes += IntSize(maxWidth, maxHeight)
      open(source, key, nonce, origin, maxWidth, maxHeight, info)
    }
    return boxes to { chatImageOpen = open }
  }

  @Test
  fun testAPageItsPictureDoesNotCoverDecodesItAgainUnlikeACoveredPageOrAWholePicture() {
    val page = mutableStateOf(DpSize(400.dp, 300.dp))
    fullScreen(gallery(quadrants(2400, 1200)), wrapper = { content -> Box(Modifier.size(page.value)) { content() } }) { _ ->
      val (boxes, restore) = recordOpens()
      try {
        page.value = DpSize(800.dp, 600.dp)
        renderDecoded(0)
        assertEquals(listOf(IntSize(800, 600)), boxes.toList())
        page.value = DpSize(400.dp, 300.dp)
        renderDecoded(0)
        page.value = DpSize(800.dp, 600.dp)
        renderDecoded(0)
        assertEquals(listOf(IntSize(800, 600)), boxes.toList())
        wheel(400f, -3f)
        renderDecoded(0)
        assertEquals(listOf(IntSize(800, 600), sourceBox), boxes.toList())
        page.value = DpSize(400.dp, 300.dp)
        renderDecoded(0)
        page.value = DpSize(800.dp, 600.dp)
        renderDecoded(0)
        assertEquals(listOf(IntSize(800, 600), sourceBox), boxes.toList())
      } finally {
        restore()
      }
    }
  }

  @Test
  fun testAZoomedAnimationIsNeitherDecodedWholeNorRestarted() {
    val gif = File("../../../tests/fixtures/gif/animated.gif").readBytes()
    fullScreen(gallery(quadrants(40, 32)) { gif }, wrapper = { content -> Box(Modifier.size(100.dp, 80.dp)) { content() } }) { _ ->
      val (boxes, restore) = recordOpens()
      try {
        sendPointerEvent(PointerEventType.Scroll, Offset(50f, 40f), scrollDelta = Offset(0f, -3f))
        renderDecoded(0)
        assertEquals(emptyList(), boxes.toList())
      } finally {
        restore()
      }
    }
  }

  @Test
  fun testTheChatsAnimationPlaysWithoutAPageDecodeAlsoAfterItsPageWidens() {
    val name = "animation-${UUID.randomUUID()}.gif"
    val path = getAppFilePath(name)
    val animation = File(path).also { it.parentFile.mkdirs(); it.writeBytes(File("../../../tests/fixtures/gif/animated.gif").readBytes()) }
    val ciFile = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(quadrants(40, 32))
    val provider = object : ImageGalleryProvider {
      override val initialIndex = 0
      override val totalMediaSize = mutableStateOf(1)
      override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(CryptoFile(path, null), ciFile, preview, null) else null
      override fun currentPageChanged(index: Int) {}
      override fun scrollToStart() {}
      override fun onDismiss(index: Int) {}
    }
    val page = mutableStateOf(DpSize(120.dp, 96.dp))
    simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
    try {
      FakePictures().use {
        runBlocking { getLoadedImage(ciFile, chatPictureBox(80), PictureScope()) }
        assertEquals(true to (80 to 64), cachedLoadedImage(ciFile)?.let { it.second to (it.first.width to it.first.height) })
        val (boxes, restore) = recordOpens()
        try {
          runBlocking(Dispatchers.Swing) {
            ImageComposeScene(800, 600, Density(1f), coroutineContext = Dispatchers.Unconfined) {
              Box(Modifier.size(page.value)) { ImageFullScreenView({ provider }) {} }
            }.use { scene ->
              fun played(): Boolean {
                val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10)
                while (pictureBox !in boxes.toList() && System.nanoTime() < deadline) {
                  scene.render()
                  Thread.sleep(10)
                }
                return pictureBox in boxes.toList()
              }
              scene.renderDecoded(0)
              assertTrue(played())
              page.value = DpSize(150.dp, 120.dp)
              scene.renderDecoded(0)
              Thread.sleep(300)
              scene.renderDecoded(0)
            }
          }
          assertEquals(listOf(pictureBox), boxes.toList())
        } finally {
          restore()
        }
      }
    } finally {
      clearImageCaches()
      animation.delete()
    }
  }

  @Test
  fun testAZoomOfTheChatsPictureResetAfterTheFullPictureArrivedFits() = chatPictureThenFull { arrive ->
    wheel(400f, -3f)
    arrive()
    wheel(400f, 10f)
    assertFits(Shown.BLUE, Shown.GREEN)
  }

  private data class Extent(val left: Int, val top: Int, val right: Int, val bottom: Int)

  private data class Frame(val fullScreen: Boolean, val extent: Extent?, val topLeft: Color)

  private fun ImageComposeScene.pictureFrame(nanoTime: Long): Frame {
    Snapshot.sendApplyNotifications()
    val fullScreen = ModalManager.fullscreen.hasModalsOpen()
    val bitmap = Bitmap.makeFromImage(render(nanoTime))
    fun shown(x: Int, y: Int) = Color(bitmap.getColor(x, y)).let { it.red > 0.5f || it.green > 0.5f || it.blue > 0.5f }
    val rows = (0 until bitmap.height).filter { shown(bitmap.width / 4, it) }
    val columns = (0 until bitmap.width).filter { shown(it, bitmap.height * 3 / 4) }
    val extent = if (rows.isEmpty() || columns.isEmpty()) null else Extent(columns.first(), rows.first(), columns.last(), rows.last())
    return Frame(fullScreen, extent, Color(bitmap.getColor(200, 200)))
  }

  @Test
  fun testAScrollRunningWhenAClickedPictureOpensDoesNotZoomIt() = clickedPictureOpens { download ->
    var frame = 1
    fun scrolled(): Frame {
      sendPointerEvent(PointerEventType.Scroll, Offset(400f, 300f), scrollDelta = Offset(0f, -0.5f))
      return pictureFrame(++frame * 16_000_000L)
    }
    repeat(5) { scrolled() }
    download()
    val frames = MutableList(34) { scrolled() }
    awaitDecodes { frames += scrolled() }
    repeat(4) { frames += scrolled() }
    assertTrue(frames.last().fullScreen)
    assertEquals(listOf(Extent(0, 100, 799, 499)), frames.filter { it.fullScreen }.map { it.extent }.distinct())
    pauseScrolls()
    sendPointerEvent(PointerEventType.Scroll, Offset(400f, 300f), scrollDelta = Offset(0f, -3f))
    assertEquals(Extent(0, 0, 799, 599), pictureFrame(++frame * 16_000_000L).extent)
  }

  @Test
  fun testAClickedPictureOpensWithItsPreviewThenItsFullPicture() {
    val decodes = CountDownLatch(1)
    clickedPictureOpens(quadrants(2400, 1200, listOf(java.awt.Color.BLUE, java.awt.Color.RED, java.awt.Color.YELLOW, java.awt.Color.GREEN))) { download ->
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (!source.startsWith("data:")) decodes.await(10, TimeUnit.SECONDS)
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      download()
      val previews = (2..10).map { pictureFrame(it * 16_000_000L) }
      decodes.countDown()
      val pictures = (11..40).map { pictureFrame(it * 16_000_000L) } + (41..44).map { awaitDecodes(); pictureFrame(it * 16_000_000L) }
      assertTrue(previews.last().fullScreen)
      assertEquals(listOf(Frame(true, Extent(0, 100, 799, 499), Color.Red)), previews.filter { it.fullScreen }.distinct())
      assertEquals(listOf(true to Extent(0, 100, 799, 499)), pictures.map { it.fullScreen to it.extent }.distinct())
      assertEquals(listOf(Color.Blue), pictures.map { it.topLeft }.dropWhile { it == Color.Red }.distinct())
    }
  }

  private fun clickedPictureOpens(picture: ByteArray = quadrants(2400, 1200), test: ImageComposeScene.(download: () -> Unit) -> Unit) {
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(quadrants(40, 20))
    val invitation = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = null, fileStatus = CIFileStatus.RcvInvitation, fileProtocol = FileProtocol.XFTP)
    val file = mutableStateOf(invitation)
    val provider = object : ImageGalleryProvider {
      override val initialIndex = 0
      override val totalMediaSize = mutableStateOf(1)
      override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(CryptoFile(path, null), file.value, preview, null) else null
      override fun currentPageChanged(index: Int) {}
      override fun scrollToStart() {}
      override fun onDismiss(index: Int) {}
    }
    simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
    try {
      FakePictures().use {
        runBlocking(Dispatchers.Swing) {
          ImageComposeScene(800, 600, Density(1f), coroutineContext = Dispatchers.Unconfined) {
            Box(Modifier.fillMaxSize()) {
              Box(Modifier.width(400.dp)) {
                CIImageView(preview, file.value, null, { provider }, mutableStateOf(false), smallView = false) {
                  file.value = invitation.copy(fileStatus = CIFileStatus.RcvAccepted)
                }
              }
              ModalManager.fullscreen.showInView()
            }
          }.use { scene ->
            scene.renderDecoded(0)
            scene.sendPointerEvent(PointerEventType.Press, Offset(50f, 30f), buttons = PointerButtons(isPrimaryPressed = true), button = PointerButton.Primary)
            scene.sendPointerEvent(PointerEventType.Release, Offset(50f, 30f), buttons = PointerButtons(), button = PointerButton.Primary)
            scene.renderDecoded(16_000_000)
            assertEquals(CIFileStatus.RcvAccepted, file.value.fileStatus)
            scene.test {
              File(path).also { it.parentFile.mkdirs() }.writeBytes(picture)
              file.value = invitation.copy(fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete)
            }
          }
        }
      }
    } finally {
      ModalManager.fullscreen.closeModals()
      clearImageCaches()
      File(path).delete()
    }
  }

  @Test
  fun testWheelZoomsAtThePointerDragPansAndWheelBackFits() = fullScreen { closed ->
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(390), shownAt(410)))
    wheel(200f, -3f)
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(530), shownAt(560)))
    drag(Offset(300f, 300f), Offset(200f, 300f))
    assertFalse(closed())
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(430), shownAt(460)))
    wheel(200f, 10f)
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(390), shownAt(410)))
    drag(Offset(300f, 300f), Offset(500f, 300f))
    assertFalse(closed())
    click(300f)
    assertTrue(closed())
  }

  @Test
  fun testPinchZoomsAtThePointerAsTheWheel() = fullScreen { _ ->
    sendPointerEvent(PointerEventType.Move, Offset(200f, 300f))
    pinchZooms.tryEmit(1.2f.pow(3))
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(530), shownAt(560)))
  }

  @Test
  fun testDragKeepsALetterboxedImageInTheView() = fullScreen(gallery(quadrants(200, 400))) { closed ->
    wheel(400f, -8f)
    drag(Offset(750f, 300f), Offset(50f, 300f))
    drag(Offset(750f, 300f), Offset(50f, 300f))
    assertFalse(closed())
    assertEquals(Shown.BLUE, shownAt(790, 200))
  }

  @Test
  fun testShortDragAt4xPansWithThePointer() = fullScreen { closed ->
    wheel(400f, -8f)
    drag(Offset(400f, 300f), Offset(340f, 300f), steps = 6)
    assertFalse(closed())
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(330), shownAt(350)))
  }

  @Test
  fun testDragFollowsThePointerWhileTheGalleryDecodesTheImageAgain() {
    val image = quadrants(400, 200)
    val larger = quadrants(800, 400)
    val data = mutableStateOf(image)
    fullScreen(gallery(image) { data.value }) { closed ->
      wheel(400f, -8f)
      drag(Offset(400f, 300f), Offset(340f, 300f), steps = 6) {
        data.value = larger.copyOf()
        render()
      }
      assertFalse(closed())
      assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(330), shownAt(350)))
    }
  }

  @Test
  fun testSecondaryButtonDragDoesNotPan() = fullScreen { _ ->
    wheel(400f, -3f)
    sendPointerEvent(PointerEventType.Press, Offset(500f, 300f), buttons = PointerButtons(isSecondaryPressed = true), button = PointerButton.Secondary)
    sendPointerEvent(PointerEventType.Move, Offset(400f, 300f), buttons = PointerButtons(isSecondaryPressed = true))
    sendPointerEvent(PointerEventType.Release, Offset(400f, 300f), buttons = PointerButtons(), button = PointerButton.Secondary)
    assertEquals(listOf(Shown.RED, Shown.BLUE), listOf(shownAt(390), shownAt(410)))
  }

  @Test
  fun testClickWithPointerJitterCloses() = fullScreen { closed ->
    wheel(400f, -8f)
    drag(Offset(300f, 300f), Offset(301f, 300f))
    assertTrue(closed())
  }

  @Test
  fun testNarrowerViewKeepsTheZoomedImageInIt() {
    val width = mutableStateOf(800)
    fullScreen(wrapper = { Box(Modifier.size(width.value.dp, 600.dp)) { it() } }) { _ ->
      wheel(0f, -3f)
      assertEquals(Shown.RED, shownAt(600))
      width.value = 600
      render()
      assertEquals(Shown.RED, shownAt(15))
    }
  }

  @Test
  fun testZoomedImageIsClippedToItsView() = fullScreen(wrapper = { Box(Modifier.padding(bottom = 100.dp)) { it() } }) { _ ->
    wheel(400f, -8f)
    assertEquals(listOf(Shown.GREEN, Shown.BACKGROUND), listOf(shownAt(300, 490), shownAt(300, 510)))
  }
}
