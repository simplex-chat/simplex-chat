package chat.simplex.app

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.layout.width
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.snapshots.Snapshot
import androidx.compose.ui.ImageComposeScene
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.layout.onSizeChanged
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.IntSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.use
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.API
import chat.simplex.common.model.CIContent
import chat.simplex.common.model.CIDirection
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CIMedia
import chat.simplex.common.model.CIMediaSize
import chat.simplex.common.model.CR
import chat.simplex.common.model.Chat
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatInfo
import chat.simplex.common.model.ChatItem
import chat.simplex.common.model.ChatLayoutMode
import chat.simplex.common.model.Contact
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.model.LinkPreview
import chat.simplex.common.model.MsgContent
import chat.simplex.common.model.NotificationPreviewMode
import chat.simplex.common.model.RemoteHostInfo
import chat.simplex.common.model.SimplexLinkMode
import chat.simplex.common.model.User
import chat.simplex.common.model.UserLike
import chat.simplex.common.model.json
import chat.simplex.common.model.NtfManager as DesktopNtfManager
import chat.simplex.common.platform.*
import chat.simplex.common.WakeClock
import chat.simplex.common.rememberUserPictureScope
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.call.RcvCallInvitation
import chat.simplex.common.views.chat.ProviderMedia
import chat.simplex.common.views.chat.item.CIImageView
import chat.simplex.common.views.chat.item.ImageFullScreenView
import chat.simplex.common.views.chat.item.ImageGalleryProvider
import chat.simplex.common.views.chat.item.LocalChatLayout
import chat.simplex.common.views.chatlist.ChatPreviewView
import chat.simplex.common.views.helpers.CachedChatPicture
import chat.simplex.common.views.helpers.ChatItemLinkView
import chat.simplex.common.views.helpers.ProfileImage
import chat.simplex.common.views.helpers.cachedLoadedImage
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.WallpaperType
import chat.simplex.common.views.helpers.getLoadedImage
import com.sshtools.twoslices.Capability
import com.sshtools.twoslices.Slice
import com.sshtools.twoslices.ToastBuilder
import com.sshtools.twoslices.Toaster
import com.sshtools.twoslices.ToasterFactory
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.CoroutineDispatcher
import kotlinx.coroutines.CoroutineStart
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.asCoroutineDispatcher
import kotlinx.coroutines.async
import kotlinx.coroutines.awaitAll
import kotlinx.coroutines.cancelAndJoin
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.swing.Swing
import kotlinx.coroutines.withTimeout
import kotlinx.datetime.Clock
import kotlinx.serialization.decodeFromString
import org.jetbrains.skia.Bitmap
import org.junit.Assume.assumeFalse
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.Executors
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.atomic.AtomicLong
import javax.imageio.ImageIO
import kotlin.random.Random
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertTrue

private const val DECODE_WAIT_SECONDS = 10L

class BackgroundDecodeTest {
  @Test
  fun aRowShowsItsPreviewThenItsPictureDecodedOutsideTheCompositionAndItsCachedPictureAtOnce() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val composition = Thread.currentThread()
    val previewDecode = CountDownLatch(1)
    val pictureDecode = CountDownLatch(1)
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      val decodes = recordDecodes(mapOf(preview to previewDecode, path to pictureDecode))
      row(preview, file).use { scene ->
        assertEquals("neither", scene.shown())
        previewDecode.countDown()
        until { cachedBase64Bitmap(preview) != null }
        awaitDecodes(listOf(PictureDecoder.previews))
        assertEquals("red", scene.shown())
        pictureDecode.countDown()
        until { cachedLoadedImage(file) != null }
        awaitDecodes()
        assertEquals("blue", scene.shown())
      }
      val opened = pictures.opened.toList()
      row(preview, file).use { scene -> assertEquals("blue", scene.shown()) }
      assertEquals(opened, pictures.opened.toList())
      assertEquals(listOf(preview, preview, path, path).sorted(), opened.sorted())
      assertTrue(decodes.isNotEmpty())
      assertTrue(decodes.none { it == composition }, "decoded on the composition's thread")
    } finally {
      previewDecode.countDown()
      pictureDecode.countDown()
      pictures.close()
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aRowNarrowerThanTheWindowsGuessShowsItsCachedPictureInItsFirstFrame() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "narrow-${UUID.randomUUID()}.png"
    val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 1000, 750)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val windowState = simplexWindowState.windowState
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      simplexWindowState.windowState = WindowState(size = DpSize(412.dp, 800.dp))
      runBlocking { getLoadedImage(file, chatPictureBox(300), PictureScope(), smallView = false) }
      assertEquals(300, cachedLoadedImage(file)?.first?.width)
      ImageComposeScene(width = 412, height = 800, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Box(Modifier.width(300.dp)) {
          CIImageView(preview, file, media = CIMedia(1000, 750, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
        }
      }.use { scene ->
        assertEquals("blue", scene.shown(150, 100))
      }
    } finally {
      simplexWindowState.windowState = windowState
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aWallClockAheadOfTheMonotonicClockByASuspendIsAWake() {
    var wall = 1_000_000L
    var monotonic = 0L
    val clock = WakeClock({ wall }, { monotonic })
    wall += 60_000
    monotonic += 60_000_000_000
    assertFalse(clock.awoke())
    wall += 3_600_000
    monotonic += 1_000_000_000
    assertTrue(clock.awoke())
    wall += 1_000
    monotonic += 1_000_000_000
    assertFalse(clock.awoke())
  }

  @Test
  fun aWatchedWakeClockReportsAWakeWithoutAWindowEvent() {
    val wall = AtomicLong(1_000_000L)
    val clock = WakeClock({ wall.get() }, { 0L })
    val woke = CountDownLatch(1)
    runBlocking {
      val watch = launch(Dispatchers.Default) { clock.watch(10) { woke.countDown() } }
      delay(100)
      assertEquals(1, woke.count, "a wake reported while both clocks stood still")
      wall.addAndGet(3_600_000)
      assertTrue(woke.await(5, TimeUnit.SECONDS), "no wake reported after the wall clock jumped")
      watch.cancel()
    }
  }

  @Test
  fun aFrameDecodedForTheWholePicturesBoxIsWholeThoughItFillsThatBox() {
    val frame = ImageBitmap(sourceBox.width, 1) to false
    assertTrue(CachedChatPicture(frame, sourceBox).whole)
    assertFalse(CachedChatPicture(frame, IntSize(sourceBox.width, 2)).whole)
  }

  @Test
  fun aChatPictureIsDecodedAgainForAWiderBoxAndKeptForANarrowerOneOrWhenItIsWhole() {
    val name = "box-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 1000, 750)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val pictures = FakePictures()
    try {
      fun loaded(width: Int) = runBlocking { getLoadedImage(file, chatPictureBox(width), PictureScope(), smallView = false) }?.first?.width
      assertEquals(300, loaded(300))
      assertNull(cachedLoadedImage(file, box = chatPictureBox(500)))
      assertEquals(300, cachedLoadedImage(file)?.first?.width)
      assertEquals(500, loaded(500))
      assertEquals(500, loaded(400))
      assertEquals(1000, loaded(2000))
      assertEquals(1000, loaded(3000))
      assertEquals(1000, cachedLoadedImage(file, box = chatPictureBox(4000))?.first?.width)
      assertEquals(listOf(path, path, path), pictures.opened.toList())
    } finally {
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aRowWidenedInItsLayoutDecodesItsPictureAgainAtTheWiderBox() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "widened-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 1000, 750)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    val parentWidth = mutableStateOf(300.dp)
    fun decodedWidth() = cachedLoadedImage(file)?.first?.width
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      ImageComposeScene(width = 800, height = 600, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Box(Modifier.width(parentWidth.value)) {
          CIImageView(preview, file, media = CIMedia(1000, 750, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
        }
      }.use { scene ->
        until { scene.shown(); decodedWidth() == 300 }
        parentWidth.value = 500.dp
        until { scene.shown(); decodedWidth() == 500 }
        parentWidth.value = 400.dp
        scene.shown()
        awaitDecodes()
        assertEquals(500, decodedWidth())
      }
      assertEquals(listOf(path, path), pictures.opened.filter { it == path })
    } finally {
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aRowPictureIsDecodedAtTheWidthItIsShownAtInAChannelAndInTheTerminalLayout() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val windowState = simplexWindowState.windowState
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      simplexWindowState.windowState = WindowState(size = DpSize(412.dp, 800.dp))
      for (layout in listOf(ChatLayoutMode.Classic, ChatLayoutMode.Terminal)) {
        val name = "channel-${UUID.randomUUID()}.png"
        val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 1000, 750)) }
        val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
        try {
          ImageComposeScene(width = 412, height = 800, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
            CompositionLocalProvider(LocalChatLayout provides layout) {
              Box(Modifier.padding(horizontal = 12.dp)) {
                CIImageView(preview, file, media = CIMedia(1000, 750, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
              }
            }
          }.use { scene ->
            until { scene.shown(); cachedLoadedImage(file) != null }
            awaitDecodes()
          }
          assertEquals(388 to 291, cachedLoadedImage(file)?.first?.let { it.width to it.height }, layout.text)
        } finally {
          clearImageCaches()
          picture.delete()
        }
      }
    } finally {
      simplexWindowState.windowState = windowState
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      pictures.close()
    }
  }

  @Test
  fun aRowPictureTallerThan4320PixelsAtItsWidthIsDecodedAndShownAtThatWidth() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED, 10, 200))
    val name = "tall-${UUID.randomUUID()}.png"
    val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 500, 10000)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      ImageComposeScene(width = 698, height = 900, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
          CIImageView(preview, file, media = CIMedia(500, 10000, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
        }
      }.use { scene ->
        until { scene.shown(187, 400) == "blue" }
      }
      assertEquals(375 to 7500, cachedLoadedImage(file)?.first?.let { it.width to it.height })
    } finally {
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aChatListSquareDecodesItsPictureInTheBoxCoveringItsSideAndCachesItApartFromTheRow() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "square-${UUID.randomUUID()}.png"
    val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 400, 300)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val pictures = FakePictures()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      ImageComposeScene(width = 100, height = 100, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Box(Modifier.size(36.dp)) {
          CIImageView(preview, file, media = CIMedia(400, 300, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = true, receiveFile = {})
        }
      }.use { scene ->
        scene.render(0)
        until { cachedLoadedImage(file, smallView = true) != null }
        awaitDecodes()
      }
      assertEquals(48 to 36, cachedLoadedImage(file, smallView = true)?.first?.let { it.width to it.height })
      assertNull(cachedLoadedImage(file))
    } finally {
      pictures.close()
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun theFullScreenShowsTheChatsPictureThenItsOwnDecodedOutsideTheComposition() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN))
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.RED)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val fullDecode = CountDownLatch(1)
    val windowState = simplexWindowState.windowState
    val pictures = FakePictures()
    try {
      runBlocking { getLoadedImage(file, chatPictureBox(40), PictureScope(), smallView = false) }
      picture.writeBytes(png(java.awt.Color.BLUE, 80, 60))
      val decodes = recordDecodes(mapOf(path to fullDecode))
      simplexWindowState.windowState = WindowState(size = DpSize(400.dp, 300.dp))
      runBlocking(Dispatchers.Swing) {
        val composition = Thread.currentThread()
        ImageComposeScene(400, 300, Density(1f), coroutineContext = Dispatchers.Unconfined) {
          ImageFullScreenView({ gallery(path, file, preview, CIMedia(80, 60, CIMediaSize.File)) }) {}
        }.use { scene ->
          assertEquals("red", scene.shown(200, 150))
          assertEquals("red", scene.shown(200, 150))
          until { decodes.isNotEmpty() }
          fullDecode.countDown()
          awaitDecodes()
          assertEquals("blue", scene.shown(200, 150))
        }
        assertTrue(decodes.none { it == composition }, "decoded on the composition's thread")
      }
    } finally {
      fullDecode.countDown()
      simplexWindowState.windowState = windowState
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun theFullScreenShowsTheChatsPictureWithoutADecodeWhenItIsAtItsFilesSize() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN))
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.RED)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val windowState = simplexWindowState.windowState
    val pictures = FakePictures()
    try {
      runBlocking { getLoadedImage(file, chatPictureBox(40), PictureScope(), smallView = false) }
      val decodes = recordDecodes(emptyMap())
      simplexWindowState.windowState = WindowState(size = DpSize(400.dp, 300.dp))
      assertEquals("red" to false, fullScreen(path, file, preview, CIMedia(40, 30, CIMediaSize.File)))
      assertEquals(emptyList(), decodes)
      assertEquals("red" to false, fullScreen(path, file, preview, null))
      assertEquals(emptyList(), decodes, "decoded without media, though its header gives the chat picture's size")
      val opened = pictures.opened.count { it == path }
      assertEquals("red" to false, fullScreen(path, file, preview, CIMedia(40, 30, CIMediaSize.Preview)))
      assertTrue(decodes.isNotEmpty())
      awaitDecodes()
      assertEquals(opened + 1, pictures.opened.count { it == path }, "decoded again after a decode in the page's box gave the whole picture")
    } finally {
      simplexWindowState.windowState = windowState
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aPictureThatDoesNotDecodeClosesTheFullScreenUnlessTheChatShowsIt() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN))
    val name = "picture-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.RED)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val windowState = simplexWindowState.windowState
    var refused = false
    val pictures = FakePictures { source -> if (refused && source == path) 2 else null }
    try {
      runBlocking { getLoadedImage(file, chatPictureBox(40), PictureScope(), smallView = false) }
      refused = true
      simplexWindowState.windowState = WindowState(size = DpSize(400.dp, 300.dp))
      assertEquals("red" to false, fullScreen(path, file, preview, null))
      clearImageCaches()
      assertEquals("neither" to true, fullScreen(path, file, preview, null))
    } finally {
      simplexWindowState.windowState = windowState
      pictures.close()
      clearImageCaches()
      clearRefusedPictures()
      picture.delete()
    }
  }

  @Test
  fun aRefusedPreviewIsOpenedAgainOnlyWhenItsChatOpensAgain() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val decoded = Collections.synchronizedList(mutableListOf<String>())
    val chat = mutableStateOf("A")
    val shown = mutableStateOf(true)
    val pictures = FakePictures { source -> if (source == preview) 2 else null }
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth != 0 || maxHeight != 0) decoded += source
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      ImageComposeScene(width = 402, height = 400, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        CompositionLocalProvider(LocalPictureScope provides remember(chat.value) { PictureScope() }) {
          if (shown.value) CIImageView(preview, null, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
        }
      }.use { scene ->
        fun showAgain() {
          shown.value = false
          Snapshot.sendApplyNotifications()
          scene.renderDecoded(0)
          shown.value = true
          Snapshot.sendApplyNotifications()
          scene.renderDecoded(0)
        }
        scene.renderDecoded(0)
        assertEquals(2, decoded.size)
        showAgain()
        assertEquals(2, decoded.size, "opened again while its chat stays open")
        chat.value = "B"
        showAgain()
        assertEquals(4, decoded.size, "not opened in another chat")
        chat.value = "A"
        showAgain()
        assertEquals(6, decoded.size, "not opened when its chat opens again")
      }
    } finally {
      pictures.close()
    }
  }

  @Test
  fun aRefusalInTheChatListIsTriedAgainAfterASwitchToAnotherProfileAndBack() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val decoded = Collections.synchronizedList(mutableListOf<String>())
    val user = chatModel.currentUser.value
    val shown = mutableStateOf(true)
    val pictures = FakePictures { source -> if (source == preview) 2 else null }
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth != 0 || maxHeight != 0) decoded += source
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      chatModel.currentUser.value = User.sampleData.copy(userId = 1)
      ImageComposeScene(width = 100, height = 100, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        CompositionLocalProvider(LocalPictureScope provides rememberUserPictureScope()) {
          if (shown.value) ProfileImage(40.dp, preview)
        }
      }.use { scene ->
        fun showAgain() {
          shown.value = false
          Snapshot.sendApplyNotifications()
          scene.renderDecoded(0)
          shown.value = true
          Snapshot.sendApplyNotifications()
          scene.renderDecoded(0)
        }
        scene.renderDecoded(0)
        assertEquals(2, decoded.size)
        showAgain()
        assertEquals(2, decoded.size, "opened again under the same profile")
        chatModel.currentUser.value = User.sampleData.copy(userId = 2)
        showAgain()
        assertEquals(4, decoded.size, "not opened under another profile")
        chatModel.currentUser.value = User.sampleData.copy(userId = 1)
        showAgain()
        assertEquals(6, decoded.size, "not opened after the switch back")
      }
    } finally {
      chatModel.currentUser.value = user
      pictures.close()
    }
  }

  @Test
  fun aPreviewRefusedWhileTheChatListAndAChatRequestItTogetherIsKeptInBoth() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val decoded = Collections.synchronizedList(mutableListOf<String>())
    val requested = CountDownLatch(1)
    val shown = mutableStateOf(true)
    val chatList = PictureScope()
    val chat = PictureScope()
    val pictures = FakePictures { source -> if (source == preview) 2 else null }
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth != 0 || maxHeight != 0) {
          decoded += source
          requested.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
        }
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      ImageComposeScene(width = 100, height = 100, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        if (shown.value) {
          CompositionLocalProvider(LocalPictureScope provides chatList) { ProfileImage(40.dp, preview) }
          CompositionLocalProvider(LocalPictureScope provides chat) { ProfileImage(40.dp, preview) }
        }
      }.use { scene ->
        until { synchronized(PictureDecoder) { PictureDecoder.previews.requests.values.sumOf { it.requesters } == 2 } }
        requested.countDown()
        scene.renderDecoded(0)
        assertEquals(4, decoded.size, "not opened once for each screen")
        shown.value = false
        Snapshot.sendApplyNotifications()
        scene.renderDecoded(0)
        shown.value = true
        Snapshot.sendApplyNotifications()
        scene.renderDecoded(0)
        assertEquals(4, decoded.size, "opened again while both screens stay open")
      }
    } finally {
      requested.countDown()
      pictures.close()
    }
  }

  @Test
  fun aPictureThatFailsTwiceIsRefusedOnlyWhereFailuresRecur() {
    val picture = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    FakePictures { 5 }.use { pictures ->
      val recurring = PictureScope(failuresRecur = true)
      repeat(3) { assertNull(decodeReceivedPicture(picture, picture, null, PictureOrigin.OthersPreview, pictureBox, recurring)) }
      assertEquals(2, pictures.opened.size, "not refused after its second failure")
      val desktop = PictureScope()
      repeat(3) { assertNull(decodeReceivedPicture(picture, picture, null, PictureOrigin.OthersPreview, pictureBox, desktop)) }
      assertEquals(5, pictures.opened.size, "refused on desktop")
      clearRefusedPictures()
      assertNull(decodeReceivedPicture(picture, picture, null, PictureOrigin.OthersPreview, pictureBox, recurring))
      assertEquals(6, pictures.opened.size, "kept after a wake")
    }
  }

  @Test
  fun aRefusedPreviewSizeIsReadAgainInAnotherScopeOrAfterAWakeAndAFailedOneAtTheNextRequest() {
    val refused = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val failed = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE))
    val statuses = mutableMapOf(refused to 2, failed to 5)
    FakePictures { statuses[it] }.use { pictures ->
      val chat = PictureScope()
      repeat(2) { assertEquals(IntSize(16, 9), previewSize(refused, chat)) }
      assertEquals(1, pictures.opened.count { it == refused }, "read again in its scope")
      assertEquals(IntSize(16, 9), previewSize(refused, PictureScope()))
      assertEquals(2, pictures.opened.count { it == refused }, "not read in another scope")
      repeat(2) { assertEquals(IntSize(16, 9), previewSize(failed, chat)) }
      assertEquals(2, pictures.opened.count { it == failed }, "a failure kept")
      statuses.clear()
      clearRefusedPictures()
      assertEquals(IntSize(40, 30), previewSize(refused, chat), "kept after a wake")
    }
  }

  @Test
  fun anItemWithMediaIsLaidOutFromItsSizeAndItsPreviewsSizeIsNotRead() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED, 41, 29))
    val link = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE, 29, 41))
    val reads = Collections.synchronizedList(mutableListOf<String>())
    FakePictures().use {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth == 0 && maxHeight == 0) reads += source
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      fun ratio(content: @Composable () -> Unit): Float {
        var size = IntSize.Zero
        ImageComposeScene(width = 402, height = 400, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
          Box(Modifier.width(402.dp)) {
            Box(Modifier.onSizeChanged { size = it }) { content() }
          }
        }.use { scene ->
          scene.render(0)
          val pending = size.height.toFloat() / size.width
          scene.renderDecoded(0)
          assertEquals(pending, size.height.toFloat() / size.width, 0.01f, "changed when the preview was decoded")
        }
        return size.height.toFloat() / size.width
      }
      val picture = ratio { CIImageView(preview, null, media = CIMedia(1600, 1137, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {}) }
      assertEquals(1137f / 1600, picture, 0.01f)
      val linkPreview = LinkPreview("https://simplex.chat", "SimpleX", "", link)
      ratio { ChatItemLinkView(linkPreview, CIMedia(29, 41, CIMediaSize.Preview), mutableStateOf(false)) {} }
      assertEquals(emptyList(), reads.toList())
      val older = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN, 43, 31))
      ratio { CIImageView(older, null, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {}) }
      assertEquals(listOf(older), reads.toList())
    }
  }

  @Test
  fun aChatListSquareOfAnItemWithASavedSizeReadsNoPreviewSize() {
    awaitDecodes()
    val picture = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED, 41, 29))
    val video = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE, 29, 41))
    val link = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN, 29, 41))
    val older = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN, 43, 31))
    val reads = Collections.synchronizedList(mutableListOf<String>())
    FakePictures().use {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth == 0 && maxHeight == 0) reads += source
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      fun square(content: MsgContent, media: CIMedia?) {
        val item = ChatItem.getSampleData(1, CIDirection.DirectRcv()).copy(content = CIContent.RcvMsgContent(content), media = media)
        val chat = Chat(remoteHostId = null, chatInfo = ChatInfo.Direct(Contact.sampleData), chatItems = listOf(item))
        ImageComposeScene(width = 402, height = 100, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
          SimpleXTheme {
            ChatPreviewView(chat, true, null, null, null, disabled = false, linkMode = SimplexLinkMode.DESCRIPTION, inProgress = false, progressByTimeout = false) {}
          }
        }.use { scene -> scene.renderDecoded(0) }
      }
      square(MsgContent.MCImage("", picture), CIMedia(1600, 1137, CIMediaSize.File))
      square(MsgContent.MCVideo("", video, 10), CIMedia(29, 41, CIMediaSize.Preview))
      square(MsgContent.MCLink("https://simplex.chat", LinkPreview("https://simplex.chat", "SimpleX", "", link)), CIMedia(29, 41, CIMediaSize.Preview))
      assertEquals(emptyList(), reads.toList())
      square(MsgContent.MCImage("", older), null)
      assertEquals(listOf(older), reads.toList())
    }
  }

  @Test
  fun aPreviewWhoseSizeIsNotReadIsLaidOutAt16To9UntilItIsDecoded() {
    awaitDecodes()
    val decoded = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val failed = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE))
    val decode = CountDownLatch(1)
    val pictures = FakePictures { source -> if (source == failed) 2 else null }
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth == 0 && maxHeight == 0 && source == decoded) {
          info[0] = 2
          0L
        } else {
          if (maxWidth != 0 || maxHeight != 0) decode.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
          open(source, key, nonce, origin, maxWidth, maxHeight, info)
        }
      }
      fun ratios(preview: String): Pair<Float, Float> {
        var size = IntSize.Zero
        return ImageComposeScene(width = 402, height = 400, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
          Box(Modifier.width(402.dp)) {
            Box(Modifier.onSizeChanged { size = it }) {
              CIImageView(preview, null, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
            }
          }
        }.use { scene ->
          scene.render(0)
          val pending = size.height.toFloat() / size.width
          decode.countDown()
          scene.renderDecoded(0)
          pending to size.height.toFloat() / size.width
        }
      }
      val (pending, shown) = ratios(decoded)
      assertEquals(9f / 16, pending, 0.01f, "not 16:9 before the decode")
      assertEquals(30f / 40, shown, 0.01f, "not at the decoded size")
      val (refused, kept) = ratios(failed)
      assertEquals(9f / 16, refused, 0.01f, "not 16:9 when refused")
      assertEquals(9f / 16, kept, 0.01f, "not 16:9 after a failed decode")
    } finally {
      decode.countDown()
      pictures.close()
      clearRefusedPictures()
    }
  }

  @Test
  fun aRowTakesItsShapeFromTheFilesSavedSizeElseTheFilesFirstBytesElseThePreviewsSavedSizeElseThePreviewElse16To9() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val refusedPreview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "shape-${UUID.randomUUID()}.png"
    val refusedName = "shape-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val refusedPath = getAppFilePath(refusedName)
    val picture = File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 30, 60)) }
    val refusedPicture = File(refusedPath).also { it.writeBytes(png(java.awt.Color.BLUE, 30, 60)) }
    fun loaded(name: String) = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val sizeReads = Collections.synchronizedList(mutableListOf<String>())
    var fileRead = CountDownLatch(1)
    val pictures = FakePictures { source -> if (source == refusedPath || source == refusedPreview) 2 else null }
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth == 0 && maxHeight == 0 && source == path) fileRead.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
        open(source, key, nonce, origin, maxWidth, maxHeight, info).also { if (maxWidth == 0 && maxHeight == 0) sizeReads += source }
      }
      val chat = PictureScope()
      fun shape(media: CIMedia?, file: CIFile?, uri: String = preview, scope: PictureScope = chat, settled: (Float) -> Boolean = { true }): Pair<Float, Float> {
        var size = IntSize.Zero
        fileRead = CountDownLatch(1)
        return ImageComposeScene(width = 402, height = 1000, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
          CompositionLocalProvider(LocalPictureScope provides scope) {
            Box(Modifier.width(402.dp)) {
              Box(Modifier.onSizeChanged { size = it }) {
                CIImageView(uri, file, media = media, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
              }
            }
          }
        }.use { scene ->
          scene.render(0)
          val first = size.height.toFloat() / size.width
          fileRead.countDown()
          until { scene.renderDecoded(0); settled(size.height.toFloat() / size.width) }
          first to size.height.toFloat() / size.width
        }
      }
      val (savedFile, savedFileKept) = shape(CIMedia(50, 40, CIMediaSize.File), loaded(name))
      assertEquals(40f / 50, savedFile, 0.01f, "not the file's saved size")
      assertEquals(40f / 50, savedFileKept, 0.01f, "changed after the file's saved size")
      assertEquals(emptyList(), sizeReads.toList(), "a size read beside the file's saved size")
      val (whileRead, fromFile) = shape(null, loaded(name)) { it > 1.9f }
      assertEquals(30f / 40, whileRead, 0.01f, "not the preview's size while the file's first bytes are read")
      assertEquals(60f / 30, fromFile, 0.01f, "not the size in the file's first bytes")
      assertEquals(listOf(path), sizeReads.toList())
      assertEquals(60f / 30, shape(null, loaded(name)).first, 0.01f, "not the size read before from the file")
      assertEquals(listOf(path), sizeReads.toList(), "read again")
      val savedPreview = CIMedia(41, 29, CIMediaSize.Preview)
      val (fromSavedPreview, savedPreviewKept) = shape(savedPreview, loaded(refusedName)) { chat.isRefused("size $refusedPath") }
      assertEquals(29f / 41, fromSavedPreview, 0.01f, "not the preview's saved size")
      assertEquals(29f / 41, savedPreviewKept, 0.01f, "not the preview's saved size after the file's first bytes gave none")
      assertEquals(29f / 41, shape(savedPreview, loaded(refusedName)).second, 0.01f)
      assertEquals(1, sizeReads.count { it == refusedPath }, "read again in its scope")
      shape(savedPreview, loaded(refusedName), scope = PictureScope()) { sizeReads.count { it == refusedPath } == 2 }
      assertEquals(30f / 40, shape(null, null).second, 0.01f, "not the preview's size without a file")
      assertEquals(9f / 16, shape(null, null, refusedPreview).second, 0.01f, "not 16:9 without the preview's size")
    } finally {
      fileRead.countDown()
      pictures.close()
      clearImageCaches()
      clearRefusedPictures()
      picture.delete()
      refusedPicture.delete()
    }
  }

  @Test
  fun rowsReadTheSizesInTheirFilesFirstBytesOneAtATime() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val names = List(3) { "sizes-${UUID.randomUUID()}.png" }
    val paths = names.map(::getAppFilePath)
    paths.forEach { path -> File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 30, 60)) } }
    val files = names.map { name -> CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP) }
    val reading = AtomicInteger()
    val readsAtOnce = Collections.synchronizedList(mutableListOf<Int>())
    val firstRead = CountDownLatch(1)
    val pictures = FakePictures()
    try {
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (maxWidth == 0 && maxHeight == 0 && source in paths) {
          readsAtOnce += reading.incrementAndGet()
          firstRead.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
          reading.decrementAndGet()
        }
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      ImageComposeScene(width = 402, height = 1000, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Column {
          files.forEach { file ->
            CIImageView(preview, file, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
          }
        }
      }.use { scene ->
        scene.render(0)
        until { readsAtOnce.isNotEmpty() }
        Thread.sleep(100)
        firstRead.countDown()
        until { readsAtOnce.size == files.size && reading.get() == 0 }
      }
      assertEquals(List(files.size) { 1 }, readsAtOnce.toList(), "files read at once")
    } finally {
      firstRead.countDown()
      pictures.close()
      clearImageCaches()
      paths.forEach { File(it).delete() }
    }
  }

  @Test
  fun aRowTakesTheShapeInItsFilesFirstBytesOnceItsRemoteFileRequestEnds() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "remote-${UUID.randomUUID()}.png"
    val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE, 30, 60)) }
    val request = CryptoFile(name, null)
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = request, fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val pictures = FakePictures()
    try {
      CIFile.cachedRemoteFileRequests[request] = false
      var size = IntSize.Zero
      ImageComposeScene(width = 402, height = 1000, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Box(Modifier.width(402.dp)) {
          Box(Modifier.onSizeChanged { size = it }) {
            CIImageView(preview, file, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
          }
        }
      }.use { scene ->
        scene.renderDecoded(0)
        assertEquals(30f / 40, size.height.toFloat() / size.width, 0.01f, "not the preview's size while the file is requested")
        CIFile.cachedRemoteFileRequests[request] = true
        until { scene.renderDecoded(0); size.height.toFloat() / size.width > 1.9f }
      }
    } finally {
      CIFile.cachedRemoteFileRequests.remove(request)
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aFullScreenClosedDuringItsRemoteFileRequestLeavesTheFileLoaded() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN))
    val storePath = "test-${UUID.randomUUID()}"
    val name = "remote-${UUID.randomUUID()}.png"
    val request = CryptoFile(name, null)
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = request, fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val requested = CountDownLatch(1)
    val sent = CountDownLatch(1)
    val host = chatModel.currentRemoteHost.value
    val user = chatModel.currentUser.value
    val windowState = simplexWindowState.windowState
    val sendCmd = chatSendCmdRetry
    val pictures = FakePictures()
    try {
      chatModel.currentRemoteHost.value = RemoteHostInfo(remoteHostId = 1, hostDeviceName = "mobile", storePath = storePath, bindAddress_ = null, bindPort_ = null, sessionState = null)
      chatModel.currentUser.value = User.sampleData
      val path = getAppFilePath(name)
      chatSendCmdRetry = { _, cmd, _ ->
        if (cmd.startsWith("/get remote file ")) {
          requested.countDown()
          sent.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
          File(path).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE)) }
        }
        """{"result": {"type": "cmdOk"}}"""
      }
      simplexWindowState.windowState = WindowState(size = DpSize(400.dp, 300.dp))
      runBlocking(Dispatchers.Swing) {
        ImageComposeScene(400, 300, Density(1f), coroutineContext = Dispatchers.Unconfined) {
          ImageFullScreenView({ gallery(path, file, preview, null) }) {}
        }.use { scene ->
          scene.renderDecoded(0)
          assertTrue(requested.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS), "the file is not requested")
        }
      }
      sent.countDown()
      until { getLoadedFilePath(file) != null }
    } finally {
      sent.countDown()
      chatSendCmdRetry = sendCmd
      chatModel.currentRemoteHost.value = host
      chatModel.currentUser.value = user
      simplexWindowState.windowState = windowState
      CIFile.cachedRemoteFileRequests.remove(request)
      pictures.close()
      clearImageCaches()
      File(remoteHostsDir, storePath).deleteRecursively()
    }
  }

  @Test
  fun aRemoteFileRequestRecomposesNoLinkPreviewAndNoRowSizedByItsFile() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val name = "sized-${UUID.randomUUID()}.png"
    val picture = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(png(java.awt.Color.BLUE)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val request = CryptoFile("requested-${UUID.randomUUID()}.png", null)
    val pictures = FakePictures()
    try {
      ImageComposeScene(width = 402, height = 1000, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
        Column {
          ChatItemLinkView(LinkPreview("https://simplex.chat", "SimpleX", "", preview), null, mutableStateOf(false)) {}
          CIImageView(preview, file, media = CIMedia(40, 30, CIMediaSize.File), imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
        }
      }.use { scene ->
        until { scene.renderDecoded(0); !scene.hasInvalidations() }
        CIFile.cachedRemoteFileRequests[request] = false
        Snapshot.sendApplyNotifications()
        assertFalse(scene.hasInvalidations(), "recomposed by a remote file request")
      }
    } finally {
      CIFile.cachedRemoteFileRequests.remove(request)
      pictures.close()
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aNotificationIconIsDecodedOnceOffItsCallersThreadAtTheSizeOfAnIconAndItsRefusalKept() {
    awaitDecodes()
    val icon = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED, 600, 400))
    val refused = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE))
    val cached = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN))
    val opens = Collections.synchronizedList(mutableListOf<Pair<String, IntSize>>())
    val pictures = FakePictures { source -> if (source == refused) 2 else null }
    try {
      val decodes = recordDecodes(emptyMap())
      val open = chatImageOpen
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        opens += source to IntSize(maxWidth, maxHeight)
        open(source, key, nonce, origin, maxWidth, maxHeight, info)
      }
      val scope = PictureScope()
      val (decoded, caller) = runBlocking { notificationIcon(icon, scope) to Thread.currentThread() }
      assertEquals(256 to 171, decoded?.let { it.width to it.height })
      assertEquals(listOf(icon to IntSize(256, 256)), opens.toList())
      assertTrue(decodes.isNotEmpty())
      assertTrue(decodes.none { it == caller }, "decoded on its caller's thread")
      assertEquals(decoded, runBlocking { notificationIcon(icon, scope) })
      assertEquals(decoded, cachedNotificationIcon(icon))
      assertEquals(1, opens.size, "a decoded icon decoded again")
      assertNull(runBlocking { notificationIcon(refused, scope) })
      assertNull(runBlocking { notificationIcon(refused, scope) })
      assertEquals(2, opens.count { it.first == refused }, "opened again after its refusal")
      val large = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN, 600, 600))
      val small = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.GREEN, 600, 600))
      base64ToBitmap(cached, scope, IntSize(137, 137))
      base64ToBitmap(large, scope, IntSize(400, 400))
      base64ToBitmap(small, scope, IntSize(137, 137))
      val opened = opens.size
      assertNotNull(runBlocking { notificationIcon(cached, scope) })
      assertNotNull(runBlocking { notificationIcon(large, scope) })
      assertEquals(opened, opens.size, "a preview cached whole or covering the icon decoded again")
      assertEquals(256 to 256, runBlocking { notificationIcon(small, scope) }?.let { it.width to it.height })
      assertEquals(listOf(small to IntSize(256, 256)), opens.drop(opened), "a preview cached smaller than the icon used for it")
    } finally {
      pictures.close()
    }
  }

  @Test
  fun aNotificationIsShownOnceAfterItsIconIsDecodedOrAtTheLimitWithoutIt() {
    awaitDecodes()
    val quick = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val slow = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.BLUE))
    val slowDecode = CountDownLatch(1)
    val shown = LinkedBlockingQueue<Pair<ImageBitmap?, Long>>()
    val pictures = FakePictures()
    try {
      val decodes = recordDecodes(mapOf(slow to slowDecode))
      withNotificationIcon(quick, TimeUnit.SECONDS.toMillis(DECODE_WAIT_SECONDS)) { shown.add(it to System.nanoTime()) }
      assertEquals(40 to 30, shown.poll(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)?.first?.let { it.width to it.height })
      assertTrue(decodes.isNotEmpty())
      val posted = System.nanoTime()
      withNotificationIcon(slow, 250) { shown.add(it to System.nanoTime()) }
      val (icon, at) = assertNotNull(shown.poll(DECODE_WAIT_SECONDS, TimeUnit.SECONDS))
      assertNull(icon)
      assertTrue(TimeUnit.NANOSECONDS.toMillis(at - posted) in 250L until 2_000L, "shown ${TimeUnit.NANOSECONDS.toMillis(at - posted)} ms after it was posted")
      slowDecode.countDown()
      awaitDecodes()
      assertNull(shown.poll(100, TimeUnit.MILLISECONDS), "shown again")
      assertNotNull(cachedNotificationIcon(slow))
      var shownOn: Thread? = null
      withNotificationIcon(slow, 250) { shownOn = Thread.currentThread() }
      assertEquals(Thread.currentThread(), shownOn)
    } finally {
      slowDecode.countDown()
      pictures.close()
    }
  }

  @Test
  fun aNotificationIsShownWithoutAnIconThatFailsToDecode() {
    awaitDecodes()
    val icon = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val shown = CompletableDeferred<ImageBitmap?>()
    val pictures = FakePictures()
    try {
      chatImageNextFrame = { _, _ -> throw IllegalStateException("frame") }
      withNotificationIcon(icon, Long.MAX_VALUE) { shown.complete(it) }
      assertNull(runBlocking { withTimeout(TimeUnit.SECONDS.toMillis(DECODE_WAIT_SECONDS)) { shown.await() } })
    } finally {
      pictures.close()
    }
  }

  @Test
  fun aCallNotificationWaitingForItsIconIsShownUnlessItsOwnCallEndsOrItIsCancelled() {
    assumeFalse("macOS shows notifications through its own toaster", desktopPlatform.isMac())
    awaitDecodes()
    val events = json.decodeFromString<List<API>>(fixtureText("calls/invitations")).map(::ringingNow)
    val invitations = events.mapNotNull { (it.result as? CR.CallInvitation)?.callInvitation }
    val (_, ringing, _, ignored) = invitations
    val iconDecode = CountDownLatch(1)
    val toasts = LinkedBlockingQueue<String>()
    val focused = simplexWindowState.windowFocused.value
    val previewMode = appPrefs.notificationPreviewMode.get()
    val factory = ToasterFactory.getFactory()
    val pictures = FakePictures()
    try {
      recordDecodes(invitations.associate { assertNotNull(it.contact.image) to iconDecode })
      ToasterFactory.setFactory(null)
      object : ToasterFactory() {
        override fun toaster(): Toaster = object : Toaster {
          override fun capabilities(): Set<Capability> = emptySet()
          override fun toast(builder: ToastBuilder): Slice = Slice.defaultSlice().also { toasts.add(builder.title()) }
        }
      }
      ntfManager = object : NtfManager() {
        override fun notifyCallInvitation(invitation: RcvCallInvitation): Boolean = DesktopNtfManager.notifyCallInvitation(invitation)
        override fun cancelCallNotification(invitation: RcvCallInvitation) = DesktopNtfManager.cancelCallNotification(invitation)
        override fun displayNotification(user: UserLike, chatId: String, displayName: String, msgText: String, image: String?, actions: List<Pair<NotificationAction, () -> Unit>>) {}
        override fun hasNotificationsForChat(chatId: String): Boolean = false
        override fun cancelNotificationsForChat(chatId: String) {}
        override fun cancelNotificationsForUser(userId: Long) {}
        override fun cancelAllNotifications() = DesktopNtfManager.cancelAllNotifications()
        override fun showMessage(title: String, text: String) {}
        override fun androidCreateNtfChannelsMaybeShowAlert() {}
      }
      simplexWindowState.windowFocused.value = false
      appPrefs.notificationPreviewMode.set(NotificationPreviewMode.MESSAGE.name)
      runBlocking { events.forEach { ChatController.processReceivedMsg(it) } }
      chatModel.activeCallInvitation.value = null
      ntfManager.cancelCallNotification(ignored)
      assertEquals(ringing.contact.displayName, toasts.poll(DECODE_WAIT_SECONDS, TimeUnit.SECONDS))
      assertNull(toasts.poll(2, TimeUnit.SECONDS), "shown after its call ended or was ignored, or shown again")
      chatModel.callManager.reportNewIncomingCall(ringing)
      ntfManager.cancelAllNotifications()
      assertNull(toasts.poll(2, TimeUnit.SECONDS), "shown after all notifications were cancelled")
    } finally {
      iconDecode.countDown()
      awaitDecodes()
      chatModel.callInvitations.clear()
      chatModel.activeCallInvitation.value = null
      simplexWindowState.windowFocused.value = focused
      appPrefs.notificationPreviewMode.set(previewMode)
      ToasterFactory.setFactory(factory)
      pictures.close()
    }
  }

  @Test
  fun aCallIconTheUiThreadMissesIsDecodedOffItAndReportedOnItWithoutThePreviewCache() {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color(Random.nextInt(1 shl 24))))
    val pictures = FakePictures()
    try {
      val decodes = recordDecodes(emptyMap())
      val reported = CompletableDeferred<Thread>()
      val (shown, ui) = runBlocking(Dispatchers.Main) {
        cachedNotificationIconOrDecode(preview, PictureScope()) { reported.complete(Thread.currentThread()) } to Thread.currentThread()
      }
      assertNull(shown)
      assertEquals(ui, runBlocking { withTimeout(TimeUnit.SECONDS.toMillis(DECODE_WAIT_SECONDS)) { reported.await() } })
      assertEquals(emptyList(), cachedBase64Bitmaps(preview))
      assertNotNull(cachedNotificationIconOrDecode(preview, PictureScope()) { error("decoded again") })
      assertTrue(decodes.isNotEmpty())
      assertTrue(decodes.none { it == ui }, "decoded on the UI thread")
    } finally {
      pictures.close()
    }
  }

  @Test
  fun aWallpaperChosenOnTheUiThreadIsDecodedOffIt() {
    awaitDecodes()
    val file = File(wallpapersDir, "test-wallpaper-${UUID.randomUUID()}.png").apply { parentFile.mkdirs(); writeBytes(png(java.awt.Color.RED)) }
    val pictures = FakePictures()
    try {
      val decodes = recordDecodes(emptyMap())
      val (image, ui) = runBlocking(Dispatchers.Main) { WallpaperType.Image(file.name, null, null).loadImage() to Thread.currentThread() }
      assertEquals(40 to 30, image?.let { it.width to it.height })
      assertTrue(decodes.isNotEmpty())
      assertTrue(decodes.none { it == ui }, "decoded on the UI thread")
    } finally {
      pictures.close()
      WallpaperType.cachedImages.remove(file.name)
      file.delete()
    }
  }

  @Test
  fun aWallpaperTheSandboxReportsUnsupportedIsNotShown() {
    val file = File(wallpapersDir, "test-wallpaper-${UUID.randomUUID()}.png").apply { parentFile.mkdirs(); writeBytes(png(java.awt.Color.RED)) }
    val pictures = FakePictures { 1 }
    try {
      assertNull(WallpaperType.Image(file.name, null, null).image)
      assertEquals(1, pictures.opened.size)
    } finally {
      pictures.close()
      WallpaperType.cachedImages.remove(file.name)
      file.delete()
    }
  }

  @Test
  fun aStoredWallpaperPathResolvesInsideTheWallpaperDirectory() {
    val name = "test-wallpaper-${UUID.randomUUID()}.png"
    val outside = File(wallpapersDir.parentFile, name).apply { parentFile.mkdirs(); writeBytes(png(java.awt.Color.RED)) }
    val inside = File(wallpapersDir, name).absolutePath
    val pictures = FakePictures()
    try {
      assertEquals(inside, File(getWallpaperFilePath("../$name")).absolutePath)
      assertEquals(inside, File(getWallpaperFilePath("a/b/$name")).absolutePath)
      assertNull(WallpaperType.Image("../$name", null, null).image)
      assertEquals(listOf(inside), pictures.opened.toList())
      val noFile = listOf("", ".", "..", "/", "a/..", "../..")
      assertEquals(List(noFile.size) { null }, noFile.map(::wallpaperFileName))
      assertTrue(noFile.all { WallpaperType.Image(it, null, null).image == null })
      assertEquals(listOf(inside), pictures.opened.toList(), "a name of no file opened")
    } finally {
      pictures.close()
      WallpaperType.cachedImages.remove("../$name")
      outside.delete()
    }
  }

  @Test
  fun previewsAreDecodedFirstARequestedDecodeIsSharedAndOneLeftUnstartedIsDropped() = runBlocking {
    awaitDecodes()
    val id = UUID.randomUUID()
    val started = Collections.synchronizedList(mutableListOf<String>())
    val slots = listOf(CountDownLatch(1), CountDownLatch(1))
    val scope = PictureScope()
    fun key(picture: String) = PictureKey("$id $picture", scope)
    fun <T> request(lane: PictureLane<T>, picture: String, value: T, slot: CountDownLatch? = null) = async(Dispatchers.Default) {
      PictureDecoder.decoded(lane, "$id $picture", scope) {
        started += picture
        slot?.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
        value
      }
    }
    val busy = slots.mapIndexed { i, slot -> request(PictureDecoder.pictures, "busy $i", null, slot) }
    until { started.size == 2 }
    val picture = request(PictureDecoder.pictures, "picture", null)
    val preview = request(PictureDecoder.previews, "preview", emptyPicture)
    val shared = request(PictureDecoder.previews, "preview", emptyPicture)
    val dropped = request(PictureDecoder.previews, "dropped", emptyPicture)
    until {
      synchronized(PictureDecoder) {
        PictureDecoder.previews.requests[key("preview")]?.requesters == 2 && key("dropped") in PictureDecoder.previews.requests && key("picture") in PictureDecoder.pictures.requests
      }
    }
    dropped.cancelAndJoin()
    assertFalse(synchronized(PictureDecoder) { key("dropped") in PictureDecoder.previews.requests })
    slots[0].countDown()
    preview.await()
    slots[1].countDown()
    (busy + picture + shared).awaitAll()
    assertEquals(setOf("busy 0", "busy 1"), started.take(2).toSet())
    assertEquals(listOf("preview", "picture"), started.drop(2))
    until { synchronized(PictureDecoder) { PictureDecoder.previews.requests.isEmpty() && PictureDecoder.pictures.requests.isEmpty() } }
  }

  @Test
  fun aRequestCancelledWhileWaitingIsDroppedAtOnceUnlessAnotherRequesterStillWaits() = runBlocking {
    awaitDecodes()
    val id = UUID.randomUUID()
    val started = Collections.synchronizedList(mutableListOf<String>())
    val slots = listOf(CountDownLatch(1), CountDownLatch(1))
    val requesterBlocked = CountDownLatch(1)
    val requester = Executors.newSingleThreadExecutor().asCoroutineDispatcher()
    val scope = PictureScope()
    fun key(picture: String) = PictureKey("$id $picture", scope)
    fun request(picture: String, dispatcher: CoroutineDispatcher, slot: CountDownLatch? = null) = async(dispatcher) {
      PictureDecoder.decoded(PictureDecoder.pictures, "$id $picture", scope) {
        started += picture
        slot?.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
        null
      }
    }
    try {
      val busy = slots.mapIndexed { i, slot -> request("busy $i", Dispatchers.Default, slot) }
      until { started.size == 2 }
      val cancelled = request("cancelled", requester)
      val sharedCancelled = request("shared", requester)
      val shared = request("shared", Dispatchers.Default)
      until {
        synchronized(PictureDecoder) {
          key("cancelled") in PictureDecoder.pictures.requests && PictureDecoder.pictures.requests[key("shared")]?.requesters == 2
        }
      }
      val requesterIdle = CountDownLatch(1)
      requester.executor.execute {
        requesterIdle.countDown()
        requesterBlocked.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
      }
      assertTrue(requesterIdle.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS))
      cancelled.cancel()
      sharedCancelled.cancel()
      synchronized(PictureDecoder) {
        assertFalse(key("cancelled") in PictureDecoder.pictures.requests, "kept until its requester's thread runs")
        assertEquals(1, PictureDecoder.pictures.requests[key("shared")]?.requesters)
      }
      val after = request("after", Dispatchers.Default)
      slots[0].countDown()
      shared.await()
      after.await()
      assertEquals(listOf("shared", "after"), started.drop(2))
      requesterBlocked.countDown()
      cancelled.join()
      sharedCancelled.join()
      assertTrue(cancelled.isCancelled && sharedCancelled.isCancelled)
      slots[1].countDown()
      busy.awaitAll()
      assertEquals(setOf("busy 0", "busy 1"), started.take(2).toSet())
      until { synchronized(PictureDecoder) { PictureDecoder.pictures.requests.isEmpty() } }
    } finally {
      requesterBlocked.countDown()
      slots.forEach { it.countDown() }
      requester.close()
    }
  }

  @Test
  fun aPreviewRequestedAgainAfterItsRetryPauseEndedWithItsRequestIsDecodedAgain() = runBlocking {
    awaitDecodes()
    val preview = "data:image/png;base64," + Base64.getEncoder().encodeToString(png(java.awt.Color.RED))
    val key = PreviewKey(preview, pictureBox)
    val scope = PictureScope()
    val opens = AtomicInteger()
    val requestCancelled = CountDownLatch(1)
    val pauseEnded = CountDownLatch(1)
    val requestedAgain = CountDownLatch(1)
    val requestedThirdTime = CountDownLatch(1)
    val pictures = FakePictures { if (opens.incrementAndGet() == 1) { requestCancelled.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS); 2 } else null }
    try {
      val first = launch(Dispatchers.Default) {
        PictureDecoder.decoded(PictureDecoder.previews, key, scope) {
          base64ToBitmap(preview, it, pictureBox).also {
            pauseEnded.countDown()
            requestedAgain.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
          }
        }
      }
      until { pictures.opened.isNotEmpty() }
      first.cancelAndJoin()
      requestCancelled.countDown()
      assertTrue(pauseEnded.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS))
      val second = async(start = CoroutineStart.UNDISPATCHED) { PictureDecoder.decoded(PictureDecoder.previews, key, scope) { base64ToBitmap(preview, it, pictureBox).also { requestedThirdTime.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS) } } }
      requestedAgain.countDown()
      PictureDecoder.decoded(PictureDecoder.previews, "after", scope) { emptyPicture }
      val third = async(start = CoroutineStart.UNDISPATCHED) { PictureDecoder.decoded(PictureDecoder.previews, key, scope) { error("decoded again") } }
      requestedThirdTime.countDown()
      assertEquals(40 to 30, second.await().let { it.width to it.height }, "shown as the error picture of the ended decode")
      assertEquals(second.await(), third.await())
      assertEquals(listOf(preview, preview), pictures.opened.toList())
    } finally {
      requestCancelled.countDown()
      requestedAgain.countDown()
      requestedThirdTime.countDown()
      pictures.close()
    }
  }

  private fun recordDecodes(gates: Map<String, CountDownLatch>): List<Thread> {
    val decodes = Collections.synchronizedList(mutableListOf<Thread>())
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
      if (maxWidth != 0 || maxHeight != 0) {
        decodes += Thread.currentThread()
        gates[source]?.await(DECODE_WAIT_SECONDS, TimeUnit.SECONDS)
      }
      open(source, key, nonce, origin, maxWidth, maxHeight, info)
    }
    chatImageNextFrame = { image, frame ->
      decodes += Thread.currentThread()
      nextFrame(image, frame)
    }
    return decodes
  }

  private fun ringingNow(event: API): API =
    (event.result as? CR.CallInvitation)?.let { API.Result(null, CR.CallInvitation(it.callInvitation.copy(callTs = Clock.System.now()))) } ?: event

  private fun gallery(path: String, file: CIFile, preview: String, media: CIMedia?) = object : ImageGalleryProvider {
    override val initialIndex = 0
    override val totalMediaSize = mutableStateOf(1)
    override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(CryptoFile(path, null), file, preview, media) else null
    override fun currentPageChanged(index: Int) {}
    override fun scrollToStart() {}
    override fun onDismiss(index: Int) {}
  }

  private fun fullScreen(path: String, file: CIFile, preview: String, media: CIMedia?): Pair<String, Boolean> {
    var closed = false
    return runBlocking(Dispatchers.Swing) {
      ImageComposeScene(400, 300, Density(1f), coroutineContext = Dispatchers.Unconfined) {
        ImageFullScreenView({ gallery(path, file, preview, media) }) { closed = true }
      }.use { scene ->
        scene.renderDecoded(0)
        scene.shown(200, 150) to closed
      }
    }
  }

  private fun row(preview: String, file: CIFile): ImageComposeScene =
    ImageComposeScene(width = 402, height = 400, density = Density(1f), coroutineContext = Dispatchers.Unconfined) {
      Box(Modifier.width(402.dp).background(Color.White)) {
        CIImageView(preview, file, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {})
      }
    }

  private fun ImageComposeScene.shown(x: Int = 20, y: Int = 20): String {
    Snapshot.sendApplyNotifications()
    val pixel = Color(Bitmap.makeFromImage(render(0)).getColor(x, y))
    return when {
      pixel.red > 0.8f && pixel.green < 0.2f && pixel.blue < 0.2f -> "red"
      pixel.blue > 0.8f && pixel.red < 0.2f && pixel.green < 0.2f -> "blue"
      else -> "neither"
    }
  }

  private fun png(color: java.awt.Color, width: Int = 40, height: Int = 30): ByteArray {
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    image.createGraphics().apply { this.color = color; fillRect(0, 0, width, height); dispose() }
    image.setRGB(width - 1, height - 1, Random.nextInt())
    return ByteArrayOutputStream().also { ImageIO.write(image, "png", it) }.toByteArray()
  }

  private fun until(condition: () -> Boolean) {
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(DECODE_WAIT_SECONDS)
    while (!condition()) {
      check(System.nanoTime() < deadline) { "the condition holds within $DECODE_WAIT_SECONDS s" }
      Thread.sleep(1)
    }
  }
}
