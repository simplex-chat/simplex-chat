package chat.simplex.app

import androidx.compose.ui.geometry.Rect
import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CIMedia
import chat.simplex.common.model.CIMediaSize
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.cachedLoadedImage
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.getLoadedImage
import kotlinx.coroutines.CompletableDeferred
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.cancelAndJoin
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import java.io.File
import java.util.Base64
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertTrue

class ReceivedPicturesTest {
  private val open = chatImageOpen
  private val nextFrame = chatImageNextFrame
  private val close = chatImageClose
  private val opened = mutableListOf<String>()
  private val boxes = mutableListOf<IntSize>()
  private var closed = 0
  private var status: (String) -> Int = { 0 }
  private var frameResult = 0
  private val scope = PictureScope()

  @BeforeTest
  fun fakeCore() {
    chatImageOpen = { source, _, _, _, maxWidth, maxHeight, info ->
      opened += source
      boxes += IntSize(maxWidth, maxHeight)
      val s = status(source)
      intArrayOf(s, 2, 1, if (s == 4) 2 else 1, 0, 0, 0).copyInto(info)
      if (s in listOf(0, 3, 4)) 1L else 0L
    }
    chatImageNextFrame = { _, frame ->
      Canvas(frame).drawRect(Rect(0f, 0f, 2f, 1f), Paint().apply { color = Color.Magenta })
      frameResult
    }
    chatImageClose = { closed++ }
  }

  @AfterTest
  fun restoreCore() {
    chatImageOpen = open
    chatImageNextFrame = nextFrame
    chatImageClose = close
    clearRefusedPictures()
    clearImageCaches()
  }

  @Test
  fun receivedPicturesAreDrawnFromThePixelsOfTheCore() {
    val bitmap = base64ToBitmap(dataUri(), scope, pictureBox)
    assertEquals(2 to 1, bitmap.width to bitmap.height)
    assertEquals(Color.Magenta, bitmap.toPixelMap()[1, 0])
    assertEquals(1, closed)
  }

  @Test
  fun aRefusedPictureShowsThePlaceholderAndIsNotOpenedAgainUntilTheSystemWakes() {
    status = { 2 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    assertEquals(List(2) { uri }, opened)
    clearRefusedPictures()
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(4) { uri }, opened)
  }

  @Test
  fun aPreviewRefusedOnceIsDecodedOnceMoreAfterThePause() {
    val opens = mutableListOf<Long>()
    status = { opens += System.nanoTime(); if (opens.size == 1) 2 else 0 }
    val uri = dataUri()
    assertEquals(Color.Magenta, base64ToBitmap(uri, scope, pictureBox).toPixelMap()[1, 0])
    assertEquals(List(2) { uri }, opened)
    assertTrue(opens[1] - opens[0] >= 300L * 1_000_000, "retried after ${(opens[1] - opens[0]) / 1_000_000} ms")
  }

  @Test
  fun aPreviewOverItsByteLimitIsOpenedOnceWithoutThePause() {
    status = { 2 }
    val uri = "data:image/png;base64," + Base64.getEncoder().encodeToString(ByteArray(65537))
    val started = System.nanoTime()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    assertEquals(listOf(uri), opened)
    assertTrue(System.nanoTime() - started < 300L * 1_000_000)
  }

  @Test
  fun aPreviewRetryPauseEndsWithItsRequest() {
    status = { 2 }
    val uri = dataUri()
    runBlocking {
      val load = launch(Dispatchers.Default) { PictureDecoder.decoded(PictureDecoder.previews, PreviewKey(uri, pictureBox), scope) { base64ToBitmap(uri, it, pictureBox) } }
      withTimeout(5_000) { while (synchronized(opened) { opened.isEmpty() }) delay(10) }
      load.cancelAndJoin()
    }
    Thread.sleep(500)
    assertEquals(listOf(uri), synchronized(opened) { opened.toList() })
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(3) { uri }, opened, "the refusal of the ended pause was kept")
  }

  @Test
  fun aCallIconRefusedAfterItsWaitEndedIsDecodedOnceMoreAfterThePauseAndCached() {
    val waitEnded = CountDownLatch(1)
    status = { if (synchronized(opened) { opened.size } == 1) { waitEnded.await(5, TimeUnit.SECONDS); 2 } else 0 }
    val uri = dataUri()
    val shown = CompletableDeferred<ImageBitmap?>()
    withNotificationIcon(uri, 250) { shown.complete(it) }
    assertNull(runBlocking { withTimeout(5_000) { shown.await() } })
    waitEnded.countDown()
    runBlocking { withTimeout(5_000) { while (cachedNotificationIcon(uri) == null) delay(10) } }
    assertEquals(List(2) { uri }, synchronized(opened) { opened.toList() })
  }

  @Test
  fun aPreviewWhoseFrameIsRefusedIsDecodedOnceMoreAfterThePause() {
    val opens = mutableListOf<Long>()
    status = { opens += System.nanoTime(); frameResult = if (opens.size == 1) -1 else 0; 0 }
    val uri = dataUri()
    assertEquals(Color.Magenta, base64ToBitmap(uri, scope, pictureBox).toPixelMap()[1, 0])
    assertEquals(List(2) { uri }, opened)
    assertTrue(opens[1] - opens[0] >= 300L * 1_000_000, "retried after ${(opens[1] - opens[0]) / 1_000_000} ms")
  }

  @Test
  fun aRefusalIsKeptOnlyInTheScopeOfItsChatUntilTheChatOpensAgainOrTheAppReturns() {
    status = { 2 }
    val uri = dataUri()
    base64ToBitmap(uri, scope, pictureBox)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(2) { uri }, opened)
    base64ToBitmap(uri, PictureScope(), pictureBox)
    assertEquals(List(4) { uri }, opened)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(4) { uri }, opened)
    clearRefusedPictures()
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(6) { uri }, opened)
  }

  @Test
  fun aPictureInAFormatTheCoreDoesNotDecodeIsKeptAsRefused() {
    status = { 1 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(listOf(uri), opened)
  }

  @Test
  fun aFailureOtherThanThePicturesIsNotKept() {
    status = { 5 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aPictureWhoseFrameTheCoreRefusesIsKeptAsRefused() {
    frameResult = -1
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(2) { uri }, opened)
  }

  @Test
  fun aFrameThatFailedOtherThanByThePictureIsNotKept() {
    frameResult = -2
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope, pictureBox).width)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aRefusalDuringADecodeAcrossAWakeIsNotKept() {
    status = { clearRefusedPictures(); 2 }
    val uri = dataUri()
    base64ToBitmap(uri, scope, pictureBox)
    base64ToBitmap(uri, scope, pictureBox)
    assertEquals(List(4) { uri }, opened)
  }

  @Test
  fun aPreviewIsOpenedInTheBoxItIsShownInAndCachedPerBox() {
    val uri = dataUri()
    val square = IntSize(108, 108)
    base64ToBitmap(uri, scope, square)
    base64ToBitmap(uri, scope, square)
    assertNotNull(cachedBase64Bitmap(uri, square))
    assertNull(cachedBase64Bitmap(uri))
    base64ToBitmap(uri, scope, pictureBox)
    assertNotNull(cachedBase64Bitmap(uri))
    assertEquals(listOf(uri, uri), opened)
    assertEquals(listOf(square, pictureBox), boxes)
    assertEquals(IntSize(4320, 4320), pictureBox)
  }

  @Test
  fun aMarkdownPictureIsOpenedInTheWindowsWidthWithinTheModulesLargestSideAnd4320PixelsHigh() {
    assertNotNull(decodeBase64Image(dataUri(), 6016) { true })
    assertNotNull(decodeBase64Image(dataUri(), 20000) { true })
    assertEquals(listOf(IntSize(6016, 4320), IntSize(16384, 4320)), boxes)
  }

  @Test
  fun aChatFileIsDrawnFromTheCoreAndARefusedOneIsNotOpenedAgain() = withChatFile { file, path ->
    val (bitmap, animated) = assertNotNull(runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) })
    assertEquals(Color.Magenta, bitmap.toPixelMap()[0, 0])
    assertEquals(false, animated)
    clearImageCaches()
    status = { 4 }
    assertEquals(true, runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) }?.second)
    clearImageCaches()
    status = { 2 }
    assertNull(runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) })
    assertNull(runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) })
    assertEquals(listOf(path, path, path), opened)
  }

  @Test
  fun aChatPictureIsOpenedInTheBoxOfItsShownWidthWithin4320PixelsAndOfTheModulesLargestHeight() = withChatFile { file, _ ->
    runBlocking { getLoadedImage(file, chatPictureBox(816), scope, smallView = false) }
    assertEquals(listOf(IntSize(816, 16384)), boxes)
    assertEquals(IntSize(4320, 16384), chatPictureBox(9000))
    assertEquals(IntSize(1, 16384), chatPictureBox(0))
  }

  @Test
  fun aChatListSquareIsOpenedInTheBoxCoveringItsSideAndCachedApartFromTheRow() = withChatFile { file, _ ->
    runBlocking { getLoadedImage(file, squarePictureBox(108, IntSize(4032, 3024)), scope, smallView = true) }
    assertNotNull(cachedLoadedImage(file, smallView = true))
    assertNull(cachedLoadedImage(file))
    runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) }
    assertNotNull(cachedLoadedImage(file))
    assertEquals(listOf(IntSize(144, 108), landscapeBox), boxes)
    assertEquals(IntSize(108, 144), squarePictureBox(108, IntSize(3024, 4032)))
    assertEquals(IntSize(108, 108), squarePictureBox(108, IntSize(16, 16)))
    assertEquals(IntSize(4320, 108), squarePictureBox(108, IntSize(100000, 1)))
  }

  @Test
  fun aPicturesFileSizeIsItsMediaFromItsFileAndIsReadFromItsHeaderOnlyForAnItemWithoutMedia() = withChatFile { _, path ->
    assertEquals(IntSize(3024, 4032), filePictureSize(CIMedia(3024, 4032, CIMediaSize.File), path, null))
    assertNull(filePictureSize(CIMedia(192, 256, CIMediaSize.Preview), path, null))
    assertEquals(emptyList(), opened)
    assertEquals(IntSize(2, 1), filePictureSize(null, path, null))
    status = { 2 }
    assertNull(filePictureSize(null, path, null))
    assertEquals(listOf(path, path), opened)
    assertEquals(listOf(IntSize(0, 0), IntSize(0, 0)), boxes)
  }

  @Test
  fun aChatPictureRefusedAfterItsRequestIsCancelledIsNotOpenedAgain() = withChatFile { file, path ->
    val requestCancelled = CountDownLatch(1)
    status = { requestCancelled.await(5, TimeUnit.SECONDS); 2 }
    val row = "${file.fileId} $path $landscapeBox"
    runBlocking {
      val load = launch(Dispatchers.Default) { PictureDecoder.decoded(PictureDecoder.pictures, row, scope) { getLoadedImage(file, landscapeBox, it, smallView = false) } }
      withTimeout(5_000) { while (synchronized(opened) { opened.isEmpty() }) delay(10) }
      load.cancelAndJoin()
      requestCancelled.countDown()
      withTimeout(5_000) { while (synchronized(PictureDecoder) { PictureKey(row, scope) in PictureDecoder.pictures.requests }) delay(10) }
    }
    status = { 0 }
    assertNull(runBlocking { PictureDecoder.decoded(PictureDecoder.pictures, row, scope) { getLoadedImage(file, landscapeBox, it, smallView = false) } })
    assertEquals(listOf(path), opened)
  }

  @Test
  fun aChatPictureRefusedInTheChatIsOpenedAgainWhole() = withChatFile { file, path ->
    status = { 2 }
    assertNull(runBlocking { getLoadedImage(file, landscapeBox, scope, smallView = false) })
    assertNull(decodeReceivedPicture(path, path, null, PictureOrigin.Others, sourceBox, scope))
    assertNull(decodeReceivedPicture(path, path, null, PictureOrigin.Others, sourceBox, scope))
    assertEquals(listOf(landscapeBox, sourceBox), boxes)
  }

  private val landscapeBox = chatPictureBox(816)

  private fun dataUri(): String = "data:image/png;base64,${UUID.randomUUID()}"

  private fun withChatFile(test: (CIFile, String) -> Unit) {
    val name = "picture-${UUID.randomUUID()}.png"
    val file = File(getAppFilePath(name)).also { it.parentFile.mkdirs(); it.writeBytes(byteArrayOf(1)) }
    try {
      test(CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP), file.path)
    } finally {
      file.delete()
    }
  }
}
