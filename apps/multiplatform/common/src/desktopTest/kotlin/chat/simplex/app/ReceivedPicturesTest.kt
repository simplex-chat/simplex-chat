package chat.simplex.app

import androidx.compose.ui.geometry.Rect
import androidx.compose.ui.graphics.*
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.getLoadedImage
import kotlinx.coroutines.runBlocking
import java.io.File
import java.util.UUID
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNotNull
import kotlin.test.assertNull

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
    val bitmap = base64ToBitmap(dataUri(), scope)
    assertEquals(2 to 1, bitmap.width to bitmap.height)
    assertEquals(Color.Magenta, bitmap.toPixelMap()[1, 0])
    assertEquals(1, closed)
  }

  @Test
  fun aRefusedPictureShowsThePlaceholderAndIsNotOpenedAgainUntilTheSystemWakes() {
    status = { 2 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope).width)
    assertEquals(64, base64ToBitmap(uri, scope).width)
    assertEquals(listOf(uri), opened)
    clearRefusedPictures()
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aRefusalIsKeptOnlyInTheScopeOfItsChatUntilTheChatOpensAgainOrTheAppReturns() {
    status = { 2 }
    val uri = dataUri()
    base64ToBitmap(uri, scope)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri), opened)
    base64ToBitmap(uri, PictureScope())
    assertEquals(listOf(uri, uri), opened)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri), opened)
    clearRefusedPictures()
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri, uri), opened)
  }

  @Test
  fun aPictureInAFormatTheCoreDoesNotDecodeIsKeptAsRefused() {
    status = { 1 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope).width)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri), opened)
  }

  @Test
  fun aFailureOtherThanThePicturesIsNotKept() {
    status = { 5 }
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope).width)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aPictureWhoseFrameTheCoreRefusesIsKeptAsRefused() {
    frameResult = -1
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope).width)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri), opened)
  }

  @Test
  fun aFrameThatFailedOtherThanByThePictureIsNotKept() {
    frameResult = -2
    val uri = dataUri()
    assertEquals(64, base64ToBitmap(uri, scope).width)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aRefusalDuringADecodeAcrossAWakeIsNotKept() {
    status = { clearRefusedPictures(); 2 }
    val uri = dataUri()
    base64ToBitmap(uri, scope)
    base64ToBitmap(uri, scope)
    assertEquals(listOf(uri, uri), opened)
  }

  @Test
  fun aChatFileIsDrawnFromTheCoreAndARefusedOneIsNotOpenedAgain() = withChatFile { file, path ->
    val (bitmap, animated) = assertNotNull(runBlocking { getLoadedImage(file, landscape, scope) })
    assertEquals(Color.Magenta, bitmap.toPixelMap()[0, 0])
    assertEquals(false, animated)
    clearImageCaches()
    status = { 4 }
    assertEquals(true, runBlocking { getLoadedImage(file, landscape, scope) }?.second)
    clearImageCaches()
    status = { 2 }
    assertNull(runBlocking { getLoadedImage(file, landscape, scope) })
    assertNull(runBlocking { getLoadedImage(file, landscape, scope) })
    assertEquals(listOf(path, path, path), opened)
  }

  @Test
  fun aChatPictureCoversTheThumbnailSizeInTheOrientationOfItsPreviewAsMasterDecodesIt() = withChatFile { file, _ ->
    runBlocking { getLoadedImage(file, landscape, scope) }
    clearImageCaches()
    runBlocking { getLoadedImage(file, IntSize(1, 2), scope) }
    assertEquals(listOf(IntSize(16384, 1000), IntSize(1000, 16384)), boxes)
  }

  @Test
  fun aChatPictureRefusedInTheChatIsOpenedAgainAtTheFullScreenSize() = withChatFile { file, path ->
    status = { 2 }
    assertNull(runBlocking { getLoadedImage(file, landscape, scope) })
    assertNull(decodeReceivedPicture(path, path, null, sourceBox, scope))
    assertNull(decodeReceivedPicture(path, path, null, sourceBox, scope))
    assertEquals(listOf(IntSize(16384, 1000), sourceBox), boxes)
  }

  private val landscape = IntSize(2, 1)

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
