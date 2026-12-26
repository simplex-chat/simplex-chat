package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.toPixelMap
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.ThemeWallpaper
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.processPickedMedia
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.MAX_IMAGE_SIZE
import chat.simplex.common.views.helpers.UploadContent
import chat.simplex.common.views.helpers.profileImageFromUri
import chat.simplex.common.views.helpers.removeWallpaperFile
import chat.simplex.common.views.helpers.savePickedWallpaper
import com.sun.jna.Memory
import com.sun.jna.NativeLibrary
import com.sun.jna.Platform
import com.sun.jna.Pointer
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import org.junit.Assume.assumeFalse
import org.junit.Assume.assumeTrue
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.Base64
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import javax.imageio.ImageIO
import kotlin.random.Random
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertSame
import kotlin.test.assertTrue

class PictureSandboxTest {
  @BeforeTest
  fun loadCore() {
    val libs = System.getenv("PICTURE_SANDBOX_LIBS")
    assumeTrue("PICTURE_SANDBOX_LIBS is not set", libs != null)
    synchronized(PictureSandboxTest) {
      if (!loaded) {
        System.load(File(libs!!, "libapp-lib.so").absolutePath)
        initHS()
        loaded = true
      }
    }
  }

  @Test
  fun still() {
    val (info, image) = open(TEST_JPG, PictureOrigin.Own)
    assertContentEquals(intArrayOf(0, 1280, 720, 1, 1, 0, 0), info)
    val frame = ImageBitmap(1280, 720)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(-1, chatImageNextFrame(image, frame))
    chatImageClose(image)
  }

  @Test
  fun aPicturesSizeIsReadFromItsHeader() {
    assertEquals(IntSize(1280, 720), pictureSizeWithRetry(TEST_JPG))
    assertEquals(IntSize(1280, 720), pictureSize(dataUri(TEST_JPG), null))
    assertEquals(IntSize(160, 128), pictureSizeWithRetry("$GIFS/animated.gif"))
  }

  @Test
  fun aPreviewAndAMarkdownPictureOver64KiBAreRefusedAndAThemePictureImported() {
    val fill = java.awt.Color.getHSBColor(Random.nextFloat(), 1f, 1f)
    val still = BufferedImage(64, 32, BufferedImage.TYPE_INT_RGB).apply { createGraphics().apply { color = fill; fillRect(0, 0, 64, 32); dispose() } }
    val jpeg = ByteArrayOutputStream().also { ImageIO.write(still, "jpg", it) }.toByteArray()
    fun uri(size: Int) = "data:image/jpg;base64," + Base64.getEncoder().encodeToString(jpeg.copyOf(size))
    val scope = PictureScope()
    assertEquals(IntSize(64, 32), base64ToBitmap(uri(65536), scope, pictureBox).let { IntSize(it.width, it.height) })
    assertSame(errorPicture, base64ToBitmap(uri(65537), scope, pictureBox))
    assertEquals(IntSize(16, 9), previewSize(uri(65537), scope))
    assertEquals(IntSize(64, 32), decodeBase64Image(uri(65536), 4320, ::pauseBeforePreviewRetry)?.let { IntSize(it.width, it.height) })
    assertNull(decodeBase64Image(uri(65537), 4320, ::pauseBeforePreviewRetry))
    File(getWallpaperFilePath("")).mkdirs()
    val imported = assertNotNull(ThemeWallpaper(image = uri(65537)).importFromString().imageFile, "a theme's picture over 64 KiB is not imported")
    try {
      assertEquals(IntSize(64, 32), pictureSizeWithRetry(getWallpaperFilePath(imported)))
    } finally {
      removeWallpaperFile(imported)
    }
  }

  @Test
  fun animation() {
    val (info, image) = open("$GIFS/animated.gif", PictureOrigin.Others)
    assertContentEquals(intArrayOf(4, 160, 128, 2, 0, 1, 0), info)
    val frame = ImageBitmap(160, 128)
    assertEquals(listOf(500, 500, 500), (1..3).map { chatImageNextFrame(image, frame) })
    chatImageClose(image)
    assertEquals(2, open("$GIFS/animated-4320x4321.gif", PictureOrigin.Others, box = 100).first[0])
  }

  @Test
  fun refusedAndFailed() {
    val broken = File.createTempFile("broken", ".jpg").apply { writeBytes(byteArrayOf(0xFF.toByte(), 0xD8.toByte(), 0xFF.toByte(), 0xD9.toByte())); deleteOnExit() }
    assertEquals(2, open(broken.path, PictureOrigin.Own).first[0])
    assertEquals(5, open("$broken.missing", PictureOrigin.Own).first[0])
  }

  @Test
  fun prepare() {
    val sent = Json.parseToJsonElement(chatPrepareImage(TEST_JPG, -1, """{"picked":true,"square":false,"picture":{"maxSize":261120,"format":"auto"},"previewMaxSize":14000}""")).jsonObject
    assertEquals("prepared", sent.getValue("type").jsonPrimitive.content)
    assertEquals(true, sent.containsKey("picture"))
    val shared = Json.parseToJsonElement(chatPrepareImage(TEST_JPG, -1, """{"picked":true,"square":false,"previewMaxSize":14000,"shareMemoryMB":17}""")).jsonObject
    assertEquals("tooLarge", shared.getValue("type").jsonPrimitive.content)
  }

  @Test
  fun concurrentCalls() {
    val pool = Executors.newFixedThreadPool(8)
    val results = (1..32).map { i ->
      pool.submit<Int> {
        val (info, image) = open(if (i % 2 == 0) TEST_JPG else "$GIFS/animated.gif", PictureOrigin.Others, box = 320)
        chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
      }
    }
    assertEquals((1..32).map { if (it % 2 == 0) 0 else 500 }, results.map { it.get(60, TimeUnit.SECONDS) })
    pool.shutdown()
  }

  @Test
  fun receivedPicturesAreDrawnFromTheCore() {
    val (bitmap, animated) = (decodePicture(dataUri(TEST_JPG), null, PictureOrigin.Others, pictureBox) as PictureResult.Opened).value
    assertEquals(1280 to 720, bitmap.width to bitmap.height)
    assertEquals(false, animated)
    assertSame(errorPicture, base64ToBitmap(dataUri(TEST_JPG), PictureScope(), pictureBox))
    assertEquals(1280, decodeThemeImage(dataUri(TEST_JPG))?.width)
    assertEquals(true, (decodePicture("$GIFS/animated.gif", null, PictureOrigin.Others, pictureBox) as PictureResult.Opened).value.second)
    assertEquals(1f, bitmap.toPixelMap()[640, 360].alpha)
    val red = BufferedImage(8, 8, BufferedImage.TYPE_INT_RGB).apply { createGraphics().apply { color = java.awt.Color.RED; fillRect(0, 0, 8, 8); dispose() } }
    val png = ByteArrayOutputStream().also { ImageIO.write(red, "png", it) }.toByteArray()
    assertEquals(Color.Red, base64ToBitmap("data:image/png;base64," + Base64.getEncoder().encodeToString(png), PictureScope(), pictureBox).toPixelMap()[4, 4])
  }

  @Test
  fun chatPicturesAreDecodedFittedToTheirShownWidthAndWholeAtTheirOwnSize() = withTempDir { dir ->
    fun picture(format: String, width: Int, height: Int) =
      File(dir.toFile(), "${width}x$height.$format").apply { ImageIO.write(BufferedImage(width, height, BufferedImage.TYPE_INT_RGB), format, this) }.path
    fun size(path: String, box: IntSize) = assertNotNull(decodeReceivedPicture(path, path, null, PictureOrigin.Others, box, PictureScope())).first.let { it.width to it.height }
    val photo = picture("jpg", 4000, 3000)
    assertEquals(816 to 612, size(photo, chatPictureBox(816)))
    assertEquals(816 to 612, size(picture("jpg", 4031, 3023), chatPictureBox(816)))
    assertEquals(612 to 1327, size(picture("jpg", 1179, 2556), chatPictureBox(612)))
    assertEquals(612 to 816, size(picture("jpg", 3000, 4000), chatPictureBox(612)))
    assertEquals(816 to 816, size(picture("jpg", 4320, 4320), chatPictureBox(816)))
    assertEquals(698 to 6980, size(picture("jpg", 1000, 10000), chatPictureBox(698)))
    assertEquals(816 to 612, size(picture("png", 4000, 3000), chatPictureBox(816)))
    assertEquals(4000 to 3000, size(photo, sourceBox))
  }

  @Test
  fun refusedPicturesShowThePlaceholder() {
    assertEquals(64, base64ToBitmap(dataUri("$GIFS/animated-4320x4321.gif"), PictureScope(), pictureBox).width)
    assertEquals(64, base64ToBitmap("data:image/png;base64,AAAA", PictureScope(), pictureBox).width)
  }

  @Test
  fun aPreviewInAFormatTheCoreDoesNotDecodeIsOpenedOnceAndItsSizeIsReadOnlyOnce() {
    val icon = "data:image/x-icon;base64," + Base64.getEncoder().encodeToString(byteArrayOf(0, 0, 1, 0, 1, 0) + ByteArray(16))
    val boxes = mutableListOf<IntSize>()
    val imageOpen = chatImageOpen
    chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
      if (source == icon) boxes += IntSize(maxWidth, maxHeight)
      imageOpen(source, key, nonce, origin, maxWidth, maxHeight, info)
    }
    try {
      val chat = PictureScope()
      assertSame(errorPicture, base64ToBitmap(icon, chat, pictureBox))
      assertEquals(listOf(pictureBox), boxes, "opened again after the pause")
      assertEquals(IntSize(16, 9), previewSize(icon, chat))
      assertEquals(IntSize(16, 9), previewSize(icon, PictureScope()))
      clearRefusedPictures()
      assertEquals(IntSize(16, 9), previewSize(icon, chat))
      assertEquals(listOf(pictureBox, IntSize.Zero), boxes, "its size read again")
    } finally {
      chatImageOpen = imageOpen
    }
  }

  @Test
  fun pickedPicturesAreSentAsTheCorePreparesThem() = withTempDir { dir ->
    val jpeg = File(dir.toFile(), "picked.jpg").apply { writeBytes(File(TEST_JPG).readBytes()) }
    val (images, content) = pickMedia(jpeg)
    assertTrue(images.single().startsWith("data:image/jpg;base64,"))
    assertTrue((content.single() as UploadContent.PreparedImage).uri.toFile().length() in 1..MAX_IMAGE_SIZE)
    val gif = File(dir.toFile(), "picked.gif").apply { writeBytes(File("$GIFS/animated.gif").readBytes()) }
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(gif.toURI())), pickMedia(gif).second)
  }

  @Test
  fun aPickedCameraRawFileIsConvertedByThePlatform() = withTempDir { dir ->
    val raw = cameraRawTiff(File(dir.toFile(), "picked.tif"))
    val (images, content) = pickMedia(raw)
    assertTrue(images.single().startsWith("data:image/"))
    assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(raw.toURI())), content)
  }

  @OptIn(ExperimentalTestApi::class)
  @Test
  fun aPickedPictureInAnotherFormatTheCoreDoesNotDecodeShowsTheFormatAlert() = withTempDir { dir ->
    val wbmp = File(dir.toFile(), "picked.png").apply { ImageIO.write(BufferedImage(8, 8, BufferedImage.TYPE_BYTE_BINARY), "wbmp", this) }
    val state = mutableStateOf(ComposeState(useLinkPreviews = false))
    val wallpapers = wallpapersDir.list()?.toSet()
    AlertManager.shared.hideAllAlerts()
    try {
      runComposeUiTest {
        setContent { AlertManager.shared.showInView() }
        runBlocking { state.processPickedMedia(listOf(wbmp.toURI()), null) }
        assertSame(ComposePreview.NoPreview, state.value.preview)
        onNodeWithText("This picture format can't be added").assertExists()
        AlertManager.shared.hideAllAlerts()
        assertNull(runBlocking { savePickedWallpaper(wbmp.toURI()) })
        onNodeWithText("This picture format can't be used").assertExists()
        assertEquals(wallpapers, wallpapersDir.list()?.toSet())
        AlertManager.shared.hideAllAlerts()
        assertNull(profileImageFromUri(wbmp.toURI()))
        onNodeWithText("This picture format can't be used").assertExists()
      }
    } finally {
      AlertManager.shared.hideAllAlerts()
    }
  }

  @Test
  fun aPickedWallpaperIsStoredAsJpegOrPngAlsoWhenThePlatformConvertsIt() = withTempDir { dir ->
    val jpeg = File(dir.toFile(), "picked.jpg").apply { writeBytes(File(TEST_JPG).readBytes()) }
    val raw = cameraRawTiff(File(dir.toFile(), "picked.tif"))
    for ((picked, size) in listOf(jpeg to IntSize(1280, 720), raw to IntSize(8, 8))) {
      val saved = assertNotNull(runBlocking { savePickedWallpaper(picked.toURI()) })
      try {
        val stored = File(getWallpaperFilePath(saved)).readBytes()
        assertTrue(ImageFileType.JPEG.matches(stored) || ImageFileType.PNG.matches(stored), "${picked.name} stored in another format")
        assertEquals(size, pictureSizeWithRetry(getWallpaperFilePath(saved)))
      } finally {
        removeWallpaperFile(saved)
      }
    }
  }

  @Test
  fun aPickedWallpaperWhoseFileCannotBeWrittenShowsTheErrorAlert() = withTempDir { dir ->
    val picked = listOf(File(TEST_JPG), cameraRawTiff(File(dir.toFile(), "picked.tif")), File("$GIFS/animated.gif"))
    AlertManager.shared.hideAllAlerts()
    wallpapersDir.setWritable(false)
    try {
      assumeFalse("needs a user without write access to a read-only directory", wallpapersDir.canWrite())
      for (file in picked) {
        assertNull(runBlocking { savePickedWallpaper(file.toURI()) }, file.name)
        assertTrue(AlertManager.shared.hasAlertsShown(), file.name)
        AlertManager.shared.hideAllAlerts()
      }
    } finally {
      wallpapersDir.setWritable(true)
      AlertManager.shared.hideAllAlerts()
    }
  }

  @Test
  fun aPastedWindowsBitmapIsSentAsTheCorePreparesItsDib() = withTempDir { dir ->
    val red = BufferedImage(8, 8, BufferedImage.TYPE_INT_RGB).apply { createGraphics().apply { color = java.awt.Color.RED; fillRect(0, 0, 8, 8); dispose() } }
    val bmp = ByteArrayOutputStream().also { ImageIO.write(red, "bmp", it) }.toByteArray()
    val dib = File(dir.toFile(), "pasted.$DIB_EXTENSION").apply { writeBytes(bmp.copyOfRange(14, bmp.size)) }
    val (images, content) = pickMedia(dib, transferred = true)
    assertTrue(images.single().startsWith("data:image/"))
    val sent = ImageIO.read((content.single() as UploadContent.PreparedImage).uri.toFile())
    assertEquals(8 to 8, sent.width to sent.height)
    val pixel = java.awt.Color(sent.getRGB(4, 4))
    assertTrue(pixel.red > 240 && pixel.green < 16 && pixel.blue < 16, "the sent JPEG's pixel is $pixel")
  }

  @Test
  fun replacedSignalHandler() {
    assertEquals(0, statusWithIgnored(null))
    assertEquals(5, statusWithIgnored(SIGSEGV))
    assertEquals(5, statusWithIgnored(deadlineSignal()))
    assertEquals(0, statusWithIgnored(null))
  }

  private fun deadlineSignal(): Int {
    val installed = Memory(SIGACTION_BYTES)
    val info = Memory(DL_INFO_BYTES)
    val first = libc.getFunction("__libc_current_sigrtmin").invokeInt(arrayOf<Any>())
    val last = libc.getFunction("__libc_current_sigrtmax").invokeInt(arrayOf<Any>())
    return (first..last).first { signal ->
      sigaction(signal, null, installed) == 0 && libc.getFunction("dladdr").invokeInt(arrayOf<Any?>(installed.getPointer(0), info)) != 0 &&
        info.getPointer(0)?.getString(0)?.contains("libsimplex") == true
    }
  }

  private fun statusWithIgnored(signal: Int?): Int {
    val ignore = Memory(SIGACTION_BYTES).apply { clear(); setPointer(0, Pointer.createConstant(1)) }
    val saved = Memory(SIGACTION_BYTES)
    if (signal != null) assertEquals(0, sigaction(signal, ignore, saved))
    val (info, image) = try {
      open(TEST_JPG, PictureOrigin.Own)
    } finally {
      if (signal != null) assertEquals(0, sigaction(signal, saved, null))
    }
    if (image != 0L) chatImageClose(image)
    return info[0]
  }

  private fun sigaction(signal: Int, action: Pointer?, previous: Pointer?): Int =
    libc.getFunction("sigaction").invokeInt(arrayOf<Any?>(signal, action, previous))

  private fun pickMedia(picked: File, transferred: Boolean = false): Pair<List<String>, List<UploadContent>> {
    val state = mutableStateOf(ComposeState(useLinkPreviews = false))
    runBlocking { state.processPickedMedia(listOf(picked.toURI()), null, transferred) }
    val media = state.value.preview as ComposePreview.MediaPreview
    return media.images to media.content
  }

  private fun cameraRawTiff(file: File): File {
    val entries = listOf(
      listOf(256, 3, 1, 8), listOf(257, 3, 1, 8), listOf(258, 3, 1, 8), listOf(259, 3, 1, 1), listOf(262, 3, 1, 1),
      listOf(273, 4, 1, 134), listOf(277, 3, 1, 1), listOf(278, 3, 1, 8), listOf(279, 4, 1, 64), listOf(50706, 1, 4, 0x0401)
    )
    val tiff = ByteBuffer.allocate(134 + 64).order(ByteOrder.LITTLE_ENDIAN)
    tiff.put("II*\u0000".toByteArray()).putInt(8).putShort(entries.size.toShort())
    for ((tag, type, count, value) in entries) tiff.putShort(tag.toShort()).putShort(type.toShort()).putInt(count).putInt(value)
    tiff.putInt(0).put(ByteArray(64) { (it * 4).toByte() })
    return file.apply { writeBytes(tiff.array()) }
  }

  private fun dataUri(path: String): String = "data:image/jpg;base64," + Base64.getEncoder().encodeToString(File(path).readBytes())

  private fun pictureSizeWithRetry(path: String): IntSize? = (1..3).firstNotNullOfOrNull { pictureSize(path, null) }

  private fun open(source: String, origin: PictureOrigin, box: Int = 4320): Pair<IntArray, Long> {
    val info = IntArray(7)
    return info to chatImageOpen(source, null, null, origin.code, box, box, info)
  }

  private companion object {
    const val TEST_JPG = "../../../tests/fixtures/test.jpg"
    const val GIFS = "../../../tests/fixtures/gif"
    const val SIGSEGV = 11
    const val SIGACTION_BYTES = 256L
    const val DL_INFO_BYTES = 32L
    val libc: NativeLibrary = NativeLibrary.getInstance(Platform.C_LIBRARY_NAME)
    var loaded = false
  }
}
