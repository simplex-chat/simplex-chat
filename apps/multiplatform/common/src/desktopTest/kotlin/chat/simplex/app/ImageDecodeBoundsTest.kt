package chat.simplex.app

import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import androidx.compose.ui.unit.IntSize
import chat.simplex.common.model.CIFile
import chat.simplex.common.platform.ImageFileType
import chat.simplex.common.platform.MAX_PICTURE_SIZE
import chat.simplex.common.platform.LoadedPicture
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureKey
import chat.simplex.common.platform.PictureResult
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.appFilesDir
import chat.simplex.common.platform.base64ToBitmap
import chat.simplex.common.platform.bitmap
import chat.simplex.common.platform.chatImageOpen
import chat.simplex.common.platform.chatResizeImage
import chat.simplex.common.platform.decodePicture
import chat.simplex.common.platform.getWallpaperFilePath
import chat.simplex.common.platform.loadPicture
import chat.simplex.common.platform.systemAwoke
import chat.simplex.common.ui.theme.ThemeWallpaper
import chat.simplex.common.views.helpers.WallpaperType
import chat.simplex.common.views.helpers.getBitmapFromUri
import chat.simplex.common.views.helpers.getLoadedImage
import chat.simplex.common.views.helpers.pickedImageConversion
import chat.simplex.common.views.helpers.removeWallpaperFile
import chat.simplex.common.views.helpers.savePickedWallpaperFile
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.async
import kotlinx.coroutines.awaitAll
import kotlinx.coroutines.cancel
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.runBlocking
import kotlinx.coroutines.withTimeout
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.Base64
import java.util.Collections
import java.util.UUID
import javax.imageio.ImageIO
import javax.swing.SwingUtilities
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNotNull
import kotlin.test.assertNotSame
import kotlin.test.assertNull
import kotlin.test.assertSame
import kotlin.test.assertTrue

class ImageDecodeBoundsTest {
  private val receivedFiles = mutableListOf<File>()
  private val resizeImage = chatResizeImage
  private val imageConversion = pickedImageConversion
  private lateinit var core: FakeCoreImages

  @BeforeTest
  fun setUp() {
    core = FakeCoreImages().install()
  }

  @AfterTest
  fun tearDown() {
    receivedFiles.forEach { it.delete() }
    chatResizeImage = resizeImage
    pickedImageConversion = imageConversion
    core.restore()
  }

  @Test
  fun testBase64ImagesAreCachedWithinMemoryLimit() {
    val images = (0..16).map { pngDataUri(encodeMarkedPng(1023, 1023, it)) }
    val first = base64ToBitmap(images[0])
    val second = base64ToBitmap(images[1])
    assertSame(first, base64ToBitmap(images[0]))
    images.drop(2).forEach { base64ToBitmap(it) }
    assertSame(first, base64ToBitmap(images[0]))
    assertNotSame(second, base64ToBitmap(images[1]))
  }

  @Test
  fun testBase64ImagesAreCachedUpTo1000() {
    val images = (0..1000).map { pngDataUri(encodeMarkedPng(1, 1, it)) }
    val bitmaps = images.map { base64ToBitmap(it) }
    assertSame(bitmaps[1], base64ToBitmap(images[1]))
    assertNotSame(bitmaps[0], base64ToBitmap(images[0]))
  }

  @Test
  fun testBase64ImageIsDecodedAtPreviewSize() {
    assertEquals(500, base64ToBitmap(pngDataUri(encodePng(500, 500))).width)
    assertEquals(1024, base64ToBitmap(pngDataUri(encodePng(4320, 4320))).width)
  }

  @Test
  fun testReceivedImageIsLoadedWithinTheRequestedSize() = runBlocking {
    val file = receivedFile(fixtureFile("test.jpg").readBytes())
    assertEquals(1024, assertNotNull(loaded(file, PREVIEW_PICTURE_SIZE)).decoded.bitmap.width)
    assertEquals(1280, assertNotNull(loaded(file, MAX_PICTURE_SIZE)).decoded.bitmap.width)
    assertEquals(listOf(PictureKey(chatFileSource(file), PREVIEW_PICTURE_SIZE), PictureKey(chatFileSource(file), MAX_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testDisplayP3PictureIsShownInItsColourSpace() {
    val displayP3 = PictureSource.DataUri(pngDataUri(encodePng(3, 2)))
    core.tagDisplayP3(displayP3)
    assertEquals(ColorSpaces.DisplayP3, assertNotNull(decodePicture(PictureKey(displayP3, MAX_PICTURE_SIZE)).bitmap).colorSpace)
    assertEquals(ColorSpaces.Srgb, assertNotNull(decodePicture(PictureKey(PictureSource.DataUri(pngDataUri(encodePng(2, 3))), MAX_PICTURE_SIZE)).bitmap).colorSpace)
  }

  @Test
  fun testReceivedImageOverThePixelLimitIsRefused() = runBlocking {
    assertEquals(PictureResult.Refused, getLoadedImage(receivedFile(binaryImage(4321, 4320, "png")), PREVIEW_PICTURE_SIZE))
  }

  @Test
  fun testReceivedFileInAnotherFormatIsUnsupported() = runBlocking {
    assertEquals(PictureResult.Unsupported, getLoadedImage(receivedFile(fixtureFile("test.pdf").readBytes()), PREVIEW_PICTURE_SIZE))
  }

  @Test
  fun testImageOfAFileThatIsNotLoadedIsNotOpened() = runBlocking {
    assertNull(getLoadedImage(CIFile.getSample(fileName = "missing-${UUID.randomUUID()}", filePath = "missing-${UUID.randomUUID()}"), PREVIEW_PICTURE_SIZE))
    assertEquals(listOf(), core.opened.toList())
  }

  @Test
  fun testReceivedImagesLoadedTogetherAreAllLoaded() = runBlocking {
    val files = listOf("test.jpg", "logo-large-rgba.png", "webp/lossless-alpha.webp", "webp/animated.webp").map { receivedFile(fixtureFile(it).readBytes()) }
    assertEquals(listOf(1024, 1024, 1000, 160), files.map { async(Dispatchers.IO) { loadedWidth(it) } }.awaitAll())
  }

  @Test
  fun testReceivedImageIsNotDecodedForCancelledLoad() = runBlocking {
    val file = receivedFile(fixtureFile("test.jpg").readBytes())
    var loaded = false
    launch {
      cancel()
      getLoadedImage(file, PREVIEW_PICTURE_SIZE)
      loaded = true
    }.join()
    assertFalse(loaded)
    assertEquals(listOf(), core.opened.toList())
    assertEquals(1024, loadedWidth(file))
  }

  @Test
  fun testReceivedImageLoadedTogetherIsDecodedOnce() = runBlocking {
    val file = receivedFile(fixtureFile("test.jpg").readBytes())
    val images = (1..8).map { async(Dispatchers.IO) { loaded(file)?.decoded?.bitmap } }.awaitAll()
    assertTrue(images.all { it != null && it === images[0] })
    assertEquals(1, core.opened.size)
  }

  @Test
  fun testPictureDecodedSlowlyDoesNotDelayOtherPictures() = runBlocking {
    val slow = receivedFile(fixtureFile("test.jpg").readBytes())
    val release = core.hold(chatFileSource(slow))
    val slowLoad = async(Dispatchers.IO) { loadedWidth(slow) }
    awaitOpened(1)
    assertEquals(1000, withTimeout(10_000) { loadedWidth(receivedFile(fixtureFile("webp/lossless-alpha.webp").readBytes())) })
    release.countDown()
    assertEquals(1024, slowLoad.await())
  }

  @Test
  fun testAtMostFourPicturesAreDecodedAtOnce() = runBlocking {
    val files = List(5) { receivedFile(fixtureFile("test.jpg").readBytes()) }
    val releases = files.map { core.hold(chatFileSource(it)) }
    val loads = files.map { async(Dispatchers.IO) { loadedWidth(it) } }
    awaitOpened(4)
    delay(300)
    assertEquals(4, core.opened.size)
    releases.forEach { it.countDown() }
    assertEquals(List(5) { 1024 }, loads.awaitAll())
  }

  @Test
  fun testReceivedImageThatCannotBeDecodedIsNotDecodedAgain() = runBlocking {
    val file = receivedFile(fixtureFile("test.pdf").readBytes())
    assertEquals(PictureResult.Unsupported, getLoadedImage(file, PREVIEW_PICTURE_SIZE))
    assertEquals(PictureResult.Unsupported, getLoadedImage(file, PREVIEW_PICTURE_SIZE))
    assertEquals(1, core.opened.size)
  }

  @Test
  fun testReceivedFileReplacedUnderItsNameIsDecodedAgain() = runBlocking {
    val file = receivedFile(fixtureFile("test.jpg").readBytes())
    assertEquals(576, loaded(file)?.decoded?.bitmap?.height)
    val name = assertNotNull(file.fileSource).filePath
    val logo = fixtureFile("logo-large-rgba.png").readBytes()
    File(appFilesDir, name).writeBytes(logo)
    assertEquals(293, loaded(CIFile.getSample(fileName = name, fileSize = logo.size.toLong(), filePath = name))?.decoded?.bitmap?.height)
  }

  @Test
  fun testReceivedImageWhoseFrameFailsInTheAppIsDecodedAgain() = runBlocking {
    val file = receivedFile(fixtureFile("test.jpg").readBytes())
    core.throwOnNextFrame(OutOfMemoryError("frame bitmap"))
    assertEquals(PictureResult.Refused, getLoadedImage(file, PREVIEW_PICTURE_SIZE))
    assertEquals(1024, loadedWidth(file))
    assertEquals(2, core.opened.size)
  }

  @Test
  fun testPictureRefusedByADecodeAcrossASystemSleepIsDecodedAgain() = runBlocking {
    val key = PictureKey(PictureSource.DataUri(pngDataUri(encodePng(3, 2))), PREVIEW_PICTURE_SIZE)
    core.refuseNextOpen(key)
    val release = core.hold(key.source)
    val loading = async(Dispatchers.IO) { loadPicture(key) }
    awaitOpened(1)
    systemAwoke()
    release.countDown()
    assertEquals(3, loading.await().bitmap?.width)
    assertEquals(listOf(key, key), core.opened.toList())
  }

  @Test
  fun testPictureRefusedBeforeTheWakeEventIsDecodedAgainAfterIt() {
    val key = PictureKey(PictureSource.DataUri(pngDataUri(encodePng(3, 4))), PREVIEW_PICTURE_SIZE)
    core.refuseNextOpen(key)
    assertEquals(PictureResult.Refused, loadPicture(key))
    systemAwoke()
    assertEquals(3, loadPicture(key).bitmap?.width)
    assertEquals(listOf(key, key), core.opened.toList())
  }

  @Test
  fun testPictureRefusedWithoutASystemSleepStaysRefused() {
    val key = PictureKey(PictureSource.DataUri(pngDataUri(encodePng(2, 3))), PREVIEW_PICTURE_SIZE)
    core.refuseNextOpen(key)
    assertEquals(PictureResult.Refused, loadPicture(key))
    assertEquals(PictureResult.Refused, loadPicture(key))
    assertEquals(listOf(key), core.opened.toList())
  }

  @Test
  fun testPickedImageIsOpenedAsAPickedFile() {
    val picked = fixtureFile("test.jpg").toURI()
    assertEquals(1280, assertNotNull(getBitmapFromUri(picked, withAlertOnException = false)).width)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(picked)), MAX_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedImageInAnotherFormatIsConvertedByThePlatform() = withTempDir { dir ->
    val picked = dir.resolve("picked.wbmp").toFile().apply { writeBytes(binaryImage(7, 5, "wbmp")) }
    assertEquals(7, assertNotNull(getBitmapFromUri(picked.toURI(), withAlertOnException = false)).width)
  }

  @Test
  fun testPickedCameraRawFileIsConvertedByThePlatformAtItsSize() {
    pickedImageConversion = { _, _ -> ImageBitmap(1952, 1104) }
    val picked = fixtureFile("raw/blackmagic.dng").toURI()
    assertEquals(1952, assertNotNull(getBitmapFromUri(picked, withAlertOnException = false)).width)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(picked)), MAX_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedImageThatIsRefusedIsNotConverted() = withTempDir { dir ->
    val picked = dir.resolve("picked.png").toFile().apply { writeBytes(encodePng(7, 5).copyOf(40)) }
    assertNull(getBitmapFromUri(picked.toURI(), withAlertOnException = false))
  }

  @Test
  fun testWallpaperFileIsOpenedAsAPickedFile() {
    val fileName = "wallpaper-test-${UUID.randomUUID()}.jpg"
    val wallpaper = File(getWallpaperFilePath(fileName)).apply { writeBytes(fixtureFile("test.jpg").readBytes()) }
    try {
      assertEquals(1280, assertNotNull(loadedWallpaper(fileName)).width)
      assertEquals(listOf(PictureKey(PictureSource.PickedFile(wallpaper), MAX_PICTURE_SIZE)), core.opened.toList())
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperFileIsDecodedByThePictureDecoder() {
    val fileName = "wallpaper-test-${UUID.randomUUID()}.jpg"
    File(getWallpaperFilePath(fileName)).writeBytes(fixtureFile("test.jpg").readBytes())
    try {
      whileDecoderIsBusy {
        assertNull(WallpaperType.Image(fileName, null, null).image)
      }
      assertEquals(1280, assertNotNull(loadedWallpaper(fileName)).width)
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperFileSavedUnderTheNameOfARemovedOneIsDecodedAgain() {
    val fileName = "wallpaper-test-${UUID.randomUUID()}.jpg"
    val wallpaper = File(getWallpaperFilePath(fileName)).apply { writeBytes(fixtureFile("test.jpg").readBytes()) }
    try {
      assertEquals(1280, assertNotNull(loadedWallpaper(fileName)).width)
      removeWallpaperFile(fileName)
      wallpaper.writeBytes(fixtureFile("logo-large-rgba.png").readBytes())
      assertEquals(1630, assertNotNull(loadedWallpaper(fileName)).width)
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperFileInAnotherFormatIsNotDrawn() {
    val fileName = "wallpaper-test-${UUID.randomUUID()}.jpg"
    File(getWallpaperFilePath(fileName)).writeBytes(binaryImage(7, 5, "wbmp"))
    try {
      assertNull(loadedWallpaper(fileName))
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperPickedInAFormatOfTheCoreIsSavedAsItsBytes() = assertPickedWallpaperIsSavedAsItsBytes(fixtureFile("test.jpg"))

  @Test
  fun testWallpaperPickedAsBmpIsSavedAsItsBytes() = withTempDir { dir ->
    assertPickedWallpaperIsSavedAsItsBytes(dir.resolve("picked.bmp").toFile().apply { writeBytes(encodeImage(7, 5, "bmp")) })
  }

  @Test
  fun testWallpaperPickedAsTiffIsSavedAsItsBytes() = withTempDir { dir ->
    assertPickedWallpaperIsSavedAsItsBytes(dir.resolve("picked.tiff").toFile().apply { writeBytes(encodeImage(7, 5, "tiff")) })
  }

  @Test
  fun testWallpaperPickedInAnotherFormatIsSavedAsAJpegOfItsPixels() = withTempDir { dir ->
    chatResizeImage = { buffer, _, _ -> Base64.getEncoder().encodeToString(ByteArray(buffer.remaining()).also { buffer.get(it) }) }
    val picked = dir.resolve("picked.wbmp").toFile().apply { writeBytes(binaryImage(7, 5, "wbmp")) }
    val fileName = assertNotNull(runBlocking { savePickedWallpaperFile(picked.toURI()) })
    try {
      assertTrue(ImageFileType.JPEG.matches(File(getWallpaperFilePath(fileName)).readBytes()))
      assertEquals(7, assertNotNull(loadedWallpaper(fileName)).width)
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperPickedAsCameraRawIsSavedAsAJpegOfThePlatformsConversion() {
    chatResizeImage = { buffer, _, _ -> Base64.getEncoder().encodeToString(ByteArray(buffer.remaining()).also { buffer.get(it) }) }
    pickedImageConversion = { _, _ -> ImageBitmap(1952, 1104) }
    val fileName = assertNotNull(runBlocking { savePickedWallpaperFile(fixtureFile("raw/blackmagic.dng").toURI()) })
    try {
      val saved = File(getWallpaperFilePath(fileName))
      assertTrue(ImageFileType.JPEG.matches(saved.readBytes()))
      assertEquals(1952, ImageIO.read(saved).width)
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testPickedWallpaperIsDecodedFromItsSavedCopyOffTheMainThread() {
    val openedOnMainThread = Collections.synchronizedList(mutableListOf<Boolean>())
    val open = chatImageOpen
    chatImageOpen = { source, maxSize, info -> openedOnMainThread += SwingUtilities.isEventDispatchThread(); open(source, maxSize, info) }
    val fileName = assertNotNull(runBlocking(Dispatchers.Main) { savePickedWallpaperFile(fixtureFile("test.jpg").toURI()) })
    try {
      assertEquals(listOf(false), openedOnMainThread.toList())
      assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(getWallpaperFilePath(fileName))), PREVIEW_PICTURE_SIZE)), core.opened.toList())
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  @Test
  fun testWallpaperThatCannotBeDecodedIsNotImported() {
    assertEquals(ThemeWallpaper(), ThemeWallpaper(image = "data:image/png;base64,AAAA").importFromString())
  }

  @Test
  fun testImportedWallpaperKeepsItsSize() {
    chatResizeImage = { buffer, _, _ -> Base64.getEncoder().encodeToString(ByteArray(buffer.remaining()).also { buffer.get(it) }) }
    val imported = ThemeWallpaper(image = pngDataUri(encodePng(1500, 1000))).importFromString()
    val fileName = assertNotNull(imported.imageFile)
    try {
      val saved = ImageIO.read(File(getWallpaperFilePath(fileName)))
      assertEquals(1500 to 1000, saved.width to saved.height)
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  private fun assertPickedWallpaperIsSavedAsItsBytes(picked: File) {
    val fileName = assertNotNull(runBlocking { savePickedWallpaperFile(picked.toURI()) })
    try {
      assertContentEquals(picked.readBytes(), File(getWallpaperFilePath(fileName)).readBytes())
      assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(getWallpaperFilePath(fileName))), PREVIEW_PICTURE_SIZE)), core.opened.toList())
    } finally {
      removeWallpaperFile(fileName)
    }
  }

  private fun loadedWallpaper(fileName: String): ImageBitmap? {
    WallpaperType.Image(fileName, null, null).image
    awaitDecodedPictures()
    return WallpaperType.Image(fileName, null, null).image
  }

  private suspend fun loaded(file: CIFile, size: IntSize = PREVIEW_PICTURE_SIZE): LoadedPicture? =
    when (val picture = getLoadedImage(file, size)) {
      is PictureResult.Opened -> picture.value
      else -> null
    }

  private suspend fun loadedWidth(file: CIFile): Int? = loaded(file)?.decoded?.bitmap?.width

  private suspend fun awaitOpened(count: Int) = withTimeout(10_000) {
    while (core.opened.size < count) delay(10)
  }

  private fun chatFileSource(file: CIFile): PictureSource =
    PictureSource.ChatFile(File(appFilesDir, assertNotNull(file.fileSource).filePath).absolutePath, null)

  private fun receivedFile(data: ByteArray): CIFile {
    val name = "received-image-test-${UUID.randomUUID()}"
    appFilesDir.mkdirs()
    receivedFiles += File(appFilesDir, name).also { it.writeBytes(data) }
    return CIFile.getSample(fileName = name, fileSize = data.size.toLong(), filePath = name)
  }

  private fun encodePng(width: Int, height: Int): ByteArray = encodeImage(width, height, "png")

  private fun binaryImage(width: Int, height: Int, format: String): ByteArray =
    ByteArrayOutputStream().use { out ->
      ImageIO.write(BufferedImage(width, height, BufferedImage.TYPE_BYTE_BINARY), format, out)
      out.toByteArray()
    }

  private fun encodeMarkedPng(width: Int, height: Int, mark: Int): ByteArray {
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB).also { it.setRGB(0, 0, mark) }
    return ByteArrayOutputStream().use { out ->
      ImageIO.write(image, "png", out)
      out.toByteArray()
    }
  }

  private fun encodeImage(width: Int, height: Int, format: String): ByteArray {
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    return ByteArrayOutputStream().use { out ->
      ImageIO.write(image, format, out)
      out.toByteArray()
    }
  }
}
