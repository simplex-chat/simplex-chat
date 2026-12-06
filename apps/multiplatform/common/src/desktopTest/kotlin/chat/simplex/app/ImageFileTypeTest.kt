package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.ImageFileType
import chat.simplex.common.platform.MAX_PICTURE_SIZE
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureKey
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.chatImageBmpHeader
import chat.simplex.common.platform.chatResizeImageFileUri
import chat.simplex.common.platform.chatResizeImageUri
import chat.simplex.common.platform.clipboardPictureFile
import chat.simplex.common.platform.isImage
import chat.simplex.common.platform.mapPictureFormatsToBytes
import chat.simplex.common.platform.transferredPictureFile
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.processPickedMedia
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.UploadContent
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import org.junit.AssumptionViolatedException
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.SystemFlavorMap
import java.awt.datatransfer.Transferable
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.ByteArrayOutputStream
import java.io.File
import java.net.URI
import java.nio.file.Path
import javax.imageio.ImageIO
import kotlin.test.AfterTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertIs
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertTrue

class ImageFileTypeTest {
  private val resizeImageUri = chatResizeImageUri
  private val resizeImageFileUri = chatResizeImageFileUri
  private val imageBmpHeader = chatImageBmpHeader

  @AfterTest
  fun tearDown() {
    chatResizeImageUri = resizeImageUri
    chatResizeImageFileUri = resizeImageFileUri
    chatImageBmpHeader = imageBmpHeader
    AlertManager.shared.hideAllAlerts()
  }

  @Test
  fun testJpegImagesLoad() {
    assertTrue(ImageFileType.JPEG.matches(encoded("jpg")))
  }

  @Test
  fun testPngImagesLoad() {
    assertTrue(ImageFileType.PNG.matches(encoded("png")))
  }

  @Test
  fun testGifImagesLoad() {
    assertTrue(ImageFileType.GIF.matches(encoded("gif")))
  }

  @Test
  fun testWebpImagesLoad() {
    assertTrue(ImageFileType.WEBP.matches(webpHeader))
  }

  @Test
  fun testTiffImagesLoad() {
    assertTrue(ImageFileType.TIFF.matches(encoded("tiff")))
    assertTrue(ImageFileType.TIFF.matches(littleEndianTiffHeader))
  }

  @Test
  fun testBmpFilesAreAttachedAsImages() {
    assertTrue(isImage(File("picked.bmp").absoluteFile.toURI()))
  }

  @Test
  fun testTiffFilesAreAttachedAsImages() {
    assertTrue(isImage(File("picked.tif").absoluteFile.toURI()))
    assertTrue(isImage(File("picked.tiff").absoluteFile.toURI()))
  }

  @Test
  fun testPickedAnimationIsSentAsItsFileWithThePreviewOfTheCore() = withFakeCoreImages { core ->
    val webp = fixtureFile("webp/animated.webp")
    val recorded = recordedPreview("webp/animated.webp")
    val requests = mutableListOf<Pair<String, Int>>()
    chatResizeImageFileUri = { path, maxSize -> requests += path to maxSize; recorded }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(webp.toURI()))
    assertEquals(listOf(webp.path to 14000), requests)
    assertEquals(listOf(recorded), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(webp.toURI())), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(webp), PREVIEW_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedAnimationWithoutAPreviewOfTheCoreHasThePreviewOfItsFirstFrame() = withFakeCoreImages { core ->
    val webp = fixtureFile("webp/animated.webp").toURI()
    val bitmapRequests = mutableListOf<Int>()
    chatResizeImageFileUri = { _, _ -> "" }
    chatResizeImageUri = { _, maxSize -> bitmapRequests += maxSize; "frame preview" }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(webp))
    assertEquals(listOf(14000), bitmapRequests)
    assertEquals(listOf("frame preview"), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(webp)), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(webp)), PREVIEW_PICTURE_SIZE), PictureKey(PictureSource.PickedFile(File(webp)), MAX_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedAnimationOutsideTheBoundsOfAnimationsIsSentAsItsFile() = withFakeCoreImages { core ->
    val webp = fixtureFile("webp/animated-4097x128.webp").toURI()
    chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(webp))
    assertEquals(listOf("file preview 14000"), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(webp)), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(webp)), PREVIEW_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedAnimationBeyondTheLimitsOfPicturesFromOthersIsSentAsAFileAttachment() = withFakeCoreImages { core ->
    val gif = fixtureFile("gif/animated-4320x4321.gif").toURI()
    chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(gif))
    assertEquals(listOf("file preview 14000"), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.File(gif)), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(gif)), PREVIEW_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedWebpOfOneFrameIsSentAsAnImage() = withFakeCoreImages { core ->
    chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
    assertSentAsImage(core, fixtureFile("webp/lossless-alpha.webp").toURI(), "file preview 14000")
  }

  @Test
  fun testPickedDeflateTiffIsSentAsAnImageWithThePreviewOfTheCore() = withFakeCoreImages { core ->
    val preview = recordedPreview("tiff/deflate.tiff")
    chatResizeImageFileUri = { _, _ -> preview }
    assertSentAsImage(core, fixtureFile("tiff/deflate.tiff").toURI(), preview)
  }

  @Test
  fun testPickedJpegAndPngAreSentAsImagesWithoutReadingTheirFrameCount() = withFakeCoreImages { core ->
    val jpeg = fixtureFile("test.jpg").toURI()
    val png = fixtureFile("logo-large-rgba.png").toURI()
    chatResizeImageFileUri = { path, maxSize -> "file preview ${File(path).name} $maxSize" }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(jpeg, png))
    assertEquals(listOf("file preview test.jpg 14000", "file preview logo-large-rgba.png 14000"), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(jpeg), UploadContent.SimpleImage(png)), picked.content)
    assertEquals(listOf(), core.opened.toList())
  }

  @Test
  fun testPickedFileWithTheTwoBytesOfTheJpegSignatureIsSentAsAnImageWithoutReadingItsFrameCount() = withFakeCoreImages { core ->
    withTempDir { dir ->
      val jpeg = dir.fileUri("image.jpg", byteArrayOf(0xFF.toByte(), 0xD8.toByte()) + ByteArray(10))
      chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
      val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(jpeg))
      assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(jpeg)), picked.content)
      assertEquals(listOf(), core.opened.toList())
    }
  }

  @Test
  fun testPickedPictureThatIsRefusedIsNotAdded() = withFakeCoreImages {
    withTempDir { dir ->
      val png = dir.fileUri("image.png", encoded("png").copyOf(40))
      chatResizeImageFileUri = { _, _ -> "" }
      assertEquals(ComposePreview.NoPreview, pickedMedia(png))
    }
  }

  @Test
  fun testTransferredPictureIsTakenAsItsBytes() {
    val png = encoded("png")
    assertTakenAsFile(transferable(DataFlavor("image/png; class=java.io.InputStream") to { ByteArrayInputStream(png) }), "png", png)
  }

  @Test
  fun testTransferredPictureWithItsBytesIsNotDecodedByThePlatform() {
    val jpeg = encoded("jpg")
    val offered = transferable(DataFlavor.imageFlavor to { error("decoded by the platform") }, DataFlavor("image/jpeg; class=java.io.InputStream") to { ByteArrayInputStream(jpeg) })
    assertTakenAsFile(offered, "jpg", jpeg)
  }

  @Test
  fun testTransferredBmpIsTakenAsItsBytes() {
    val bmp = encoded("bmp")
    assertTakenAsFile(transferable(DataFlavor("image/bmp; class=java.io.InputStream") to { ByteArrayInputStream(bmp) }), "bmp", bmp)
  }

  @Test
  fun testPngOfTheWindowsOrMacosClipboardIsTakenAsItsBytes() {
    val png = encoded("png")
    assertTakenAsFile(offeredAs("PNG", png), "png", png)
  }

  @Test
  fun testJpegOfTheWindowsOrMacosClipboardIsTakenAsItsBytes() {
    val jpeg = encoded("jpg")
    assertTakenAsFile(offeredAs("JFIF", jpeg), "jpg", jpeg)
  }

  @Test
  fun testWindowsBitmapIsTakenAsABmpFileWithTheHeaderOfTheCore() {
    val bmp = encoded("bmp")
    val dib = bmp.copyOfRange(14, bmp.size)
    val headerRequests = mutableListOf<ByteArray>()
    chatImageBmpHeader = { headerRequests += it; bmp.copyOf(14) }
    assertTakenAsFile(offeredAs("DIB", jdkWindowsBitmap(dib, paletteEntries = 2)), "bmp", bmp)
    assertContentEquals(dib, headerRequests.single())
  }

  @Test
  fun testPastedWindowsBitmapIsSentAsAnImage() = withFakeCoreImages { core ->
    val bmp = encoded("bmp")
    chatImageBmpHeader = { bmp.copyOf(14) }
    chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
    assertPastedAsImage(core, offeredAs("DIB", jdkWindowsBitmap(bmp.copyOfRange(14, bmp.size))), "file preview 14000")
  }

  @Test
  fun testTiffOfTheWindowsOrMacosClipboardIsTakenAsItsBytes() {
    val tiff = fixtureFile("test.tiff").readBytes()
    assertTakenAsFile(offeredAs("TIFF", tiff), "tiff", tiff)
  }

  @Test
  fun testTiffOnTheMacosPasteboardIsTakenAsItsBytes() {
    val copied = System.getenv("MACOS_PASTEBOARD_TIFF") ?: throw AssumptionViolatedException("no TIFF picture on the macOS pasteboard")
    assertPictureFile(clipboardPictureFile(), "tiff", File(copied).readBytes())
  }

  @Test
  fun testPastedTiffIsSentAsAnImage() = withFakeCoreImages { core ->
    chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
    assertPastedAsImage(core, offeredAs("TIFF", fixtureFile("test.tiff").readBytes()), "file preview 14000")
  }

  @Test
  fun testPastedDeflateTiffIsSentAsAnImageWithThePreviewOfTheCore() = withFakeCoreImages { core ->
    val preview = recordedPreview("tiff/deflate.tiff")
    chatResizeImageFileUri = { _, _ -> preview }
    assertPastedAsImage(core, offeredAs("TIFF", fixtureFile("tiff/deflate.tiff").readBytes()), preview)
  }

  @Test
  fun testDroppedTiffIsTakenAsItsBytesWithoutAMappingMadeBefore() {
    val tiff = fixtureFile("test.tiff").readBytes()
    (SystemFlavorMap.getDefaultFlavorMap() as SystemFlavorMap).setFlavorsForNative("TIFF", arrayOf())
    assertTakenAsFile(droppedAs("TIFF", tiff), "tiff", tiff)
  }

  @Test
  fun testTransferredPictureWithoutItsBytesIsNotTaken() {
    assertNull(transferredPictureFile { transferable(DataFlavor.imageFlavor to { BufferedImage(3, 2, BufferedImage.TYPE_INT_RGB) }) })
  }

  @Test
  fun testTransferredTextIsNotTakenAsAPicture() {
    assertNull(transferredPictureFile { transferable(DataFlavor.stringFlavor to { "text" }) })
  }

  private fun assertTakenAsFile(offered: Transferable, ext: String, bytes: ByteArray) =
    assertPictureFile(transferredPictureFile { offered }, ext, bytes)

  private fun assertPictureFile(picture: File?, ext: String, bytes: ByteArray) {
    val file = assertNotNull(picture)
    try {
      assertTrue(file.name.endsWith(".$ext"))
      assertContentEquals(bytes, file.readBytes())
    } finally {
      file.delete()
    }
  }

  private fun assertPastedAsImage(core: FakeCoreImages, offered: Transferable, preview: String) {
    val file = assertNotNull(transferredPictureFile { offered })
    try {
      assertSentAsImage(core, file.toURI(), preview)
    } finally {
      file.delete()
    }
  }

  private fun assertSentAsImage(core: FakeCoreImages, uri: URI, preview: String) {
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(uri))
    assertEquals(listOf(preview), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(uri)), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(File(uri)), PREVIEW_PICTURE_SIZE)), core.opened.toList())
  }

  private fun transferable(vararg offered: Pair<DataFlavor, () -> Any>): Transferable = object : Transferable {
    override fun getTransferDataFlavors(): Array<DataFlavor> = offered.map { it.first }.toTypedArray()
    override fun isDataFlavorSupported(other: DataFlavor): Boolean = offered.any { it.first == other }
    override fun getTransferData(other: DataFlavor): Any = offered.first { it.first == other }.second()
  }

  private fun offeredAs(native: String, bytes: ByteArray): Transferable {
    mapPictureFormatsToBytes()
    val flavors = (SystemFlavorMap.getDefaultFlavorMap() as SystemFlavorMap).getFlavorsForNative(native)
    return transferable(*flavors.map { flavor -> flavor to { if (flavor.isRepresentationClassInputStream) ByteArrayInputStream(bytes) else error("decoded by the platform") } }.toTypedArray())
  }

  private fun droppedAs(native: String, bytes: ByteArray): Transferable = object : Transferable {
    private val flavors: List<DataFlavor> get() = (SystemFlavorMap.getDefaultFlavorMap() as SystemFlavorMap).getFlavorsForNative(native)
    override fun getTransferDataFlavors(): Array<DataFlavor> = flavors.toTypedArray()
    override fun isDataFlavorSupported(other: DataFlavor): Boolean = other in flavors
    override fun getTransferData(other: DataFlavor): Any = if (other.isRepresentationClassInputStream) ByteArrayInputStream(bytes) else error("decoded by the platform")
  }

  private fun jdkWindowsBitmap(dib: ByteArray, paletteEntries: Int = 0): ByteArray =
    byteArrayOf(0x00, 0x03, paletteEntries.toByte(), 0x00) + ByteArray(4 + 4 * paletteEntries) + dib

  private fun pickedMedia(vararg uris: URI): ComposePreview {
    val composeState = mutableStateOf(ComposeState(useLinkPreviews = false))
    runBlocking { composeState.processPickedMedia(uris.toList(), null) }
    return composeState.value.preview
  }

  private fun recordedPreview(file: String): String =
    Json.parseToJsonElement(fixtureText("images/resize-file-uri")).jsonObject.getValue(file).jsonPrimitive.content

  private fun Path.fileUri(name: String, bytes: ByteArray): URI = resolve(name).toFile().apply { writeBytes(bytes) }.toURI()

  private fun encoded(format: String): ByteArray {
    val out = ByteArrayOutputStream()
    ImageIO.write(BufferedImage(2, 2, BufferedImage.TYPE_INT_RGB), format, out)
    return out.toByteArray()
  }

  private val webpHeader = listOf(0x52, 0x49, 0x46, 0x46, 0x36, 0xC8, 0x00, 0x00, 0x57, 0x45, 0x42, 0x50, 0x56, 0x50, 0x38, 0x58).map { it.toByte() }.toByteArray()

  private val littleEndianTiffHeader = byteArrayOf(0x49, 0x49, 0x2A, 0x00, 0x08, 0x00, 0x00, 0x00)
}
