package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.ImageFileType
import chat.simplex.common.platform.MAX_PICTURE_SIZE
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureKey
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.chatResizeImageFileUri
import chat.simplex.common.platform.chatResizeImageUri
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
import java.awt.Color
import java.awt.datatransfer.DataFlavor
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

  @AfterTest
  fun tearDown() {
    chatResizeImageUri = resizeImageUri
    chatResizeImageFileUri = resizeImageFileUri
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
  fun testPickedAnimationIsSentAsItsFileWithThePreviewOfTheCore() = withFakeCoreImages { core ->
    val webp = File("../../../tests/fixtures/webp/animated.webp").canonicalFile
    val recorded = Json.parseToJsonElement(fixtureText("images/resize-file-uri")).jsonObject.getValue("webp/animated.webp").jsonPrimitive.content
    core.animate(PictureSource.PickedFile(webp.toURI()), listOf(FakeFrame(Color.GREEN, 20), FakeFrame(Color.YELLOW, 20)))
    val requests = mutableListOf<Pair<String, Int>>()
    chatResizeImageFileUri = { path, maxSize -> requests += path to maxSize; recorded }
    val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(webp.toURI()))
    assertEquals(listOf(webp.path to 14000), requests)
    assertEquals(listOf(recorded), picked.images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(webp.toURI())), picked.content)
    assertEquals(listOf(PictureKey(PictureSource.PickedFile(webp.toURI()), PREVIEW_PICTURE_SIZE)), core.opened.toList())
  }

  @Test
  fun testPickedAnimationWithoutAPreviewOfTheCoreHasThePreviewOfItsFirstFrame() = withFakeCoreImages { core ->
    withTempDir { dir ->
      val gif = dir.fileUri("image.gif", encoded("gif"))
      core.animate(PictureSource.PickedFile(gif), listOf(FakeFrame(Color.GREEN, 20), FakeFrame(Color.YELLOW, 20)))
      val bitmapRequests = mutableListOf<Int>()
      chatResizeImageFileUri = { _, _ -> "" }
      chatResizeImageUri = { _, maxSize -> bitmapRequests += maxSize; "frame preview" }
      val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(gif))
      assertEquals(listOf(14000), bitmapRequests)
      assertEquals(listOf("frame preview"), picked.images)
      assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(gif)), picked.content)
      assertEquals(listOf(PictureKey(PictureSource.PickedFile(gif), PREVIEW_PICTURE_SIZE), PictureKey(PictureSource.PickedFile(gif), MAX_PICTURE_SIZE)), core.opened.toList())
    }
  }

  @Test
  fun testPickedGifOfOneFrameIsSentAsAnImage() = withFakeCoreImages { core ->
    withTempDir { dir ->
      val gif = dir.fileUri("image.gif", encoded("gif"))
      chatResizeImageFileUri = { _, maxSize -> "file preview $maxSize" }
      val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(gif))
      assertEquals(listOf("file preview 14000"), picked.images)
      assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(gif)), picked.content)
      assertEquals(listOf(PictureKey(PictureSource.PickedFile(gif), PREVIEW_PICTURE_SIZE)), core.opened.toList())
    }
  }

  @Test
  fun testPickedJpegAndPngAreSentAsImagesWithoutReadingTheirFrameCount() = withFakeCoreImages { core ->
    withTempDir { dir ->
      val jpeg = dir.fileUri("image.jpg", encoded("jpg"))
      val png = dir.fileUri("image.png", encoded("png"))
      chatResizeImageFileUri = { path, maxSize -> "file preview ${File(path).name} $maxSize" }
      val picked = assertIs<ComposePreview.MediaPreview>(pickedMedia(jpeg, png))
      assertEquals(listOf("file preview image.jpg 14000", "file preview image.png 14000"), picked.images)
      assertEquals(listOf<UploadContent>(UploadContent.SimpleImage(jpeg), UploadContent.SimpleImage(png)), picked.content)
      assertEquals(listOf(), core.opened.toList())
    }
  }

  @Test
  fun testPickedFileWithTheTwoBytesOfTheJpegSignatureIsSentAsAnImageWithoutReadingItsFrameCount() = withFakeCoreImages { core ->
    withTempDir { dir ->
      val jpeg = dir.fileUri("image.jpg", byteArrayOf(0xFF.toByte(), 0xD8.toByte(), 0, 0, 0, 0, 0, 0))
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
    val file = assertNotNull(transferredPictureFile(transferable(DataFlavor("image/png; class=java.io.InputStream") to { ByteArrayInputStream(png) })))
    assertTrue(file.name.endsWith(".png"))
    assertContentEquals(png, file.readBytes())
    file.delete()
  }

  @Test
  fun testTransferredPictureWithItsBytesIsNotDecodedByThePlatform() {
    val jpeg = encoded("jpg")
    val offered = transferable(DataFlavor.imageFlavor to { error("decoded by the platform") }, DataFlavor("image/jpeg; class=java.io.InputStream") to { ByteArrayInputStream(jpeg) })
    val file = assertNotNull(transferredPictureFile(offered))
    assertTrue(file.name.endsWith(".jpg"))
    assertContentEquals(jpeg, file.readBytes())
    file.delete()
  }

  @Test
  fun testTransferredPictureWithoutItsBytesIsTakenAsAPngOfItsPixels() {
    val image = BufferedImage(3, 2, BufferedImage.TYPE_INT_RGB).apply { setRGB(2, 1, Color.RED.rgb) }
    val file = assertNotNull(transferredPictureFile(transferable(DataFlavor.imageFlavor to { image })))
    assertTrue(file.name.endsWith(".png"))
    assertTrue(ImageFileType.PNG.matches(file.readBytes()))
    val written = ImageIO.read(file)
    assertEquals(3 to 2, written.width to written.height)
    assertEquals(Color.RED.rgb, written.getRGB(2, 1))
    file.delete()
  }

  @Test
  fun testTransferredTextIsNotTakenAsAPicture() {
    assertNull(transferredPictureFile(transferable(DataFlavor.stringFlavor to { "text" })))
  }

  private fun transferable(vararg offered: Pair<DataFlavor, () -> Any>): Transferable = object : Transferable {
    override fun getTransferDataFlavors(): Array<DataFlavor> = offered.map { it.first }.toTypedArray()
    override fun isDataFlavorSupported(other: DataFlavor): Boolean = offered.any { it.first == other }
    override fun getTransferData(other: DataFlavor): Any = offered.first { it.first == other }.second()
  }

  private fun pickedMedia(vararg uris: URI): ComposePreview {
    val composeState = mutableStateOf(ComposeState(useLinkPreviews = false))
    runBlocking { composeState.processPickedMedia(uris.toList(), null) }
    return composeState.value.preview
  }

  private fun Path.fileUri(name: String, bytes: ByteArray): URI = resolve(name).toFile().apply { writeBytes(bytes) }.toURI()

  private fun encoded(format: String): ByteArray {
    val out = ByteArrayOutputStream()
    ImageIO.write(BufferedImage(2, 2, BufferedImage.TYPE_INT_RGB), format, out)
    return out.toByteArray()
  }

  private val webpHeader = listOf(0x52, 0x49, 0x46, 0x46, 0x36, 0xC8, 0x00, 0x00, 0x57, 0x45, 0x42, 0x50, 0x56, 0x50, 0x38, 0x58).map { it.toByte() }.toByteArray()
}
