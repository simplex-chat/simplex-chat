package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.platform.DIB_EXTENSION
import chat.simplex.common.platform.chatPrepareImage
import chat.simplex.common.platform.getWallpaperFilePath
import chat.simplex.common.platform.mapPictureFormatsToBytes
import chat.simplex.common.platform.offersPicture
import chat.simplex.common.platform.offersPictureWithoutText
import chat.simplex.common.platform.toFile
import chat.simplex.common.platform.transferredPictureFile
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.processPickedMedia
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.UploadContent
import chat.simplex.common.views.helpers.profileImageFromUri
import chat.simplex.common.views.helpers.removeWallpaperFile
import chat.simplex.common.views.helpers.savePickedWallpaper
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.SystemFlavorMap
import java.awt.datatransfer.Transferable
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.File
import java.util.Base64
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertSame
import kotlin.test.assertTrue

class PickedPicturesTest {
  private val prepare = chatPrepareImage
  private val options = mutableListOf<String>()
  private val png = byteArrayOf(0x89.toByte(), 0x50, 0x4E, 0x47)
  private val preview = "data:image/png;base64,AA=="
  private var prepared = """{"type": "prepared", "picture": "${Base64.getEncoder().encodeToString(png)}", "preview": "$preview"}"""

  @BeforeTest
  fun fakeCore() {
    chatPrepareImage = { _, _, o -> options += o; prepared }
  }

  @AfterTest
  fun restoreCore() {
    chatPrepareImage = prepare
  }

  @Test
  fun aPickedPictureIsSentAsThePictureAndPreviewThatTheCorePrepared() = withPicked { picked ->
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertContentEquals(png, (content.single() as UploadContent.PreparedImage).uri.toFile().readBytes())
    assertEquals(
      Json.parseToJsonElement("""{"picked": true, "square": false, "picture": {"maxSize": 261120, "format": "auto"}, "previewMaxSize": 14000}"""),
      Json.parseToJsonElement(options.single())
    )
  }

  @Test
  fun aPickedTiffOrBitmapIsSentAsThePictureThatTheCorePrepared() = withTempDir { dir ->
    for (name in listOf("picked.tif", "picked.tiff", "picked.bmp")) {
      val (images, content) = pickMedia(File(dir.toFile(), name).apply { writeBytes(png) })
      assertEquals(listOf(preview), images)
      assertContentEquals(png, (content.single() as UploadContent.PreparedImage).uri.toFile().readBytes())
    }
  }

  @Test
  fun aPickedAnimationIsSentAsItsFile() = withPicked { picked ->
    prepared = """{"type": "animation", "preview": "$preview"}"""
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(picked.toURI())), content)
  }

  @Test
  fun aPickedAnimationBeyondTheLimitsOfPicturesFromOthersIsSentAsAFileAttachment() = withPicked { picked ->
    prepared = """{"type": "animationBeyondOthers", "preview": "$preview"}"""
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertEquals(listOf<UploadContent>(UploadContent.File(picked.toURI())), content)
  }

  @OptIn(ExperimentalTestApi::class)
  @Test
  fun aPickedPictureInAnUnknownFormatShowsTheFormatAlertAndARefusedOneTheDecodingAlert() = withPicked { picked ->
    runComposeUiTest {
      setContent { AlertManager.shared.showInView() }
      for ((result, alert) in listOf(
        """{"type": "unknownFormat"}""" to listOf("This picture format can't be added", "Save the picture as a file and attach it."),
        """{"type": "refused", "refusal": "invalid sandbox output"}""" to listOf("Decoding error", "The image cannot be decoded. Please, try a different image or contact developers.")
      )) {
        prepared = result
        AlertManager.shared.hideAllAlerts()
        val state = mutableStateOf(ComposeState(useLinkPreviews = false))
        runBlocking { state.processPickedMedia(listOf(picked.toURI()), null) }
        assertSame(ComposePreview.NoPreview, state.value.preview)
        alert.forEach { onNodeWithText(it).assertExists() }
      }
      AlertManager.shared.hideAllAlerts()
    }
  }

  @Test
  fun aProfilePictureIsTheSquarePreviewThatTheCorePrepared() = withPicked { picked ->
    assertEquals(preview, profileImageFromUri(picked.toURI()))
    assertEquals(Json.parseToJsonElement("""{"picked": true, "square": true, "previewMaxSize": 12500}"""), Json.parseToJsonElement(options.single()))
  }

  @OptIn(ExperimentalTestApi::class)
  @Test
  fun aProfilePictureOrWallpaperInAnUnknownFormatCannotBeUsedAndARefusedOneShowsTheDecodingAlert() = withPicked { picked ->
    runComposeUiTest {
      setContent { AlertManager.shared.showInView() }
      for ((result, alert) in listOf(
        """{"type": "unknownFormat"}""" to listOf("This picture format can't be used", "Choose a picture in another format."),
        """{"type": "refused", "refusal": "invalid sandbox output"}""" to listOf("Decoding error", "The image cannot be decoded. Please, try a different image or contact developers.")
      )) {
        prepared = result
        AlertManager.shared.hideAllAlerts()
        assertNull(profileImageFromUri(picked.toURI()))
        alert.forEach { onNodeWithText(it).assertExists() }
        AlertManager.shared.hideAllAlerts()
        assertNull(runBlocking { savePickedWallpaper(picked.toURI()) })
        alert.forEach { onNodeWithText(it).assertExists() }
      }
      AlertManager.shared.hideAllAlerts()
    }
  }

  @Test
  fun aPickedWallpaperIsStoredAsThePictureThatTheCorePreparedAndAnAnimationAsItsFile() = withPicked { picked ->
    val picture = assertNotNull(runBlocking { savePickedWallpaper(picked.toURI()) })
    prepared = """{"type": "animation", "preview": "$preview"}"""
    val animation = assertNotNull(runBlocking { savePickedWallpaper(picked.toURI()) })
    try {
      assertTrue(picture.endsWith(".png"))
      assertContentEquals(png, File(getWallpaperFilePath(picture)).readBytes())
      assertContentEquals(picked.readBytes(), File(getWallpaperFilePath(animation)).readBytes())
      assertEquals(
        List(2) { Json.parseToJsonElement("""{"picked": true, "square": false, "picture": {"maxSize": 5000000, "format": "auto"}, "previewMaxSize": 14000}""") },
        options.map { Json.parseToJsonElement(it) }
      )
    } finally {
      removeWallpaperFile(picture)
      removeWallpaperFile(animation)
    }
  }

  @Test
  fun aPastedOrDroppedWindowsBitmapIsPreparedAsADib() = withTempDir { dir ->
    val dib = File(dir.toFile(), "image.dib").apply { writeBytes(png) }
    val (images, content) = pickMedia(dib, transferred = true)
    assertEquals(listOf(preview), images)
    assertContentEquals(png, (content.single() as UploadContent.PreparedImage).uri.toFile().readBytes())
    assertEquals(
      Json.parseToJsonElement("""{"picked": true, "square": false, "picture": {"maxSize": 261120, "format": "auto"}, "previewMaxSize": 14000, "dib": true}"""),
      Json.parseToJsonElement(options.single())
    )
  }

  @Test
  fun aPastedOrDroppedPictureInAnotherFormatIsPreparedAsItsBytes() = withTempDir { dir ->
    val tiff = File(dir.toFile(), "image.tiff").apply { writeBytes(png) }
    assertEquals(listOf(preview), pickMedia(tiff, transferred = true).first)
    assertEquals(
      Json.parseToJsonElement("""{"picked": true, "square": false, "picture": {"maxSize": 261120, "format": "auto"}, "previewMaxSize": 14000}"""),
      Json.parseToJsonElement(options.single())
    )
  }

  @Test
  fun aBitmapOfTheClipboardIsTakenAsItsBytes() {
    val bmp = byteArrayOf(0x42, 0x4D, 1, 2, 3)
    val file = assertNotNull(transferredPictureFile(transferable(DataFlavor("image/bmp; class=java.io.InputStream") to { ByteArrayInputStream(bmp) })))
    assertTrue(file.name.endsWith(".bmp"))
    assertContentEquals(bmp, file.readBytes())
    file.delete()
  }

  @Test
  fun aPngOrJpegOfTheWindowsOrMacosClipboardIsTakenAsItsBytes() {
    for ((native, ext) in listOf("PNG" to "png", "JFIF" to "jpg")) {
      val file = assertNotNull(transferredPictureFile(offeredAs(native, png)))
      assertTrue(file.name.endsWith(".$ext"))
      assertContentEquals(png, file.readBytes())
      file.delete()
    }
  }

  @Test
  fun aWindowsBitmapIsTakenAsItsDibWithoutThePaletteOfTheJdk() {
    val dib = byteArrayOf(40, 0, 0, 0, 1, 2, 3)
    val paletteEntries = 2
    val jdkBitmap = byteArrayOf(0x00, 0x03, paletteEntries.toByte(), 0x00) + ByteArray(4 + 4 * paletteEntries) + dib
    val file = assertNotNull(transferredPictureFile(offeredAs("DIB", jdkBitmap)))
    assertTrue(file.name.endsWith(".$DIB_EXTENSION"))
    assertContentEquals(dib, file.readBytes())
    file.delete()
  }

  @Test
  fun aPictureOfferedOnlyAsPixelsOrTextIsNotTaken() {
    assertNull(transferredPictureFile(transferable(DataFlavor.imageFlavor to { BufferedImage(3, 2, BufferedImage.TYPE_INT_RGB) })))
    assertNull(transferredPictureFile(transferable(DataFlavor.stringFlavor to { "text" })))
  }

  @Test
  fun aPictureThatIsNotTakenIsToldApartFromText() {
    val icon = transferable(DataFlavor("image/x-icon; class=java.io.InputStream") to { ByteArrayInputStream(ByteArray(4)) })
    assertNull(transferredPictureFile(icon))
    assertTrue(offersPicture(icon))
    assertTrue(offersPicture(transferable(DataFlavor.imageFlavor to { BufferedImage(3, 2, BufferedImage.TYPE_INT_RGB) })))
    assertFalse(offersPicture(transferable(DataFlavor.stringFlavor to { "text" })))
    assertFalse(offersPicture(null))
  }

  @Test
  fun textBesideAPictureThatIsNotTakenGetsNoFormatAlert() {
    val icon = DataFlavor("image/x-icon; class=java.io.InputStream") to { ByteArrayInputStream(ByteArray(4)) }
    val iconAndText = transferable(icon, DataFlavor.stringFlavor to { "text" })
    assertNull(transferredPictureFile(iconAndText))
    assertFalse(offersPictureWithoutText(iconAndText))
    assertTrue(offersPictureWithoutText(transferable(icon)))
    assertFalse(offersPictureWithoutText(transferable(DataFlavor.stringFlavor to { "text" })))
    assertFalse(offersPictureWithoutText(null))
  }

  private fun transferable(vararg offered: Pair<DataFlavor, () -> Any>): Transferable = object : Transferable {
    override fun getTransferDataFlavors(): Array<DataFlavor> = offered.map { it.first }.toTypedArray()
    override fun isDataFlavorSupported(flavor: DataFlavor): Boolean = offered.any { it.first == flavor }
    override fun getTransferData(flavor: DataFlavor): Any = offered.first { it.first == flavor }.second()
  }

  private fun offeredAs(native: String, bytes: ByteArray): Transferable {
    mapPictureFormatsToBytes()
    val flavors = (SystemFlavorMap.getDefaultFlavorMap() as SystemFlavorMap).getFlavorsForNative(native)
    return transferable(*flavors.map { flavor -> flavor to { if (flavor.isRepresentationClassInputStream) ByteArrayInputStream(bytes) else error("decoded by the platform") } }.toTypedArray())
  }

  private fun pickMedia(picked: File, transferred: Boolean = false): Pair<List<String>, List<UploadContent>> {
    val state = mutableStateOf(ComposeState(useLinkPreviews = false))
    runBlocking { state.processPickedMedia(listOf(picked.toURI()), null, transferred) }
    val media = state.value.preview as ComposePreview.MediaPreview
    return media.images to media.content
  }

  private fun withPicked(test: (File) -> Unit) = withTempDir { dir ->
    test(File(dir.toFile(), "picked.png").apply { writeBytes(png) })
  }
}
