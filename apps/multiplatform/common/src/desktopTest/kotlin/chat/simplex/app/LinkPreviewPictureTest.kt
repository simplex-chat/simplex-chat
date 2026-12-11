package chat.simplex.app

import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.chatResizeImageUri
import chat.simplex.common.views.helpers.getLinkPreview
import com.sun.net.httpserver.HttpServer
import kotlinx.coroutines.runBlocking
import java.net.InetSocketAddress
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertIs
import kotlin.test.assertNotNull
import kotlin.test.assertNull

class LinkPreviewPictureTest {
  private val resizeImageUri = chatResizeImageUri
  private val useSocksProxy = appPrefs.networkUseSocksProxy.get()
  private lateinit var core: FakeCoreImages
  private lateinit var server: HttpServer

  @BeforeTest
  fun setUp() {
    appPrefs.networkUseSocksProxy.set(false)
    core = FakeCoreImages().install()
    server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
    server.start()
  }

  @AfterTest
  fun tearDown() {
    server.stop(0)
    core.restore()
    chatResizeImageUri = resizeImageUri
    appPrefs.networkUseSocksProxy.set(useSocksProxy)
  }

  @Test
  fun testWebsitePictureIsDecodedByTheCoreAsAPictureFromOthers() {
    serve("/picture.jpg", fixtureFile("test.jpg").readBytes())
    val sizes = mutableListOf<Int>()
    chatResizeImageUri = { _, maxSize -> sizes += maxSize; "data:image/jpg;base64,preview" }
    val preview = assertNotNull(runBlocking { getLinkPreview(url("/picture.jpg")) })
    assertEquals("data:image/jpg;base64,preview", preview.image)
    assertEquals(listOf(14000), sizes)
    val opened = core.opened.single()
    assertIs<PictureSource.ChatFile>(opened.source)
    assertNull((opened.source as PictureSource.ChatFile).cryptoArgs)
    assertEquals(PREVIEW_PICTURE_SIZE, opened.maxSize)
  }

  @Test
  fun testWebsitePictureInAFormatTheCoreDoesNotDecodeLeavesTheLinkWithoutPreview() {
    serve("/picture.png", fixtureFile("test.pdf").readBytes())
    chatResizeImageUri = { _, _ -> error("not resized") }
    assertNull(runBlocking { getLinkPreview(url("/picture.png")) })
  }

  @Test
  fun testWebsiteIconInAFormatOfTheCoreIsTakenBeforeAnIcoIcon() {
    serve("/", "<html><head><title>Site</title><link rel=\"icon\" href=\"${url("/favicon.ico")}\"><link rel=\"apple-touch-icon\" href=\"${url("/apple-touch-icon.png")}\"></head></html>".toByteArray())
    serve("/apple-touch-icon.png", fixtureFile("logo-large-rgba.png").readBytes())
    chatResizeImageUri = { _, _ -> "data:image/jpg;base64,preview" }
    val preview = assertNotNull(runBlocking { getLinkPreview(url("/")) })
    assertEquals("Site", preview.title)
    assertEquals("data:image/jpg;base64,preview", preview.image)
  }

  @Test
  fun testWebsiteIconInAFormatOfTheCoreIsTakenBeforeSvgIcons() {
    val icons = listOf(
      "<link rel=\"icon\" href=\"${url("/favicon.ico")}\">",
      "<link rel=\"icon\" type=\"image/svg+xml\" href=\"${url("/icon")}\">",
      "<link rel=\"icon\" href=\"${url("/vector.svg?v=2")}\">",
      "<link rel=\"apple-touch-icon\" href=\"${url("/apple-touch-icon.png")}\">"
    )
    serve("/", "<html><head><title>Site</title>${icons.joinToString("")}</head></html>".toByteArray())
    serve("/icon", "<svg xmlns=\"http://www.w3.org/2000/svg\"/>".toByteArray())
    serve("/vector.svg", "<svg xmlns=\"http://www.w3.org/2000/svg\"/>".toByteArray())
    serve("/apple-touch-icon.png", fixtureFile("logo-large-rgba.png").readBytes())
    chatResizeImageUri = { _, _ -> "data:image/jpg;base64,preview" }
    val preview = assertNotNull(runBlocking { getLinkPreview(url("/")) })
    assertEquals("data:image/jpg;base64,preview", preview.image)
  }

  @Test
  fun testLinkToAnIcoPictureIsNotDecoded() {
    serve("/favicon.ico", ByteArray(64))
    assertNull(runBlocking { getLinkPreview(url("/favicon.ico")) })
    assertEquals(listOf(), core.opened.toList())
  }

  private fun serve(path: String, body: ByteArray) {
    server.createContext(path) { exchange ->
      exchange.sendResponseHeaders(200, body.size.toLong())
      exchange.responseBody.use { it.write(body) }
    }
  }

  private fun url(path: String): String = "http://127.0.0.1:${server.address.port}$path"
}
