package chat.simplex.app

import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureSource
import chat.simplex.common.platform.chatResizeImageUri
import chat.simplex.common.views.helpers.getLinkPreview
import com.sun.net.httpserver.HttpServer
import kotlinx.coroutines.runBlocking
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.net.InetSocketAddress
import javax.imageio.ImageIO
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
    serve("/picture.png", png(30, 20))
    val sizes = mutableListOf<Int>()
    chatResizeImageUri = { _, maxSize -> sizes += maxSize; "data:image/jpg;base64,preview" }
    val preview = assertNotNull(runBlocking { getLinkPreview(url("/picture.png")) })
    assertEquals("data:image/jpg;base64,preview", preview.image)
    assertEquals(listOf(14000), sizes)
    val opened = core.opened.single()
    assertIs<PictureSource.ChatFile>(opened.source)
    assertNull((opened.source as PictureSource.ChatFile).cryptoArgs)
    assertEquals(PREVIEW_PICTURE_SIZE, opened.maxSize)
  }

  @Test
  fun testWebsitePictureRefusedByTheCoreLeavesTheLinkWithoutPreview() {
    serve("/picture.png", png(30, 20).copyOf(40))
    chatResizeImageUri = { _, _ -> error("not resized") }
    assertNull(runBlocking { getLinkPreview(url("/picture.png")) })
  }

  private fun serve(path: String, body: ByteArray) {
    server.createContext(path) { exchange ->
      exchange.sendResponseHeaders(200, body.size.toLong())
      exchange.responseBody.use { it.write(body) }
    }
  }

  private fun url(path: String): String = "http://127.0.0.1:${server.address.port}$path"

  private fun png(width: Int, height: Int): ByteArray =
    ByteArrayOutputStream().use { out ->
      ImageIO.write(BufferedImage(width, height, BufferedImage.TYPE_INT_RGB), "png", out)
      out.toByteArray()
    }
}
