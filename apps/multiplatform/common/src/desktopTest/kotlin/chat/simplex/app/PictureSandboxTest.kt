package chat.simplex.app

import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.toPixelMap
import chat.simplex.common.platform.*
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import org.junit.Assume.assumeTrue
import java.io.File
import java.util.Base64
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals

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
    val (info, image) = open(TEST_JPG, picked = 1)
    assertContentEquals(intArrayOf(0, 1280, 720, 1, 1, 0, 0), info)
    val frame = ImageBitmap(1280, 720)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(-1, chatImageNextFrame(image, frame))
    chatImageClose(image)
  }

  @Test
  fun animation() {
    val (info, image) = open("$GIFS/animated.gif", picked = 0)
    assertContentEquals(intArrayOf(4, 160, 128, 2, 0, 1, 0), info)
    val frame = ImageBitmap(160, 128)
    assertEquals(listOf(500, 500, 500), (1..3).map { chatImageNextFrame(image, frame) })
    chatImageClose(image)
    assertEquals(2, open("$GIFS/animated-4320x4321.gif", picked = 0, box = 100).first[0])
  }

  @Test
  fun refusedAndFailed() {
    val broken = File.createTempFile("broken", ".jpg").apply { writeBytes(byteArrayOf(0xFF.toByte(), 0xD8.toByte(), 0xFF.toByte(), 0xD9.toByte())); deleteOnExit() }
    assertEquals(2, open(broken.path, picked = 1).first[0])
    assertEquals(5, open("$broken.missing", picked = 1).first[0])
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
        val (info, image) = open(if (i % 2 == 0) TEST_JPG else "$GIFS/animated.gif", picked = 0, box = 320)
        chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
      }
    }
    assertEquals((1..32).map { if (it % 2 == 0) 0 else 500 }, results.map { it.get(60, TimeUnit.SECONDS) })
    pool.shutdown()
  }

  @Test
  fun receivedPicturesAreDrawnFromTheCore() {
    val (bitmap, animated) = (decodePicture(dataUri(TEST_JPG), null, picked = false, pictureBox) as PictureResult.Opened).value
    assertEquals(1280 to 720, bitmap.width to bitmap.height)
    assertEquals(false, animated)
    assertEquals(1280, base64ToBitmap(dataUri(TEST_JPG)).width)
    assertEquals(true, (decodePicture("$GIFS/animated.gif", null, picked = false, pictureBox) as PictureResult.Opened).value.second)
    assertEquals(1f, bitmap.toPixelMap()[640, 360].alpha)
  }

  @Test
  fun refusedPicturesShowThePlaceholder() {
    assertEquals(64, base64ToBitmap(dataUri("$GIFS/animated-4320x4321.gif")).width)
    assertEquals(64, base64ToBitmap("data:image/png;base64,AAAA").width)
  }

  private fun dataUri(path: String): String = "data:image/jpg;base64," + Base64.getEncoder().encodeToString(File(path).readBytes())

  private fun open(source: String, picked: Int, box: Int = 4320): Pair<IntArray, Long> {
    val info = IntArray(7)
    return info to chatImageOpen(source, null, null, picked, box, box, info)
  }

  private companion object {
    const val TEST_JPG = "../../../tests/fixtures/test.jpg"
    const val GIFS = "../../../tests/fixtures/gif"
    var loaded = false
  }
}
