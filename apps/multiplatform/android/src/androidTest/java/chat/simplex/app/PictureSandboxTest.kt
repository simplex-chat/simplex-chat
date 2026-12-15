package chat.simplex.app

import android.graphics.Bitmap
import android.util.Base64
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import chat.simplex.common.platform.chatImageClose
import chat.simplex.common.platform.chatImageNextFrame
import chat.simplex.common.platform.chatImageOpen
import chat.simplex.common.platform.chatPrepareImage
import org.json.JSONObject
import org.junit.Assert.assertArrayEquals
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import org.junit.runner.RunWith
import java.io.ByteArrayOutputStream
import java.io.File
import java.nio.ByteBuffer
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit

@RunWith(AndroidJUnit4::class)
class PictureSandboxTest {
  private val context = InstrumentationRegistry.getInstrumentation().targetContext
  private val testAssets = InstrumentationRegistry.getInstrumentation().context.assets

  @Test
  fun stillFromFileAndDataUri() {
    val jpeg = file("still.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    val (info, image) = open(jpeg.path, picked = 1)
    assertArrayEquals(intArrayOf(0, 64, 32, 1, 1, 0, 0), info)
    val pixels = ByteBuffer.allocateDirect(64 * 32 * 4)
    assertEquals(0, chatImageNextFrame(image, pixels, 64 * 4, 0))
    assertEquals(255, pixels.get(3).toInt() and 0xFF)
    assertEquals(-1, chatImageNextFrame(image, pixels, 64 * 4, 0))
    chatImageClose(image)
    val png = compressed(Bitmap.CompressFormat.PNG, 16, 8)
    val (uriInfo, uriImage) = open("data:image/png;base64," + Base64.encodeToString(png, Base64.NO_WRAP), picked = 0)
    assertArrayEquals(intArrayOf(0, 16, 8), uriInfo.copyOf(3))
    chatImageClose(uriImage)
  }

  @Test
  fun animations() {
    val (info, gif) = open(asset("animated.gif").path, picked = 0)
    assertArrayEquals(intArrayOf(4, 160, 128, 2, 0, 1, 0), info)
    val pixels = ByteBuffer.allocateDirect(160 * 128 * 4)
    assertEquals(listOf(500, 500, 500), (1..3).map { chatImageNextFrame(gif, pixels, 160 * 4, 1) })
    chatImageClose(gif)
    val beyondOthers = asset("animated-4320x4321.gif").path
    val (pickedInfo, picked) = open(beyondOthers, picked = 1, box = 100)
    assertEquals(3, pickedInfo[0])
    chatImageClose(picked)
    val (othersInfo, others) = open(beyondOthers, picked = 0, box = 100)
    assertEquals(2, othersInfo[0])
    assertEquals(0L, others)
  }

  @Test
  fun refusedAndFailed() {
    val broken = file("broken.jpg", byteArrayOf(0xFF.toByte(), 0xD8.toByte(), 0xFF.toByte(), 0xD9.toByte()))
    assertEquals(2, open(broken.path, picked = 1).first[0])
    assertEquals(5, open(File(context.cacheDir, "missing.jpg").path, picked = 1).first[0])
    assertEquals(2, open(broken.path, picked = 1, key = "", nonce = null).first[0])
  }

  @Test
  fun prepare() {
    val jpeg = file("photo.jpg", compressed(Bitmap.CompressFormat.JPEG, 640, 480))
    val prepared = prepared(jpeg.path, """{"picked":true,"square":false,"picture":{"maxSize":261120,"format":"auto"},"previewMaxSize":14000}""")
    assertEquals("prepared", prepared.getString("type"))
    assertTrue(prepared.getString("preview").startsWith("data:image/jpg;base64,"))
    assertNotEquals(0, Base64.decode(prepared.getString("picture"), Base64.DEFAULT).size)
    val preview = prepared(jpeg.path, """{"picked":false,"square":true,"previewMaxSize":12500}""")
    assertEquals("prepared", preview.getString("type"))
    assertTrue(!preview.has("picture"))
    val shared = prepared(jpeg.path, """{"picked":true,"square":false,"previewMaxSize":14000,"shareMemoryMB":17}""")
    assertEquals("tooLarge", shared.getString("type"))
    assertEquals("refused", prepared(jpeg.path, """{"picked":true}""").getString("type"))
  }

  @Test
  fun concurrentCalls() {
    val jpeg = file("concurrent.jpg", compressed(Bitmap.CompressFormat.JPEG, 1280, 720))
    val gif = asset("animated.gif").path
    val pool = Executors.newFixedThreadPool(8)
    val results = (1..32).map { i ->
      pool.submit<Int> {
        if (i % 2 == 0) {
          val (info, image) = open(jpeg.path, picked = 0, box = 320)
          val pixels = ByteBuffer.allocateDirect(info[1] * info[2] * 4)
          chatImageNextFrame(image, pixels, info[1] * 4, 0).also { chatImageClose(image) }
        } else {
          val (_, image) = open(gif, picked = 0)
          val pixels = ByteBuffer.allocateDirect(160 * 128 * 4)
          chatImageNextFrame(image, pixels, 160 * 4, 0).also { chatImageClose(image) }
        }
      }
    }
    assertEquals((1..32).map { if (it % 2 == 0) 0 else 500 }, results.map { it.get(60, TimeUnit.SECONDS) })
    pool.shutdown()
  }

  private fun open(source: String, picked: Int, box: Int = 4320, key: String? = null, nonce: String? = null): Pair<IntArray, Long> {
    val info = IntArray(7)
    return info to chatImageOpen(source, key, nonce, picked, box, box, info)
  }

  private fun prepared(path: String, options: String): JSONObject = JSONObject(chatPrepareImage(path, -1, options))

  private fun compressed(format: Bitmap.CompressFormat, width: Int, height: Int): ByteArray {
    val bitmap = Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888)
    for (y in 0 until height) for (x in 0 until width) bitmap.setPixel(x, y, android.graphics.Color.rgb(x % 256, y % 256, 128))
    return ByteArrayOutputStream().also { bitmap.compress(format, 90, it) }.toByteArray()
  }

  private fun file(name: String, bytes: ByteArray): File = File(context.cacheDir, name).also { it.writeBytes(bytes) }

  private fun asset(name: String): File = file(name, testAssets.open(name).use { it.readBytes() })
}
