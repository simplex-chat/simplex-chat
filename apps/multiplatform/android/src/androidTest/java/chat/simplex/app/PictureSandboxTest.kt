package chat.simplex.app

import android.app.Instrumentation
import android.graphics.Bitmap
import android.os.Bundle
import android.os.ParcelFileDescriptor
import android.os.Process
import android.system.OsConstants
import android.util.Base64
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.asAndroidBitmap
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import chat.simplex.common.platform.chatImageClose
import chat.simplex.common.platform.chatImageNextFrame
import chat.simplex.common.platform.chatImageOpen
import chat.simplex.common.platform.chatPrepareImage
import chat.simplex.testjni.SignalHandlers
import chat.simplex.testjni.ThreadClamps
import org.json.JSONObject
import org.junit.Assert.assertArrayEquals
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import org.junit.runner.RunWith
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import kotlin.concurrent.thread

private const val MAX_UTILIZATION = 1024

@RunWith(AndroidJUnit4::class)
class PictureSandboxTest {
  private val context = InstrumentationRegistry.getInstrumentation().targetContext
  private val testAssets = InstrumentationRegistry.getInstrumentation().context.assets

  @Test
  fun stillFromFileAndDataUri() {
    val jpeg = file("still.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    val (info, image) = open(jpeg.path, picked = 1)
    assertArrayEquals(intArrayOf(0, 64, 32, 1, 1, 0, 0), info)
    val frame = ImageBitmap(64, 32)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(255, android.graphics.Color.alpha(frame.asAndroidBitmap().getPixel(0, 0)))
    assertEquals(-1, chatImageNextFrame(image, frame))
    chatImageClose(image)
    val png = compressed(Bitmap.CompressFormat.PNG, 16, 8)
    val (uriInfo, uriImage) = open("data:image/png;base64," + Base64.encodeToString(png, Base64.NO_WRAP), picked = 0)
    assertArrayEquals(intArrayOf(0, 16, 8), uriInfo.copyOf(3))
    chatImageClose(uriImage)
  }

  @Test
  fun framesAreWrittenWithinTheBitmapsHeight() {
    val portrait = file("portrait.jpg", compressed(Bitmap.CompressFormat.JPEG, 32, 64))
    val (info, image) = open(portrait.path, picked = 1)
    assertArrayEquals(intArrayOf(0, 32, 64), info.copyOf(3))
    val frame = ImageBitmap(32, 64)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(255, android.graphics.Color.alpha(frame.asAndroidBitmap().getPixel(0, 63)))
    chatImageClose(image)
    val landscape = file("landscape.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    val (_, short) = open(landscape.path, picked = 1)
    assertEquals(-1, chatImageNextFrame(short, ImageBitmap(64, 31)))
    chatImageClose(short)
  }

  @Test
  fun animations() {
    val (info, gif) = open(asset("animated.gif").path, picked = 0)
    assertArrayEquals(intArrayOf(4, 160, 128, 2, 0, 1, 0), info)
    val frame = ImageBitmap(160, 128)
    assertEquals(listOf(500, 500, 500), (1..3).map { chatImageNextFrame(gif, frame) })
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
  fun preparePipeOfASlowProvider() {
    val jpeg = compressed(Bitmap.CompressFormat.JPEG, 640, 480)
    val (read, write) = ParcelFileDescriptor.createPipe()
    val provider = thread {
      ParcelFileDescriptor.AutoCloseOutputStream(write).use { out ->
        out.write(jpeg, 0, jpeg.size / 2)
        out.flush()
        Thread.sleep(1000)
        out.write(jpeg, jpeg.size / 2, jpeg.size - jpeg.size / 2)
      }
    }
    val prepared = JSONObject(chatPrepareImage(null, read.detachFd(), """{"picked":true,"square":false,"picture":{"maxSize":261120,"format":"auto"},"previewMaxSize":14000}"""))
    provider.join()
    assertEquals("prepared", prepared.getString("type"))
    assertTrue(prepared.getString("preview").startsWith("data:image/jpg;base64,"))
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
          chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
        } else {
          val (_, image) = open(gif, picked = 0)
          chatImageNextFrame(image, ImageBitmap(160, 128)).also { chatImageClose(image) }
        }
      }
    }
    assertEquals((1..32).map { if (it % 2 == 0) 0 else 500 }, results.map { it.get(60, TimeUnit.SECONDS) })
    pool.shutdown()
  }

  @Test
  fun replacedSignalHandler() {
    val jpeg = file("handler.jpg", compressed(Bitmap.CompressFormat.JPEG, 8, 8))
    assertEquals(0, statusWithIgnored(null, jpeg))
    assertEquals(if (Process.is64Bit()) 5 else 0, statusWithIgnored(OsConstants.SIGSEGV, jpeg))
    assertEquals(5, statusWithIgnored(SignalHandlers.deadlineSignal(), jpeg))
    assertEquals(0, statusWithIgnored(null, jpeg))
  }

  @Test
  fun utilizationClamps() {
    val unavailable = ThreadClamps.setMinimum(Process.myTid(), 0)
    if (unavailable != 0) {
      assertTrue("sched_setattr: errno $unavailable", unavailable == OsConstants.EINVAL || unavailable == OsConstants.EOPNOTSUPP)
      report("utilizationClamps: the kernel lacks uclamp, sched_setattr returned errno $unavailable")
      return
    }
    val jpeg = file("clamped.jpg", compressed(Bitmap.CompressFormat.JPEG, 1280, 720))
    val still = {
      val (info, image) = open(jpeg.path, picked = 0)
      chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
    }
    try {
      assertEquals(0, still())
      val beforeStill = clampAll(0)
      var status = -1
      val call = thread { status = still() }
      var boostedWhileRunning = false
      while (call.isAlive) if (anyClamped(beforeStill, MAX_UTILIZATION) && call.isAlive) boostedWhileRunning = true
      call.join()
      assertEquals(0, status)
      assertTrue(boostedWhileRunning)
      val (_, gif) = open(asset("animated.gif").path, picked = 0)
      val frame = ImageBitmap(160, 128)
      val beforeFirstFrame = clampAll(0)
      assertEquals(500, chatImageNextFrame(gif, frame))
      assertTrue(anyClamped(beforeFirstFrame, MAX_UTILIZATION))
      val beforeSecondFrame = clampAll(MAX_UTILIZATION)
      assertEquals(500, chatImageNextFrame(gif, frame))
      chatImageClose(gif)
      assertTrue(anyClamped(beforeSecondFrame, 0))
      val beforePrepare = clampAll(MAX_UTILIZATION)
      assertEquals("prepared", prepared(jpeg.path, """{"picked":true,"square":false,"previewMaxSize":14000}""").getString("type"))
      assertTrue(anyClamped(beforePrepare, 0))
    } finally {
      clampAll(0)
    }
  }

  private fun clampAll(minimum: Int): List<Int> =
    File("/proc/self/task").list().orEmpty().map { it.toInt() }.filter { ThreadClamps.setMinimum(it, minimum) == 0 }

  private fun anyClamped(threads: List<Int>, minimum: Int): Boolean = threads.any { ThreadClamps.minimum(it) == minimum }

  private fun report(line: String) =
    InstrumentationRegistry.getInstrumentation().sendStatus(0, Bundle().apply { putString(Instrumentation.REPORT_KEY_STREAMRESULT, "$line\n") })

  private fun statusWithIgnored(signal: Int?, jpeg: File): Int {
    if (signal != null) assertTrue(SignalHandlers.ignore(signal))
    val (info, image) = try {
      open(jpeg.path, picked = 1)
    } finally {
      if (signal != null) assertTrue(SignalHandlers.restore(signal))
    }
    if (image != 0L) chatImageClose(image)
    return info[0]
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
