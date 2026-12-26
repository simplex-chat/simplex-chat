package chat.simplex.app

import android.app.ActivityManager
import android.app.Instrumentation
import android.app.Notification
import android.app.NotificationManager
import android.graphics.Bitmap
import android.os.Build
import android.os.Bundle
import android.os.Looper
import android.os.ParcelFileDescriptor
import android.os.Process
import android.service.notification.StatusBarNotification
import android.system.OsConstants
import android.util.Base64
import androidx.activity.ComponentActivity
import androidx.activity.compose.setContent
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.asAndroidBitmap
import androidx.compose.ui.graphics.toPixelMap
import androidx.compose.ui.test.captureToImage
import androidx.compose.ui.test.junit4.createEmptyComposeRule
import androidx.compose.ui.test.onRoot
import androidx.compose.ui.unit.IntSize
import androidx.test.core.app.ActivityScenario
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import chat.simplex.app.model.NtfManager
import chat.simplex.common.model.API
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CR
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.model.NotificationPreviewMode
import chat.simplex.common.model.User
import chat.simplex.common.model.json
import chat.simplex.common.platform.MAX_PICTURE_SIDE
import chat.simplex.common.platform.NotificationAction
import chat.simplex.common.platform.base64ToBitmap
import chat.simplex.common.platform.cachedNotificationIcon
import chat.simplex.common.platform.chatImageClose
import chat.simplex.common.platform.chatImageNextFrame
import chat.simplex.common.platform.chatImageOpen
import chat.simplex.common.platform.chatPrepareImage
import chat.simplex.common.platform.PictureOrigin
import chat.simplex.common.platform.PictureScope
import chat.simplex.common.platform.chatPictureBox
import chat.simplex.common.platform.decodeBase64Image
import chat.simplex.common.platform.decodeReceivedPicture
import chat.simplex.common.platform.getAppFilePath
import chat.simplex.common.platform.getWallpaperFilePath
import chat.simplex.common.platform.isAppOnForeground
import chat.simplex.common.platform.pauseBeforePreviewRetry
import chat.simplex.common.platform.pictureBox
import chat.simplex.common.platform.pictureSize
import chat.simplex.common.platform.previewSize
import chat.simplex.common.platform.previewWarmUpInputs
import chat.simplex.common.ui.theme.ThemeWallpaper
import chat.simplex.common.views.call.RcvCallInvitation
import chat.simplex.common.views.chat.ProviderMedia
import chat.simplex.common.views.chat.item.CIImageView
import chat.simplex.common.views.chat.item.ImageFullScreenView
import chat.simplex.common.views.chat.item.ImageGalleryProvider
import chat.simplex.common.views.chatlist.LocalChatListHidden
import chat.simplex.common.views.helpers.cachedLoadedImage
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.errorBitmap
import chat.simplex.common.views.helpers.getLoadedImage
import chat.simplex.common.views.helpers.removeWallpaperFile
import chat.simplex.testjni.SignalHandlers
import chat.simplex.testjni.ThreadClamps
import kotlinx.coroutines.runBlocking
import org.json.JSONObject
import org.junit.Assert.assertArrayEquals
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNotEquals
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Assert.assertSame
import org.junit.Assert.assertTrue
import org.junit.Ignore
import org.junit.Rule
import org.junit.Test
import org.junit.runner.RunWith
import java.io.ByteArrayOutputStream
import java.io.File
import java.util.Collections
import java.util.UUID
import java.util.concurrent.CountDownLatch
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicInteger
import kotlin.concurrent.thread
import kotlin.random.Random

private const val MAX_UTILIZATION = 1024

private const val DECODE_WAIT_MILLIS = 60_000L

@RunWith(AndroidJUnit4::class)
class PictureSandboxTest {
  @get:Rule
  val compose = createEmptyComposeRule()

  private val context = InstrumentationRegistry.getInstrumentation().targetContext
  private val testAssets = InstrumentationRegistry.getInstrumentation().context.assets

  @Test
  fun stillFromFileAndDataUri() {
    val jpeg = file("still.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    val (info, image) = open(jpeg.path, PictureOrigin.Own)
    assertArrayEquals(intArrayOf(0, 64, 32, 1, 1, 0, 0), info)
    val frame = ImageBitmap(64, 32)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(255, android.graphics.Color.alpha(frame.asAndroidBitmap().getPixel(0, 0)))
    assertEquals(-1, chatImageNextFrame(image, frame))
    chatImageClose(image)
    val png = compressed(Bitmap.CompressFormat.PNG, 16, 8)
    val (uriInfo, uriImage) = open("data:image/png;base64," + Base64.encodeToString(png, Base64.NO_WRAP), PictureOrigin.Others)
    assertArrayEquals(intArrayOf(0, 16, 8), uriInfo.copyOf(3))
    chatImageClose(uriImage)
  }

  @Test
  fun aPicturesSizeIsReadFromItsHeader() {
    val jpeg = file("header.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    assertEquals(IntSize(64, 32), pictureSizeWithRetry(jpeg.path))
    val png = compressed(Bitmap.CompressFormat.PNG, 16, 8)
    assertEquals(IntSize(16, 8), pictureSize("data:image/png;base64," + Base64.encodeToString(png, Base64.NO_WRAP), null))
    assertEquals(null, pictureSize(File(context.cacheDir, "missing.jpg").path, null))
  }

  @Test
  fun aPreviewRefusedOnceIsDecodedOnceMore() {
    val width = Random.nextInt(41, 400)
    val preview = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.RED, width, 29), Base64.NO_WRAP)
    assertNotNull(decodeBase64Image(preview, 4320, ::pauseBeforePreviewRetry))
    val open = chatImageOpen
    var opens = 0
    try {
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (opens++ == 0) {
          info[0] = 2
          0L
        } else {
          open(source, key, nonce, origin, maxWidth, maxHeight, info)
        }
      }
      assertEquals(IntSize(width, 29), base64ToBitmap(preview, PictureScope(), pictureBox).let { IntSize(it.width, it.height) })
      assertEquals(2, opens)
    } finally {
      chatImageOpen = open
    }
  }

  @Test
  fun theSixWarmUpInputsDecodeAsStills() {
    assertEquals(List(6) { 0 }, previewWarmUpInputs().map { firstFrame(it) })
  }

  @Test
  fun aPreviewAndAMarkdownPictureOver64KiBAreRefusedAndAThemePictureImported() {
    val jpeg = ByteArrayOutputStream().also {
      Bitmap.createBitmap(64, 32, Bitmap.Config.ARGB_8888).apply { eraseColor(android.graphics.Color.HSVToColor(floatArrayOf(Random.nextFloat() * 360, 1f, 1f))) }.compress(Bitmap.CompressFormat.JPEG, 90, it)
    }.toByteArray()
    fun uri(size: Int) = "data:image/jpg;base64," + Base64.encodeToString(jpeg.copyOf(size), Base64.NO_WRAP)
    val scope = PictureScope()
    assertEquals(IntSize(64, 32), base64ToBitmap(uri(65536), scope, pictureBox).let { IntSize(it.width, it.height) })
    assertSame(errorBitmap, base64ToBitmap(uri(65537), scope, pictureBox).asAndroidBitmap())
    assertEquals(IntSize(16, 9), previewSize(uri(65537), scope))
    assertEquals(IntSize(64, 32), decodeBase64Image(uri(65536), 4320, ::pauseBeforePreviewRetry)?.let { IntSize(it.width, it.height) })
    assertNull(decodeBase64Image(uri(65537), 4320, ::pauseBeforePreviewRetry))
    File(getWallpaperFilePath("")).mkdirs()
    val imported = ThemeWallpaper(image = uri(65537)).importFromString().imageFile
    assertNotNull("a theme's picture over 64 KiB is not imported", imported)
    try {
      assertEquals(IntSize(64, 32), pictureSizeWithRetry(getWallpaperFilePath(imported!!)))
    } finally {
      removeWallpaperFile(imported)
    }
  }

  @Test
  fun aPreviewMarkdownAndThemePictureAreDecodedWithin4096PixelsPerSideOnlyOnAndroid8() {
    val decodedSide = if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.P) 4200 else 4096
    val wide = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.RED, 4200, 1), Base64.NO_WRAP)
    val tall = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.RED, 1, 4200), Base64.NO_WRAP)
    assertEquals(IntSize(decodedSide, 1), base64ToBitmap(wide, PictureScope(), pictureBox).let { IntSize(it.width, it.height) })
    assertEquals(IntSize(decodedSide, 1), decodeBase64Image(wide, 4320, ::pauseBeforePreviewRetry)?.let { IntSize(it.width, it.height) })
    assertEquals(IntSize(1, decodedSide), decodeBase64Image(tall, 4320, ::pauseBeforePreviewRetry)?.let { IntSize(it.width, it.height) })
    File(getWallpaperFilePath("")).mkdirs()
    val imported = ThemeWallpaper(image = wide).importFromString().imageFile
    assertNotNull("a theme's picture 4200 pixels wide is not imported", imported)
    try {
      assertEquals(IntSize(decodedSide, 1), pictureSizeWithRetry(getWallpaperFilePath(imported!!)))
    } finally {
      removeWallpaperFile(imported)
    }
  }

  @Test
  fun aChatJpegIsDecodedFittedToItsShownWidth() {
    fun decoded(name: String, width: Int, height: Int, shownWidth: Int): Pair<Int, Int>? {
      val jpeg = ByteArrayOutputStream().also { Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888).compress(Bitmap.CompressFormat.JPEG, 90, it) }.toByteArray()
      val path = file(name, jpeg).path
      return decodeReceivedPicture(path, path, null, PictureOrigin.Others, chatPictureBox(shownWidth), PictureScope())?.first?.let { it.width to it.height }
    }
    assertEquals(816 to 612, decoded("chat-1600x1200.jpg", 1600, 1200, 816))
    assertEquals(816 to 680, decoded("chat-2400x2000.jpg", 2400, 2000, 816))
    assertEquals(612 to 734, decoded("chat-2000x2400.jpg", 2000, 2400, 612))
    assertEquals(1600 to 1200, decoded("chat-1600x1200-wide.jpg", 1600, 1200, 1600))
    assertEquals(if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.P) 698 to 6980 else 410 to 4096, decoded("chat-1000x10000.jpg", 1000, 10000, 698))
  }

  @Test
  fun framesAreWrittenWithinTheBitmapsHeight() {
    val portrait = file("portrait.jpg", compressed(Bitmap.CompressFormat.JPEG, 32, 64))
    val (info, image) = open(portrait.path, PictureOrigin.Own)
    assertArrayEquals(intArrayOf(0, 32, 64), info.copyOf(3))
    val frame = ImageBitmap(32, 64)
    assertEquals(0, chatImageNextFrame(image, frame))
    assertEquals(255, android.graphics.Color.alpha(frame.asAndroidBitmap().getPixel(0, 63)))
    chatImageClose(image)
    val landscape = file("landscape.jpg", compressed(Bitmap.CompressFormat.JPEG, 64, 32))
    val (_, short) = open(landscape.path, PictureOrigin.Own)
    assertEquals(-1, chatImageNextFrame(short, ImageBitmap(64, 31)))
    chatImageClose(short)
  }

  @Test
  fun animations() {
    val (info, gif) = open(asset("animated.gif").path, PictureOrigin.Others)
    assertArrayEquals(intArrayOf(4, 160, 128, 2, 0, 1, 0), info)
    val frame = ImageBitmap(160, 128)
    assertEquals(listOf(500, 500, 500), (1..3).map { chatImageNextFrame(gif, frame) })
    chatImageClose(gif)
    val beyondOthers = asset("animated-4320x4321.gif").path
    val (pickedInfo, picked) = open(beyondOthers, PictureOrigin.Own, box = 100)
    assertEquals(3, pickedInfo[0])
    chatImageClose(picked)
    val (othersInfo, others) = open(beyondOthers, PictureOrigin.Others, box = 100)
    assertEquals(2, othersInfo[0])
    assertEquals(0L, others)
  }

  @Test
  fun refusedAndFailed() {
    val broken = file("broken.jpg", byteArrayOf(0xFF.toByte(), 0xD8.toByte(), 0xFF.toByte(), 0xD9.toByte()))
    assertEquals(2, open(broken.path, PictureOrigin.Own).first[0])
    assertEquals(5, open(File(context.cacheDir, "missing.jpg").path, PictureOrigin.Own).first[0])
    assertEquals(2, open(broken.path, PictureOrigin.Own, key = "", nonce = null).first[0])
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
          val (info, image) = open(jpeg.path, PictureOrigin.Others, box = 320)
          chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
        } else {
          val (_, image) = open(gif, PictureOrigin.Others)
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
  fun headerReadsOfStarvedCallersEndWhileDecodesComplete() {
    val frames = 2800
    val gif = "data:image/gif;base64," + Base64.encodeToString(gifOfFrames(frames), Base64.NO_WRAP)
    val jpeg = file("beside-headers.jpg", compressed(Bitmap.CompressFormat.JPEG, 640, 480))
    assertEquals(0, firstFrame(jpeg.path))
    val busy = AtomicBoolean(true)
    val count = 2 * Runtime.getRuntime().availableProcessors()
    val started = CountDownLatch(count)
    val hogs = List(count) {
      thread {
        started.countDown()
        while (busy.get()) {
          val until = System.nanoTime() + 1_000_000
          while (System.nanoTime() < until) {}
          Thread.sleep(0, 100_000)
        }
      }
    }
    started.await()
    val pool = Executors.newFixedThreadPool(4)
    val (headers, decodes) = try {
      val headers = List(2) {
        pool.submit<List<Int>> {
          Process.setThreadPriority(Process.THREAD_PRIORITY_LOWEST)
          List(2) { open(gif, PictureOrigin.Others, box = 0).first[0] }
        }
      }
      val decodes = List(2) { pool.submit<List<Int>> { List(2) { firstFrame(jpeg.path) } } }
      headers.map { it.get(60, TimeUnit.SECONDS) } to decodes.map { it.get(60, TimeUnit.SECONDS) }
    } finally {
      busy.set(false)
      hogs.forEach { it.join() }
      pool.shutdown()
    }
    assertTrue("header reads $headers", headers.flatten().all { it == 2 || it == 3 })
    assertEquals(List(2) { listOf(0, 0) }, decodes)
    assertArrayEquals(intArrayOf(3, 1, 1, frames), open(gif, PictureOrigin.Others, box = 0).first.copyOf(4))
  }

  @Test
  fun aStillDecodeOutlastingItsDeadlineIsStoppedInItsModule() {
    val jpeg = "data:image/jpeg;base64," + Base64.encodeToString(progressiveJpeg(500), Base64.NO_WRAP)
    val (_, wholeMillis) = timedFrame(jpeg, PictureOrigin.Own)
    val (preview, previewMillis) = timedFrame(jpeg, PictureOrigin.OthersPreview)
    assertEquals(-1, preview)
    assertTrue("the preview's frame ended in $previewMillis ms, the picture's in $wholeMillis ms", previewMillis * 3 < wholeMillis)
  }

  @Ignore("Android CI runs the app only under ARM translation, whose translator stops delivering signals to threads under a signal every millisecond; testDecodesUnderSignals of the core tests runs it natively on Linux and macOS")
  @Test
  fun decodesCompleteWhileTheirWorkersReceiveTheDeadlineSignalFromElsewhere() {
    val jpeg = file("signalled.jpg", compressed(Bitmap.CompressFormat.JPEG, 640, 480))
    val pool = Executors.newFixedThreadPool(4)
    List(4) { pool.submit<Int> { firstFrame(jpeg.path) } }.forEach { assertEquals(0, it.get(60, TimeUnit.SECONDS)) }
    val workers = threadsNamed("sandbox-worker")
    val signal = SignalHandlers.deadlineSignal()
    val sending = AtomicBoolean(true)
    var sent = 0
    val sender = thread {
      while (sending.get()) {
        sent += workers.count { SignalHandlers.send(it, signal) }
        Thread.sleep(1)
      }
    }
    val decodes = try {
      List(32) { pool.submit<Int> { firstFrame(jpeg.path) } }.map { it.get(60, TimeUnit.SECONDS) }
    } finally {
      sending.set(false)
      sender.join()
      pool.shutdown()
    }
    assertTrue(workers.isNotEmpty())
    assertTrue(sent > 0)
    assertEquals(List(32) { 0 }, decodes)
  }

  @Test
  fun closingAPictureDuringItsFrameReturnsAfterTheFrameIsWritten() {
    val width = 3000
    val height = 2000
    val blue = Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888).apply { eraseColor(android.graphics.Color.BLUE) }
    val jpeg = file("closed.jpg", ByteArrayOutputStream().also { blue.compress(Bitmap.CompressFormat.JPEG, 90, it) }.toByteArray())
    val (info, image) = open(jpeg.path, PictureOrigin.Others)
    assertArrayEquals(intArrayOf(0, width, height), info.copyOf(3))
    val frame = ImageBitmap(width, height)
    val rows = frame.asAndroidBitmap()
    var decoded = -1
    val decoding = thread { decoded = chatImageNextFrame(image, frame) }
    while (decoding.isAlive && android.graphics.Color.alpha(rows.getPixel(0, 0)) == 0) Thread.yield()
    val lastRowAtClose = rows.getPixel(0, height - 1)
    chatImageClose(image)
    val lastRowAfterClose = rows.getPixel(0, height - 1)
    decoding.join()
    assertEquals(0, lastRowAtClose)
    assertEquals(255, android.graphics.Color.alpha(lastRowAfterClose))
    assertEquals(0, decoded)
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
      val (info, image) = open(jpeg.path, PictureOrigin.Others)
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
      val (_, gif) = open(asset("animated.gif").path, PictureOrigin.Others)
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

  @Test
  fun aRowShowsItsPreviewThenItsPictureDecodedOffTheMainThread() {
    val preview = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.RED), Base64.NO_WRAP)
    val name = "row-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile?.mkdirs(); it.writeBytes(solid(android.graphics.Color.BLUE)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val pictureDecode = CountDownLatch(1)
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      val decodes = recordDecodes(mapOf(path to pictureDecode))
      ActivityScenario.launch(ComponentActivity::class.java).use { scenario ->
        scenario.onActivity {
          it.setContent { CIImageView(preview, file, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = false, receiveFile = {}) }
        }
        compose.waitUntil(DECODE_WAIT_MILLIS) { shown { _, _ -> 20 to 20 } == "red" }
        pictureDecode.countDown()
        compose.waitUntil(DECODE_WAIT_MILLIS) { shown { _, _ -> 20 to 20 } == "blue" }
      }
      assertTrue(decodes.isNotEmpty())
      assertTrue("decoded on the main thread", decodes.none { it == Looper.getMainLooper().thread })
    } finally {
      pictureDecode.countDown()
      chatImageOpen = open
      chatImageNextFrame = nextFrame
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      picture.delete()
    }
  }

  @Test
  fun aChatListAnimationPlaysOnlyWhileTheListIsShown() {
    val preview = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.RED), Base64.NO_WRAP)
    val name = "list-${UUID.randomUUID()}.gif"
    val animation = File(getAppFilePath(name)).also { it.parentFile?.mkdirs(); it.writeBytes(testAssets.open("animated.gif").use { gif -> gif.readBytes() }) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val listHidden = mutableStateOf(false)
    val frames = AtomicInteger()
    val nextFrame = chatImageNextFrame
    val blurRadius = appPrefs.privacyMediaBlurRadius.get()
    val foreground = isAppOnForeground
    try {
      appPrefs.privacyMediaBlurRadius.set(0)
      chatImageNextFrame = { image, frame -> frames.incrementAndGet(); nextFrame(image, frame) }
      ActivityScenario.launch(ComponentActivity::class.java).use { scenario ->
        scenario.onActivity {
          isAppOnForeground = true
          it.setContent {
            CompositionLocalProvider(LocalChatListHidden provides listHidden.value) {
              CIImageView(preview, file, media = null, imageProvider = { error("not opened") }, showMenu = mutableStateOf(false), smallView = true, receiveFile = {})
            }
          }
        }
        compose.waitUntil(DECODE_WAIT_MILLIS) { frames.get() >= 3 }
        listHidden.value = true
        runFramesFor(1_000)
        val stopped = frames.get()
        runFramesFor(2_000)
        assertEquals("frames decoded while the list is hidden", stopped, frames.get())
        listHidden.value = false
        compose.waitUntil(DECODE_WAIT_MILLIS) { frames.get() > stopped }
      }
    } finally {
      chatImageNextFrame = nextFrame
      appPrefs.privacyMediaBlurRadius.set(blurRadius)
      isAppOnForeground = foreground
      animation.delete()
    }
  }

  @Test
  fun theFullScreenShowsTheChatsPictureThenItsOwnDecodedOffTheMainThread() {
    val name = "full-${UUID.randomUUID()}.png"
    val path = getAppFilePath(name)
    val picture = File(path).also { it.parentFile?.mkdirs(); it.writeBytes(solid(android.graphics.Color.RED)) }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    val preview = "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.GREEN), Base64.NO_WRAP)
    val fullDecode = CountDownLatch(1)
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    try {
      runBlocking { getLoadedImage(file, chatPictureBox(40), PictureScope(), smallView = false) }
      picture.writeBytes(solid(android.graphics.Color.BLUE, 80, 60))
      val decodes = recordDecodes(mapOf(path to fullDecode))
      val gallery = object : ImageGalleryProvider {
        override val initialIndex = 0
        override val totalMediaSize = mutableStateOf(1)
        override fun getMedia(index: Int) = if (index == 0) ProviderMedia.Image(CryptoFile(path, null), file, preview, null) else null
        override fun currentPageChanged(index: Int) {}
        override fun scrollToStart() {}
        override fun onDismiss(index: Int) {}
      }
      ActivityScenario.launch(ComponentActivity::class.java).use { scenario ->
        scenario.onActivity { it.setContent { ImageFullScreenView({ gallery }) {} } }
        compose.waitUntil(DECODE_WAIT_MILLIS) { shown { width, height -> width / 2 to height / 2 } == "red" }
        fullDecode.countDown()
        compose.waitUntil(DECODE_WAIT_MILLIS) { shown { width, height -> width / 2 to height / 2 } == "blue" }
      }
      assertTrue(decodes.isNotEmpty())
      assertTrue("decoded on the main thread", decodes.none { it == Looper.getMainLooper().thread })
    } finally {
      fullDecode.countDown()
      chatImageOpen = open
      chatImageNextFrame = nextFrame
      clearImageCaches()
      picture.delete()
    }
  }

  @Test
  fun aChatPictureOverHalfTheCacheIsNotCachedAndNoCachedPictureIsEvicted() {
    fun loadedFile(fileId: Long): CIFile {
      val name = "cache-${UUID.randomUUID()}.png"
      File(getAppFilePath(name)).also { it.parentFile?.mkdirs(); it.writeBytes(solid(android.graphics.Color.RED)) }
      return CIFile(fileId = fileId, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    }
    val cached = loadedFile(1)
    val large = loadedFile(2)
    val cacheBytes = context.getSystemService(ActivityManager::class.java).memoryClass * 1024 * 1024 / 8
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    val close = chatImageClose
    try {
      assertNotNull(runBlocking { getLoadedImage(cached, chatPictureBox(40), PictureScope(), smallView = false) })
      chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
        if (source == getAppFilePath(large.fileName)) {
          intArrayOf(0, maxWidth, cacheBytes * 3 / 4 / (maxWidth * 4), 1, 0, 0, 0).copyInto(info)
          0L
        } else {
          open(source, key, nonce, origin, maxWidth, maxHeight, info)
        }
      }
      chatImageNextFrame = { image, frame -> if (image == 0L) 0 else nextFrame(image, frame) }
      chatImageClose = { if (it != 0L) close(it) }
      assertNotNull(runBlocking { getLoadedImage(large, chatPictureBox(MAX_PICTURE_SIDE), PictureScope(), smallView = false) })
      assertNull(cachedLoadedImage(large))
      assertNotNull("a cached picture evicted", cachedLoadedImage(cached))
    } finally {
      chatImageOpen = open
      chatImageNextFrame = nextFrame
      chatImageClose = close
      clearImageCaches()
      listOf(cached, large).forEach { File(getAppFilePath(it.fileName)).delete() }
    }
  }

  @Test
  fun aMessageNotificationIsPostedAgainWithItsDecodedPictureAndAlertsOnce() = withNotifications { manager ->
    val chatId = "@${UUID.randomUUID()}"
    val icon = uniqueIcon()
    withDecodesHeld(listOf(icon)) { release ->
      notifyMessage(chatId, "hello", icon)
      waitFor { posted(manager, chatId.hashCode()) != null }
      assertEquals(0, alertOnce(manager, chatId))
      release()
      waitFor { alertOnce(manager, chatId) != 0 }
    }
    NtfManager.cancelNotificationsForChat(chatId)
  }

  @Test
  fun aMessageNotificationCancelledOrDismissedBeforeItsPictureIsNotPostedAgain() = withNotifications { manager ->
    val removals = listOf<(String) -> Unit>({ NtfManager.cancelNotificationsForChat(it) }, { manager.cancel(it.hashCode()) })
    for (remove in removals) {
      val chatId = "@${UUID.randomUUID()}"
      val icon = uniqueIcon()
      withDecodesHeld(listOf(icon)) { release ->
        notifyMessage(chatId, "hello", icon)
        waitFor { posted(manager, chatId.hashCode()) != null }
        remove(chatId)
        waitFor { posted(manager, chatId.hashCode()) == null }
        release()
        waitFor { cachedNotificationIcon(icon) != null }
        Thread.sleep(500)
        assertNull(posted(manager, chatId.hashCode()))
      }
    }
  }

  @Test
  fun aReplacedMessageNotificationIsPostedAgainOnlyAsTheNewOne() = withNotifications { manager ->
    val chatId = "@${UUID.randomUUID()}"
    val first = uniqueIcon()
    val second = uniqueIcon()
    withDecodesHeld(listOf(first, second)) { release ->
      notifyMessage(chatId, "first", first)
      notifyMessage(chatId, "second", second)
      waitFor { text(manager, chatId) == "second" }
      release()
      waitFor { cachedNotificationIcon(first) != null && cachedNotificationIcon(second) != null && alertOnce(manager, chatId) != 0 }
      Thread.sleep(500)
      assertEquals("second", text(manager, chatId))
    }
    NtfManager.cancelNotificationsForChat(chatId)
  }

  @Test
  fun aCallIsPostedOnceAtItsWaitWhenTheCallersPictureIsDecodedLater() = withNotifications { manager ->
    val icon = uniqueIcon()
    val foreground = isAppOnForeground
    isAppOnForeground = false
    try {
      withDecodesHeld(listOf(icon)) { release ->
        assertTrue(NtfManager.notifyCallInvitation(recordedInvitation(icon)))
        waitFor { posted(manager, NtfManager.CallNotificationId) != null }
        val postTime = posted(manager, NtfManager.CallNotificationId)?.postTime
        release()
        waitFor { cachedNotificationIcon(icon) != null }
        Thread.sleep(500)
        assertEquals(postTime, posted(manager, NtfManager.CallNotificationId)?.postTime)
      }
    } finally {
      isAppOnForeground = foreground
      NtfManager.cancelCallNotification()
    }
  }

  @Test
  fun aCallCancelledDuringItsWaitIsNotPosted() = withNotifications { manager ->
    val foreground = isAppOnForeground
    isAppOnForeground = false
    try {
      for (cancel in listOf(NtfManager::cancelCallNotification, NtfManager::cancelAllNotifications)) {
        val icon = uniqueIcon()
        withDecodesHeld(listOf(icon)) { release ->
          assertTrue(NtfManager.notifyCallInvitation(recordedInvitation(icon)))
          cancel()
          Thread.sleep(500)
          release()
          waitFor { cachedNotificationIcon(icon) != null }
          Thread.sleep(500)
          assertNull(posted(manager, NtfManager.CallNotificationId))
        }
      }
    } finally {
      isAppOnForeground = foreground
      NtfManager.cancelCallNotification()
    }
  }

  private fun withNotifications(test: (NotificationManager) -> Unit) {
    if (Build.VERSION.SDK_INT >= 33) {
      InstrumentationRegistry.getInstrumentation().uiAutomation.grantRuntimePermission(context.packageName, "android.permission.POST_NOTIFICATIONS")
    }
    NtfManager.createNtfChannelsMaybeShowAlert()
    val previewMode = appPrefs.notificationPreviewMode.get()
    appPrefs.notificationPreviewMode.set(NotificationPreviewMode.MESSAGE.name)
    try {
      test(context.getSystemService(NotificationManager::class.java))
    } finally {
      appPrefs.notificationPreviewMode.set(previewMode)
    }
  }

  private fun withDecodesHeld(sources: List<String>, test: (release: () -> Unit) -> Unit) {
    val held = CountDownLatch(1)
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    try {
      recordDecodes(sources.associateWith { held })
      test { held.countDown() }
    } finally {
      held.countDown()
      chatImageOpen = open
      chatImageNextFrame = nextFrame
    }
  }

  private fun notifyMessage(chatId: String, text: String, icon: String) =
    NtfManager.displayNotification(User.sampleData, chatId, "alice", text, icon, listOf(NotificationAction.ACCEPT_CONTACT_REQUEST))

  private fun recordedInvitation(icon: String): RcvCallInvitation =
    json.decodeFromString<List<API>>(testAssets.open("invitations.json").bufferedReader().use { it.readText() })
      .firstNotNullOf { (it.result as? CR.CallInvitation)?.callInvitation }
      .let { it.copy(contact = it.contact.copy(profile = it.contact.profile.copy(image = icon))) }

  private fun posted(manager: NotificationManager, id: Int): StatusBarNotification? = manager.activeNotifications.firstOrNull { it.id == id }

  private fun alertOnce(manager: NotificationManager, chatId: String): Int =
    (posted(manager, chatId.hashCode())?.notification?.flags ?: 0) and Notification.FLAG_ONLY_ALERT_ONCE

  private fun text(manager: NotificationManager, chatId: String): String? =
    posted(manager, chatId.hashCode())?.notification?.extras?.getCharSequence(Notification.EXTRA_TEXT)?.toString()

  private fun uniqueIcon(): String =
    "data:image/png;base64," + Base64.encodeToString(solid(android.graphics.Color.rgb(Random.nextInt(256), Random.nextInt(256), Random.nextInt(256))), Base64.NO_WRAP)

  private fun waitFor(condition: () -> Boolean) {
    val deadline = System.currentTimeMillis() + DECODE_WAIT_MILLIS
    while (!condition()) {
      assertTrue("waited $DECODE_WAIT_MILLIS ms", System.currentTimeMillis() < deadline)
      Thread.sleep(50)
    }
  }

  private fun recordDecodes(gates: Map<String, CountDownLatch>): List<Thread> {
    val decodes = Collections.synchronizedList(mutableListOf<Thread>())
    val open = chatImageOpen
    val nextFrame = chatImageNextFrame
    chatImageOpen = { source, key, nonce, origin, maxWidth, maxHeight, info ->
      if (maxWidth != 0 || maxHeight != 0) {
        decodes += Thread.currentThread()
        gates[source]?.await(DECODE_WAIT_MILLIS, TimeUnit.MILLISECONDS)
      }
      open(source, key, nonce, origin, maxWidth, maxHeight, info)
    }
    chatImageNextFrame = { image, frame ->
      decodes += Thread.currentThread()
      nextFrame(image, frame)
    }
    return decodes
  }

  private fun runFramesFor(millis: Long) {
    val end = System.nanoTime() + millis * 1_000_000
    compose.waitUntil(millis + DECODE_WAIT_MILLIS) { System.nanoTime() >= end }
  }

  private fun shown(at: (width: Int, height: Int) -> Pair<Int, Int>): String {
    val pixels = try {
      compose.onRoot().captureToImage().toPixelMap()
    } catch (e: AssertionError) {
      return "no window"
    }
    val (x, y) = at(pixels.width, pixels.height)
    val pixel = pixels[x, y]
    return when {
      pixel.red > 0.8f && pixel.green < 0.2f && pixel.blue < 0.2f -> "red"
      pixel.blue > 0.8f && pixel.red < 0.2f && pixel.green < 0.2f -> "blue"
      else -> "neither"
    }
  }

  private fun solid(color: Int, width: Int = 40, height: Int = 30): ByteArray {
    val bitmap = Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888).apply { eraseColor(color) }
    return ByteArrayOutputStream().also { bitmap.compress(Bitmap.CompressFormat.PNG, 90, it) }.toByteArray()
  }

  private fun clampAll(minimum: Int): List<Int> =
    File("/proc/self/task").list().orEmpty().map { it.toInt() }.filter { ThreadClamps.setMinimum(it, minimum) == 0 }

  private fun anyClamped(threads: List<Int>, minimum: Int): Boolean = threads.any { ThreadClamps.minimum(it) == minimum }

  private fun threadsNamed(name: String): List<Int> =
    File("/proc/self/task").list().orEmpty().filter { runCatching { File("/proc/self/task/$it/comm").readText().trim() }.getOrNull() == name }.map { it.toInt() }

  private fun report(line: String) =
    InstrumentationRegistry.getInstrumentation().sendStatus(0, Bundle().apply { putString(Instrumentation.REPORT_KEY_STREAMRESULT, "$line\n") })

  private fun statusWithIgnored(signal: Int?, jpeg: File): Int {
    if (signal != null) assertTrue(SignalHandlers.ignore(signal))
    val (info, image) = try {
      open(jpeg.path, PictureOrigin.Own)
    } finally {
      if (signal != null) assertTrue(SignalHandlers.restore(signal))
    }
    if (image != 0L) chatImageClose(image)
    return info[0]
  }

  private fun pictureSizeWithRetry(path: String): IntSize? = (1..3).firstNotNullOfOrNull { pictureSize(path, null) }

  private fun open(source: String, origin: PictureOrigin, box: Int = 4320, key: String? = null, nonce: String? = null): Pair<IntArray, Long> {
    val info = IntArray(7)
    return info to chatImageOpen(source, key, nonce, origin.code, box, box, info)
  }

  private fun firstFrame(path: String): Int {
    val (info, image) = open(path, PictureOrigin.Others)
    assertNotEquals("open status ${info[0]}", 0L, image)
    return chatImageNextFrame(image, ImageBitmap(info[1], info[2])).also { chatImageClose(image) }
  }

  private fun timedFrame(source: String, origin: PictureOrigin): Pair<Int, Long> {
    val (info, image) = open(source, origin, box = 256)
    assertNotEquals("open status ${info[0]}", 0L, image)
    val start = System.nanoTime()
    val frame = chatImageNextFrame(image, ImageBitmap(info[1], info[2]))
    val millis = (System.nanoTime() - start) / 1_000_000
    chatImageClose(image)
    return frame to millis
  }

  private fun progressiveJpeg(scans: Int): ByteArray {
    val header = bytes(0xFF, 0xD8, 0xFF, 0xDB, 0, 67, 0) + ByteArray(64) { 1 } + bytes(0xFF, 0xC2, 0, 11, 8, 8, 0, 8, 0, 1, 1, 0x11, 0, 0xFF, 0xC4, 0, 20, 0x10, 1) + ByteArray(15) + bytes(0xE0)
    val scan = bytes(0xFF, 0xDA, 0, 8, 1, 1, 0, 1, 63, 0) + ByteArray(7) + bytes(0x0F)
    return header + ByteArray(scan.size * scans) { scan[it % scan.size] } + bytes(0xFF, 0xD9)
  }

  private fun gifOfFrames(count: Int): ByteArray {
    val screen = bytes(1, 0, 1, 0, 0x80, 0, 0, 0, 0, 0, 0xFF, 0xFF, 0xFF)
    val frame = bytes(0x21, 0xF9, 4, 0, 10, 0, 0, 0, 0x2C, 0, 0, 0, 0, 1, 0, 1, 0, 0, 2, 2, 0x44, 1, 0)
    return "GIF89a".toByteArray() + screen + ByteArray(frame.size * count) { frame[it % frame.size] } + bytes(0x3B)
  }

  private fun bytes(vararg values: Int): ByteArray = ByteArray(values.size) { values[it].toByte() }

  private fun prepared(path: String, options: String): JSONObject = JSONObject(chatPrepareImage(path, -1, options))

  private fun compressed(format: Bitmap.CompressFormat, width: Int, height: Int): ByteArray {
    val bitmap = Bitmap.createBitmap(width, height, Bitmap.Config.ARGB_8888)
    for (y in 0 until height) for (x in 0 until width) bitmap.setPixel(x, y, android.graphics.Color.rgb(x % 256, y % 256, 128))
    return ByteArrayOutputStream().also { bitmap.compress(format, 90, it) }.toByteArray()
  }

  private fun file(name: String, bytes: ByteArray): File = File(context.cacheDir, name).also { it.writeBytes(bytes) }

  private fun asset(name: String): File = file(name, testAssets.open(name).use { it.readBytes() })
}
