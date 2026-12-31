package chat.simplex.app

import android.view.Window
import android.view.WindowManager.LayoutParams
import android.view.WindowManager.LayoutParams.FLAG_KEEP_SCREEN_ON
import androidx.compose.ui.graphics.ImageBitmap
import androidx.test.platform.app.InstrumentationRegistry
import chat.simplex.common.platform.VideoPlayer
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import java.io.File
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger

class VideoPlayerTest {
  @Test
  fun replayRequestsKeepScreenOnOncePerStart() {
    val test = InstrumentationRegistry.getInstrumentation()
    val context = test.targetContext
    val launch = requireNotNull(context.packageManager.getLaunchIntentForPackage(context.packageName))
    val activity = test.startActivitySync(launch)
    test.waitForIdleSync()
    val window = activity.window
    val original = requireNotNull(window.callback)
    val clip = File.createTempFile("replay", ".mp3", context.cacheDir)
    var player: VideoPlayer? = null
    try {
      // Muted audio exercises the same playback listener without needing a video surface.
      context.resources.openRawResource(R.raw.ring_once).use { input ->
        clip.outputStream().use { input.copyTo(it) }
      }
      test.runOnMainSync {
        player = VideoPlayer(clip.toURI(), false, ImageBitmap(1, 1), 0L, false)
      }
      repeat(3) { i ->
        val started = CountDownLatch(1)
        val requests = AtomicInteger()
        test.runOnMainSync {
          // A flag check alone misses duplicate requests from accumulated listeners.
          window.callback = object : Window.Callback by original {
            override fun onWindowAttributesChanged(attrs: LayoutParams) {
              original.onWindowAttributesChanged(attrs)
              if (attrs.flags and FLAG_KEEP_SCREEN_ON != 0) {
                requests.incrementAndGet()
                started.countDown()
              }
            }
          }
          player!!.play(true)
        }
        assertTrue("Playback did not start", started.await(10, TimeUnit.SECONDS))
        test.waitForIdleSync()
        assertEquals("Keep-screen-on requests on start ${i + 1}", 1, requests.get())
        test.runOnMainSync { player!!.stop() }
        test.waitForIdleSync()
        assertEquals(0, window.attributes.flags and FLAG_KEEP_SCREEN_ON)
      }
    } finally {
      test.runOnMainSync {
        window.callback = original
        player?.release(true)
        activity.finish()
      }
      clip.delete()
    }
  }
}
