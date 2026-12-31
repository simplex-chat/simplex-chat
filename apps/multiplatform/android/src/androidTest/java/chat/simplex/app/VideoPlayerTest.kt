package chat.simplex.app

import android.view.WindowManager.LayoutParams.FLAG_KEEP_SCREEN_ON
import androidx.compose.ui.graphics.ImageBitmap
import androidx.test.platform.app.InstrumentationRegistry
import chat.simplex.common.platform.VideoPlayer
import chat.simplex.common.views.helpers.keepScreenOn
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import java.io.File
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

class VideoPlayerTest {
  @Test
  fun replayRequestsKeepScreenOnOncePerTransition() {
    val test = InstrumentationRegistry.getInstrumentation()
    val context = test.targetContext
    val launch = requireNotNull(context.packageManager.getLaunchIntentForPackage(context.packageName))
    val activity = test.startActivitySync(launch)
    val requests = LinkedBlockingQueue<Boolean>()
    fun checkRequest(expected: Boolean, step: String) {
      assertEquals("Screen request on $step", expected, requests.poll(10, TimeUnit.SECONDS))
      // Let all listeners finish and the posted window update run before checking both.
      var screenOn = false
      test.runOnMainSync {
        screenOn = activity.window.attributes.flags and FLAG_KEEP_SCREEN_ON != 0
      }
      assertTrue("Extra screen requests on $step: $requests", requests.isEmpty())
      assertEquals("Window flag on $step", expected, screenOn)
    }

    val clip = File.createTempFile("replay", ".mp3", context.cacheDir)
    var player: VideoPlayer? = null
    try {
      // Muted audio exercises the same playback listener without needing a video surface.
      context.resources.openRawResource(R.raw.ring_once).use { input ->
        clip.outputStream().use { input.copyTo(it) }
      }
      test.runOnMainSync {
        player = VideoPlayer(clip.toURI(), false, ImageBitmap(1, 1), 0L, false) { on ->
          keepScreenOn(on)
          requests.add(on)
        }
      }
      for (i in 1..3) {
        test.runOnMainSync { player!!.play(true) }
        checkRequest(true, "start $i")
        test.runOnMainSync { player!!.stop() }
        checkRequest(false, "stop $i")
      }
    } finally {
      test.runOnMainSync {
        player?.release(true)
        activity.finish()
      }
      clip.delete()
    }
  }
}
