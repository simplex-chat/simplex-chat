package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.width
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Rect
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.hasClickAction
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.dp
import chat.simplex.common.model.CIDirection
import chat.simplex.common.model.CIStatus
import chat.simplex.common.model.ChatItem
import chat.simplex.common.platform.PlaybackSpeed
import chat.simplex.common.platform.PlaybackSpeed.*
import chat.simplex.common.views.chat.item.LocalTerminalLayout
import chat.simplex.common.views.chat.item.PreviewVoiceMessage
import chat.simplex.common.views.chat.item.previewDate
import java.util.Locale
import kotlin.math.pow
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

@OptIn(ExperimentalTestApi::class)
class PlaybackSpeedTest {
  @Test
  fun tapGoesFromNormalToFasterToSlower() {
    assertEquals(listOf(X1_4, X0_7, X1), listOf(X1, X1_4, X0_7).map { it.next })
    assertEquals(List(6) { X1 }, listOf(X0_5, X0_6, X0_85, X1_2, X1_7, X2).map { it.next })
  }

  @Test
  fun ratesAreQuarterOctaves() {
    PlaybackSpeed.entries.forEachIndexed { i, speed -> assertEquals(2.0.pow((i - 4) / 4.0), speed.rate.toDouble(), 1e-6) }
  }

  @Test
  fun menusListFiveThenNineSpeeds() = withLocale(Locale.US) {
    assertEquals(listOf("0.5×", "0.7×", "1×", "1.4×", "2×"), PlaybackSpeed.main.map { it.text })
    assertEquals(listOf("0.5×", "0.6×", "0.7×", "0.85×", "1×", "1.2×", "1.4×", "1.7×", "2×"), PlaybackSpeed.entries.map { it.text })
  }

  @Test
  fun labelsUseTheDeviceNumberFormat() = withLocale(Locale.GERMANY) {
    assertEquals("0,85×", X0_85.text)
  }

  @Test
  fun playButtonAndTimeKeepTheirPlaces() {
    for (terminal in listOf(false, true)) {
      for (sent in listOf(false, true)) {
        val stopped = placement(terminal, sent, playing = false, speed = X1)
        assertEquals(stopped, placement(terminal, sent, playing = true, speed = X1), "terminal $terminal, sent $sent, 1×")
        assertEquals(stopped, placement(terminal, sent, playing = true, speed = X1_4), "terminal $terminal, sent $sent, 1.4×")
      }
    }
  }

  @Test
  fun sliderGoesUnderTheControlsWhenTheRowIsNarrow() {
    assertEquals(false, sliderUnderControls(terminal = false, fontScale = 1.5f, width = 402))
    assertEquals(false, sliderUnderControls(terminal = true, fontScale = 1.5f, width = 402))
    assertEquals(true, sliderUnderControls(terminal = true, fontScale = 1.5f, width = 280))
  }

  @Test
  fun speedSitsByTheMessageTime() {
    for (terminal in listOf(false, true)) {
      runComposeUiTest {
        setContent {
          CompositionLocalProvider(LocalTerminalLayout provides terminal) {
            Box(Modifier.width(402.dp)) {
              PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = X1_4)
            }
          }
        }
        val play = onNode(hasClickAction() and !SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot
        val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot
        if (terminal) {
          assertTrue(speed.center.y in play.top..play.bottom, "flat: the speed is on the player's line")
          assertTrue(onAllNodesWithText(previewTime()).fetchSemanticsNodes().isEmpty(), "flat: the speed takes the time's place")
        } else {
          assertTrue(speed.top >= play.bottom, "bubbles: the speed is on the time's line under the player")
          val time = onNodeWithText(previewTime()).fetchSemanticsNode().boundsInRoot
          assertTrue(speed.left > time.right, "bubbles: the speed follows the time")
        }
      }
    }
  }

  private fun previewTime(): String =
    ChatItem.getSampleData(1, CIDirection.DirectRcv(), previewDate, "", CIStatus.RcvRead()).timestampText

  private fun sliderUnderControls(terminal: Boolean, fontScale: Float, width: Int): Boolean {
    var under: Boolean? = null
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalDensity provides Density(1f, fontScale), LocalTerminalLayout provides terminal) {
          Box(Modifier.width(width.dp)) {
            PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = X1)
          }
        }
      }
      val play = onNode(hasClickAction() and !SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot
      val slider = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.ProgressBarRangeInfo)).fetchSemanticsNode().boundsInRoot
      assertTrue(slider.width >= 88f, "terminal $terminal, font $fontScale: slider width ${slider.width}")
      under = slider.top >= play.bottom
    }
    return under!!
  }

  private fun placement(terminal: Boolean, sent: Boolean, playing: Boolean, speed: PlaybackSpeed): Pair<Rect, Float> {
    var placed: Pair<Rect, Float>? = null
    val endAligned = sent && !terminal
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalTerminalLayout provides terminal) {
          Box(Modifier.width(402.dp), contentAlignment = if (endAligned) Alignment.CenterEnd else Alignment.CenterStart) {
            PreviewVoiceMessage(sent, playing, progressMs = if (playing) 8_000 else 0, speed = speed)
          }
        }
      }
      val play = onNode(hasClickAction() and !SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot
      val time = onNodeWithText(if (playing) "00:08" else "00:21").fetchSemanticsNode().boundsInRoot
      placed = play to if (endAligned) time.right else time.left
    }
    return placed!!
  }

  private fun withLocale(locale: Locale, block: () -> Unit) {
    val default = Locale.getDefault()
    try {
      Locale.setDefault(locale)
      block()
    } finally {
      Locale.setDefault(default)
    }
  }
}
