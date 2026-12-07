package chat.simplex.app

import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.IntrinsicSize
import androidx.compose.foundation.layout.width
import androidx.compose.material.MaterialTheme
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.MutableState
import androidx.compose.runtime.saveable.LocalSaveableStateRegistry
import androidx.compose.runtime.saveable.SaveableStateRegistry
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Rect
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.toPixelMap
import androidx.compose.ui.layout.FirstBaseline
import androidx.compose.ui.layout.positionInRoot
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.semantics.SemanticsActions
import androidx.compose.ui.semantics.SemanticsNode
import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.assert
import androidx.compose.ui.test.captureToImage
import androidx.compose.ui.test.click
import androidx.compose.ui.test.hasClickAction
import androidx.compose.ui.test.longClick
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithTag
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.onRoot
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performMouseInput
import androidx.compose.ui.test.performTouchInput
import androidx.compose.ui.test.rightClick
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.text.TextLayoutResult
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.rememberTextMeasurer
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.CIDirection
import chat.simplex.common.model.CIStatus
import chat.simplex.common.model.ChatItem
import chat.simplex.common.model.ChatLayoutMode
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.getTimestampText
import chat.simplex.common.platform.PlaybackSpeed
import chat.simplex.common.platform.PlaybackSpeed.*
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.item.LocalChatLayout
import chat.simplex.common.views.chat.item.PreviewChatItemView
import chat.simplex.common.views.chat.item.PreviewFramedVoice
import chat.simplex.common.views.chat.item.PreviewVoiceMessage
import chat.simplex.common.views.chat.item.previewFramedVoiceItem
import chat.simplex.common.views.chat.item.previewDate
import kotlinx.datetime.Instant
import org.jetbrains.skia.Bitmap
import java.util.Locale
import kotlin.math.abs
import kotlin.math.pow
import kotlin.time.Duration.Companion.minutes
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
  fun flatRowKeepsItsHeightWhenPlaybackStarts() {
    for (width in listOf(340, 380)) {
      assertEquals(flatRowHeight(width, playing = false), flatRowHeight(width, playing = true), "width $width")
    }
    assertEquals(flatRowHeight(1000, playing = false), flatRowHeight(380, playing = false), "380: the stopped row as on master, the slider fits beside")
    assertTrue(flatRowHeight(340, playing = false) > flatRowHeight(1000, playing = false), "340: the stopped row keeps the slider's line")
    for (width in 300..440 step 20) {
      assertEquals(flatRowHeight(width, playing = false, showTimestamp = false), flatRowHeight(width, playing = true, showTimestamp = false), "width $width, time hidden")
    }
    assertEquals(flatRowHeight(1000, playing = false, showTimestamp = false), flatRowHeight(460, playing = false, showTimestamp = false), "460, time hidden: the stopped row as on master")
  }

  @Test
  fun stoppedBubbleKeepsMastersHeight() {
    assertEquals(flatRowHeight(1000, playing = false, terminal = false), flatRowHeight(null, playing = false, terminal = false), "bubble hugging its controls")
    assertEquals(flatRowHeight(1000, playing = false, terminal = false, hasText = true), flatRowHeight(null, playing = false, terminal = false, hasText = true), "framed voice hugging its controls")
  }

  private fun flatRowHeight(width: Int?, playing: Boolean, terminal: Boolean = true, hasText: Boolean = false, showTimestamp: Boolean = true): Float {
    var height: Float? = null
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalDensity provides Density(1f, 1.5f), LocalChatLayout provides if (terminal) ChatLayoutMode.Terminal else ChatLayoutMode.Classic) {
          SimpleXTheme {
            Box(Modifier.then(if (width != null) Modifier.width(width.dp) else Modifier.width(IntrinsicSize.Max)).testTag("row")) {
              PreviewVoiceMessage(sent = false, playing = playing, progressMs = if (playing) 8_000 else 0, speed = X1, hasText = hasText, showTimestamp = showTimestamp)
            }
          }
        }
      }
      height = onNodeWithTag("row").fetchSemanticsNode().boundsInRoot.height
    }
    return height!!
  }

  @Test
  fun speedSitsByTheMessageTime() {
    for (terminal in listOf(false, true)) {
      for (sent in listOf(false, true)) {
        val case = "terminal $terminal, sent $sent"
        runComposeUiTest {
          setContent {
            CompositionLocalProvider(LocalChatLayout provides if (terminal) ChatLayoutMode.Terminal else ChatLayoutMode.Classic) {
              Box(Modifier.width(402.dp), contentAlignment = if (sent && !terminal) Alignment.CenterEnd else Alignment.CenterStart) {
                PreviewVoiceMessage(sent = sent, playing = true, progressMs = 8_000, speed = X1_4)
              }
            }
          }
          val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode()
          if (terminal) {
            assertEquals(textBaseline(onNodeWithText("00:08", useUnmergedTree = true).fetchSemanticsNode()), baseline(speed), 1f, "$case: the speed is on the time's line")
            assertTrue(onAllNodesWithText(previewTime()).fetchSemanticsNodes().isEmpty(), "$case: the speed takes the time's place")
          } else {
            val time = onNodeWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNode()
            assertEquals(textBaseline(time), baseline(speed), 1f, "$case: the speed is on the time's line")
            if (sent) {
              assertTrue(speed.boundsInRoot.right < time.boundsInRoot.left, "$case: the speed precedes the time")
            } else {
              assertTrue(speed.boundsInRoot.left > time.boundsInRoot.right, "$case: the speed follows the time")
            }
          }
        }
      }
    }
  }

  @Test
  fun framedSpeedSitsBeforeTheTime() {
    val gaps = listOf(false, true).map { sent ->
      val (stoppedTime, stoppedSpeeds) = framedVoice(sent, playing = false) {
        onNodeWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNode().boundsInRoot to
          onAllNodes(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNodes().size
      }
      assertEquals(0, stoppedSpeeds, "sent $sent: no speed while stopped")
      framedVoice(sent, playing = true) {
        val time = onNodeWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNode()
        val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode()
        assertEquals(stoppedTime, time.boundsInRoot, "sent $sent: the time keeps its place")
        assertEquals(textBaseline(time), baseline(speed), 1f, "sent $sent: the speed is on the time's line")
        assertTrue(speed.boundsInRoot.right <= time.boundsInRoot.left, "sent $sent: the speed precedes the time")
        inkGapAfter(speed.boundsInRoot)
      }
    }
    assertEquals(gaps[1], gaps[0], 2f, "the same visible gap before the meta: received ${gaps[0]} px, sent ${gaps[1]} px")
  }

  @Test
  fun chatItemViewHandsItsPlaybackToTheFramedMeta() {
    val registry = SaveableStateRegistry(null) { true }
    simplexWindowState.windowState = WindowState(size = DpSize(402.dp, 800.dp))
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalSaveableStateRegistry provides registry) {
          PreviewChatItemView(previewFramedVoiceItem(sent = false))
        }
      }
      assertTrue(onAllNodes(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNodes().isEmpty(), "no speed while stopped")
      pauseMidWay(registry)
      val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode()
      val time = onNodeWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNode()
      assertEquals(textBaseline(time), baseline(speed), 1f, "paused mid-way: the speed is on the time's line")
      assertTrue(speed.boundsInRoot.right <= time.boundsInRoot.left, "paused mid-way: the speed precedes the time")
    }
  }

  @Test
  fun speedGesturesKeepTheMessageMenuClosed() {
    val registry = SaveableStateRegistry(null) { true }
    simplexWindowState.windowState = WindowState(size = DpSize(402.dp, 800.dp))
    val item = previewFramedVoiceItem(sent = false).let { it.copy(file = it.file?.copy(fileSource = CryptoFile.plain("voice.m4a"))) }
    val speedMenu = PlaybackSpeed.main.map { it.text } + "More…"
    val messageMenu = "Info"
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalSaveableStateRegistry provides registry) {
          PreviewChatItemView(item)
        }
      }
      pauseMidWay(registry)
      val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription))
      speed.performTouchInput { click() }
      speed.assert(SemanticsMatcher.expectValue(SemanticsProperties.StateDescription, X1_4.text))
      speed.performTouchInput { longClick() }
      speedMenu.forEach { onNodeWithText(it).assertExists("long press: $it") }
      onNodeWithText(messageMenu).assertDoesNotExist()
      onNodeWithText(X0_7.text).performClick()
      speed.assert(SemanticsMatcher.expectValue(SemanticsProperties.StateDescription, X0_7.text))
      speed.performMouseInput { rightClick() }
      speedMenu.forEach { onNodeWithText(it).assertExists("right click: $it") }
      onNodeWithText(messageMenu).assertDoesNotExist()
      onNodeWithText(X2.text).performClick()
      speed.assert(SemanticsMatcher.expectValue(SemanticsProperties.StateDescription, X2.text))
      onNodeWithText(previewTime(), useUnmergedTree = true).performTouchInput { longClick() }
      onNodeWithText(messageMenu).assertExists("a long press beside the speed opens the message menu")
    }
  }

  private fun ComposeUiTest.pauseMidWay(registry: SaveableStateRegistry) {
    @Suppress("UNCHECKED_CAST")
    val zeros = registry.performSave().values.flatten().filterIsInstance<MutableState<*>>().filter { it.value == 0 }.map { it as MutableState<Int> }
    val progress = zeros.filter { state ->
      runOnIdle { state.value = 8_000 }
      onAllNodesWithText("00:08", useUnmergedTree = true).fetchSemanticsNodes().isNotEmpty().also { runOnIdle { state.value = 0 } }
    }
    assertEquals(1, progress.size, "the saved progress that the voice time shows, which the player writes")
    runOnIdle { progress.single().value = 8_000 }
  }

  private fun ComposeUiTest.inkGapAfter(bounds: Rect): Float {
    val pixels = onRoot().captureToImage().toPixelMap()
    val rows = bounds.top.toInt() until bounds.bottom.toInt()
    val start = bounds.right.toInt() + 1
    val ground = pixels[start, bounds.center.y.toInt()]
    val ink = (start until pixels.width).first { x -> rows.any { y -> differs(pixels[x, y], ground) } }
    return ink - bounds.right
  }

  private fun differs(a: Color, b: Color): Boolean =
    abs(a.red - b.red) + abs(a.green - b.green) + abs(a.blue - b.blue) > 0.3f

  private fun <T : Any> framedVoice(sent: Boolean, playing: Boolean, read: ComposeUiTest.() -> T): T {
    var result: T? = null
    simplexWindowState.windowState = WindowState(size = DpSize(402.dp, 800.dp))
    runComposeUiTest {
      setContent {
        Box(Modifier.width(402.dp), contentAlignment = if (sent) Alignment.CenterEnd else Alignment.CenterStart) {
          PreviewFramedVoice(sent, playing, quote = "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor")
        }
      }
      result = read()
    }
    return result!!
  }

  @Test
  fun framedFlatRowShowsTheSpeedInTheTimesPlace() {
    val quote = "Loremipsumdolorsitamet".repeat(6)
    for (sent in listOf(false, true)) {
      for (showTimestamp in listOf(true, false)) {
        val case = "sent $sent, time ${if (showTimestamp) "shown" else "hidden"}"
        val (stopped, timeLeft) = framedFlatRow(sent, playing = false, showTimestamp, quote) {
          assertTrue(onAllNodes(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNodes().isEmpty(), "$case: no speed while stopped")
          framedFlatPlaces("00:21", quote) to onAllNodesWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNodes().singleOrNull()?.boundsInRoot?.left
        }
        framedFlatRow<Unit>(sent, playing = true, showTimestamp, quote) {
          assertEquals(stopped, framedFlatPlaces("00:08", quote), "$case: the row, the quote, the voice time and the status keep their places")
          val speed = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode()
          assertEquals(textBaseline(onNodeWithText("00:08", useUnmergedTree = true).fetchSemanticsNode()), baseline(speed), 1f, "$case: the speed is on the time's line")
          if (showTimestamp) {
            assertEquals(timeLeft!!, speed.boundsInRoot.left, 1f, "$case: the speed starts where the time started")
            assertTrue(onAllNodesWithText(previewTime()).fetchSemanticsNodes().isEmpty(), "$case: the speed takes the time's place")
          } else if (sent) {
            assertTrue(speed.boundsInRoot.right <= statusBounds().first(), "$case: the speed precedes the status")
          }
        }
      }
    }
  }

  private fun <T : Any> framedFlatRow(sent: Boolean, playing: Boolean, showTimestamp: Boolean, quote: String, read: ComposeUiTest.() -> T): T {
    var result: T? = null
    simplexWindowState.windowState = WindowState(size = DpSize(402.dp, 800.dp))
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
          Box(Modifier.width(402.dp).testTag("row")) {
            PreviewFramedVoice(sent, playing, quote, showTimestamp, status = if (sent) CIStatus.SndErrorAuth() else CIStatus.RcvRead())
          }
        }
      }
      result = read()
    }
    return result!!
  }

  private fun ComposeUiTest.framedFlatPlaces(time: String, quote: String): List<Any> = listOf(
    onNodeWithTag("row").fetchSemanticsNode().boundsInRoot,
    onNodeWithText(quote, substring = true, useUnmergedTree = true).fetchSemanticsNode().boundsInRoot,
    onNodeWithText(time, useUnmergedTree = true).fetchSemanticsNode().boundsInRoot.topLeft,
    statusBounds()
  )

  private fun ComposeUiTest.statusBounds(): List<Int> {
    val pixels = onRoot().captureToImage().toPixelMap()
    val red = (0 until pixels.width).flatMap { x -> (0 until pixels.height).filter { y -> inks(pixels[x, y], Color.Red) }.map { y -> x to y } }
    return if (red.isEmpty()) listOf() else listOf(red.minOf { it.first }, red.maxOf { it.first }, red.minOf { it.second }, red.maxOf { it.second })
  }

  @Test
  fun flatRowKeepsTheStatusInPlaceOfTheTime() {
    for (sent in listOf(false, true)) {
      val (stopped, playing1x, playing14x) = listOf(false to X1, true to X1, true to X1_4).map { (playing, speed) -> metaColumns(sent, playing, speed) }
      if (sent) {
        for (playing in listOf(playing1x, playing14x)) {
          assertEquals(stopped.first(), playing.firstOrNull(), "sent: the status keeps its place")
          assertTrue(playing.size < 20, "sent: the time is replaced, ${playing.size} columns in the meta colour")
        }
      } else {
        assertEquals(listOf<Int>(), playing1x + playing14x, "received: the speed alone")
      }
    }
  }

  @Test
  fun flatRowWithTheTimeHiddenKeepsTheStatusInPlace() {
    val (stopped, playing1x, playing14x) = listOf(false to X1, true to X1, true to X1_4).map { (playing, speed) -> statusAndSpeed(playing, speed) }
    assertEquals(listOf<Int>(), stopped.second, "no speed while stopped")
    for ((row, speed) in listOf(playing1x to X1, playing14x to X1_4)) {
      assertEquals(stopped.first, row.first, "${speed.text}: the status keeps its bounds")
      assertTrue(row.second.isNotEmpty(), "${speed.text}: the speed before the status")
    }
    assertEquals(playing1x.second.last(), playing14x.second.last(), "the speed ends at the same place at 1× and 1.4×")
  }

  private fun statusAndSpeed(playing: Boolean, speed: PlaybackSpeed): Pair<List<Int>, List<Int>> {
    var primary = Color.Unspecified
    val bitmap = Bitmap.makeFromImage(renderScene(width = 402, height = 100) {
      CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
        SimpleXTheme {
          primary = MaterialTheme.colors.primary
          PreviewVoiceMessage(sent = true, playing = playing, progressMs = if (playing) 8_000 else 0, speed = speed, showTimestamp = false, status = CIStatus.SndErrorAuth())
        }
      }
    })
    fun inked(x: Int, y: Int, ink: Color) = inks(Color(bitmap.getColor(x, y)), ink)
    val columns = (0 until 402).filter { x -> (0 until 100).any { y -> inked(x, y, Color.Red) } }
    val rows = (0 until 100).filter { y -> (0 until 402).any { x -> inked(x, y, Color.Red) } }
    val speedColumns = (250 until columns.first()).filter { x -> (0 until 100).any { y -> inked(x, y, primary) } }
    return listOf(columns.first(), columns.last(), rows.first(), rows.last()) to speedColumns
  }

  @Test
  fun flatSpeedTakesTheTimeBox() {
    for (sent in listOf(false, true)) {
      val time = flatRow(sent, playing = false, X1) { onNodeWithText(previewTime(), useUnmergedTree = true).fetchSemanticsNode().boundsInRoot }
      val (speed1x, slider1x) = flatRow(sent, playing = true, X1) { speedAndSlider() }
      val (speed14x, slider14x) = flatRow(sent, playing = true, X1_4) { speedAndSlider() }
      assertEquals(time.left, speed1x.left, 1f, "sent $sent: the speed at 1× starts where the time started")
      assertEquals(time.left, speed14x.left, 1f, "sent $sent: the speed at 1.4× starts where the time started")
      assertEquals(slider1x.right, slider14x.right, 1f, "sent $sent: the slider keeps its end")
    }
  }

  @Test
  fun flatSpeedFitsAShortTime() = withLocale(Locale("es", "ES")) {
    val itemTs = previewDate - 70.minutes
    val shortTime = getTimestampText(itemTs, true)
    assertEquals("9:05", shortTime)
    val label = textWidth(X0_85.text)
    for (sent in listOf(false, true)) {
      val stopped = metaColumns(sent, playing = false, X1, itemTs)
      val playing = metaColumns(sent, playing = true, X0_85, itemTs)
      val time = flatRow(sent, playing = false, X1, itemTs) { onNodeWithText(shortTime, useUnmergedTree = true).fetchSemanticsNode().boundsInRoot }
      val (speed, _) = flatRow(sent, playing = true, X0_85, itemTs) { speedAndSlider() }
      assertTrue(time.width < label, "sent $sent: \"$shortTime\" ${time.width} px is narrower than \"${X0_85.text}\" $label px")
      if (sent) {
        assertEquals(stopped.first(), playing.firstOrNull(), "sent: the status keeps its place")
      }
      assertEquals(time.left, speed.left, 1f, "sent $sent: the speed starts where the time started")
      assertTrue(speed.width >= label, "sent $sent: the speed is complete, ${speed.width} px for $label px")
      assertTrue(speed.right <= 400f, "sent $sent: the speed ends inside the row at ${speed.right}")
    }
  }

  private fun textWidth(text: String): Int {
    var width = 0
    renderScene(width = 200, height = 50) {
      width = rememberTextMeasurer().measure(text, TextStyle(fontSize = 12.sp)).size.width
    }
    return width
  }

  private fun metaColumns(sent: Boolean, playing: Boolean, speed: PlaybackSpeed, itemTs: Instant = previewDate): List<Int> {
    var metaColor = Color.Unspecified
    val bitmap = Bitmap.makeFromImage(renderScene(width = 402, height = 100) {
      metaColor = MaterialTheme.colors.secondary
      CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
        PreviewVoiceMessage(sent = sent, playing = playing, progressMs = if (playing) 8_000 else 0, speed = speed, itemTs = itemTs)
      }
    })
    return (250 until 402).filter { x -> (0 until 100).any { y -> inks(Color(bitmap.getColor(x, y)), metaColor) } }
  }

  private fun inks(pixel: Color, ink: Color): Boolean =
    pixel.alpha > 0.5f && abs(pixel.red - ink.red) < 0.1f && abs(pixel.green - ink.green) < 0.1f && abs(pixel.blue - ink.blue) < 0.1f

  private fun <T : Any> flatRow(sent: Boolean, playing: Boolean, speed: PlaybackSpeed, itemTs: Instant = previewDate, read: ComposeUiTest.() -> T): T {
    var result: T? = null
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
          Box(Modifier.width(402.dp)) {
            PreviewVoiceMessage(sent = sent, playing = playing, progressMs = if (playing) 8_000 else 0, speed = speed, itemTs = itemTs)
          }
        }
      }
      result = read()
    }
    return result!!
  }

  private fun ComposeUiTest.speedAndSlider(): Pair<Rect, Rect> =
    onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot to
      onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.ProgressBarRangeInfo)).fetchSemanticsNode().boundsInRoot

  private fun baseline(node: SemanticsNode): Float =
    node.layoutInfo.coordinates.let { it.positionInRoot().y + it[FirstBaseline] }

  private fun textBaseline(node: SemanticsNode): Float {
    val layouts = mutableListOf<TextLayoutResult>()
    node.config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
    return node.boundsInRoot.top + layouts.single().firstBaseline
  }

  private fun previewTime(): String =
    ChatItem.getSampleData(1, CIDirection.DirectRcv(), previewDate, "", CIStatus.RcvRead()).timestampText

  private fun sliderUnderControls(terminal: Boolean, fontScale: Float, width: Int): Boolean {
    var under: Boolean? = null
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalDensity provides Density(1f, fontScale), LocalChatLayout provides if (terminal) ChatLayoutMode.Terminal else ChatLayoutMode.Classic) {
          SimpleXTheme {
            Box(Modifier.width(width.dp)) {
              PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = X1)
            }
          }
        }
      }
      val play = onNode(hasClickAction() and !SemanticsMatcher.keyIsDefined(SemanticsProperties.StateDescription)).fetchSemanticsNode().boundsInRoot
      val slider = onNode(SemanticsMatcher.keyIsDefined(SemanticsProperties.ProgressBarRangeInfo)).fetchSemanticsNode().boundsInRoot
      assertTrue(slider.width >= 44f, "terminal $terminal, font $fontScale: slider width ${slider.width}")
      under = slider.top >= play.bottom
    }
    return under!!
  }

  private fun placement(terminal: Boolean, sent: Boolean, playing: Boolean, speed: PlaybackSpeed): Pair<Rect, Float> {
    var placed: Pair<Rect, Float>? = null
    val endAligned = sent && !terminal
    runComposeUiTest {
      setContent {
        CompositionLocalProvider(LocalChatLayout provides if (terminal) ChatLayoutMode.Terminal else ChatLayoutMode.Classic) {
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
