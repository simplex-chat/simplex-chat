package chat.simplex.common

import androidx.compose.foundation.Image
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.awt.SwingPanel
import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.toComposeImageBitmap
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.unit.Density
import chat.simplex.common.platform.*
import chat.simplex.common.views.helpers.desktopDensityScaleMultiplier
import chat.simplex.common.views.helpers.fontSizeMultiplier
import com.sun.jna.Callback
import com.sun.jna.Library
import com.sun.jna.Native
import com.sun.jna.Pointer
import com.sun.jna.ptr.IntByReference
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext
import java.awt.AWTEvent
import java.awt.Canvas
import java.awt.Graphics
import java.awt.KeyboardFocusManager
import java.awt.Window
import java.awt.event.*
import java.awt.image.BufferedImage
import java.io.File
import javax.swing.SwingUtilities
import kotlin.concurrent.thread

private val qtDir: File? = System.getProperty("compose.application.resources.dir")?.let { File(it, "qt") }

val qtAvailable: Boolean = qtDir?.isDirectory == true

private interface SxQt : Library {
  fun interface EventCallback : Callback {
    fun invoke(event: Int, text: String?)
  }

  fun sxqt_start(qtDir: String, scale: Double, callback: EventCallback): Int
  fun sxqt_attach(parent: Long, width: Int, height: Int, scale: Double)
  fun sxqt_resize(width: Int, height: Int, scale: Double)
  fun sxqt_focus(edge: Int)
  fun sxqt_host_focus(focused: Int)
  fun sxqt_detach()
  fun sxqt_set_zoom(zoom: Double, fontScale: Double)
  fun sxqt_grab(width: IntByReference, height: IntByReference): Pointer?
  fun sxqt_free(pixels: Pointer)
  fun sxqt_key(qtKey: Int, modifiers: Int, text: String)
}

private enum class QtEvent(val code: Int) { Ready(1), TabOut(2), FocusRequest(3), Failed(4) }

private enum class QtFocusEdge(val code: Int) { Current(0), First(1), Last(2) }

private object QtBridge {
  private val dir = qtDir!!
  private val sxqt: SxQt by lazy {
    val library = File(if (desktopPlatform.isWindows()) dir else File(dir, "lib"), System.mapLibraryName("sxqt"))
    Native.load(library.absolutePath, SxQt::class.java, mapOf(Library.OPTION_STRING_ENCODING to "UTF-8"))
  }
  @Volatile private var ready = false
  @Volatile private var canvas: QtCanvas? = null
  @Volatile private var zoom = 1.0 to 1.0
  val lastFrame = mutableStateOf<ImageBitmap?>(null)
  var restoreFocus = false

  private val callback = SxQt.EventCallback { code, text ->
    SwingUtilities.invokeLater {
      when (QtEvent.entries.firstOrNull { it.code == code }) {
        QtEvent.Ready -> {
          Log.i(TAG, "Qt view: first frame $text ms after attach")
          lastFrame.value = null
        }
        QtEvent.TabOut -> canvas?.tabOut(forward = text == "next")
        QtEvent.FocusRequest -> canvas?.let { if (it.isFocusOwner) focus(it, QtFocusEdge.Current) else it.requestFocus(FocusEvent.Cause.MOUSE_EVENT) }
        QtEvent.Failed -> {
          Log.e(TAG, "Qt view: Qt Quick failed: $text")
          ready = false
        }
        null -> {}
      }
    }
  }

  fun start(scale: Double) {
    thread(name = "qt-start", isDaemon = true) {
      val start = System.nanoTime()
      val result = try {
        sxqt.sxqt_start(dir.absolutePath, scale, callback)
      } catch (e: Throwable) {
        Log.e(TAG, "Qt view: ${e.stackTraceToString()}")
        -1
      }
      if (result == 0) {
        Log.i(TAG, "Qt view: Qt started in ${(System.nanoTime() - start) / 1_000_000} ms, the library load included")
        SwingUtilities.invokeLater {
          ready = true
          canvas?.let {
            attachNow(it)
            if (it.isFocusOwner) sxqt.sxqt_focus(QtFocusEdge.Current.code)
          }
        }
      } else {
        Log.e(TAG, "Qt view: start failed with $result")
      }
    }
  }

  fun attach(canvas: QtCanvas) {
    this.canvas = canvas
    if (ready) attachNow(canvas)
  }

  private fun attachNow(canvas: QtCanvas) {
    sxqt.sxqt_set_zoom(zoom.first, zoom.second)
    sxqt.sxqt_host_focus(if (canvas.isFocusOwner) 1 else 0)
    sxqt.sxqt_attach(Native.getComponentID(canvas), canvas.width, canvas.height, canvas.graphicsConfiguration.defaultTransform.scaleX)
  }

  fun setZoom(densityScale: Float, fontScale: Float) {
    zoom = densityScale.toDouble() to fontScale.toDouble()
    if (ready) sxqt.sxqt_set_zoom(zoom.first, zoom.second)
  }

  fun resize(canvas: QtCanvas) {
    if (this.canvas === canvas && ready) {
      sxqt.sxqt_resize(canvas.width, canvas.height, canvas.graphicsConfiguration.defaultTransform.scaleX)
    }
  }

  fun hostFocus(canvas: QtCanvas, focused: Boolean) {
    if (this.canvas === canvas && ready) sxqt.sxqt_host_focus(if (focused) 1 else 0)
  }

  fun focus(canvas: QtCanvas, edge: QtFocusEdge) {
    if (this.canvas === canvas && ready) sxqt.sxqt_focus(edge.code)
  }

  fun key(qtKey: Int, modifiers: Int, text: String) {
    if (ready) sxqt.sxqt_key(qtKey, modifiers, text)
  }

  fun detach(canvas: QtCanvas) {
    if (this.canvas !== canvas) return
    this.canvas = null
    if (ready) {
      sxqt.sxqt_host_focus(0)
      sxqt.sxqt_detach()
    }
  }

  fun cover() {
    restoreFocus = canvas?.focusHeld == true
  }

  fun grab(): ImageBitmap? {
    if (!ready) return null
    val start = System.nanoTime()
    val width = IntByReference()
    val height = IntByReference()
    val pixels = sxqt.sxqt_grab(width, height) ?: return null
    try {
      val image = BufferedImage(width.value, height.value, BufferedImage.TYPE_INT_ARGB)
      image.setRGB(0, 0, width.value, height.value, pixels.getIntArray(0, width.value * height.value), 0, width.value)
      Log.i(TAG, "Qt view: last frame of ${width.value}x${height.value} grabbed in ${(System.nanoTime() - start) / 1_000_000} ms")
      return image.toComposeImageBitmap()
    } finally {
      sxqt.sxqt_free(pixels)
    }
  }
}

fun startQt(scale: Double) = QtBridge.start(scale)

private val xembed = desktopPlatform.isLinux()

private val qtKeys = mapOf(
  KeyEvent.VK_ESCAPE to 0x01000000,
  KeyEvent.VK_BACK_SPACE to 0x01000003,
  KeyEvent.VK_ENTER to 0x01000004,
  KeyEvent.VK_DELETE to 0x01000007,
  KeyEvent.VK_HOME to 0x01000010,
  KeyEvent.VK_END to 0x01000011,
  KeyEvent.VK_LEFT to 0x01000012,
  KeyEvent.VK_UP to 0x01000013,
  KeyEvent.VK_RIGHT to 0x01000014,
  KeyEvent.VK_DOWN to 0x01000015,
  KeyEvent.VK_PAGE_UP to 0x01000016,
  KeyEvent.VK_PAGE_DOWN to 0x01000017,
)

private fun qtModifiers(e: KeyEvent): Int =
  (if (e.isShiftDown) 0x02000000 else 0) or (if (e.isControlDown) 0x04000000 else 0) or (if (e.isAltDown) 0x08000000 else 0)

private class QtCanvas : Canvas() {
  private var pendingTabOut: Boolean? = null
  var focusHeld = false
    private set

  init {
    isFocusable = true
    enableInputMethods(false)
    if (desktopPlatform.isWindows()) enableEvents(AWTEvent.KEY_EVENT_MASK)
    background = java.awt.Color.WHITE
    addFocusListener(object : FocusListener {
      override fun focusGained(e: FocusEvent) {
        focusHeld = true
        QtBridge.hostFocus(this@QtCanvas, true)
        val forward = pendingTabOut
        pendingTabOut = null
        if (forward != null) traverse(forward) else QtBridge.focus(this@QtCanvas, focusEdge(e.cause))
      }

      override fun focusLost(e: FocusEvent) {
        if (!e.isTemporary && e.oppositeComponent !is Window) focusHeld = false
        QtBridge.hostFocus(this@QtCanvas, false)
      }
    })
    addComponentListener(object : ComponentAdapter() {
      override fun componentResized(e: ComponentEvent) = QtBridge.resize(this@QtCanvas)
    })
    addHierarchyListener { e ->
      if ((e.changeFlags and HierarchyEvent.SHOWING_CHANGED.toLong()) != 0L && isShowing) {
        QtBridge.attach(this)
        if (QtBridge.restoreFocus) {
          QtBridge.restoreFocus = false
          requestFocus(FocusEvent.Cause.ACTIVATION)
        }
      }
    }
  }

  override fun addNotify() {
    if (xembed) System.setProperty("sun.awt.xembedserver", "true")
    try {
      super.addNotify()
    } finally {
      if (xembed) System.clearProperty("sun.awt.xembedserver")
    }
  }

  override fun removeNotify() {
    QtBridge.detach(this)
    super.removeNotify()
  }

  override fun paint(g: Graphics) {}

  override fun update(g: Graphics) {}

  override fun requestFocus() {}

  override fun processKeyEvent(e: KeyEvent) {
    when (e.id) {
      KeyEvent.KEY_TYPED ->
        if (!e.isControlDown && !e.isAltDown && !Character.isISOControl(e.keyChar)) QtBridge.key(0, qtModifiers(e), e.keyChar.toString())
      KeyEvent.KEY_PRESSED -> {
        val shortcut = (e.isControlDown || e.isAltDown) && (e.keyCode in KeyEvent.VK_A..KeyEvent.VK_Z || e.keyCode in KeyEvent.VK_0..KeyEvent.VK_9)
        val key = qtKeys[e.keyCode] ?: e.keyCode.takeIf { shortcut }
        if (key != null) QtBridge.key(key, qtModifiers(e), "")
      }
    }
    e.consume()
  }

  fun tabOut(forward: Boolean) {
    if (isFocusOwner) {
      traverse(forward)
    } else {
      pendingTabOut = forward
      requestFocus(FocusEvent.Cause.UNKNOWN)
    }
  }

  private fun traverse(forward: Boolean) {
    val manager = KeyboardFocusManager.getCurrentKeyboardFocusManager()
    if (forward) manager.focusNextComponent(this) else manager.focusPreviousComponent(this)
  }
}

private fun focusEdge(cause: FocusEvent.Cause): QtFocusEdge = when (cause) {
  FocusEvent.Cause.TRAVERSAL_FORWARD -> QtFocusEdge.First
  FocusEvent.Cause.TRAVERSAL_BACKWARD -> QtFocusEdge.Last
  else -> QtFocusEdge.Current
}

@Composable
fun QtView(covered: Boolean, modifier: Modifier) {
  val zoom = desktopDensityScaleMultiplier
  val fontScale = fontSizeMultiplier
  LaunchedEffect(zoom, fontScale) { QtBridge.setZoom(zoom, fontScale) }
  var shown by remember { mutableStateOf(!covered) }
  LaunchedEffect(covered) {
    if (covered) {
      QtBridge.cover()
      QtBridge.lastFrame.value = withContext(Dispatchers.IO) { QtBridge.grab() }
    }
    shown = !covered
  }
  Box(modifier) {
    QtBridge.lastFrame.value?.let { Image(it, null, Modifier.fillMaxSize(), contentScale = ContentScale.FillBounds) }
    val window = simplexWindowState.window
    if (shown && window != null) {
      val windowDensity = Density(window.graphicsConfiguration.defaultTransform.scaleX.toFloat(), LocalDensity.current.fontScale)
      CompositionLocalProvider(LocalDensity provides windowDensity) {
        SwingPanel(factory = { QtCanvas() }, modifier = Modifier.fillMaxSize())
      }
    }
  }
}
