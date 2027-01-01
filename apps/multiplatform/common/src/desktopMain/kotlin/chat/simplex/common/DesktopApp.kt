package chat.simplex.common

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.awt.ComposeWindow
import androidx.compose.ui.input.key.*
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.*
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.DEFAULT_START_MODAL_WIDTH
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.TerminalView
import chat.simplex.common.views.chat.item.addPinchListener
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.*
import kotlinx.coroutines.flow.first
import java.awt.Desktop
import java.awt.Frame
import java.awt.desktop.AppReopenedListener
import java.awt.event.WindowEvent
import java.awt.event.WindowFocusListener
import java.io.File
import kotlin.system.exitProcess

val simplexWindowState = SimplexWindowState()

fun showApp() {
  // Probe SystemTray off the EDT — the lazy's first read would otherwise block the
  // EDT during composition; JDK-8322750's GNOME detection forks a subprocess.
  trayIsAvailable
  var crashes = 0
  while (true) {
    val closedByError = mutableStateOf(false)
    application(exitProcessOnExit = false) {
      CompositionLocalProvider(
        LocalWindowExceptionHandlerFactory provides WindowExceptionHandlerFactory { window ->
          WindowExceptionHandler { e ->
            AlertManager.shared.showAlertMsg(
              title = generalGetString(MR.strings.app_was_crashed),
              text = e.stackTraceToString(),
              shareText = true
            )
            Log.e(TAG, "App crashed, thread name: " + Thread.currentThread().name + ", exception: " + e.stackTraceToString())
            if (++crashes > 1) failUnconfirmedUiUpdate()
            // Must precede dispatchEvent — handleCloseRequest reads this flag.
            closedByError.value = true
            window.dispatchEvent(WindowEvent(window, WindowEvent.WINDOW_CLOSING))
            includeMoreFailedComposables()
            // If the left side of screen has open modal, it's probably caused the crash
            if (ModalManager.start.hasModalsOpen()) {
              ModalManager.start.closeModal()
            } else if (ModalManager.center.hasModalsOpen() || ModalManager.end.hasModalsOpen()) {
              ModalManager.center.closeModal()
              ModalManager.end.closeModal()
              // Better to not close fullscreen since it can contain passcode
            } else {
              // The last possible cause that can be closed
              withApi {
                withContext(Dispatchers.Main) {
                  chatModel.chatId.value = null
                  chatModel.chatsContext.chatItems.clearAndNotify()
                }
                withContext(Dispatchers.Main) {
                  chatModel.secondaryChatsContext.value = null
                }
              }
            }
            chatModel.activeCall.value?.let {
              withBGApi {
                chatModel.callManager.endCall(it)
              }
            }
          }
        }
      ) {
        SimplexTray()
        AppWindow(closedByError)
      }
      val reloading = simplexWindowState.reloading.value
      LaunchedEffect(reloading) {
        if (reloading) exitApplication()
      }
    }
    if (!closedByError.value) break
  }
  keepConfirmedUiUpdate()
  if (!simplexWindowState.reloading.value) exitProcess(0)
}

fun uiReloadRefusal(): StringResource? = when {
  chatModel.activeCall.value != null || chatModel.activeCallInvitation.value != null -> MR.strings.reload_ui_refused_call
  !chatModel.controller.hasChatCtrl() || chatModel.chatRunning.value != true -> MR.strings.reload_ui_refused_chat_stopped
  DatabaseUtils.ksSelfDestructPassword.get() != null -> MR.strings.reload_ui_refused_self_destruct
  !uiReloadable() -> MR.strings.reload_ui_refused_no_installed_ui
  else -> null
}

fun reloadUiOrAlert() {
  val refusal = uiReloadRefusal()
  if (refusal != null) AlertManager.shared.showAlertMsg(MR.strings.reload_ui_refused_title, refusal) else reloadUi()
}

fun reloadUi(): Boolean {
  if (uiReloadRefusal() != null) return false
  stopUpdateChecker()
  AudioPlayer.stop()
  VideoPlayerHolder.stopAll()
  chatModel.controller.handOffForReload()
  handOffSingleInstance()
  removeReopenHandler()
  uiReloadRequested = true
  simplexWindowState.reloading.value = true
  return true
}

@Composable
private fun ApplicationScope.AppWindow(closedByError: MutableState<Boolean>) {
  // Creates file if not exists; comes with proper defaults
  val state = getStoredWindowState()
  val windowState: WindowState = rememberWindowState(
    placement = WindowPlacement.Floating,
    width = state.width.dp,
    height = state.height.dp,
    position = WindowPosition(state.x.dp, state.y.dp)
  )

  val storingJob: MutableState<Job> = remember { mutableStateOf(Job()) }
  LaunchedEffect(
    windowState.position.x.value,
    windowState.position.y.value,
    windowState.size.width.value,
    windowState.size.height.value
  ) {
    storingJob.value.cancel()
    storingJob.value = launch {
      delay(1000L)
      storeWindowState(
        WindowPositionSize(
          x = windowState.position.x.value.toInt(),
          y = windowState.position.y.value.toInt(),
          width = windowState.size.width.value.toInt(),
          height = windowState.size.height.value.toInt()
        )
      )
    }
  }

  simplexWindowState.windowState = windowState
  // Reload all strings in all @Composable's after language change at runtime
  if (remember { ChatController.appPrefs.appLanguage.state }.value != "") {
    Window(state = windowState, visible = simplexWindowState.windowVisible.value, icon = painterResource(MR.images.ic_simplex), onCloseRequest = { handleCloseRequest(closedByError) }, onKeyEvent = {
      if (it.key == Key.Escape && it.type == KeyEventType.KeyUp) {
        simplexWindowState.backstack.lastOrNull()?.invoke() != null
      } else {
        false
      }
    }, title = "SimpleX") {
//      val hardwareAccelerationDisabled = remember { listOf(GraphicsApi.SOFTWARE_FAST, GraphicsApi.SOFTWARE_COMPAT, GraphicsApi.UNKNOWN).contains(window.renderApi) }
      simplexWindowState.window = window
      val parentUriHandler = LocalUriHandler.current
      CompositionLocalProvider(LocalUriHandler provides remember { desktopUriHandler(desktopPlatform, thisInstallation(), parentUriHandler, ::runProcess, ::startProcess, ::windowsSchemeHasApp, ::windowsShellOpen) }) {
        AppScreen()
      }
      if (simplexWindowState.openDialog.isAwaiting) {
        FileDialogChooser(
          title = "SimpleX",
          isLoad = true,
          params = simplexWindowState.openDialog.params,
          onResult = {
            simplexWindowState.openDialog.onResult(it.firstOrNull())
          }
        )
      }

      if (simplexWindowState.openMultipleDialog.isAwaiting) {
        FileDialogChooser(
          title = "SimpleX",
          isLoad = true,
          params = simplexWindowState.openMultipleDialog.params,
          onResult = {
            simplexWindowState.openMultipleDialog.onResult(it)
          }
        )
      }

      if (simplexWindowState.saveDialog.isAwaiting) {
        FileDialogChooser(
          title = "SimpleX",
          isLoad = false,
          params = simplexWindowState.saveDialog.params,
          onResult = { simplexWindowState.saveDialog.onResult(it.firstOrNull()) }
        )
      }
      val toasts = remember { simplexWindowState.toasts }
      val toast = toasts.firstOrNull()
      if (toast != null) {
        SimpleXTheme {
          Box(Modifier.fillMaxSize().padding(bottom = 20.dp), contentAlignment = Alignment.BottomCenter) {
            Text(
              escapedHtmlToAnnotatedString(toast.first, LocalDensity.current),
              Modifier.background(MaterialTheme.colors.primary, RoundedCornerShape(100)).padding(vertical = 5.dp, horizontal = 10.dp),
              color = MaterialTheme.colors.onPrimary,
              style = MaterialTheme.typography.body1
            )
          }
        }
        // Shows toast in insertion order with preferred delay per toast. New one will be shown once previous one expires
        LaunchedEffect(toast, toasts.size) {
          delay(toast.second)
          simplexWindowState.toasts.removeFirstOrNull()
        }
      }
      var windowFocused by remember { simplexWindowState.windowFocused }
      val showCallView = ChatModel.showCallView.value
      LaunchedEffect(windowFocused, showCallView) {
        val delay = ChatController.appPrefs.laLockDelay.get()
        if (!windowFocused && !showCallView && ChatModel.showAuthScreen.value && delay > 0) {
          delay(delay * 1000L)
          // Trigger auth state check when delay ends (and if it ends)
          AppLock.recheckAuthState()
        }
      }
      LaunchedEffect(Unit) {
        window.addWindowFocusListener(object: WindowFocusListener {
          override fun windowGainedFocus(p0: WindowEvent?) {
            windowFocused = true
            AppLock.recheckAuthState()
          }

          override fun windowLostFocus(p0: WindowEvent?) {
            windowFocused = false
            AppLock.appWasHidden()
          }
        })
        if (desktopPlatform.isMac()) addPinchListener(window.rootPane)
      }
      LaunchedEffect(Unit) {
        snapshotFlow { chatModel.chatRunning.value }.first { it == true }
        delay(UI_UPDATE_CONFIRM_DELAY)
        confirmUiUpdate()
      }
    }
  }
  // Reload all strings in all @Composable's after language change at runtime
  if (remember { ChatController.appPrefs.developerTools.state }.value && remember { ChatController.appPrefs.terminalAlwaysVisible.state }.value && remember { ChatController.appPrefs.appLanguage.state }.value != "") {
    var hiddenUntilRestart by remember { mutableStateOf(false) }
    if (!hiddenUntilRestart) {
      val cWindowState = rememberWindowState(placement = WindowPlacement.Floating, width = DEFAULT_START_MODAL_WIDTH * fontSizeSqrtMultiplier, height =
      768.dp)
      Window(state = cWindowState, onCloseRequest = { hiddenUntilRestart = true }, title = stringResource(MR.strings.chat_console)) {
        val data = remember { ModalData() }
        SimpleXTheme {
          CompositionLocalProvider(LocalAppBarHandler provides data.appBarHandler) {
            ModalView({ hiddenUntilRestart = true }) {
              TerminalView(true)
            }
            ModalManager.floatingTerminal.showInView()
            DisposableEffect(Unit) {
              onDispose {
                ModalManager.floatingTerminal.closeModals()
              }
            }
          }
        }
      }
    }
  }
}

// Not invoked for macOS Cmd+Q — that goes through the QuitHandler of keepConfirmedUiUpdateOnQuit and
// exits the process directly. Intentional: Cmd+Q is canonical "always quit" on macOS.
private fun ApplicationScope.handleCloseRequest(closedByError: MutableState<Boolean>) {
  // Crash dispatch — bypass user-facing policy and exit; outer loop will restart.
  if (closedByError.value) {
    exitApplication()
    return
  }
  val pref = ChatController.appPrefs.closeBehavior
  when (pref.get()) {
    CloseBehavior.Quit -> exitApplication()
    CloseBehavior.MinimizeToTray -> if (trayIsAvailable && singleInstanceLock) {
      simplexWindowState.windowVisible.value = false
    } else exitApplication()
    CloseBehavior.Ask -> if (trayIsAvailable && singleInstanceLock) {
      requestCloseBehavior()
    } else {
      // Tray unavailable — Minimize is not a real option; remember Quit and exit.
      pref.set(CloseBehavior.Quit)
      exitApplication()
    }
  }
}

fun showWindow() {
  simplexWindowState.windowVisible.value = true
  simplexWindowState.window?.apply {
    // During a crash restart this is the disposed window, and showing it would bring it back.
    if (!isDisplayable) return
    // Clear ICONIFIED so a minimized window un-minimizes; preserves MAXIMIZED_BOTH
    // when set. toFront() alone does not un-minimize on any AWT platform.
    extendedState = extendedState and Frame.ICONIFIED.inv()
    // The window is made visible before the activation below; the next recomposition would be too late.
    isVisible = true
    toFront()
    requestFocus()
    if (desktopPlatform.isLinux()) requestX11Activation(this)
    // toFront() does not activate the app on macOS, so the window stayed behind the active app's windows
    if (desktopPlatform.isMac()) Desktop.getDesktop().requestForeground(true)
  }
}

private val reopenListener = AppReopenedListener { showWindow() }

// macOS sends a reopen event on a Dock click; without a listener the JDK drops it and no window is shown
fun installReopenHandler() {
  if (!Desktop.isDesktopSupported()) return
  val desktop = Desktop.getDesktop()
  if (!desktop.isSupported(Desktop.Action.APP_EVENT_REOPENED)) return
  desktop.addAppEventListener(reopenListener)
}

// The JDK adds listeners, so after a UI reload it would keep this one and the old UI's classes with it
private fun removeReopenHandler() {
  if (desktopPlatform.isMac() && Desktop.isDesktopSupported()) Desktop.getDesktop().removeAppEventListener(reopenListener)
}

class SimplexWindowState {
  lateinit var windowState: WindowState
  val backstack = mutableStateListOf<() -> Unit>()
  val openDialog = DialogState<File?>()
  val openMultipleDialog = DialogState<List<File>>()
  val saveDialog = DialogState<File?>()
  val toasts = mutableStateListOf<Pair<String, Long>>()
  var windowFocused = mutableStateOf(true)
  val windowVisible = mutableStateOf(true)
  var window: ComposeWindow? = null
  val reloading = mutableStateOf(false)
}

data class DialogParams(
  val filename: String? = null,
  val allowMultiple: Boolean = false,
  val fileFilter: ((File?) -> Boolean)? = null,
  val fileFilterDescription: String = "",
)

class DialogState<T> {
  private var onResult: CompletableDeferred<T>? by mutableStateOf(null)
  var params = DialogParams()
  val isAwaiting get() = onResult != null

  suspend fun awaitResult(params: DialogParams = DialogParams()): T {
    onResult = CompletableDeferred()
    this.params = params
    val result = onResult!!.await()
    onResult = null
    return result
  }

  fun onResult(result: T) = onResult!!.complete(result)
}
