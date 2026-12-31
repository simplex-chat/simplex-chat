package chat.simplex.common.platform

import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.snapshotFlow
import androidx.compose.runtime.withFrameNanos
import chat.simplex.common.model.*
import chat.simplex.common.simplexWindowState
import chat.simplex.common.views.call.RcvCallInvitation
import chat.simplex.common.views.database.deleteOldChatArchive
import chat.simplex.common.views.helpers.*
import kotlinx.coroutines.channels.Channel
import java.util.*
import chat.simplex.res.*
import java.io.File
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference

actual val appPlatform = AppPlatform.DESKTOP

actual val deviceName = generalGetString(MR.strings.desktop_device)

actual fun isAppVisibleAndFocused() = simplexWindowState.windowFocused.value

actual fun isUiUpdateRunning(): Boolean = runningUiUpdateDir() != null

actual fun isMainThread(): Boolean = java.awt.EventQueue.isDispatchThread()

private val waiter = AtomicReference<AtomicBoolean?>(null)
internal val modelPassRequests = Channel<Unit>(Channel.CONFLATED)

actual fun startModelWake() {
  val stop = AtomicBoolean(false)
  if (!waiter.compareAndSet(null, stop)) return
  Thread({
    val seen = LongArray(2)
    requestModelPass()
    while (!stop.get()) if (chatModelWait(seen) == 1) requestModelPass()
  }, "simplex-model-wake").apply { isDaemon = true; start() }
}

actual fun stopModelWake() {
  val stop = waiter.getAndSet(null) ?: return
  stop.set(true)
  chatModelWaitCancel()
}

actual fun requestModelPass() {
  modelPassRequests.trySend(Unit)
}

@Composable
fun ModelPasses() {
  LaunchedEffect(Unit) {
    while (true) {
      modelPassRequests.receive()
      while (withFrameNanos { ModelStore.pass() }) {}
    }
  }
  LaunchedEffect(Unit) {
    snapshotFlow { simplexWindowState.windowVisible.value && !simplexWindowState.windowState.isMinimized }
      .collect { rendering -> if (!rendering) ModelStore.endDeferred() }
  }
}

@Suppress("ConstantLocale")
val defaultLocale: Locale = Locale.getDefault()

fun initApp() {
  ntfManager = object : NtfManager() {
    override fun notifyCallInvitation(invitation: RcvCallInvitation): Boolean = chat.simplex.common.model.NtfManager.notifyCallInvitation(invitation)
    override fun hasNotificationsForChat(chatId: String): Boolean = chat.simplex.common.model.NtfManager.hasNotificationsForChat(chatId)
    override fun cancelNotificationsForChat(chatId: String) = chat.simplex.common.model.NtfManager.cancelNotificationsForChat(chatId)
    override fun cancelNotificationsForUser(userId: Long) = chat.simplex.common.model.NtfManager.cancelNotificationsForUser(userId)
    override fun displayNotification(user: UserLike, chatId: String, displayName: String, msgText: String, image: String?, actions: List<Pair<NotificationAction, () -> Unit>>) = chat.simplex.common.model.NtfManager.displayNotification(user, chatId, displayName, msgText, image, actions)
    override fun androidCreateNtfChannelsMaybeShowAlert() {}
    override fun cancelCallNotification() {}
    override fun cancelAllNotifications() = chat.simplex.common.model.NtfManager.cancelAllNotifications()
    override fun showMessage(title: String, text: String) = chat.simplex.common.model.NtfManager.showMessage(title, text)
  }
  applyAppLocale()
  deleteOldChatArchive()
  if (DatabaseUtils.ksSelfDestructPassword.get() == null) {
    initChatControllerOnStart()
  }
  // LALAL
  //testCrypto()
}

//fun discoverVlcLibs(path: String) {
//  uk.co.caprica.vlcj.binding.LibC.INSTANCE.setenv("VLC_PLUGIN_PATH", path, 1)
//}

private fun applyAppLocale() {
  val lang = ChatController.appPrefs.appLanguage.get()
  if (lang == null || lang == Locale.getDefault().language) return
  Locale.setDefault(Locale.forLanguageTag(lang))
}
