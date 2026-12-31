package chat.simplex.common.platform

import android.annotation.SuppressLint
import android.content.Context
import android.net.LocalServerSocket
import android.os.Handler
import android.os.Looper
import android.os.MessageQueue.OnFileDescriptorEventListener.EVENT_INPUT
import android.os.ParcelFileDescriptor
import android.system.ErrnoException
import android.system.Os
import android.util.Log
import android.view.Choreographer
import androidx.activity.ComponentActivity
import androidx.fragment.app.FragmentActivity
import androidx.work.Configuration
import androidx.work.WorkManager
import chat.simplex.common.model.ModelStore
import java.io.*
import java.lang.ref.WeakReference
import java.util.*
import java.util.concurrent.Semaphore
import java.util.concurrent.atomic.AtomicReference
import kotlin.concurrent.thread

actual val appPlatform = AppPlatform.ANDROID

actual val deviceName = android.os.Build.MODEL

var isAppOnForeground: Boolean = false

@Suppress("ConstantLocale")
val defaultLocale: Locale = Locale.getDefault()

actual fun isAppVisibleAndFocused(): Boolean = isAppOnForeground

// the manifest declares the scheme
actual fun appLinkSchemeRegistered(): Boolean = true

actual fun isUiUpdateRunning(): Boolean = false

actual fun isMainThread(): Boolean = Looper.getMainLooper().isCurrentThread

private val wakeFd = AtomicReference<ParcelFileDescriptor?>(null)
private val mainHandler = Handler(Looper.getMainLooper())
private var passRequested = false

actual fun startModelWake() {
  val raw = chatModelEventFd()
  val fd = try {
    if (raw < 0) throw IOException("no eventfd")
    ParcelFileDescriptor.fromFd(raw)
  } catch (e: IOException) {
    Log.e(TAG, "model wake: ${e.message}")
    return
  }
  if (!wakeFd.compareAndSet(null, fd)) return fd.close()
  mainHandler.post {
    if (wakeFd.get() !== fd) return@post
    Looper.myQueue().addOnFileDescriptorEventListener(fd.fileDescriptor, EVENT_INPUT) { d, _ ->
      try {
        Os.read(d, ByteArray(8), 0, 8)
      } catch (e: ErrnoException) {
        Log.e(TAG, "model wake: ${e.message}")
      }
      requestModelPass()
      EVENT_INPUT
    }
    requestModelPass()
  }
}

actual fun requestModelPass() {
  if (passRequested) return
  passRequested = true
  Choreographer.getInstance().postFrameCallback {
    passRequested = false
    if (ModelStore.pass()) requestModelPass()
  }
}

actual fun stopModelWake() {
  val fd = wakeFd.getAndSet(null) ?: return
  mainHandler.post {
    Looper.myQueue().removeOnFileDescriptorEventListener(fd.fileDescriptor)
    fd.close()
  }
}

@SuppressLint("StaticFieldLeak")
lateinit var androidAppContext: Context
var mainActivity: WeakReference<FragmentActivity> = WeakReference(null)
var callActivity: WeakReference<ComponentActivity> = WeakReference(null)

fun initHaskell(packageName: String) {
  val s = Semaphore(0)
  thread(name="stdout/stderr pipe") {
    Log.d(TAG, "starting server")
    val server: LocalServerSocket
    try {
      server = LocalServerSocket(packageName)
    } catch (e: IOException) {
      Log.e(TAG, e.stackTraceToString())
      Log.e(TAG, "Unable to setup local server socket. Contact developers")
      s.release()
      // Will not have logs from backend
      return@thread
    }
    Log.d(TAG, "started server")
    s.release()
    val receiver = server.accept()
    Log.d(TAG, "started receiver")
    val logbuffer = FifoQueue<String>(500)
    if (receiver != null) {
      val inStream = receiver.inputStream
      val inStreamReader = InputStreamReader(inStream)
      val input = BufferedReader(inStreamReader)
      Log.d(TAG, "starting receiver loop")
      while (true) {
        val line = input.readLine() ?: break
        Log.w(TAG, "(stdout/stderr) $line")
        logbuffer.add(line)
      }
      Log.w(TAG, "exited receiver loop")
    }
  }

  System.loadLibrary("app-lib")

  s.acquire()
  pipeStdOutToSocket(packageName)

  initHS()
}

fun Context.getWorkManagerInstance(): WorkManager {
  // https://github.com/OneSignal/OneSignal-Android-SDK/pull/2052/files
  // https://github.com/OneSignal/OneSignal-Android-SDK/issues/1672
  if (!WorkManager.isInitialized()) {
    try {
      WorkManager.initialize(this, Configuration.Builder().build())
    } catch (e: IllegalStateException) {
      Log.e(TAG, "Error initializing WorkManager: ${e.stackTraceToString()}")
    }
  }
  return WorkManager.getInstance(this)
}
