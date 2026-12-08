package chat.simplex.common.platform

import chat.simplex.common.model.ChatController.appPrefs

const val TAG = "SIMPLEX"

enum class LogLevel {
  DEBUG, INFO, WARNING, ERROR
}

expect object Log {
  fun d(tag: String, text: String)
  fun e(tag: String, text: String)
  fun i(tag: String, text: String)
  fun w(tag: String, text: String)
}

val debugLogEnabled: Boolean get() = appPrefs.logLevel.get() <= LogLevel.DEBUG && appPrefs.developerTools.get()

inline fun Log.d(tag: String, text: () -> String) {
  if (debugLogEnabled) d(tag, text())
}
