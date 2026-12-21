package chat.simplex.testjni

object SignalHandlers {
  init {
    System.loadLibrary("test-jni")
  }

  external fun deadlineSignal(): Int

  external fun ignore(signal: Int): Boolean

  external fun restore(signal: Int): Boolean

  external fun send(tid: Int, signal: Int): Boolean
}
