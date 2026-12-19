package chat.simplex.testjni

object ThreadClamps {
  init {
    System.loadLibrary("test-jni")
  }

  external fun minimum(tid: Int): Int

  external fun setMinimum(tid: Int, minimum: Int): Int
}
