#include <jni.h>
#include <signal.h>
#include <string.h>

static struct sigaction saved;

JNIEXPORT jint JNICALL
Java_chat_simplex_testjni_SignalHandlers_deadlineSignal(JNIEnv *env, jobject self) {
  return SIGRTMAX - 4;
}

JNIEXPORT jboolean JNICALL
Java_chat_simplex_testjni_SignalHandlers_ignore(JNIEnv *env, jobject self, jint number) {
  struct sigaction ignore;
  memset(&ignore, 0, sizeof(ignore));
  ignore.sa_handler = SIG_IGN;
  sigemptyset(&ignore.sa_mask);
  return sigaction(number, &ignore, &saved) == 0;
}

JNIEXPORT jboolean JNICALL
Java_chat_simplex_testjni_SignalHandlers_restore(JNIEnv *env, jobject self, jint number) {
  return sigaction(number, &saved, NULL) == 0;
}
