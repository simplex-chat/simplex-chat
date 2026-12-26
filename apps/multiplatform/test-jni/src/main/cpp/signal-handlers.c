#include <dlfcn.h>
#include <jni.h>
#include <signal.h>
#include <string.h>
#include <unistd.h>

static struct sigaction saved;

JNIEXPORT jint JNICALL
Java_chat_simplex_testjni_SignalHandlers_deadlineSignal(JNIEnv *env, jobject self) {
  struct sigaction installed;
  Dl_info info;
  int number;
  for (number = SIGRTMIN; number <= SIGRTMAX; number++)
    if (sigaction(number, NULL, &installed) == 0 && dladdr((void *) installed.sa_sigaction, &info) != 0 && info.dli_fname != NULL &&
        strstr(info.dli_fname, "libsimplex") != NULL)
      return number;
  return -1;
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

JNIEXPORT jboolean JNICALL
Java_chat_simplex_testjni_SignalHandlers_send(JNIEnv *env, jobject self, jint tid, jint number) {
  return tgkill(getpid(), tid, number) == 0;
}
