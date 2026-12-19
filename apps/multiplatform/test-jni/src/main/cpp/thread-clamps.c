#include <errno.h>
#include <jni.h>
#include <linux/sched.h>
#include <linux/sched/types.h>
#include <sys/syscall.h>
#include <unistd.h>

JNIEXPORT jint JNICALL
Java_chat_simplex_testjni_ThreadClamps_minimum(JNIEnv *env, jobject self, jint tid) {
  struct sched_attr attr = {0};
  return syscall(__NR_sched_getattr, tid, &attr, sizeof(attr), 0) == 0 ? (jint) attr.sched_util_min : -1;
}

JNIEXPORT jint JNICALL
Java_chat_simplex_testjni_ThreadClamps_setMinimum(JNIEnv *env, jobject self, jint tid, jint minimum) {
  struct sched_attr attr = {.size = sizeof(attr), .sched_flags = SCHED_FLAG_KEEP_ALL | SCHED_FLAG_UTIL_CLAMP_MIN, .sched_util_min = minimum};
  return syscall(__NR_sched_setattr, tid, &attr, 0) == 0 ? 0 : errno;
}
