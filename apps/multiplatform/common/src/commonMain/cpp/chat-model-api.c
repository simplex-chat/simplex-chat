#include <jni.h>
#include "chat_model.h"

static jclass objectClass;

static jobjectArray model_reads(JNIEnv *env, int r, const chat_model_read *reads, int count, jintArray knownArray) {
    jsize types = (*env)->GetArrayLength(env, knownArray);
    jint *known = (*env)->GetIntArrayElements(env, knownArray, NULL);
    jlongArray headArray = (*env)->NewLongArray(env, 2 + types + 5 * count);
    jlong *head = (*env)->GetLongArrayElements(env, headArray, NULL);
    head[0] = r;
    head[1] = count;
    jsize buffers = 0;
    for (jsize t = 0; t < types; t++) {
        int size = 0;
        jint n = known[t];
        while (chat_model_chunk(t, n, &size) != NULL) n++;
        head[2 + t] = n;
        buffers += n - known[t];
    }
    for (int i = 0; i < count; i++) {
        head[2 + types + 5 * i] = reads[i].type;
        head[3 + types + 5 * i] = reads[i].chunk;
        head[4 + types + 5 * i] = reads[i].off;
        head[5 + types + 5 * i] = reads[i].size;
        head[6 + types + 5 * i] = reads[i].zone;
    }
    if (objectClass == NULL) objectClass = (jclass)(*env)->NewGlobalRef(env, (*env)->FindClass(env, "java/lang/Object"));
    jobjectArray result = (*env)->NewObjectArray(env, 1 + buffers, objectClass, NULL);
    jsize b = 1;
    for (jsize t = 0; t < types; t++) {
        for (jint c = known[t]; c < head[2 + t]; c++) {
            int size = 0;
            char *p = chat_model_chunk(t, c, &size);
            jobject buffer = (*env)->NewDirectByteBuffer(env, p, size);
            (*env)->SetObjectArrayElement(env, result, b++, buffer);
            (*env)->DeleteLocalRef(env, buffer);
        }
    }
    (*env)->ReleaseLongArrayElements(env, headArray, head, 0);
    (*env)->ReleaseIntArrayElements(env, knownArray, known, JNI_ABORT);
    (*env)->SetObjectArrayElement(env, result, 0, headArray);
    return result;
}

JNIEXPORT jobjectArray JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelObserve(JNIEnv *env, jclass clazz, jint type, jlong id, jintArray known) {
    const chat_model_read *reads;
    int count;
    int r = chat_model_observe(type, id, &reads, &count);
    return model_reads(env, r, reads, count, known);
}

JNIEXPORT jint JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelUnobserve(JNIEnv *env, jclass clazz, jint type, jlong id) {
    return chat_model_unobserve(type, id);
}

JNIEXPORT jobjectArray JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelPassBegin(JNIEnv *env, jclass clazz, jintArray known) {
    const chat_model_read *reads;
    int count;
    int r = chat_model_pass_begin(&reads, &count);
    return model_reads(env, r, reads, count, known);
}

JNIEXPORT void JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelPassEnd(JNIEnv *env, jclass clazz, jint decoded) {
    chat_model_pass_end(decoded);
}

JNIEXPORT void JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelSetRendering(JNIEnv *env, jclass clazz, jboolean rendering) {
    chat_model_set_rendering(rendering);
}
