#include <jni.h>
#include <stdio.h>
#include <string.h>

JNIEXPORT void JNICALL Java_chat_simplex_common_platform_CoreKt_initHS(JNIEnv *env, jclass clazz);
JNIEXPORT jbyteArray JNICALL Java_chat_simplex_common_platform_CoreKt_chatImageBmpHeader(JNIEnv *env, jclass clazz, jbyteArray dib);

static jbyte dib[40] = {40};
static jbyte header[14];
static jbyte *elements;
static jsize created;
static int released;

static jsize array_length(JNIEnv *env, jarray array) {
    return sizeof(dib);
}

static jbyte *array_elements(JNIEnv *env, jbyteArray array, jboolean *copy) {
    return elements;
}

static void release_elements(JNIEnv *env, jbyteArray array, jbyte *bytes, jint mode) {
    released++;
}

static jbyteArray new_array(JNIEnv *env, jsize length) {
    created = length;
    return (jbyteArray) header;
}

static void set_region(JNIEnv *env, jbyteArray array, jsize start, jsize length, const jbyte *bytes) {
    memcpy((jbyte *) array + start, bytes, length);
}

static int check(int passed, const char *what) {
    printf("%s %s\n", passed ? "PASS" : "FAIL", what);
    return passed;
}

int main(void) {
    struct JNINativeInterface_ functions = {0};
    functions.GetArrayLength = array_length;
    functions.GetByteArrayElements = array_elements;
    functions.ReleaseByteArrayElements = release_elements;
    functions.NewByteArray = new_array;
    functions.SetByteArrayRegion = set_region;
    JNIEnv env = &functions;

    created = -1;
    jbyteArray result = Java_chat_simplex_common_platform_CoreKt_chatImageBmpHeader(&env, NULL, (jbyteArray) dib);
    int passed = check(result == (jbyteArray) header && created == 0 && released == 0, "a bitmap whose bytes cannot be read gets an empty header");

    Java_chat_simplex_common_platform_CoreKt_initHS(&env, NULL);
    elements = dib;
    created = -1;
    result = Java_chat_simplex_common_platform_CoreKt_chatImageBmpHeader(&env, NULL, (jbyteArray) dib);
    passed &= check(result == (jbyteArray) header && created == 14 && released == 1 && memcmp(header, "BM", 2) == 0 && header[2] == 54 && header[10] == 54,
                    "a bitmap of a 40-byte header gets the file header of the core");
    return passed ? 0 : 1;
}
