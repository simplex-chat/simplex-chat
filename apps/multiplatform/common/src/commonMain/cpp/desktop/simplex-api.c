#include <jni.h>
#include <string.h>
#include <stdlib.h>
#include <stdint.h>
#include "chat_model.h"

// from the RTS
void hs_init_with_rtsopts(int * argc, char **argv[]);

JNIEXPORT void JNICALL
Java_chat_simplex_common_platform_CoreKt_initHS(JNIEnv *env, jclass clazz) {
#ifdef _WIN32
    int argc = 4;
    char *argv[] = {"simplex", "+RTS", "-A4m", "-kc4k", NULL}; // non-moving GC is broken on windows with GHC 9.4-9.6.3
#else
    int argc = 5;
    char *argv[] = {"simplex", "+RTS", "-A4m", "-kc4k", "-xn", NULL}; // see android/simplex-api.c for details
#endif
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

// from simplex-chat
typedef long* chat_ctrl;

/*
   When you start using any new function from Haskell libraries,
   you have to add the function name to the file libsimplex.dll.def in the root directory.
   And do the same by adding it into flake.nix file in the root directory,
   Otherwise, Windows and Android libraries cannot be built.
*/

extern char *chat_migrate_init(const char *path, const char *key, const char *confirm, chat_ctrl *ctrl);
extern char *chat_close_store(chat_ctrl ctrl);
extern char *chat_send_cmd_retry(chat_ctrl ctrl, const char *cmd, const int retryNum);
extern char *chat_send_remote_cmd_retry(chat_ctrl ctrl, const int rhId, const char *cmd, const int retryNum);
extern char *chat_recv_msg(chat_ctrl ctrl); // deprecated
extern char *chat_recv_msg_wait(chat_ctrl ctrl, const int wait);
extern char *chat_parse_markdown(const char *str);
extern char *chat_parse_server(const char *str);
extern char *chat_parse_uri(const char *str, const int safe);
extern char *chat_password_hash(const char *pwd, const char *salt);
extern char *chat_valid_name(const char *name);
extern char *chat_parse_badge_code(const char *code);
extern int chat_json_length(const char *str);
extern char *chat_write_file(chat_ctrl ctrl, const char *path, char *ptr, int length);
extern char *chat_read_file(const char *path, const char *key, const char *nonce);
extern char *chat_encrypt_file(chat_ctrl ctrl, const char *from_path, const char *to_path);
extern char *chat_decrypt_file(const char *from_path, const char *key, const char *nonce, const char *to_path);
extern char *chat_resize_image_uri(char *ptr, int length, int max_size);
extern char *chat_resize_image(char *ptr, int length, int max_size, int png);
extern char *chat_resize_image_file_uri(const char *path, int max_size);
extern char *chat_resize_image_file(const char *path, int max_size, int png);

// As a reference: https://stackoverflow.com/a/60002045
jstring decode_to_utf8_string(JNIEnv *env, char *string) {
    jobject bb = (*env)->NewDirectByteBuffer(env, (void *)string, strlen(string));
    jclass cls_charset = (*env)->FindClass(env, "java/nio/charset/Charset");
    jmethodID mid_charset_forName = (*env)->GetStaticMethodID(env, cls_charset, "forName", "(Ljava/lang/String;)Ljava/nio/charset/Charset;");
    jobject charset = (*env)->CallStaticObjectMethod(env, cls_charset, mid_charset_forName, (*env)->NewStringUTF(env, "UTF-8"));

    jmethodID mid_decode = (*env)->GetMethodID(env, cls_charset, "decode", "(Ljava/nio/ByteBuffer;)Ljava/nio/CharBuffer;");
    jobject cb = (*env)->CallObjectMethod(env, charset, mid_decode, bb);

    jclass cls_char_buffer = (*env)->FindClass(env, "java/nio/CharBuffer");
    jmethodID mid_to_string = (*env)->GetMethodID(env, cls_char_buffer, "toString", "()Ljava/lang/String;");
    jstring res = (*env)->CallObjectMethod(env, cb, mid_to_string);

    (*env)->DeleteLocalRef(env, bb);
    (*env)->DeleteLocalRef(env, charset);
    (*env)->DeleteLocalRef(env, cb);
    free(string);
    return res;
}

char * encode_to_utf8_chars(JNIEnv *env, jstring string) {
    if (!string) return strdup("");

    const jclass cls_string = (*env)->FindClass(env, "java/lang/String");
    const jmethodID mid_getBytes = (*env)->GetMethodID(env, cls_string, "getBytes", "(Ljava/lang/String;)[B");
    const jbyteArray jbyte_array = (jbyteArray) (*env)->CallObjectMethod(env, string, mid_getBytes, (*env)->NewStringUTF(env, "UTF-8"));
    jint length = (jint) (*env)->GetArrayLength(env, jbyte_array);
    jbyte *jbytes = malloc(length + 1);
    (*env)->GetByteArrayRegion(env, jbyte_array, 0, length, jbytes);
    // char * should be null terminated but jbyte * isn't. Terminate it with \0. Otherwise, Haskell will not see the end of string
    jbytes[length] = '\0';

    //for (int i = 0; i < length; ++i)
    //    fprintf(stderr, "%d: %02x\n", i, jbytes[i]);

    (*env)->DeleteLocalRef(env, jbyte_array);
    (*env)->DeleteLocalRef(env, cls_string);
    return (char *) jbytes;
}

JNIEXPORT jobjectArray JNICALL
Java_chat_simplex_common_platform_CoreKt_chatMigrateInit(JNIEnv *env, jclass clazz, jstring dbPath, jstring dbKey, jstring confirm) {
    const char *_dbPath = encode_to_utf8_chars(env, dbPath);
    const char *_dbKey = encode_to_utf8_chars(env, dbKey);
    const char *_confirm = encode_to_utf8_chars(env, confirm);
    long int *_ctrl = (long) 0;
    jstring res = decode_to_utf8_string(env, chat_migrate_init(_dbPath, _dbKey, _confirm, &_ctrl));
    free((void *) _dbPath);
    free((void *) _dbKey);
    free((void *) _confirm);

    // Creating array of Object's (boxed values can be passed, eg. Long instead of long)
    jobjectArray ret = (jobjectArray)(*env)->NewObjectArray(env, 2, (*env)->FindClass(env, "java/lang/Object"), NULL);
    // Java's String
    (*env)->SetObjectArrayElement(env, ret, 0, res);
    // Java's Long
    (*env)->SetObjectArrayElement(env, ret, 1,
        (*env)->NewObject(env, (*env)->FindClass(env, "java/lang/Long"),
        (*env)->GetMethodID(env, (*env)->FindClass(env, "java/lang/Long"), "<init>", "(J)V"),
        _ctrl));
    return ret;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatCloseStore(JNIEnv *env, jclass clazz, jlong controller) {
    jstring res = decode_to_utf8_string(env, chat_close_store((void*)controller));
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatSendCmdRetry(JNIEnv *env, jclass clazz, jlong controller, jstring msg, jint retryNum) {
    const char *_msg = encode_to_utf8_chars(env, msg);
    jstring res = decode_to_utf8_string(env, chat_send_cmd_retry((void*)controller, _msg, retryNum));
    free((void *) _msg);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatSendRemoteCmdRetry(JNIEnv *env, jclass clazz, jlong controller, jint rhId, jstring msg, jint retryNum) {
    const char *_msg = encode_to_utf8_chars(env, msg);
    jstring res = decode_to_utf8_string(env, chat_send_remote_cmd_retry((void*)controller, rhId, _msg, retryNum));
    free((void *) _msg);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatRecvMsg(JNIEnv *env, jclass clazz, jlong controller) {
    return decode_to_utf8_string(env, chat_recv_msg((void*)controller));
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatRecvMsgWait(JNIEnv *env, jclass clazz, jlong controller, jint wait) {
    return decode_to_utf8_string(env, chat_recv_msg_wait((void*)controller, wait));
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatParseMarkdown(JNIEnv *env, jclass clazz, jstring str) {
    const char *_str = encode_to_utf8_chars(env, str);
    jstring res = decode_to_utf8_string(env, chat_parse_markdown(_str));
    free((void *) _str);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatParseServer(JNIEnv *env, jclass clazz, jstring str) {
    const char *_str = encode_to_utf8_chars(env, str);
    jstring res = decode_to_utf8_string(env, chat_parse_server(_str));
    free((void *) _str);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatParseUri(JNIEnv *env, jclass clazz, jstring str, jint safe) {
    const char *_str = encode_to_utf8_chars(env, str);
    jstring res = decode_to_utf8_string(env, chat_parse_uri(_str, safe));
    free((void *) _str);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatPasswordHash(JNIEnv *env, jclass clazz, jstring pwd, jstring salt) {
    const char *_pwd = encode_to_utf8_chars(env, pwd);
    const char *_salt = encode_to_utf8_chars(env, salt);
    jstring res = decode_to_utf8_string(env, chat_password_hash(_pwd, _salt));
    free((void *) _pwd);
    free((void *) _salt);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatValidName(JNIEnv *env, jclass clazz, jstring name) {
    const char *_name = encode_to_utf8_chars(env, name);
    jstring res = decode_to_utf8_string(env, chat_valid_name(_name));
    free((void *) _name);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatParseBadgeCode(JNIEnv *env, jclass clazz, jstring code) {
    const char *_code = encode_to_utf8_chars(env, code);
    jstring res = decode_to_utf8_string(env, chat_parse_badge_code(_code));
    free((void *) _code);
    return res;
}

JNIEXPORT int JNICALL
Java_chat_simplex_common_platform_CoreKt_chatJsonLength(JNIEnv *env, jclass clazz, jstring str) {
    const char *_str = encode_to_utf8_chars(env, str);
    int res = chat_json_length(_str);
    free((void *) _str);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatWriteFile(JNIEnv *env, jclass clazz, jlong controller, jstring path, jobject buffer) {
    const char *_path = encode_to_utf8_chars(env, path);
    jbyte *buff = (jbyte *) (*env)->GetDirectBufferAddress(env, buffer);
    jlong capacity = (*env)->GetDirectBufferCapacity(env, buffer);
    jstring res = decode_to_utf8_string(env, chat_write_file((void*)controller, _path, buff, capacity));
    free((void *) _path);
    return res;
}

JNIEXPORT jobjectArray JNICALL
Java_chat_simplex_common_platform_CoreKt_chatReadFile(JNIEnv *env, jclass clazz, jstring path, jstring key, jstring nonce) {
    const char *_path = encode_to_utf8_chars(env, path);
    const char *_key = encode_to_utf8_chars(env, key);
    const char *_nonce = encode_to_utf8_chars(env, nonce);

    jbyte *res = chat_read_file(_path, _key, _nonce);
    free((void *) _path);
    free((void *) _key);
    free((void *) _nonce);

    jint status = (jint)res[0];
    jbyteArray arr;
    if (status == 0) {
        union {
            uint32_t w;
            uint8_t b[4];
        } len;
        len.b[0] = (uint8_t)res[1];
        len.b[1] = (uint8_t)res[2];
        len.b[2] = (uint8_t)res[3];
        len.b[3] = (uint8_t)res[4];
        arr = (*env)->NewByteArray(env, len.w);
        (*env)->SetByteArrayRegion(env, arr, 0, len.w, res + 5);
    } else {
        int len = strlen(res + 1); // + 1 offset here is to not include status byte
        arr = (*env)->NewByteArray(env, len);
        (*env)->SetByteArrayRegion(env, arr, 0, len, res + 1);
    }
    free(res);

    jobjectArray ret = (jobjectArray)(*env)->NewObjectArray(env, 2, (*env)->FindClass(env, "java/lang/Object"), NULL);
    jobject statusObj = (*env)->NewObject(env, (*env)->FindClass(env, "java/lang/Integer"),
                                           (*env)->GetMethodID(env, (*env)->FindClass(env, "java/lang/Integer"), "<init>", "(I)V"),
                                           status);
    (*env)->SetObjectArrayElement(env, ret, 0, statusObj);
    (*env)->SetObjectArrayElement(env, ret, 1, arr);
    return ret;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatEncryptFile(JNIEnv *env, jclass clazz, jlong controller, jstring from_path, jstring to_path) {
    const char *_from_path = encode_to_utf8_chars(env, from_path);
    const char *_to_path = encode_to_utf8_chars(env, to_path);
    jstring res = decode_to_utf8_string(env, chat_encrypt_file((void*)controller, _from_path, _to_path));
    free((void *) _from_path);
    free((void *) _to_path);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatDecryptFile(JNIEnv *env, jclass clazz, jstring from_path, jstring key, jstring nonce, jstring to_path) {
    const char *_from_path = encode_to_utf8_chars(env, from_path);
    const char *_key = encode_to_utf8_chars(env, key);
    const char *_nonce = encode_to_utf8_chars(env, nonce);
    const char *_to_path = encode_to_utf8_chars(env, to_path);
    jstring res = decode_to_utf8_string(env, chat_decrypt_file(_from_path, _key, _nonce, _to_path));
    free((void *) _from_path);
    free((void *) _key);
    free((void *) _nonce);
    free((void *) _to_path);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatResizeImageUri(JNIEnv *env, jclass clazz, jobject buffer, jint maxSize) {
    jbyte *buff = (jbyte *) (*env)->GetDirectBufferAddress(env, buffer);
    jlong capacity = (*env)->GetDirectBufferCapacity(env, buffer);
    return decode_to_utf8_string(env, chat_resize_image_uri(buff, capacity, maxSize));
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatResizeImage(JNIEnv *env, jclass clazz, jobject buffer, jint maxSize, jint png) {
    jbyte *buff = (jbyte *) (*env)->GetDirectBufferAddress(env, buffer);
    jlong capacity = (*env)->GetDirectBufferCapacity(env, buffer);
    return decode_to_utf8_string(env, chat_resize_image(buff, capacity, maxSize, png));
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatResizeImageFileUri(JNIEnv *env, jclass clazz, jstring path, jint maxSize) {
    const char *_path = encode_to_utf8_chars(env, path);
    jstring res = decode_to_utf8_string(env, chat_resize_image_file_uri(_path, maxSize));
    free((void *) _path);
    return res;
}

JNIEXPORT jstring JNICALL
Java_chat_simplex_common_platform_CoreKt_chatResizeImageFile(JNIEnv *env, jclass clazz, jstring path, jint maxSize, jint png) {
    const char *_path = encode_to_utf8_chars(env, path);
    jstring res = decode_to_utf8_string(env, chat_resize_image_file(_path, maxSize, png));
    free((void *) _path);
    return res;
}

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

JNIEXPORT jint JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelWait(JNIEnv *env, jclass clazz, jlongArray seen) {
    jlong s[2];
    (*env)->GetLongArrayRegion(env, seen, 0, 2, s);
    int64_t wake = s[0], cancel = s[1];
    int r = chat_model_wait(&wake, &cancel);
    s[0] = wake;
    s[1] = cancel;
    (*env)->SetLongArrayRegion(env, seen, 0, 2, s);
    return r;
}

JNIEXPORT void JNICALL
Java_chat_simplex_common_platform_CoreKt_chatModelWaitCancel(JNIEnv *env, jclass clazz) {
    chat_model_wait_cancel();
}
