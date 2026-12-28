package chat.simplex.common.platform;

import java.nio.ByteBuffer;
import java.nio.file.Files;
import java.nio.file.Path;

public class CoreKt {
  static native void initHS();
  static native Object[] chatMigrateInit(String dbPath, String dbKey, String confirm);
  static native String chatSendCmdRetry(long ctrl, String msg, int retryNum);
  static native String chatSendRemoteCmdRetry(long ctrl, int rhId, String msg, int retryNum);
  static native String chatParseMarkdown(String str);
  static native String chatParseServer(String str);
  static native String chatParseUri(String str, int safe);
  static native String chatPasswordHash(String pwd, String salt);
  static native String chatValidName(String name);
  static native String chatParseBadgeCode(String code);
  static native int chatJsonLength(String str);
  static native String chatWriteFile(long ctrl, String path, ByteBuffer buffer);
  static native Object[] chatReadFile(String path, String key, String nonce);
  static native String chatEncryptFile(long ctrl, String fromPath, String toPath);
  static native String chatDecryptFile(String fromPath, String key, String nonce, String toPath);
  static native String chatResizeImageFileUri(String path, int maxSize);
  static native String chatResizeImageFile(String path, int maxSize, int png);

  public static void main(String[] args) throws Exception {
    System.load(Path.of(args[0]).toAbsolutePath().toString());
    String image = args[1];
    String dir = Files.createTempDirectory("jni-test").toString();
    initHS();
    Object[] migrated = chatMigrateInit(dir + "/simplex_v1", "", "yesUp");
    if (!migrated[0].equals("{\"type\":\"ok\"}")) throw new AssertionError(migrated[0]);
    long ctrl = (Long) migrated[1];
    chatSendCmdRetry(ctrl, "/v", 1);
    chatSendRemoteCmdRetry(ctrl, 1, "/v", 1);
    chatParseMarkdown("*hello*");
    chatParseServer("smp://localhost");
    chatParseUri("https://simplex.chat", 1);
    chatPasswordHash("password", "salt");
    chatValidName("alice");
    chatParseBadgeCode("code");
    chatJsonLength("hello");
    chatWriteFile(ctrl, dir + "/file", ByteBuffer.allocateDirect(1));
    chatReadFile(dir + "/file", "key", "nonce");
    chatEncryptFile(ctrl, image, dir + "/encrypted");
    chatDecryptFile(dir + "/encrypted", "key", "nonce", dir + "/decrypted");
    chatResizeImageFileUri(image, 14000);
    chatResizeImageFile(image, 14000, 0);
    int nullLength = chatJsonLength(null);
    if (nullLength != 0) throw new AssertionError("chatJsonLength(null) = " + nullLength);
    System.out.println("JNI test passed");
  }
}
