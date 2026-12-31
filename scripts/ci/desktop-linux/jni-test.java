package chat.simplex.common.platform;

import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Base64;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class CoreKt {
  static native void initHS();
  static native Object[] chatMigrateInit(String dbPath, String dbKey, String confirm);
  static native String chatSendCmdRetry(long ctrl, String msg, int retryNum);
  static native String chatSendRemoteCmdRetry(long ctrl, int rhId, String msg, int retryNum);
  static native String chatRecvMsgWait(long ctrl, int timeout);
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
  static native Object[] chatModelSwap(int[] known0, int[] known1, boolean attach);
  static native int chatModelWait(long[] seen);
  static native void chatModelWaitCancel();

  static void check(String function, boolean passed, Object result) {
    if (!passed) throw new AssertionError(function + ": " + result);
  }

  static String[] cryptoArgs(String function, String result) {
    Matcher m = Pattern.compile("^\\{\"type\":\"result\",\"cryptoArgs\":\\{\"fileKey\":\"([^\"]+)\",\"fileNonce\":\"([^\"]+)\"\\}\\}$").matcher(result);
    check(function, m.matches(), result);
    return new String[] {m.group(1), m.group(2)};
  }

  static boolean jpeg(byte[] b) {
    return b.length > 4 && b[0] == (byte) 0xFF && b[1] == (byte) 0xD8 && b[b.length - 2] == (byte) 0xFF && b[b.length - 1] == (byte) 0xD9;
  }

  public static void main(String[] args) throws Exception {
    System.load(Path.of(args[0]).toAbsolutePath().toString());
    Path dir = Files.createTempDirectory("jni-test");
    Path image = Files.copy(Path.of(args[1]), dir.resolve("картинка 😀.jpg"));
    initHS();
    String db = dir.resolve("база 😀").toString();
    Object[] migrated = chatMigrateInit(db, "jni-test-key", "yesUp");
    check("chatMigrateInit", migrated[0].equals("{\"type\":\"ok\"}") && Files.exists(Path.of(db + "_chat.db")) && Files.exists(Path.of(db + "_agent.db")), migrated[0]);
    long ctrl = (Long) migrated[1];

    String version = chatSendCmdRetry(ctrl, "/v", 1);
    check("chatSendCmdRetry", version.startsWith("{\"result\":{\"type\":\"versionInfo\","), version);
    String newUser = "/_create user {\"profile\":{\"displayName\":\"Джон Доу 👍\",\"fullName\":\"\"},\"pastTimestamp\":false}";
    String user = chatSendCmdRetry(ctrl, newUser, 1);
    check("chatSendCmdRetry", user.contains("\"displayName\":\"Джон Доу 👍\""), user);
    String remote = chatSendRemoteCmdRetry(ctrl, 2, newUser, 1);
    check("chatSendRemoteCmdRetry", remote.equals("{\"remoteHostId\":2,\"error\":{\"type\":\"errorRemoteHost\",\"rhKey\":{\"type\":\"id\",\"remoteHostId\":2},\"remoteHostError\":{\"type\":\"missing\"}}}"), remote);
    String event = "{\"type\":\"chatErrors\",\"chatErrors\":[{\"type\":\"error\",\"errorType\":{\"type\":\"internalError\",\"message\":\"привет 😀\"}}]}";
    String debug = chatSendCmdRetry(ctrl, "/debug event " + event, 1);
    check("chatSendCmdRetry", debug.equals("{\"result\":{\"type\":\"cmdOk\"}}"), debug);
    String received = "";
    for (int i = 0; i < 10 && !received.equals("{\"result\":" + event + "}"); i++) received = chatRecvMsgWait(ctrl, 3000000);
    check("chatRecvMsgWait", received.equals("{\"result\":" + event + "}"), received);
    String markdown = chatParseMarkdown("*привет 😀*");
    check("chatParseMarkdown", markdown.equals("{\"formattedText\":[{\"format\":{\"type\":\"bold\",\"singleStar\":true},\"text\":\"привет 😀\"}]}"), markdown);
    String server = chatParseServer("smp://0YuTwO05YJWS8rkjn9eLJDjQhFKvIYd8d4xG8X1blIU=@smp8.simplex.im");
    check("chatParseServer", server.contains("\"hostnames\":[\"smp8.simplex.im\"]") && server.contains("\"keyHash\":\"0YuTwO05YJWS8rkjn9eLJDjQhFKvIYd8d4xG8X1blIU=\""), server);
    String uri = chatParseUri("https://example.com/page?ref=123#section", 1);
    check("chatParseUri", uri.equals("{\"uriInfo\":{\"scheme\":\"https\",\"sanitized\":\"https://example.com/page#section\"},\"parseError\":\"\"}"), uri);
    String hash = chatPasswordHash("пароль 😀", "c2FsdHlz");
    check("chatPasswordHash", hash.equals("MlU-JE9TkrYpUjpt2vvIvZ__C3F5h8smC632xnrxloCGsNlNaVFvSyzLNJ8xP21BY9IsMITPIF_SZVkb4V9cqw=="), hash);
    String name = chatValidName(" @'Джон'  Доу   👍");
    check("chatValidName", name.equals("Джон Доу 👍"), name);
    String code = chatParseBadgeCode("sb-oc0qs-xaqwi-nivsa-r00y3");
    check("chatParseBadgeCode", code.equals("SB0C0QSXAQW1N1VSAR00Y3"), code);
    int japanese = chatJsonLength("こんにちは！");
    check("chatJsonLength", japanese == 18, japanese);
    int emoji = chatJsonLength("привет 😀");
    check("chatJsonLength", emoji == 17, emoji);
    int empty = chatJsonLength(null);
    check("chatJsonLength", empty == 0, empty);

    byte[] text = "привет 😀".getBytes(StandardCharsets.UTF_8);
    String file = dir.resolve("файл 😀").toString();
    String[] fileArgs = cryptoArgs("chatWriteFile", chatWriteFile(ctrl, file, ByteBuffer.allocateDirect(text.length).put(text)));
    Object[] read = chatReadFile(file, fileArgs[0], fileArgs[1]);
    check("chatReadFile", Files.exists(Path.of(file)) && read[0].equals(0) && Arrays.equals((byte[]) read[1], text), new String((byte[]) read[1], StandardCharsets.UTF_8));

    String encrypted = dir.resolve("зашифровано 😀").toString();
    String[] imageArgs = cryptoArgs("chatEncryptFile", chatEncryptFile(ctrl, image.toString(), encrypted));
    Path decrypted = dir.resolve("расшифровано 😀");
    String decryptError = chatDecryptFile(encrypted, imageArgs[0], imageArgs[1], decrypted.toString());
    check("chatDecryptFile", Files.exists(Path.of(encrypted)) && decryptError.isEmpty() && Arrays.equals(Files.readAllBytes(decrypted), Files.readAllBytes(image)), decryptError);

    String imageUri = chatResizeImageFileUri(image.toString(), 14000);
    String uriPrefix = "data:image/jpg;base64,";
    check("chatResizeImageFileUri", imageUri.startsWith(uriPrefix) && imageUri.length() <= 14000 && jpeg(Base64.getDecoder().decode(imageUri.substring(uriPrefix.length()))), imageUri.length());
    byte[] resized = Base64.getDecoder().decode(chatResizeImageFile(image.toString(), 14000, 0));
    check("chatResizeImageFile", resized.length <= 14000 && jpeg(resized), resized.length);

    String started = chatSendCmdRetry(ctrl, "/_start main=on model=on", 1);
    check("chatSendCmdRetry", started.equals("{\"result\":{\"type\":\"chatStarted\"}}"), started);
    Thread canceller = new Thread(() -> {
      try {
        Thread.sleep(30000);
        chatModelWaitCancel();
      } catch (InterruptedException e) {
      }
    });
    canceller.setDaemon(true);
    canceller.start();
    long[] seen = new long[2];
    int woken = chatModelWait(seen);
    canceller.interrupt();
    check("chatModelWait", woken == 1 && seen[0] > 0, woken);
    Object[] swapped = chatModelSwap(new int[0], new int[0], true);
    for (int i = 0; i < 100 && ((long[]) swapped[0])[0] == -1; i++) {
      Thread.sleep(10);
      swapped = chatModelSwap(new int[0], new int[0], true);
    }
    long[] head = (long[]) swapped[0];
    check("chatModelSwap", head[0] == 1 && head[2] > 0 && swapped.length == 1 + head[2], Arrays.toString(head));
    ByteBuffer directory = ((ByteBuffer) swapped[1]).order(ByteOrder.nativeOrder());
    ByteBuffer index = ((ByteBuffer) swapped[1 + directory.getInt(16)]).order(ByteOrder.nativeOrder());
    int entry = directory.getInt(20);
    check("chatModelSwap", index.getInt(entry + 20) == 1 && index.getLong(entry) == 0 && index.getInt(entry + 16) == 24, entry);
    ByteBuffer block = ((ByteBuffer) swapped[1 + index.getInt(entry + 8)]).order(ByteOrder.nativeOrder());
    int off = index.getInt(entry + 12);
    check("chatModelSwap", block.getLong(off) == 0 && block.getLong(off + 8) == 0, off);
    String stopped = chatSendCmdRetry(ctrl, "/_stop", 1);
    check("chatSendCmdRetry", stopped.equals("{\"result\":{\"type\":\"chatStopped\"}}"), stopped);

    String encryption = chatSendCmdRetry(ctrl, "/_db encryption {\"currentKey\":\"jni-test-key\",\"newKey\":\"\"}", 1);
    check("chatSendCmdRetry", encryption.equals("{\"result\":{\"type\":\"cmdOk\"}}"), encryption);
    System.out.println("JNI test passed");
  }
}
