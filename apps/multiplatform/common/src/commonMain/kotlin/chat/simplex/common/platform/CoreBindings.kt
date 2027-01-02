@file:JvmName("CoreKt")

package chat.simplex.common.platform

import kotlinx.coroutines.Job
import java.nio.ByteBuffer
import java.nio.channels.FileLock
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit

// ghc's rts
// Spec: spec/architecture.md#initHS
external fun initHS()

external fun pipeStdOutToSocket(socketName: String) : Int

// SimpleX API
typealias ChatCtrl = Long
// Spec: spec/architecture.md#chatMigrateInit
external fun chatMigrateInit(dbPath: String, dbKey: String, confirm: String): Array<Any>
external fun chatCloseStore(ctrl: ChatCtrl): String
@JvmName("chatSendCmdRetry") external fun nativeChatSendCmdRetry(ctrl: ChatCtrl, msg: String, retryNum: Int): String
@JvmName("chatSendRemoteCmdRetry") external fun nativeChatSendRemoteCmdRetry(ctrl: ChatCtrl, rhId: Int, msg: String, retryNum: Int): String
external fun chatRecvMsg(ctrl: ChatCtrl): String
@JvmName("chatRecvMsgWait") external fun nativeChatRecvMsgWait(ctrl: ChatCtrl, timeout: Int): String
@JvmName("chatParseMarkdown") external fun nativeChatParseMarkdown(str: String): String
external fun chatParseServer(str: String): String
@JvmName("chatParseUri") external fun nativeChatParseUri(str: String, safe: Int): String
external fun chatPasswordHash(pwd: String, salt: String): String
external fun chatValidName(name: String): String
external fun chatParseBadgeCode(code: String): String
external fun chatJsonLength(str: String): Int
external fun chatWriteFile(ctrl: ChatCtrl, path: String, buffer: ByteBuffer): String
external fun chatReadFile(path: String, key: String, nonce: String): Array<Any>
external fun chatEncryptFile(ctrl: ChatCtrl, fromPath: String, toPath: String): String
external fun chatDecryptFile(fromPath: String, key: String, nonce: String, toPath: String): String
external fun chatResizeImageUri(buffer: ByteBuffer, maxSize: Int): String
external fun chatResizeImage(buffer: ByteBuffer, maxSize: Int, png: Int): String
external fun chatResizeImageFileUri(path: String, maxSize: Int): String
external fun chatResizeImageFile(path: String, maxSize: Int, png: Int): String
external fun chatResizeImageFdUri(fd: Int, maxSize: Int): String
external fun chatResizeImageFd(fd: Int, maxSize: Int, png: Int): String
@JvmName("chatModelObserve") external fun nativeChatModelObserve(type: Int, id: Long, known: IntArray): Array<Any?>
@JvmName("chatModelUnobserve") external fun nativeChatModelUnobserve(type: Int, id: Long): Int
@JvmName("chatModelPassBegin") external fun nativeChatModelPassBegin(known: IntArray): Array<Any?>
@JvmName("chatModelPassEnd") external fun nativeChatModelPassEnd(decoded: Int)
@JvmName("chatModelSetRendering") external fun nativeChatModelSetRendering(rendering: Boolean)
@JvmName("chatModelEventFd") external fun nativeChatModelEventFd(): Int
@JvmName("chatModelWait") external fun nativeChatModelWait(seen: LongArray): Int
@JvmName("chatModelWaitCancel") external fun nativeChatModelWaitCancel()

@Suppress("UnsafeDynamicallyLoadedCode")
fun loadCoreLibrary(path: String) = System.load(path)

var chatRecvMsgWait: (ChatCtrl, Int) -> String = ::nativeChatRecvMsgWait
var chatModelObserve: (Int, Long, IntArray) -> Array<Any?> = ::nativeChatModelObserve
var chatModelUnobserve: (Int, Long) -> Int = ::nativeChatModelUnobserve
var chatModelPassBegin: (IntArray) -> Array<Any?> = ::nativeChatModelPassBegin
var chatModelPassEnd: (Int) -> Unit = ::nativeChatModelPassEnd
var chatModelSetRendering: (Boolean) -> Unit = ::nativeChatModelSetRendering
var chatModelEventFd: () -> Int = ::nativeChatModelEventFd
var chatModelWait: (LongArray) -> Int = ::nativeChatModelWait
var chatModelWaitCancel: () -> Unit = ::nativeChatModelWaitCancel
var reloadedChatCtrl: ChatCtrl? = null
var reloadedChatDbEncrypted: Boolean? = null
var reloadedInstanceLock: FileLock? = null
var uiReloadRequested = false

private class ChatEvents(val ctrl: ChatCtrl) {
  val queue = LinkedBlockingQueue<String>(1)
  var taken: TakenChatEvent? = null
}

private class TakenChatEvent(val receiver: Job, val event: String)

private val chatEventsLock = Any()
@Volatile private var chatEvents: ChatEvents? = null

fun takeChatEvent(ctrl: ChatCtrl, timeout: Int, receiver: Job): String {
  val events = synchronized(chatEventsLock) {
    chatEvents?.takeIf { it.ctrl == ctrl } ?: ChatEvents(ctrl).also { created ->
      chatEvents = created
      val reader = Thread({
        while (chatEvents === created) {
          val event = chatRecvMsgWait(ctrl, timeout)
          while (event != "" && chatEvents === created && !created.queue.offer(event, 1, TimeUnit.SECONDS)) {}
        }
      }, "simplex-core-events")
      reader.isDaemon = true
      reader.start()
    }
  }
  synchronized(events) {
    events.taken?.takeIf { !it.receiver.isActive }?.let { unprocessed ->
      events.taken = TakenChatEvent(receiver, unprocessed.event)
      return unprocessed.event
    }
  }
  val event = events.queue.poll(timeout.toLong(), TimeUnit.MICROSECONDS) ?: return ""
  synchronized(events) { events.taken = TakenChatEvent(receiver, event) }
  return event
}

fun chatEventProcessed(receiver: Job) {
  val events = chatEvents ?: return
  synchronized(events) { if (receiver.isActive && events.taken?.receiver === receiver) events.taken = null }
}
