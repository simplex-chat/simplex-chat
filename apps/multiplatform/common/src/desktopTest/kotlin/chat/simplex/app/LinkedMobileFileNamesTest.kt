package chat.simplex.app

import chat.simplex.common.model.AChatItem
import chat.simplex.common.model.CIContent
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatInfo
import chat.simplex.common.model.ChatItem
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.model.MsgContent
import chat.simplex.common.model.RemoteHostInfo
import chat.simplex.common.platform.chatModel
import chat.simplex.common.platform.fileSourcePath
import chat.simplex.common.platform.getLoadedFilePath
import chat.simplex.common.platform.getLoadedFileSource
import chat.simplex.common.platform.remoteHostsDir
import chat.simplex.common.views.chat.ProviderMedia
import chat.simplex.common.views.chat.providerForGallery
import chat.simplex.common.views.helpers.removeFile
import java.io.File
import java.util.UUID
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNull
import kotlin.test.assertTrue

class LinkedMobileFileNamesTest {
  @Test
  fun aLinkedMobilesFileIsDeletedAndOpenedOnlyByItsPlainName() {
    val storePath = "test-${UUID.randomUUID()}"
    val host = File(remoteHostsDir, storePath)
    val files = File(host, "simplex_v1_files").apply { mkdirs() }
    val outside = File(host, "outside.txt").apply { writeText("outside") }
    val plain = File(files, "plain.txt").apply { writeText("plain") }
    val previous = chatModel.currentRemoteHost.value
    try {
      chatModel.currentRemoteHost.value = null
      assertEquals(outside.absolutePath, fileSourcePath(CryptoFile.plain(outside.absolutePath)), "a local absolute path changed with no mobile linked")
      chatModel.currentRemoteHost.value = RemoteHostInfo(remoteHostId = 1, hostDeviceName = "mobile", storePath = storePath, bindAddress_ = null, bindPort_ = null, sessionState = null)
      for (name in listOf("../outside.txt", "..\\outside.txt", ".", "..", "C:\\x\\y.txt", "/tmp/x", outside.absolutePath)) {
        ChatController.cleanupFile(cancelledFileItem(name))
        assertTrue(outside.exists(), "deleted by the cleanup of a cancelled \"$name\"")
        assertFalse(removeFile(name), "deleted by \"$name\"")
        assertNull(getLoadedFilePath(file(name, outside.length())), "opened by \"$name\"")
        assertNull(getLoadedFileSource(file(name, outside.length())), "opened by \"$name\"")
        assertNull(fileSourcePath(CryptoFile.plain(name)), "\"$name\" of the linked mobile taken as a local path, also when it is absolute on this system")
      }
      assertTrue(outside.exists())
      assertEquals(plain.absolutePath, getLoadedFilePath(file("plain.txt", plain.length())))
      assertEquals(CryptoFile.plain("plain.txt"), getLoadedFileSource(file("plain.txt", plain.length())))
      assertEquals(plain.absolutePath, fileSourcePath(CryptoFile.plain("plain.txt")))
      ChatController.cleanupFile(cancelledFileItem("plain.txt"))
      assertFalse(plain.exists())
    } finally {
      chatModel.currentRemoteHost.value = previous
      host.deleteRecursively()
    }
  }

  @Test
  fun aLinkedMobilesPictureOpensInTheGalleryOnlyByItsPlainName() {
    val storePath = "test-${UUID.randomUUID()}"
    val host = File(remoteHostsDir, storePath)
    val plain = File(File(host, "simplex_v1_files").apply { mkdirs() }, "plain.jpg").apply { writeText("plain") }
    val previous = chatModel.currentRemoteHost.value
    try {
      chatModel.currentRemoteHost.value = RemoteHostInfo(remoteHostId = 1, hostDeviceName = "mobile", storePath = storePath, bindAddress_ = null, bindPort_ = null, sessionState = null)
      for (name in listOf("../outside.jpg", "..\\outside.jpg", ".", "..", "C:\\x\\y.jpg", "/tmp/x", File(host, "outside.jpg").absolutePath)) {
        assertNull(galleryMedia(name), "opened by \"$name\"")
      }
      assertEquals(plain.absolutePath, (galleryMedia("plain.jpg") as? ProviderMedia.Image)?.file?.filePath)
    } finally {
      chatModel.currentRemoteHost.value = previous
      host.deleteRecursively()
    }
  }

  private fun galleryMedia(name: String): ProviderMedia? {
    val item = ChatItem.getFileMsgContentSample(fileName = name).copy(content = CIContent.RcvMsgContent(MsgContent.MCImage("", "")), file = file(name, 5))
    val gallery = providerForGallery(listOf(item), item.id) {}
    return gallery.getMedia(gallery.initialIndex)
  }

  private fun file(name: String, size: Long) =
    CIFile(fileId = 1, fileName = name, fileSize = size, fileSource = CryptoFile.plain(name), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)

  private fun cancelledFileItem(name: String): AChatItem =
    AChatItem(
      ChatInfo.Direct.sampleData,
      ChatItem.getFileMsgContentSample(fileName = name).copy(file = CIFile.getSample(fileName = name, filePath = name, fileStatus = CIFileStatus.RcvCancelled))
    )
}
