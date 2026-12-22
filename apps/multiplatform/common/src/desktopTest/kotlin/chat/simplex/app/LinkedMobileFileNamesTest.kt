package chat.simplex.app

import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.model.RemoteHostInfo
import chat.simplex.common.platform.chatModel
import chat.simplex.common.platform.getLoadedFilePath
import chat.simplex.common.platform.getLoadedFileSource
import chat.simplex.common.platform.remoteHostsDir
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
    chatModel.currentRemoteHost.value = RemoteHostInfo(remoteHostId = 1, hostDeviceName = "mobile", storePath = storePath, bindAddress_ = null, bindPort_ = null, sessionState = null)
    try {
      for (name in listOf("../outside.txt", "..\\outside.txt", ".", "..")) {
        assertFalse(removeFile(name), "deleted by \"$name\"")
        assertNull(getLoadedFilePath(file(name, outside.length())), "opened by \"$name\"")
        assertNull(getLoadedFileSource(file(name, outside.length())), "opened by \"$name\"")
      }
      assertTrue(outside.exists())
      assertEquals(plain.absolutePath, getLoadedFilePath(file("plain.txt", plain.length())))
      assertEquals(CryptoFile.plain("plain.txt"), getLoadedFileSource(file("plain.txt", plain.length())))
      assertTrue(removeFile("plain.txt"))
      assertFalse(plain.exists())
    } finally {
      chatModel.currentRemoteHost.value = previous
      host.deleteRecursively()
    }
  }

  private fun file(name: String, size: Long) =
    CIFile(fileId = 1, fileName = name, fileSize = size, fileSource = CryptoFile.plain(name), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
}
