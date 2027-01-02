package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.User
import chat.simplex.common.platform.dbAbsolutePrefixPath
import kotlinx.coroutines.runBlocking
import java.io.File
import kotlin.test.*
import kotlin.time.Duration.Companion.days

@OptIn(ExperimentalTestApi::class)
class DatabaseBackupsTest : RecordedApiTest() {
  private val chatStopped = appPrefs.chatStopped.get()
  private val users = ChatModel.users.toList()
  private val backups = listOf("_chat.db.bak", "_agent.db.bak").map { File(dbAbsolutePrefixPath + it) }

  @BeforeTest
  fun createBackups() {
    ChatModel.currentUser.value = null
    ChatModel.chatRunning.value = true
    File(dbAbsolutePrefixPath).parentFile.mkdirs()
    backups.forEach { it.writeText("backup") }
  }

  @AfterTest
  fun deleteBackups() {
    appPrefs.chatStopped.set(chatStopped)
    ChatModel.users.clear()
    ChatModel.users.addAll(users)
    backups.forEach { it.delete() }
  }

  @Test
  fun startDeletesOldBackups() = recorded("database/start", ::netCfgPlaceholder) {
    madeDaysAgo(8)
    runBlocking { ChatController.startChat(User.sampleData) }
    assertEquals(listOf(false, false), backups.map { it.exists() })
  }

  @Test
  fun startKeepsRecentBackups() = recorded("database/start", ::netCfgPlaceholder) {
    madeDaysAgo(6)
    runBlocking { ChatController.startChat(User.sampleData) }
    assertEquals(listOf(true, true), backups.map { it.exists() })
  }

  @Test
  fun failedStartKeepsBackups() = recorded("database/start", ::netCfgPlaceholder, unanswered = setOf("/_start main=on model=on")) {
    madeDaysAgo(8)
    assertFails { runBlocking { ChatController.startChat(User.sampleData) } }
    assertEquals(listOf("/_start main=on model=on"), unrecorded.toList())
    unrecorded.clear()
    assertEquals(listOf(true, true), backups.map { it.exists() })
  }

  private fun madeDaysAgo(days: Int) = backups.forEach { it.setLastModified(System.currentTimeMillis() - days.days.inWholeMilliseconds) }
}

private fun netCfgPlaceholder(cmd: String): String = if (cmd.startsWith("/_network ")) "/_network NET_CFG" else cmd
