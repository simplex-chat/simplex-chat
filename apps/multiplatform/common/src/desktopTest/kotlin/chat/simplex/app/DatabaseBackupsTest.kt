package chat.simplex.app

import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.User
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.dbAbsolutePrefixPath
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import java.io.File
import kotlin.test.*

class DatabaseBackupsTest {
  private val sendCmd = chatSendCmdRetry
  private val chatStopped = appPrefs.chatStopped.get()
  private val currentUser = ChatModel.currentUser.value
  private val users = ChatModel.users.toList()
  private val backups = listOf("_chat.db.bak", "_agent.db.bak").map { File(dbAbsolutePrefixPath + it) }
  private val commands = Json.parseToJsonElement(fixtureText("database/start")).jsonObject.getValue("commands").jsonObject.toMutableMap()
  private val unanswered = mutableListOf<String>()

  @BeforeTest
  fun setUp() {
    ChatModel.currentUser.value = null
    File(dbAbsolutePrefixPath).parentFile.mkdirs()
    backups.forEach { it.writeText("backup") }
    chatSendCmdRetry = { _, cmd, _ ->
      val key = if (cmd.startsWith("/_network ")) "/_network NET_CFG" else cmd
      commands[key]?.toString() ?: "{}".also { unanswered += key }
    }
  }

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
    appPrefs.chatStopped.set(chatStopped)
    ChatModel.currentUser.value = currentUser
    ChatModel.users.clear()
    ChatModel.users.addAll(users)
    backups.forEach { it.delete() }
  }

  @Test
  fun startDeletesBackups() {
    runBlocking { ChatController.startChat(User.sampleData) }
    assertEquals(listOf(), unanswered)
    assertEquals(listOf(false, false), backups.map { it.exists() })
  }

  @Test
  fun failedStartKeepsBackups() {
    commands.remove("/_start main=on")
    assertFails { runBlocking { ChatController.startChat(User.sampleData) } }
    assertEquals(listOf("/_start main=on"), unanswered)
    assertEquals(listOf(true, true), backups.map { it.exists() })
  }
}
