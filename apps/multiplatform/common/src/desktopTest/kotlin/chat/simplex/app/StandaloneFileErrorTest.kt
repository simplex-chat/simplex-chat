package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertEquals

class StandaloneFileErrorTest {
  private val sendCmd = chatSendCmdRetry

  @BeforeTest
  fun setUp() {
    val commands = Json.parseToJsonElement(fixtureText("files/standalone-errors")).jsonObject.getValue("commands").jsonObject
    chatSendCmdRetry = { _, cmd, _ -> commands.getValue(cmd).toString() }
  }

  @AfterTest
  fun tearDown() {
    chatSendCmdRetry = sendCmd
  }

  @Test
  fun uploadErrorShowsTheCoreError() {
    val (res, error) = runBlocking { ChatController.uploadStandaloneFile(user(1), CryptoFile.plain("./tests/fixtures/missing.jpg"), ctrl = 0L) }
    assertEquals(null, res)
    assertEquals("error chat: error chat exception ./tests/fixtures/missing.jpg: getFileSize:getFileStatus: does not exist (No such file or directory)", error)
  }

  @Test
  fun downloadErrorShowsTheCoreError() {
    val (res, error) = runBlocking { ChatController.downloadStandaloneFile(user(2), "simplex:/file#/?desc=DESCRIPTION", CryptoFile.plain("./tests/tmp/logo.jpg"), ctrl = 0L) }
    assertEquals(null, res)
    assertEquals("error chat: error chat differentActiveUser", error)
  }

  private fun user(userId: Long) = UserRef(userId, "alice", activeUser = true, showNtfs = true)
}
