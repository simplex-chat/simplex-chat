package chat.simplex.app

import androidx.compose.ui.test.ExperimentalTestApi
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class LongMessageAlertTest : RecordedApiTest() {
  private val olderRelayResponse = Json.parseToJsonElement(fixtureText("long-messages/older-relay")).jsonObject.getValue("commands").jsonObject.values.single().toString()

  @Test
  fun sendWithOlderRelay() = recordedAlerts("long-messages/older-relay") {
    chatSendCmdRetry = { _, _, _ -> olderRelayResponse }
    runBlocking { ChatController.apiSendMessages(null, ChatType.Group, 1, null, sendAsGroup = true, composedMessages = listOf(ComposedMessage(null, null, MsgContent.MCText("long"), mapOf()))) }
    assertTexts("Long message not sent", "Relay bob of this channel uses an older version.", "OK")
  }

  @Test
  fun editWithOlderRelay() = recordedAlerts("long-messages/older-relay") {
    chatSendCmdRetry = { _, _, _ -> olderRelayResponse }
    runBlocking { ChatController.apiUpdateChatItem(null, ChatType.Group, 1, null, 1, UpdatedMessage(MsgContent.MCText("long"), mapOf())) }
    assertTexts("Long message not sent", "Relay bob of this channel uses an older version.", "OK")
  }
}
