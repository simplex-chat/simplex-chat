package chat.simplex.app

import chat.simplex.common.model.*
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

class ErrorTextTest {
  @Test
  fun proxyErrorsShowTheServerError() {
    assertEquals("ProxyProtocolError AUTH", ProxyClientError.ProxyProtocolError(SMPErrorType.AUTH()).string)
    assertEquals("ProxyResponseError QUOTA", ProxyClientError.ProxyResponseError(SMPErrorType.QUOTA()).string)
  }

  @Test
  fun remoteControlExceptionShowsItsText() {
    assertEquals("EXCEPTION connection refused", RCErrorType.EXCEPTION("connection refused").string)
  }

  @Test
  fun relayFailureDetailsShowTheRelayError() {
    val relay = UserChatRelay(chatRelayId = 1, address = "relay.example", relayProfile = RelayProfile("relay", ""), domains = listOf(), preset = false, enabled = true, deleted = false)
    val result = AddRelayResult(relay, ChatError.ChatErrorChat(ChatErrorType.CommandError("relay unavailable")))
    val details = CR.GroupRelaysAddFailed(UserRef(1, "alice", activeUser = true, showNtfs = true), listOf(result)).details
    assertTrue(details.contains("\"commandError\"") && details.contains("\"relay unavailable\""), details)
  }
}
