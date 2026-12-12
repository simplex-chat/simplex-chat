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

  @Test
  fun relayTestDetailsShowTheTestError() {
    val failure = RelayTestFailure(RelayTestStep.Connect, ChatError.ChatErrorChat(ChatErrorType.CommandError("no response")))
    val details = CR.ChatRelayTestResult(UserRef(1, "alice", activeUser = true, showNtfs = true), relayTestFailure = failure).details
    assertTrue(details.contains("\"commandError\"") && details.contains("\"no response\""), details)
  }

  @Test
  fun removedSubscriptionDetailsShowTheError() {
    val details = CR.SubscriptionStatusEvt(SubscriptionStatus.Removed("queue deleted"), listOf()).details
    assertTrue(details.contains("\"queue deleted\""), details)
  }

  @Test
  fun remoteControlStopDetailsShowTheError() {
    val reason = RemoteCtrlStopReason.ConnectionFailed(ChatError.ChatErrorChat(ChatErrorType.CommandError("host unreachable")))
    val details = CR.RemoteCtrlStopped(RemoteCtrlSessionState.Connecting, reason).details
    assertTrue(details.contains("\"connecting\"") && details.contains("\"host unreachable\""), details)
  }
}
