package chat.simplex.app

import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.decodeFromString
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*

class PublicGroupReportTest {
  private val sendCmd = chatSendCmdRetry

  @BeforeTest
  fun setUp() {
    ChatModel.currentUser.value = User.sampleData
  }

  @AfterTest
  fun tearDown() {
    ChatModel.chatsContext.chats.value.clear()
    ChatModel.currentUser.value = null
    PublicGroupReportModel.groupId.value = null
    PublicGroupReportModel.report.value = null
    ChannelRelaysModel.reset()
    chatSendCmdRetry = sendCmd
  }

  @Test
  fun reportStatusesFollowTheRelay() = runBlocking {
    replay("public-group-reports/report")
    val (_, noReport) = assertNotNull(ChatController.apiGetPublicGroupReport(null, 1))
    assertNull(noReport)
    val (groupInfo, report) = assertNotNull(ChatController.apiReportPublicGroup(null, 1, ReportReason.Spam, "test report"))
    assertNotNull(groupInfo.publicGroupReportedAt)
    assertEquals(ReportReason.Spam, report.reason)
    assertEquals("test report", report.text)
    assertIs<GroupSndStatus.New>(report.relays.single().memberDeliveryStatus)
    PublicGroupReportModel.set(groupInfo.groupId, report)
    events("public-group-reports/report-updated").forEach { ChatController.processReceivedMsg(it) }
    assertIs<GroupSndStatus.Rcvd>(PublicGroupReportModel.report.value?.relays?.single()?.memberDeliveryStatus)
    replay("public-group-reports/received")
    val received = assertNotNull(ChatController.apiGetPublicGroupReport(null, 1)?.second)
    assertIs<GroupSndStatus.Rcvd>(received.relays.single().memberDeliveryStatus)
    assertFalse(received.reportAgain)
  }

  @Test
  fun relayNoticesUpdateTheRelayForOwners() = runBlocking {
    val events = events("public-group-reports/relay-notices")
    val notices = events.mapNotNull { (it.result as? CR.NewChatItems)?.chatItems?.single()?.chatItem }
    assertEquals(listOf("Delivery suspended", "Delivery resumed", "Notice: Posts are *checked*", "Relay notice"), notices.map { it.content.text })
    assertTrue(notices.all { it.isRelayNotice })
    assertNotNull(notices[2].formattedText)
    val updates = events.filter { it.result is CR.GroupRelayUpdated }
    val (suspended, resumed) = updates.map { it.result as CR.GroupRelayUpdated }
    ChannelRelaysModel.set(suspended.groupInfo.groupId, listOf(suspended.groupRelay.copy(deliverySuspended = false)))
    ChatController.processReceivedMsg(updates[0])
    assertTrue(ChannelRelaysModel.groupRelays.single().deliverySuspended)
    ChatController.processReceivedMsg(updates[1])
    assertFalse(ChannelRelaysModel.groupRelays.single().deliverySuspended)
    assertFalse(resumed.groupRelay.deliverySuspended)
  }

  private fun replay(fixture: String) {
    val commands = Json.parseToJsonElement(fixtureText(fixture)).jsonObject.getValue("commands").jsonObject
    chatSendCmdRetry = { _, cmd, _ -> assertNotNull(commands[cmd], "no recorded response to $cmd").toString() }
  }

  private fun events(fixture: String): List<API> = json.decodeFromString(fixtureText(fixture))
}
