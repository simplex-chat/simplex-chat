package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import chat.simplex.common.model.*
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.rememberAppBarHandler
import chat.simplex.common.views.names.NameOrderView
import chat.simplex.common.views.names.NameRegistrationView
import chat.simplex.common.views.names.loadNameOrders
import kotlinx.coroutines.runBlocking
import kotlinx.datetime.Instant
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class NamesTest : RecordedApiTest() {
  @AfterTest
  fun clearNames() {
    NamesModel.set(null, 0, emptyList(), wordsShown = false)
    NamesModel.userId.value = null
  }

  @Test
  fun codeCheck() = recorded("names/code-check") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_CODE") }
    assertEquals(NameCodeCheck(minLength = 8, years = 2, state = NameCodeState.Unused), assertIs<NameResult.Ok<NameCodeCheck>>(r).value)
  }

  @Test
  fun placedOrder() = recorded("names/code-order") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals("alicebakery.testing", order.simplexDomain)
    assertEquals(NameOpens.Address, order.opens)
    assertEquals(NameOrderKind.Code(codeShown = "SN8-CODE…SHOWN", years = 2), order.kind)
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Ordering), order.stage)
    assertEquals(Instant.parse("2030-01-01T00:00:00Z"), order.termEnds)
    assertEquals(NameTermsText(community = false, link = "TERMS_LINK", termsHash = "TERMS_HASH", text = "SimpleX general terms v1"), order.terms)
    assertTrue(order.active)
    assertFalse(NamesModel.wordsShown.value)
    assertSame(order, NamesModel.current)
    assertNull(NamesModel.ended)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("Registering alicebakery.testing").assertExists()
    onNodeWithText("Ordering").assertExists()
    onNodeWithText("REGISTRATION_ID").assertExists()
    onNodeWithText("SN8-CODE…SHOWN").assertExists()
  }

  @Test
  fun orderChangedEvent() = recorded("names/code-order") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val placed = NamesModel.orders.value.single()
    val registered = placed.copy(stage = NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registered(Instant.parse("2030-01-01T00:00:00Z"))))
    val event = json.decodeFromString<API>("""{"result": ${json.encodeToString(CR.serializer(), CR.NameOrderChanged(User.sampleData, registered))}}""")
    runBlocking { ChatController.processReceivedMsg(event) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(RegistrationStage.Registered(Instant.parse("2030-01-01T00:00:00Z")), order.registration)
    assertFalse(order.active)
    assertSame(order, NamesModel.current)
    val taken = placed.copy(stage = NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Taken))
    NamesModel.update(null, User.sampleData.userId, taken)
    assertNull(NamesModel.current)
    assertSame(taken, NamesModel.ended)
  }

  @Test
  fun draftOrder() = recorded("names/code-draft") {
    val r = runBlocking { ChatController.apiCreateNameOrder(null, 1, "alicebakery.testing", NameOpens.Address, "NAME_CODE") }
    val order = assertIs<NameResult.Ok<NameOrder>>(r).value
    assertEquals(NameOrderStage.Draft, order.stage)
    assertEquals(NameOrderKind.Code(codeShown = "SN8-CODE…SHOWN", years = 2), order.kind)
    assertEquals(NameTermsText(community = false, link = "TERMS_LINK", termsHash = "TERMS_HASH", text = "SimpleX general terms v1"), order.terms)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameOrderView(null, User.sampleData, "NAME_CODE", remember { mutableStateOf(order) }, remember { mutableStateOf(false) }, onPlaced = {})
      }
    }
    onNodeWithText("Check your order").assertExists()
    onNodeWithText("alicebakery.testing").assertExists()
    onNodeWithText("SN8-CODE…SHOWN").assertExists()
    onNodeWithText("Register with your code").performClick()
    waitForIdle()
  }

  @Test
  fun unknownCodeState() {
    val check = json.decodeFromString<NameCodeCheck>("""{"minLength": 8, "years": 2, "state": "frozen"}""")
    assertEquals(NameCodeState.Unknown("frozen"), check.state)
    assertEquals(""""frozen"""", json.encodeToString(NameCodeState.serializer(), check.state))
  }
}
