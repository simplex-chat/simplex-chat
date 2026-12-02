package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.assertIsNotEnabled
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
    assertEquals(NameCodeCheck(codeShown = "SN8-CODE…SHOWN", minLength = 8, years = 2, state = NameCodeState.Unused), assertIs<NameResult.Ok<NameCodeCheck>>(r).value)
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
  fun orderTakenEvent() = recorded("names/code-order") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val events = json.decodeFromString<List<API>>(fixtureText("names/order-taken"))
    runBlocking { events.forEach { ChatController.processReceivedMsg(it) } }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Taken), order.stage)
    assertFalse(order.active)
    assertNull(NamesModel.current)
    assertSame(order, NamesModel.ended)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("Someone registered it first").assertExists()
    onNodeWithText("REGISTRATION_ID").assertExists()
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
    onNodeWithText("Register with your code").assertIsNotEnabled()
  }

  @Test
  fun staleTermsRefused() = recorded("names/code-draft") {
    val r = runBlocking { ChatController.apiRegisterNameWithCode(null, 1, 1, "0x" + "0".repeat(64)) }
    val err = assertIs<NameResult.Failed>(r).err
    assertEquals("The conditions changed. Search the name again.", ChatController.nameErrorText(err))
  }

  @Test
  fun walletOfOrder() = recorded("names/code-draft") {
    val r = runBlocking { ChatController.apiGetWallet(null, 1) }
    val wallet = assertIs<NameResult.Ok<WalletInfo?>>(r).value
    assertEquals(WalletInfo(accountIndexes = listOf(1), nextAccountIndex = 2, wordsShown = false), wallet)
  }

  @Test
  fun unknownCodeState() {
    val check = json.decodeFromString<NameCodeCheck>("""{"codeShown": "SN8-CODE…SHOWN", "minLength": 8, "years": 2, "state": "frozen"}""")
    assertEquals(NameCodeState.Unknown("frozen"), check.state)
    assertEquals(""""frozen"""", json.encodeToString(NameCodeState.serializer(), check.state))
  }
}
