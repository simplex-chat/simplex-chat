package chat.simplex.app

import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.hasSetTextAction
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.assertIsEnabled
import androidx.compose.ui.test.assertIsNotEnabled
import androidx.compose.ui.test.performTextInput
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.*
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.views.helpers.LocalAppBarHandler
import chat.simplex.common.views.helpers.rememberAppBarHandler
import chat.simplex.common.views.names.BringInNameLayout
import chat.simplex.common.views.names.BringInNameView
import chat.simplex.common.views.names.HandSetNameLayout
import chat.simplex.common.views.names.NameOrderView
import chat.simplex.common.views.names.NameSearchView
import chat.simplex.common.views.names.namesEditUrl
import chat.simplex.common.views.names.NameRegistrationLayout
import chat.simplex.common.views.names.NameRegistrationView
import chat.simplex.common.views.names.SimplexNameView
import chat.simplex.common.views.names.SimplexNamesView
import chat.simplex.common.views.names.showSimplexNames
import chat.simplex.common.views.names.loadNameOrders
import chat.simplex.common.views.names.namesPageUrl
import chat.simplex.common.views.names.removeOrderName
import chat.simplex.common.views.names.searchName
import kotlinx.coroutines.runBlocking
import kotlinx.datetime.Instant
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlin.test.*
import kotlin.time.Duration.Companion.seconds

@OptIn(ExperimentalTestApi::class)
class NamesTest : RecordedApiTest() {
  @AfterTest
  fun clearNames() {
    NamesModel.set(null, 0, emptyList(), wordsShown = false)
    NamesModel.userId.value = null
    ChatController.appPrefs.simplexNameBought.set(false)
  }

  @Test
  fun codeCheck() = recorded("names/code-prepaid") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_CODE") }
    val checked = assertIs<CheckedNameCode.Prepaid>(assertIs<NameResult.Ok<CheckedNameCode>>(r).value)
    assertEquals(NameCodeCheck(codeShown = "SN8-CODE…SHOWN", minLength = 8, years = 2, state = NameCodeState.Unused), checked.check)
  }

  @Test
  fun moveCheck() = recorded("names/move-check") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_KEY") }
    val check = assertIs<CheckedNameCode.Owner>(assertIs<NameResult.Ok<CheckedNameCode>>(r).value).check
    assertEquals(
      NameMoveCheck(
        codeShown = "SN-NAME…KEY",
        simplexDomain = "alicebakery.simplex",
        termEnds = Instant.parse("2030-01-01T00:00:00Z"),
        opens = NameCodeOpens.Address,
        registrationId = "site-registration",
        terms = NameTermsText(community = false, link = "TERMS_LINK", termsHash = "TERMS_HASH", text = "SimpleX general terms v1")
      ),
      check
    )
    assertEquals("https://simplex.domains/#/edit/site-registration", namesEditUrl(check.registrationId))
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        BringInNameView(null, User.sampleData, "NAME_KEY", check, onMoved = {})
      }
    }
    onNodeWithText("Bring in a name").assertExists()
    onNodeWithText("SN-NAME…KEY").assertExists()
    onNodeWithText("alice's address").assertExists()
    onNodeWithText("Move into this app").assertIsNotEnabled()
    onNodeWithText("Edit links on simplex.domains").assertDoesNotExist()
  }

  @Test
  fun moveOffForNoOwnChat() = recorded("names/move-check") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_KEY") }
    val recordedCheck = assertIs<CheckedNameCode.Owner>(assertIs<NameResult.Ok<CheckedNameCode>>(r).value).check
    val opens = mutableStateOf<NameCodeOpens>(NameCodeOpens.AnotherAddress)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        BringInNameLayout("alice", recordedCheck.copy(opens = opens.value), remember { mutableStateOf(true) }, moving = false, showConditions = {}, move = {}, editLinks = {})
      }
    }
    for ((o, text) in listOf(NameCodeOpens.AnotherAddress to "Another address", NameCodeOpens.AnotherChannel to "Another channel", NameCodeOpens.Empty to "Nothing")) {
      opens.value = o
      waitForIdle()
      onNodeWithText(text).assertExists()
      onNodeWithText("Set your address or channel on the name at simplex.domains first. Saved links reach the app within a few minutes.").assertExists()
      onNodeWithText("Move into this app").assertDoesNotExist()
      onNodeWithText("Check again").assertIsEnabled()
      onNodeWithText("Edit links on simplex.domains").assertExists()
    }
  }

  @Test
  fun checkAgainReadsTheKeyAgain() = recorded("names/move-check") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_KEY") }
    val recordedCheck = assertIs<CheckedNameCode.Owner>(assertIs<NameResult.Ok<CheckedNameCode>>(r).value).check
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        BringInNameView(null, User.sampleData, "NAME_KEY", recordedCheck.copy(opens = NameCodeOpens.AnotherAddress), onMoved = {})
      }
    }
    onNodeWithText("Another address").assertExists()
    press("Check again")
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText("Move into this app").fetchSemanticsNodes().isNotEmpty() }
    onNodeWithText("alice's address").assertExists()
    onNodeWithText("Check again").assertDoesNotExist()
  }

  @Test
  fun moveIntoOwnChannel() = recorded("names/move-check-channel") {
    val r = runBlocking { ChatController.apiCheckNameCode(null, 1, "NAME_KEY") }
    val check = assertIs<CheckedNameCode.Owner>(assertIs<NameResult.Ok<CheckedNameCode>>(r).value).check
    val groupId = assertIs<NameCodeOpens.Channel>(check.opens).groupId
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        BringInNameLayout("alice", check, remember { mutableStateOf(true) }, moving = false, showConditions = {}, move = {}, editLinks = {})
      }
    }
    onNodeWithText("#$groupId").assertExists()
    onNodeWithText("Set your address or channel on the name at simplex.domains first. Saved links reach the app within a few minutes.").assertDoesNotExist()
    onNodeWithText("Move into this app").assertIsEnabled()
    onNodeWithText("Edit links on simplex.domains").assertDoesNotExist()
  }

  @Test
  fun otherOwner() = recorded("names/order-other-owner") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Refused("REGISTRATION_ID", "owned_by_other"), order.stage)
    assertFalse(order.active)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("Not registered").assertExists()
    onNodeWithText("The name is registered, and the name lookup gives it another owner.").assertExists()
    onNodeWithText("Contact SimpleX support with the order reference and the name address.").assertExists()
    onNodeWithText("REGISTRATION_ID").assertExists()
  }

  @Test
  fun signAgain() = recorded("names/order-sign-again") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    val newTerms = NameTermsText(community = false, link = "NEW_TERMS_LINK", termsHash = "NEW_TERMS_HASH", text = "SimpleX general terms v2")
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.SignAgain(newTerms)), order.stage)
    assertTrue(order.active)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("SimpleX changed the conditions of use. Accept them to complete the registration.").assertExists()
    onNodeWithText("Review conditions").assertExists()
  }

  @Test
  fun channelOrder() = recorded("names/channel-order-draft") {
    val r = runBlocking { ChatController.apiCreateNameOrder(null, 1, "alicebakery.simplex", NameOpens.Channel(1), "NAME_CODE") }
    val order = assertIs<NameResult.Ok<NameOrder>>(r).value
    assertEquals(NameOpens.Channel(1), order.opens)
    assertEquals(NameOrderStage.Draft, order.stage)
  }

  @Test
  fun channelOrderRegistered() = recorded("names/channel-order-registered") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOpens.Channel(1), order.opens)
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registered(Instant.parse("2099-01-01T12:00:00Z"), NameShownOn.This)), order.stage)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        SimplexNamesView(User.sampleData)
      }
    }
    onNodeWithText("Until Jan 1, 2099 · opens #1").assertExists()
  }

  @Test
  fun moveName() = recorded("names/move-released") {
    val order = assertIs<NameResult.Ok<NameOrder>>(runBlocking { ChatController.apiMoveName(null, 1, "NAME_KEY", "TERMS_HASH") }).value
    assertEquals("alicebakery.simplex", order.simplexDomain)
    assertEquals(NameOrderKind.Moved(codeShown = "SN-NAME…KEY"), order.kind)
    assertEquals(NameOrderStage.Moving(NameMoveProgress.Released), order.stage)
    assertTrue(order.active)
  }

  @Test
  fun movingOrder() = recorded("names/move-moving") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Moving(NameMoveProgress.Moving), order.stage)
    assertSame(order, NamesModel.current)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("Moving alicebakery.simplex").assertExists()
    onNodeWithText("The name is moved from its name key to this app on this device, at no charge.").assertExists()
    onNodeWithText("Released").assertExists()
    onNodeWithText("Shown").assertExists()
  }

  @Test
  fun movedOrderWaitsForLookup() = recorded("names/move-moved") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Moving(NameMoveProgress.Moved), order.stage)
    assertTrue(order.active)
  }

  @Test
  fun movedOrder() = recorded("names/move-registered") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("site-registration", RegistrationStage.Registered(Instant.parse("2099-01-01T12:00:00Z"), NameShownOn.This)), order.stage)
    assertFalse(order.active)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("The name is in your app").assertExists()
    onNodeWithText("alicebakery.simplex is yours, controlled by your recovery key. Its name key can no longer be used for it.").assertExists()
    onNodeWithText("Moved").assertExists()
    onNodeWithText("Save your key").assertExists()
  }

  @Test
  fun nameAvailable() = recorded("names/search-available") {
    val r = runBlocking { searchName(null, 1, "alicebakery.simplex", NameOpens.Address) }
    assertEquals(NameSearch("alicebakery.simplex", NameAvailability.Available(price = 10000, years = 2)), assertIs<NameResult.Ok<NameSearch>>(r).value)
  }

  @Test
  fun nameLookedUpOnSearch() = recorded("names/search-available") {
    val recordedSend = chatSendCmdRetry
    val sent = mutableListOf<String>()
    chatSendCmdRetry = { ctrl, cmd, retryNum -> synchronized(sent) { sent += cmd }; recordedSend(ctrl, cmd, retryNum) }
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameSearchView(null, User.sampleData, null, null, ordering = false, opens = NameOpens.Address, onRegister = {}, onRemoveCode = null)
      }
    }
    onNode(hasSetTextAction()).performTextInput("alicebakery")
    mainClock.advanceTimeBy(2_000)
    waitForIdle()
    assertEquals(listOf(), synchronized(sent) { sent.toList() })
    onNodeWithText("Register").assertDoesNotExist()
    press("Search")
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText("Available").fetchSemanticsNodes().isNotEmpty() }
    assertEquals(listOf("/_name search 1 alicebakery.simplex"), synchronized(sent) { sent.toList() })
    onNodeWithText("Register").assertIsEnabled()
  }

  @Test
  fun nameAvailableWithoutPayment() = recorded("names/search-available") {
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameSearchView(null, User.sampleData, null, null, ordering = false, opens = NameOpens.Address, onRegister = {}, onRemoveCode = null, canPay = false)
      }
    }
    onNode(hasSetTextAction()).performTextInput("alicebakery")
    press("Search")
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText("Available").fetchSemanticsNodes().isNotEmpty() }
    onNodeWithText("Buying a name comes in a later version of the app. A code or a name key works now.").assertExists()
    onNodeWithText("Register").assertIsNotEnabled()
  }

  @Test
  fun namesOnConnectedDesktop() = recordedAlerts("names/search-available") {
    showSimplexNames(User.sampleData.copy(remoteHostId = 1)) {}
    assertTexts("Use your phone for SimpleX names", "For security, the key that controls your names is created and shown only on your phone, not from a connected desktop.", "OK")
  }

  @Test
  fun channelNameOpensChat() = recorded("names/plan-own-not-shown") {
    val opens = runBlocking { searchName(null, 1, "team.simplex", NameOpens.Channel(1)) }
    assertEquals(NameSearch("team.simplex", NameAvailability.OpensChat), assertIs<NameResult.Ok<NameSearch>>(opens).value)
    val other = runBlocking { searchName(null, 1, "team.simplex", NameOpens.Channel(2)) }
    assertEquals(NameSearch("team.simplex", NameAvailability.Registered), assertIs<NameResult.Ok<NameSearch>>(other).value)
    val address = runBlocking { searchName(null, 1, "team.simplex", NameOpens.Address) }
    assertEquals(NameSearch("team.simplex", NameAvailability.OpensChat), assertIs<NameResult.Ok<NameSearch>>(address).value)
  }

  @Test
  fun nameOpensChatUsed() = recorded("names/search-registered-own") {
    val r = runBlocking { searchName(null, 1, "alicebakery.simplex", NameOpens.Address) }
    assertEquals(NameSearch("alicebakery.simplex", NameAvailability.OpensChat), assertIs<NameResult.Ok<NameSearch>>(r).value)
    var used: String? = null
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameSearchView(null, User.sampleData, null, null, ordering = false, opens = NameOpens.Address, onRegister = {}, onRemoveCode = null, onUseName = { used = it })
      }
    }
    onNode(hasSetTextAction()).performTextInput("alicebakery")
    press("Search")
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText("Use this name").fetchSemanticsNodes().isNotEmpty() }
    onNodeWithText("Registered · opens this chat").assertExists()
    press("Use this name")
    assertEquals("alicebakery.simplex", used)
  }

  @Test
  fun codeEnteredInSearch() = recorded("names/code-prepaid") {
    val recordedSend = chatSendCmdRetry
    chatSendCmdRetry = { ctrl, cmd, retryNum -> recordedSend(ctrl, cmd.replace("sn8-4k2p7-9qw3e-mx6tr-8hj52", "NAME_CODE"), retryNum) }
    var used: Pair<String, CheckedNameCode>? = null
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameSearchView(null, User.sampleData, null, null, ordering = false, opens = NameOpens.Address, onRegister = {}, onRemoveCode = null, onUseCode = { text, checked -> used = text to checked })
      }
    }
    onNodeWithText("Enter name, code or key").assertExists()
    onNode(hasSetTextAction()).performTextInput("SN8-4K2P7-9QW3E-MX6TR-8HJ52")
    press("Search")
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText("Use this code").fetchSemanticsNodes().isNotEmpty() }
    onNodeWithText("This code allows you to register a free name of 8 or more characters, for 2 years.").assertExists()
    press("Use this code")
    assertEquals("sn8-4k2p7-9qw3e-mx6tr-8hj52", used?.first)
    assertIs<CheckedNameCode.Prepaid>(used?.second)
  }

  @Test
  fun browserOrder() = recorded("names/order-browser") {
    val draft = assertIs<NameResult.Ok<NameOrder>>(runBlocking { ChatController.apiCreateNameOrder(null, 1, "alicebakery.simplex", NameOpens.Address, null) }).value
    assertEquals(NameOrderKind.Paid(price = 10000, years = 2), draft.kind)
    assertEquals(NameOrderStage.Draft, draft.stage)
    val (order, browserOrder) = assertIs<NameResult.Ok<Pair<NameOrder, String>>>(runBlocking { ChatController.apiPayNameInBrowser(null, 1, 1, "TERMS_HASH") }).value
    assertEquals(NameOrderStage.Browser(Instant.parse("2099-01-01T12:00:00Z")), order.stage)
    assertTrue(order.active)
    assertEquals("https://simplex.domains/#/pay?app=true&order=browserOrder", namesPageUrl(browserOrder, linkReturns = true))
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameOrderView(User.sampleData, remember { mutableStateOf(order) }, remember { mutableStateOf(true) }, changeOpens = { NameResult.Ok(order) }, place = { NameResult.Ok(it) }, onPlaced = {}, remove = {})
      }
    }
    onNodeWithText("$100.00").assertExists()
    onNodeWithText("Waiting for your payment. This goes on by itself once it's confirmed. alicebakery.simplex isn't held until then.").assertExists()
    onNodeWithText("Pay in browser").assertExists()
    onNodeWithText("Remove order").assertExists()
  }

  @Test
  fun browserOrderRemoved() = recorded("names/order-browser-removed") {
    assertIs<NameResult.Ok<Unit>>(runBlocking { ChatController.apiDeleteNameOrder(null, 1, 1) })
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    assertEquals(listOf(), NamesModel.orders.value)
  }

  @Test
  fun nameSetByHand() = runComposeUiTest {
    var movedIn = false
    var byHand = false
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        HandSetNameLayout("alice", "alicebakery.simplex", NameOpens.Channel(1), copy = {}, moveIn = { movedIn = true }, setByHand = { byHand = true })
      }
    }
    onNodeWithText("alicebakery.simplex").assertExists()
    onNodeWithText("#1").assertExists()
    onNodeWithText("The key that protects your names").assertDoesNotExist()
    onNodeWithText("Move into this app").performClick()
    onNodeWithText("Change or remove by hand").performClick()
    assertTrue(movedIn)
    assertTrue(byHand)
  }

  @Test
  fun removedNameShownElsewhere() = recorded("names/order-removed") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    assertTrue(NamesModel.orders.value.single().shownElsewhere)
  }

  @Test
  fun channelNameShownOnChannel() = recorded("names/channel-order-registered") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    assertFalse(NamesModel.orders.value.single().shownElsewhere)
  }

  @Test
  fun browserOrderPlaced() = recorded("names/order-browser-placed") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Ordering), order.stage)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("Payment received. Placing your order.").assertExists()
    onNodeWithText("$100.00 · simplex.domains").assertExists()
  }

  @Test
  fun placedOrder() = recorded("names/order-ordering") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals("alicebakery.simplex", order.simplexDomain)
    assertEquals(NameOpens.Address, order.opens)
    assertEquals(NameOrderKind.Code(codeShown = "SN8-CODE…SHOWN", minLength = 8, years = 2), order.kind)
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
    onNodeWithText("Registering alicebakery.simplex").assertExists()
    onNodeWithText("Ordering").assertExists()
    onNodeWithText("REGISTRATION_ID").assertExists()
    onNodeWithText("SN8-CODE…SHOWN").assertExists()
    onNodeWithText("0x014f…9b73").assertDoesNotExist()
    onNodeWithText("Your name address is public. Send it with the order reference in any support requests.").assertExists()
  }

  @Test
  fun waitEndsInRegistering() = recorded("names/order-waiting") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    val registerAfter = Instant.parse("2030-01-01T00:01:00Z")
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Waiting(registerAfter)), order.stage)
    assertTrue(order.active)
    val now = mutableStateOf(registerAfter - 18.seconds)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationLayout("alice", order, now.value, wordsShown = false, close = {}, saveKey = {}, searchAnother = {})
      }
    }
    onNodeWithText("0:18  The name is registered when the wait ends.").assertExists()
    now.value = registerAfter
    waitForIdle()
    onNodeWithText("Registering the name. It is yours in a moment.").assertExists()
  }

  @Test
  fun registeringOrder() = recorded("names/order-registering") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registering), NamesModel.orders.value.single().stage)
  }

  @Test
  fun registeredOrder() = recorded("names/order-registered") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registered(Instant.parse("2099-01-01T12:00:00Z"), NameShownOn.This)), order.stage)
    assertFalse(order.active)
    assertFalse(NamesModel.wordsShown.value)
    assertNull(NamesModel.current)
    assertSame(order, NamesModel.ended)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("alicebakery.simplex is yours").assertExists()
    onNodeWithText("Save your key").assertExists()
  }

  @Test
  fun registeredName() = recorded("names/order-registered") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        SimplexNameView(null, User.sampleData, order.nameOrderId)
      }
    }
    onNodeWithText("Your SimpleX name").assertExists()
    onNodeWithText("alicebakery.simplex").assertExists()
    onNodeWithText("Copy").assertExists()
    onNodeWithText("Not saved yet").assertExists()
    onNodeWithText("Remove name").assertExists()
  }

  @Test
  fun removeName() = recorded("names/order-removed") {
    val recording = Json.parseToJsonElement(fixtureText("names/order-registered")).jsonObject.getValue("commands").jsonObject
    val registered = (json.decodeFromString<API>(recording.getValue("/_name orders 1").toString()) as API.Result).res as CR.NameOrdersR
    NamesModel.set(null, 1, registered.nameOrders, registered.wordsShown)
    runBlocking { removeOrderName(null, registered.nameOrders.single()) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registered(Instant.parse("2099-01-01T12:00:00Z"), NameShownOn.None)), order.stage)
    assertNull(ChatModel.currentUser.value?.profile?.contactDomain)
    assertEquals("alice", ChatModel.currentUser.value?.localDisplayName)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        SimplexNameView(null, User.sampleData, order.nameOrderId)
      }
    }
    onNodeWithText("This name is not shown on your address.").assertExists()
    onNodeWithText("Remove name").assertDoesNotExist()
  }

  @Test
  fun replacedName() = recorded("names/order-replaced") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Registered(Instant.parse("2099-01-01T12:00:00Z"), NameShownOn.Another("alicebakes.simplex"))), order.stage)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        SimplexNamesView(User.sampleData)
      }
    }
    assertTrue(ChatController.appPrefs.simplexNameBought.get())
    onNodeWithText("SimpleX names").assertExists()
    onNodeWithText("Replaced by alicebakes.simplex").assertExists()
    onNodeWithText("Register a name").assertExists()
    onNodeWithText("Not saved yet").assertExists()
  }

  @Test
  fun takenOrderSelectsAnotherName() = recorded("names/order-select") {
    val terms = runBlocking { ChatController.apiGetNameTerms(null, 1, "alicebakes.simplex") }
    assertEquals(NameTermsText(community = false, link = "TERMS_LINK", termsHash = "TERMS_HASH", text = "SimpleX general terms v1"), assertIs<NameResult.Ok<NameTermsText>>(terms).value)
    val r = runBlocking { ChatController.apiSelectOrderName(null, 1, 1, "alicebakes.simplex", NameOpens.Address, "TERMS_HASH") }
    val order = assertIs<NameResult.Ok<NameOrder>>(r).value
    assertEquals("alicebakes.simplex", order.simplexDomain)
    assertEquals(NameOrderKind.Code(codeShown = "SN8-CODE…SHOWN", minLength = 8, years = 2), order.kind)
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Ordering), order.stage)
    assertTrue(order.active)
  }

  @Test
  fun orderTakenEvent() = recorded("names/order-ordering") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val events = json.decodeFromString<List<API>>(fixtureText("names/order-taken-code"))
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
    onNodeWithText("Your code wasn't used: the app keeps it for another name.").assertExists()
    onNodeWithText("One name, 2 years").assertExists()
    onNodeWithText("Search another name").assertExists()
  }

  @Test
  fun paidOrderTaken() = recorded("names/order-taken-paid") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Taken), order.stage)
    assertIs<NameOrderKind.Paid>(order.kind)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("alicebakery.simplex was taken").assertExists()
    onNodeWithText("What you paid is kept for another name. For a refund, contact the SimpleX team with its reference.").assertExists()
    onNodeWithText("Paid").assertExists()
    onNodeWithText("Kept for").assertExists()
    onNodeWithText("REGISTRATION_ID").assertExists()
    onNodeWithText("Choose another name").assertExists()
  }

  @Test
  fun closedBrowserOrder() = recorded("names/order-browser-closed") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertIs<NameOrderStage.Browser>(order.stage)
    assertEquals("alicebakers.simplex", order.simplexDomain)
  }

  @Test
  fun cancelledOrder() = recorded("names/order-cancelled") {
    runBlocking { loadNameOrders(null, User.sampleData) }
    waitForIdle()
    val order = NamesModel.orders.value.single()
    assertEquals(NameOrderStage.Placed("REGISTRATION_ID", RegistrationStage.Cancelled), order.stage)
    assertFalse(order.active)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameRegistrationView(null, User.sampleData, order.nameOrderId, close = {})
      }
    }
    onNodeWithText("The order of alicebakes.simplex was cancelled. Contact support with the order reference.").assertExists()
  }

  @Test
  fun draftOrder() = recorded("names/order-draft") {
    val r = runBlocking { ChatController.apiCreateNameOrder(null, 1, "alicebakery.simplex", NameOpens.Address, "NAME_CODE") }
    val order = assertIs<NameResult.Ok<NameOrder>>(r).value
    assertEquals(NameOrderStage.Draft, order.stage)
    assertEquals(NameOrderKind.Code(codeShown = "SN8-CODE…SHOWN", minLength = 8, years = 2), order.kind)
    assertEquals(NameTermsText(community = false, link = "TERMS_LINK", termsHash = "TERMS_HASH", text = "SimpleX general terms v1"), order.terms)
    setContent {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
        NameOrderView(User.sampleData, remember { mutableStateOf(order) }, remember { mutableStateOf(false) }, changeOpens = { NameResult.Ok(order) }, place = { NameResult.Ok(it) }, onPlaced = {})
      }
    }
    onNodeWithText("Check your order").assertExists()
    onNodeWithText("alicebakery.simplex").assertExists()
    onNodeWithText("SN8-CODE…SHOWN").assertExists()
    onNodeWithText("Register with your code").assertIsNotEnabled()
  }

  @Test
  fun staleTermsRefused() = recorded("names/order-draft") {
    val r = runBlocking { ChatController.apiRegisterNameWithCode(null, 1, 1, "0x" + "0".repeat(64)) }
    val err = assertIs<NameResult.Failed>(r).err
    assertEquals("The conditions changed. Search the name again.", ChatController.nameErrorText(err))
  }

  @Test
  fun walletOfOrder() = recorded("names/order-draft") {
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
