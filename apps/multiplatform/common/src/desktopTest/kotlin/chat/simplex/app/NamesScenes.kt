package chat.simplex.app

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.Surface
import androidx.compose.runtime.Composable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.text.input.TextFieldValue
import chat.simplex.common.model.*
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.chat.item.previewDate
import chat.simplex.common.views.names.*
import kotlinx.datetime.Instant
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.jsonObject
import kotlin.time.Duration.Companion.seconds

private fun recordedCommands(fixture: String): JsonObject =
  Json.parseToJsonElement(fixtureText("names/$fixture")).jsonObject.getValue("commands").jsonObject

private fun recordedResult(response: JsonElement): CR = (json.decodeFromString<API>(response.toString()) as API.Result).res

private fun recordedCode(): Pair<String, NameCodeCheck> {
  val (cmd, response) = recordedCommands("code-prepaid").entries.single()
  return cmd.removePrefix("/_name code 1 ") to (recordedResult(response) as CR.NameCodeCheckR).nameCodeCheck
}

private fun recordedDraft(): CR.NameOrderR =
  recordedResult(recordedCommands("order-draft").entries.first { it.key.startsWith("/_name order ") }.value) as CR.NameOrderR

private fun recordedOrders(fixture: String): CR.NameOrdersR = recordedResult(recordedCommands(fixture).getValue("/_name orders 1")) as CR.NameOrdersR

private fun recordedTaken(): CR.NameOrderChanged =
  json.decodeFromString<List<API>>(fixtureText("names/order-taken-code")).map { (it as API.Result).res }.filterIsInstance<CR.NameOrderChanged>().last()

@Composable
fun RecordedNameCode() = SimpleXTheme {
  val (code, check) = recordedCode()
  NameSearchLayout(remember { mutableStateOf(TextFieldValue(code)) }, null, null, null, null, ordering = false, searching = false, onSearch = {}, onRegister = {}, onRemoveCode = null, codeCheck = CheckedNameCode.Prepaid(check))
}

private fun recordedMoveCheck(): Pair<String, CR.NameMoveCheckR> {
  val (cmd, response) = recordedCommands("move-check").entries.single()
  return cmd.removePrefix("/_name code 1 ") to recordedResult(response) as CR.NameMoveCheckR
}

@Composable
fun RecordedMoveCode() = SimpleXTheme {
  val (code, r) = recordedMoveCheck()
  NameSearchLayout(remember { mutableStateOf(TextFieldValue(code)) }, null, null, null, null, ordering = false, searching = false, onSearch = {}, onRegister = {}, onRemoveCode = null, codeCheck = CheckedNameCode.Owner(r.nameMoveCheck))
}

@Composable
private fun RecordedBringIn(opens: NameCodeOpens?) = SimpleXTheme {
  val (_, r) = recordedMoveCheck()
  val check = if (opens != null) r.nameMoveCheck.copy(opens = opens) else r.nameMoveCheck
  BringInNameLayout(r.user.localDisplayName, check, remember { mutableStateOf(opens == null) }, moving = false, showConditions = {}, move = {}, editLinks = {})
}

@Composable
fun RecordedBringInName() = RecordedBringIn(null)

@Composable
fun RecordedBringInAnotherAddress() = RecordedBringIn(NameCodeOpens.AnotherAddress)

@Composable
fun RecordedNameSignAgain() = RecordedRegistration("order-sign-again")

@Composable
fun RecordedNameOtherOwner() = RecordedRegistration("order-other-owner")

@Composable
fun RecordedNameMoving() = RecordedRegistration("move-moving")

@Composable
fun RecordedNameMovedLookup() = RecordedRegistration("move-moved")

@Composable
fun RecordedNameMoved() = RecordedRegistration("move-registered")

@Composable
fun RecordedNameSearch() = SimpleXTheme {
  val (code, check) = recordedCode()
  val search = (recordedResult(recordedCommands("search-available").values.single()) as CR.NameSearchR).nameSearch
  NameSearchLayout(remember { mutableStateOf(TextFieldValue(search.simplexDomain.substringBefore("."))) }, code, check, search, null, ordering = false, searching = false, onSearch = {}, onRegister = {}, onRemoveCode = {})
}

@Composable
fun RecordedNameOrder() = SimpleXTheme {
  val draft = recordedDraft()
  NameOrderLayout(draft.user.localDisplayName, draft.nameOrder, remember { mutableStateOf(false) }, submitting = false, setOpens = {}, showConditions = {}, register = {})
}

@Composable
fun RecordedNameConditions() = SimpleXTheme {
  val draft = recordedDraft()
  SheetOver(420.dp, sheet = { NameConditionsView(draft.nameOrder.terms, openLink = {}, accept = {}) }) {
    NameOrderLayout(draft.user.localDisplayName, draft.nameOrder, remember { mutableStateOf(false) }, submitting = false, setOpens = {}, showConditions = {}, register = {})
  }
}

@Composable
fun RecordedKeyCreated() = SimpleXTheme {
  SheetOver(380.dp, sheet = { KeyCreatedLayout(remember { mutableStateOf(null) }, showWords = {}, copyWords = {}, onContinue = {}) }) {
    SetUpKeyLayout(createKey = {})
  }
}

@Composable
private fun SheetOver(sheetHeight: Dp, sheet: @Composable () -> Unit, content: @Composable () -> Unit) {
  Box(Modifier.fillMaxSize()) {
    content()
    Box(Modifier.fillMaxSize().background(Color.Black.copy(alpha = 0.12F)))
    Surface(Modifier.align(Alignment.BottomCenter).fillMaxWidth(), shape = RoundedCornerShape(topStart = 18.dp, topEnd = 18.dp)) { NamesSheetContent(sheetHeight, sheet) }
  }
}

@Composable
private fun RecordedRegistration(fixture: String, now: (NameOrder) -> Instant = { previewDate }) = SimpleXTheme {
  val orders = recordedOrders(fixture)
  val order = orders.nameOrders.single()
  NameRegistrationLayout(orders.user.localDisplayName, order, now(order), orders.wordsShown, close = {}, saveKey = {}, searchAnother = {})
}

@Composable
fun RecordedNameOrdering() = RecordedRegistration("order-ordering")

@Composable
fun RecordedNameWaiting() = RecordedRegistration("order-waiting") { (it.registration as RegistrationStage.Waiting).registerAfter - 18.seconds }

@Composable
fun RecordedNameWaitEnded() = RecordedRegistration("order-waiting") { (it.registration as RegistrationStage.Waiting).registerAfter }

@Composable
fun RecordedNameRegistering() = RecordedRegistration("order-registering")

@Composable
fun RecordedNameRegistered() = RecordedRegistration("order-registered")

@Composable
fun RecordedNameTaken() = SimpleXTheme {
  val taken = recordedTaken()
  NameRegistrationLayout(taken.user.displayName, taken.nameOrder, previewDate, wordsShown = false, close = {}, saveKey = {}, searchAnother = {})
}

@Composable
fun RecordedNameSelection() = SimpleXTheme {
  val taken = recordedTaken()
  val terms = (recordedResult(recordedCommands("order-select").getValue("/_name terms 1 alicebakes.simplex")) as CR.NameTermsR).termsOfName
  NameOrderLayout(taken.user.displayName, taken.nameOrder.copy(simplexDomain = "alicebakes.simplex", terms = terms), remember { mutableStateOf(false) }, submitting = false, setOpens = {}, showConditions = {}, register = {})
}

@Composable
fun RecordedNameSelected() = SimpleXTheme {
  val selected = recordedResult(recordedCommands("order-select").entries.first { it.key.startsWith("/_name select ") }.value) as CR.NameOrderR
  NameRegistrationLayout(selected.user.localDisplayName, selected.nameOrder, previewDate, wordsShown = false, close = {}, saveKey = {}, searchAnother = {})
}

@Composable
fun RecordedSimplexNames() = SimpleXTheme {
  val registered = recordedOrders("order-registered")
  val orders = listOf("order-registered", "order-removed", "order-replaced").map { recordedOrders(it).nameOrders.single() } + recordedTaken().nameOrder
  SimplexNamesLayout(registered.user.localDisplayName, orders, registered.wordsShown, openOrder = {}, register = {}, showKey = {})
}

@Composable
private fun RecordedSimplexName(fixture: String) = SimpleXTheme {
  val orders = recordedOrders(fixture)
  SimplexNameLayout(orders.user.localDisplayName, orders.nameOrders.single(), orders.wordsShown, copy = {}, showKey = {}, removeName = {})
}

@Composable
fun RecordedSimplexNameShown() = RecordedSimplexName("order-registered")

@Composable
fun RecordedSimplexNameRemoved() = RecordedSimplexName("order-removed")

@Composable
fun HandSetAddressName() = SimpleXTheme {
  HandSetNameLayout("alice", "alicebakery.simplex", NameOpens.Address, copy = {}, moveIn = {}, setByHand = {})
}

@Composable
fun RecordedPaidNameSearch() = SimpleXTheme {
  val search = (recordedResult(recordedCommands("search-available").values.single()) as CR.NameSearchR).nameSearch
  NameSearchLayout(remember { mutableStateOf(TextFieldValue(search.simplexDomain.substringBefore("."))) }, null, null, search, null, ordering = false, searching = false, onSearch = {}, onRegister = {}, onRemoveCode = null)
}

@Composable
private fun RecordedBrowserOrder(command: String) = SimpleXTheme {
  val r = recordedResult(recordedCommands("order-browser").entries.first { it.key.startsWith(command) }.value)
  val (user, order) = when (r) {
    is CR.NameOrderR -> r.user.localDisplayName to r.nameOrder
    is CR.NameBrowserOrderR -> "alice" to r.nameOrder
    else -> error("unexpected $r")
  }
  NameOrderLayout(user, order, remember { mutableStateOf(false) }, submitting = false, setOpens = {}, showConditions = {}, register = {}, remove = {})
}

@Composable
fun RecordedPaidOrder() = RecordedBrowserOrder("/_name order ")

@Composable
fun RecordedPaidWaiting() = RecordedBrowserOrder("/_name browser ")

@Composable
fun RecordedPaidOrdering() = RecordedRegistration("order-browser-placed")

@Composable
fun RecordedPaidTaken() = RecordedRegistration("order-taken-paid")

@Composable
fun RecordedPaymentKept() = SimpleXTheme {
  val taken = recordedOrders("order-taken-paid").nameOrders.single()
  val search = (recordedResult(recordedCommands("search-available").values.single()) as CR.NameSearchR).nameSearch.copy(simplexDomain = "alicebakers.simplex")
  NameSearchLayout(remember { mutableStateOf(TextFieldValue(search.simplexDomain.substringBefore("."))) }, null, null, search, null, ordering = false, searching = false, onSearch = {}, onRegister = {}, onRemoveCode = null, kept = taken.kind as NameOrderKind.Paid)
}

@Composable
fun RecordedKeptOrder() = SimpleXTheme {
  val taken = recordedOrders("order-taken-paid")
  val terms = (recordedResult(recordedCommands("order-select-paid").getValue("/_name terms 1 alicebakers.simplex")) as CR.NameTermsR).termsOfName
  NameOrderLayout(taken.user.localDisplayName, taken.nameOrders.single().copy(simplexDomain = "alicebakers.simplex", terms = terms), remember { mutableStateOf(false) }, submitting = false, setOpens = {}, showConditions = {}, register = {}, keptPayment = true)
}

@Composable
fun RecordedNameCancelled() = RecordedRegistration("order-cancelled")

@Composable
fun RecoveryKeyMasked() = SimpleXTheme {
  YourRecoveryKeyLayout(remember { mutableStateOf(null) }, reveal = {})
}
