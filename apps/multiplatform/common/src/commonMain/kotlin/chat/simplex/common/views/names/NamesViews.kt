package chat.simplex.common.views.names

import SectionBottomSpacer
import SectionDividerSpaced
import SectionItemView
import SectionItemViewSpaceBetween
import SectionTextFooter
import SectionView
import TextIconSpaced
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.BasicTextField
import androidx.compose.foundation.text.KeyboardActions
import androidx.compose.foundation.text.KeyboardOptions
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.SolidColor
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.platform.LocalWindowInfo
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.TextRange
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.input.ImeAction
import androidx.compose.ui.text.input.TextFieldValue
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.badges.InvestorOffer
import chat.simplex.common.views.badges.badgeBrowserAllowed
import chat.simplex.common.views.badges.badgeStoreAvailable
import chat.simplex.common.views.chat.item.previewDate
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.onboarding.OnboardingActionButton
import chat.simplex.common.views.onboarding.TextButtonBelowOnboardingButton
import chat.simplex.common.views.usersettings.SettingsActionItem
import chat.simplex.common.views.usersettings.simplexTeamUri
import chat.simplex.common.views.usersettings.networkAndServers.ConditionsMarkdown
import chat.simplex.common.views.usersettings.networkAndServers.internalUriHandler
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.withContext
import kotlinx.datetime.Clock
import kotlin.time.Duration.Companion.seconds

private const val nameTLD = ".simplex"

private const val ownedByOther = "owned_by_other"

const val namesTestBuild = false

fun showGetSimplexName(rhId: Long?, user: User, opens: NameOpens = NameOpens.Address, label: String = "") {
  val depth = ModalManager.start.openModalCount()
  if (appPrefs.simplexNameBought.get()) {
    showNameSearch(rhId, user, null, null, depth, opens, label)
  } else {
    ModalManager.start.showModalCloseable { _ ->
      NamesWelcomeView(onContinue = { showNameSearch(rhId, user, null, null, depth, opens, label) })
    }
  }
}

fun namesPageUrl(browserOrder: String, linkReturns: Boolean): String =
  "https://simplex.domains/#/pay?app=${if (linkReturns) "true" else "desktop"}&order=$browserOrder"

fun namesEditUrl(registrationId: String): String = "https://simplex.domains/#/edit/$registrationId"

fun openNameOrderLink(user: User) {
  withBGApi {
    loadNameOrders(user.remoteHostId, user)
    withContext(Dispatchers.Main) {
      val order = NamesModel.current ?: NamesModel.ended
      if (order != null && NamesModel.userId.value == user.userId) showNameOrder(user.remoteHostId, user, order)
    }
  }
}

fun showNameRegistration(rhId: Long?, user: User, nameOrderId: Long) {
  ModalManager.start.showModalCloseable { close ->
    NameRegistrationView(rhId, user, nameOrderId, close)
  }
}

fun showUseMobileForNames() {
  AlertManager.shared.showAlertMsg(generalGetString(MR.strings.names_use_mobile_title), generalGetString(MR.strings.names_use_mobile_text))
}

fun showSimplexNames(user: User, setNameByHand: () -> Unit) {
  if (user.remoteHostId != null) {
    showUseMobileForNames()
    return
  }
  if (user.hidden) {
    setNameByHand()
    return
  }
  withBGApi {
    loadNameOrders(user.remoteHostId, user)
    withContext(Dispatchers.Main) {
      if (NamesModel.userId.value == user.userId && NamesModel.orders.value.any { it.stage !is NameOrderStage.Draft }) {
        showYourNames(user)
      } else {
        showGetSimplexName(user.remoteHostId, user)
      }
    }
  }
}

fun showChannelNames(user: User, groupId: Long, claimedName: String?, setNameByHand: () -> Unit) {
  if (user.remoteHostId != null) {
    showUseMobileForNames()
    return
  }
  if (user.hidden) {
    setNameByHand()
    return
  }
  withBGApi {
    loadNameOrders(user.remoteHostId, user)
    withContext(Dispatchers.Main) {
      val order = NamesModel.orders.value.firstOrNull { (it.opens as? NameOpens.Channel)?.groupId == groupId && it.stage !is NameOrderStage.Draft && !it.shownElsewhere }
      when {
        order != null && NamesModel.userId.value == user.userId -> showNameOrder(user.remoteHostId, user, order)
        claimedName != null -> showHandSetName(user, claimedName, NameOpens.Channel(groupId), setNameByHand)
        else -> showGetSimplexName(user.remoteHostId, user, NameOpens.Channel(groupId))
      }
    }
  }
}

private fun showYourNames(user: User) {
  ModalManager.start.showModal(settings = true, cardScreen = true) { SimplexNamesView(user) }
}

fun showSimplexName(rhId: Long?, user: User, nameOrderId: Long) {
  ModalManager.start.showModal(settings = true, cardScreen = true) { SimplexNameView(rhId, user, nameOrderId) }
}

private fun showRecoveryKey(rhId: Long?) {
  ModalManager.start.showModal { YourRecoveryKeyView(rhId) }
}

fun showNameOrder(rhId: Long?, user: User, order: NameOrder) {
  when {
    order.registration is RegistrationStage.Registered -> showSimplexName(rhId, user, order.nameOrderId)
    order.stage is NameOrderStage.Browser -> showBrowserOrder(rhId, user, order)
    else -> showNameRegistration(rhId, user, order.nameOrderId)
  }
}

suspend fun removeOrderName(rhId: Long?, order: NameOrder) {
  val userId = NamesModel.userId.value ?: return
  when (val r = chatModel.controller.apiRemoveOrderName(rhId, userId, order.nameOrderId)) {
    is NameResult.Ok -> withContext(Dispatchers.Main) {
      val (user, removed) = r.value
      chatModel.updateUser(user)
      NamesModel.update(rhId, user.userId, removed)
    }
    is NameResult.Failed -> showNameErrorAlert(r.err)
  }
}

suspend fun loadNameOrders(rhId: Long?, user: User) {
  when (val r = chatModel.controller.apiGetNameOrders(rhId, user.userId)) {
    is NameResult.Ok -> withContext(Dispatchers.Main) { NamesModel.set(rhId, user.userId, r.value.first, r.value.second) }
    is NameResult.Failed -> Log.e(TAG, "apiGetNameOrders: ${r.err?.string}")
  }
}

fun openNameCodeLink(user: User, code: String) {
  withBGApi {
    when (val r = chatModel.controller.apiCheckNameCode(user.remoteHostId, user.userId, code)) {
      is NameResult.Ok -> withContext(Dispatchers.Main) {
        val checked = r.value
        if (checked is CheckedNameCode.Prepaid && checked.check.state != NameCodeState.Unused) {
          AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.names_error_title), text = chatModel.controller.nameCodeStateText(checked.check.state))
        } else {
          showCheckedCode(user.remoteHostId, user, code, checked, ModalManager.start.openModalCount(), NameOpens.Address)
        }
      }
      is NameResult.Failed -> showNameErrorAlert(r.err)
    }
  }
}

private fun showCheckedCode(rhId: Long?, user: User, code: String, checked: CheckedNameCode, depth: Int, opens: NameOpens) {
  when (checked) {
    is CheckedNameCode.Prepaid -> showNameSearch(rhId, user, code, checked.check, depth, opens)
    is CheckedNameCode.Owner -> showBringInName(rhId, user, code, checked.check, depth)
  }
}

private fun showBringInName(rhId: Long?, user: User, code: String, check: NameMoveCheck, depth: Int) {
  ModalManager.start.showModalCloseable { _ ->
    BringInNameView(rhId, user, code, check, onMoved = { moved -> showPlacedOrder(rhId, user, moved, depth) })
  }
}

fun showNameSearchFor(user: User, label: String) {
  showGetSimplexName(user.remoteHostId, user, label = label)
}

private fun showNameSearch(rhId: Long?, user: User, code: String?, check: NameCodeCheck?, depth: Int, opens: NameOpens, label: String = "") {
  val ordering = mutableStateOf(false)
  ModalManager.start.showModalCloseable { close ->
    NameSearchView(
      rhId, user, code, check, ordering.value, opens,
      onRegister = { name -> startOrder(rhId, user, code, name, depth, ordering, opens) },
      onRemoveCode = if (code != null) close else null,
      initialLabel = label,
      canPay = namesTestBuild || !badgeStoreAvailable || badgeBrowserAllowed(),
      onUseCode = if (code == null) {{ text, checked -> showCheckedCode(rhId, user, text, checked, depth, opens) }} else null,
      onUseName = { name -> useName(rhId, user, opens, name, depth) }
    )
  }
}

private fun startOrder(rhId: Long?, user: User, code: String?, name: String, depth: Int, ordering: MutableState<Boolean>, opens: NameOpens) {
  if (ordering.value) return
  ordering.value = true
  withBGApi {
    try {
      withRecoveryKey(rhId, user) { draftOrder(rhId, user, code, name, depth, opens) }
    } finally {
      withContext(Dispatchers.Main) { ordering.value = false }
    }
  }
}

private suspend fun withRecoveryKey(rhId: Long?, user: User, next: suspend () -> Unit) {
  when (val wallet = chatModel.controller.apiGetWallet(rhId, user.userId)) {
    is NameResult.Ok ->
      if (wallet.value == null) {
        withContext(Dispatchers.Main) {
          ModalManager.start.showModalCloseable { close ->
            RecoveryKeyView(rhId, created = false, onContinue = {
              close()
              withBGApi { next() }
            })
          }
        }
      } else {
        next()
      }
    is NameResult.Failed -> showNameErrorAlert(wallet.err)
  }
}

private suspend fun draftOrder(rhId: Long?, user: User, code: String?, name: String, depth: Int, opens: NameOpens) {
  val draft = chatModel.controller.apiCreateNameOrder(rhId, user.userId, name, opens, code)
  val noAddressLink = draft is NameResult.Failed && (draft.err as? ChatError.ChatErrorChat)?.errorType.let { it is ChatErrorType.CENameOrderError && it.nameOrderError is NameOrderError.NoAddressLink }
  if (noAddressLink) {
    AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.names_order_opens), text = generalGetString(MR.strings.names_opens_nothing_no_link))
  }
  when (val r = if (noAddressLink) chatModel.controller.apiCreateNameOrder(rhId, user.userId, name, NameOpens.Empty, code) else draft) {
    is NameResult.Ok -> withContext(Dispatchers.Main) {
      val order = mutableStateOf(r.value)
      val accepted = mutableStateOf(false)
      val changeOpens: suspend (NameOpens) -> NameResult<NameOrder> = { o -> chatModel.controller.apiCreateNameOrder(rhId, user.userId, order.value.simplexDomain, o, code) }
      ModalManager.start.showModalCloseable { close ->
        if (code == null) {
          PaidOrderView(rhId, user, order, accepted, depth, close, changeOpens, target = opens)
        } else {
          NameOrderView(
            user, order, accepted, changeOpens,
            place = { o -> chatModel.controller.apiRegisterNameWithCode(rhId, user.userId, o.nameOrderId, o.terms.termsHash) },
            onPlaced = { placed -> showPlacedOrder(rhId, user, placed, depth) },
            target = opens
          )
        }
      }
    }
    is NameResult.Failed -> showNameErrorAlert(r.err)
  }
}

private fun showPlacedOrder(rhId: Long?, user: User, placed: NameOrder, depth: Int) {
  NamesModel.update(rhId, user.userId, placed)
  while (ModalManager.start.openModalCount() > depth) ModalManager.start.closeModal()
  showNameRegistration(rhId, user, placed.nameOrderId)
}

private fun showBrowserOrder(rhId: Long?, user: User, browserOrder: NameOrder) {
  val order = mutableStateOf(browserOrder)
  val accepted = mutableStateOf(true)
  val depth = ModalManager.start.openModalCount()
  ModalManager.start.showModalCloseable { close ->
    PaidOrderView(rhId, user, order, accepted, depth, close, changeOpens = { NameResult.Ok(order.value) }, target = orderTarget(browserOrder.opens))
  }
}

@Composable
private fun PaidOrderView(rhId: Long?, user: User, order: MutableState<NameOrder>, accepted: MutableState<Boolean>, depth: Int, close: () -> Unit, changeOpens: suspend (NameOpens) -> NameResult<NameOrder>, target: NameOpens) {
  val placed = NamesModel.order(order.value.nameOrderId)?.takeIf { it.stage is NameOrderStage.Placed || it.stage is NameOrderStage.Refused }
  if (placed != null) {
    NameRegistrationView(rhId, user, placed.nameOrderId, close)
    return
  }
  val uriHandler = LocalUriHandler.current
  NameOrderView(
    user, order, accepted, changeOpens,
    place = { o -> payInBrowser(rhId, user, o) { uriHandler.openUriCatching(it) } },
    onPlaced = { inBrowser ->
      order.value = inBrowser
      NamesModel.update(rhId, user.userId, inBrowser)
    },
    remove = { removeBrowserOrder(rhId, user, order.value) { while (ModalManager.start.openModalCount() > depth) ModalManager.start.closeModal() } },
    target = target
  )
}

suspend fun payInBrowser(rhId: Long?, user: User, order: NameOrder, open: (String) -> Unit): NameResult<NameOrder> =
  when (val r = chatModel.controller.apiPayNameInBrowser(rhId, user.userId, order.nameOrderId, order.terms.termsHash)) {
    is NameResult.Ok -> {
      val (inBrowser, browserOrder) = r.value
      withContext(Dispatchers.Main) { open(namesPageUrl(browserOrder, appLinkSchemeRegistered())) }
      NameResult.Ok(inBrowser)
    }
    is NameResult.Failed -> r
  }

private fun removeBrowserOrder(rhId: Long?, user: User, order: NameOrder, onRemoved: () -> Unit) {
  withBGApi {
    when (val r = chatModel.controller.apiDeleteNameOrder(rhId, user.userId, order.nameOrderId)) {
      is NameResult.Ok -> withContext(Dispatchers.Main) {
        NamesModel.remove(rhId, user.userId, order.nameOrderId)
        onRemoved()
      }
      is NameResult.Failed -> showNameErrorAlert(r.err)
    }
  }
}

private fun showOrderNameSearch(rhId: Long?, user: User, order: NameOrder) {
  val kind = order.kind
  val check = (kind as? NameOrderKind.Code)?.let { NameCodeCheck(codeShown = it.codeShown, minLength = it.minLength, years = it.years, state = NameCodeState.Unused) }
  val depth = ModalManager.start.openModalCount() - 1
  val ordering = mutableStateOf(false)
  ModalManager.start.showModalCloseable { _ ->
    NameSearchView(rhId, user, if (check != null) "" else null, check, ordering.value, order.opens, onRegister = { name -> selectOrderName(rhId, user, order, name, depth, ordering) }, onRemoveCode = null, kept = kind as? NameOrderKind.Paid)
  }
}

private fun useName(rhId: Long?, user: User, opens: NameOpens, name: String, depth: Int) {
  withBGApi {
    val used = when (opens) {
      is NameOpens.Address -> runCatching { chatModel.controller.apiSetUserDomain(rhId, name) }.getOrNull()?.also { u -> withContext(Dispatchers.Main) { chatModel.updateUser(u) } } != null
      is NameOpens.Channel -> {
        val groupInfo = (chatModel.getGroupChat(opens.groupId)?.chatInfo as? ChatInfo.Group)?.groupInfo
        val access = groupInfo?.groupProfile?.publicGroup?.publicGroupAccess ?: PublicGroupAccess()
        chatModel.controller.apiSetPublicGroupAccess(rhId, opens.groupId, access.copy(groupDomainClaim = SimplexDomainClaim(name)))?.also { g -> withContext(Dispatchers.Main) { chatModel.chatsContext.updateGroup(rhId, g) } } != null
      }
      is NameOpens.ChannelDeleted, is NameOpens.Empty -> false
    }
    if (used) {
      loadNameOrders(rhId, user)
      withContext(Dispatchers.Main) { while (ModalManager.start.openModalCount() > depth) ModalManager.start.closeModal() }
    }
  }
}

private fun selectOrderName(rhId: Long?, user: User, taken: NameOrder, name: String, depth: Int, ordering: MutableState<Boolean>) {
  if (ordering.value) return
  ordering.value = true
  withBGApi {
    try {
      when (val terms = chatModel.controller.apiGetNameTerms(rhId, user.userId, name)) {
        is NameResult.Ok -> withContext(Dispatchers.Main) {
          val order = mutableStateOf(taken.copy(simplexDomain = name, terms = terms.value, stage = NameOrderStage.Draft))
          val accepted = mutableStateOf(false)
          ModalManager.start.showModalCloseable { _ ->
            NameOrderView(
              user, order, accepted,
              changeOpens = { opens -> NameResult.Ok(order.value.copy(opens = opens)) },
              place = { o -> chatModel.controller.apiSelectOrderName(rhId, user.userId, o.nameOrderId, o.simplexDomain, o.opens, o.terms.termsHash) },
              onPlaced = { placed -> showPlacedOrder(rhId, user, placed, depth) },
              keptPayment = taken.kind is NameOrderKind.Paid,
              target = orderTarget(taken.opens)
            )
          }
        }
        is NameResult.Failed -> showNameErrorAlert(terms.err)
      }
    } finally {
      withContext(Dispatchers.Main) { ordering.value = false }
    }
  }
}

private fun showNameErrorAlert(err: ChatError?) {
  AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.names_error_title), text = chatModel.controller.nameErrorText(err))
}

private fun nameCodeComplete(text: String): Boolean = text.count { it.isLetterOrDigit() } >= 23

private fun orderTarget(opens: NameOpens): NameOpens = if (opens is NameOpens.Channel) opens else NameOpens.Address

private fun channelName(groupId: Long): String = chatModel.getGroupChat(groupId)?.chatInfo?.displayName ?: "$groupId"

@Composable
private fun opensText(profileName: String, opens: NameOpens): String = when (opens) {
  is NameOpens.Address -> String.format(stringResource(MR.strings.names_opens_address), profileName)
  is NameOpens.Channel -> String.format(stringResource(MR.strings.names_opens_channel), channelName(opens.groupId))
  is NameOpens.ChannelDeleted -> stringResource(MR.strings.names_opens_deleted_channel)
  is NameOpens.Empty -> stringResource(MR.strings.names_opens_nothing)
}

private fun nameLabel(text: String): String =
  text.lowercase().filter { it in 'a'..'z' || it in '0'..'9' || it == '-' }.take(63)

@Composable
fun NameOrderRow(profileName: String, order: NameOrder, click: () -> Unit) {
  SectionItemView(click) {
    Icon(painterResource(MR.images.ic_at), null, tint = MaterialTheme.colors.secondary)
    Spacer(Modifier.width(DEFAULT_PADDING_HALF + 4.dp))
    Column {
      Text(order.simplexDomain)
      Text(nameStateText(profileName, order), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary)
    }
  }
}

@Composable
private fun nameStateText(profileName: String, order: NameOrder): String {
  if (order.stage is NameOrderStage.Refused) return stringResource(
    when {
      order.stage.refusal == ownedByOther -> MR.strings.names_step_not_registered
      order.kind is NameOrderKind.Moved -> MR.strings.names_not_moved_title
      else -> MR.strings.names_refused_title
    }
  )
  if (order.stage is NameOrderStage.Moving) return stringResource(MR.strings.names_row_moving)
  return when (val r = order.registration) {
    is RegistrationStage.Registered -> {
      val until = localDate(r.expiresAt)
      when {
        order.opens == NameOpens.Empty -> stringResource(MR.strings.names_row_opens_nothing)
        r.shownOn is NameShownOn.Another -> String.format(stringResource(MR.strings.names_replaced_by), r.shownOn.simplexDomain)
        r.shownOn is NameShownOn.None -> String.format(stringResource(if (order.opens is NameOpens.Address) MR.strings.names_until_not_shown else MR.strings.names_until_not_shown_channel), until)
        else -> String.format(stringResource(MR.strings.names_until_opens), until, opensText(profileName, order.opens))
      }
    }
    is RegistrationStage.Taken -> stringResource(MR.strings.names_step_taken)
    is RegistrationStage.NotRegistered -> stringResource(MR.strings.names_step_not_registered)
    is RegistrationStage.Cancelled -> stringResource(MR.strings.names_cancelled)
    else -> stringResource(MR.strings.names_step_registering)
  }
}

@Composable
fun SimplexNamesView(user: User) {
  val orders = NamesModel.orders.value.filter { it.stage !is NameOrderStage.Draft }
  SimplexNamesLayout(
    user.displayName,
    orders,
    NamesModel.wordsShown.value,
    openOrder = { showNameOrder(user.remoteHostId, user, it) },
    register = { showGetSimplexName(user.remoteHostId, user) },
    showKey = { showRecoveryKey(user.remoteHostId) }
  )
}

@Composable
internal fun SimplexNamesLayout(profileName: String, orders: List<NameOrder>, wordsShown: Boolean, openOrder: (NameOrder) -> Unit, register: () -> Unit, showKey: () -> Unit) {
  ColumnWithScrollBar {
    AppBarTitle(stringResource(MR.strings.names_simplex_names))
    SectionView(stringResource(MR.strings.names_your_names)) {
      orders.forEach { order ->
        SectionItemView({ openOrder(order) }) {
          Column {
            Text(order.simplexDomain, fontWeight = FontWeight.Medium)
            Text(nameStateText(profileName, order), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary)
          }
        }
      }
    }
    SectionDividerSpaced()
    SectionView {
      SettingsActionItem(painterResource(MR.images.ic_add), stringResource(MR.strings.names_register_a_name), register, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
    }
    SectionDividerSpaced()
    RecoveryKeySection(wordsShown, showKey)
    SectionBottomSpacer()
  }
}

@Composable
private fun RecoveryKeySection(wordsShown: Boolean, showKey: () -> Unit) {
  SectionView(stringResource(MR.strings.names_your_recovery_key)) {
    SectionItemView(showKey) {
      Icon(painterResource(MR.images.ic_vpn_key_filled), null, tint = MaterialTheme.colors.secondary)
      TextIconSpaced()
      Column {
        Text(stringResource(MR.strings.names_key_protects))
        if (!wordsShown) Text(stringResource(MR.strings.names_not_saved_yet), style = MaterialTheme.typography.caption, color = WarningOrange)
      }
    }
  }
  SectionTextFooter(stringResource(MR.strings.names_one_key_footer))
}

@Composable
fun SimplexNameView(rhId: Long?, user: User, nameOrderId: Long) {
  val order = NamesModel.order(nameOrderId) ?: return
  val clipboard = LocalClipboardManager.current
  val removing = remember { mutableStateOf(false) }
  fun removeName() {
    val registered = order.registration as? RegistrationStage.Registered ?: return
    AlertManager.shared.showAlertDialog(
      title = generalGetString(MR.strings.names_remove_name_question),
      text = String.format(generalGetString(MR.strings.names_remove_name_text), order.simplexDomain, localDate(registered.expiresAt)),
      confirmText = generalGetString(MR.strings.names_remove_name),
      destructive = true,
      onConfirm = {
        if (!removing.value) {
          removing.value = true
          withBGApi {
            try {
              removeOrderName(rhId, order)
            } finally {
              withContext(Dispatchers.Main) { removing.value = false }
            }
          }
        }
      }
    )
  }
  SimplexNameLayout(
    user.displayName,
    order,
    NamesModel.wordsShown.value,
    copy = {
      clipboard.setText(AnnotatedString(order.simplexDomain))
      showToast(generalGetString(MR.strings.copied))
    },
    showKey = { showRecoveryKey(rhId) },
    removeName = ::removeName
  )
}

@Composable
internal fun SimplexNameLayout(profileName: String, order: NameOrder, wordsShown: Boolean, copy: () -> Unit, showKey: () -> Unit, removeName: () -> Unit) {
  val registered = order.registration as? RegistrationStage.Registered
  ColumnWithScrollBar {
    AppBarTitle(stringResource(MR.strings.your_simplex_name))
    SectionView {
      SectionItemViewSpaceBetween {
        Text(order.simplexDomain, fontWeight = FontWeight.Medium)
        Text(stringResource(MR.strings.copy_verb), Modifier.clickable(onClick = copy), color = MaterialTheme.colors.primary)
      }
      if (registered != null) {
        NameRow(stringResource(MR.strings.names_order_until), localDate(registered.expiresAt))
      }
      NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, order.opens))
    }
    when (val shownOn = registered?.shownOn) {
      is NameShownOn.Another -> SectionTextFooter(String.format(stringResource(MR.strings.names_replaced_by), shownOn.simplexDomain))
      is NameShownOn.None -> when (order.opens) {
        is NameOpens.Address -> SectionTextFooter(stringResource(MR.strings.names_error_name_not_shown))
        is NameOpens.Channel -> SectionTextFooter(stringResource(MR.strings.names_error_name_not_shown_channel))
        else -> {}
      }
      else -> {}
    }
    SectionDividerSpaced()
    RecoveryKeySection(wordsShown, showKey)
    if (registered?.shownOn is NameShownOn.This) {
      SectionDividerSpaced()
      SectionView {
        SettingsActionItem(painterResource(MR.images.ic_delete), stringResource(MR.strings.names_remove_name), removeName, textColor = Color.Red, iconColor = Color.Red)
      }
    }
    SectionBottomSpacer()
  }
}

fun showHandSetName(user: User, name: String, opens: NameOpens, setNameByHand: () -> Unit) {
  ModalManager.start.showModal(settings = true, cardScreen = true) {
    val clipboard = LocalClipboardManager.current
    HandSetNameLayout(
      user.displayName,
      name,
      opens,
      copy = {
        clipboard.setText(AnnotatedString(name))
        showToast(generalGetString(MR.strings.copied))
      },
      moveIn = { showGetSimplexName(user.remoteHostId, user, opens) },
      setByHand = setNameByHand
    )
  }
}

@Composable
internal fun HandSetNameLayout(profileName: String, name: String, opens: NameOpens, copy: () -> Unit, moveIn: () -> Unit, setByHand: () -> Unit) {
  ColumnWithScrollBar {
    AppBarTitle(stringResource(MR.strings.your_simplex_name))
    SectionView {
      SectionItemViewSpaceBetween {
        Text(name, fontWeight = FontWeight.Medium)
        Text(stringResource(MR.strings.copy_verb), Modifier.clickable(onClick = copy), color = MaterialTheme.colors.primary)
      }
      NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, opens))
    }
    SectionTextFooter(stringResource(MR.strings.names_set_by_hand_footer))
    SectionDividerSpaced()
    SectionView {
      SettingsActionItem(painterResource(MR.images.ic_login), stringResource(MR.strings.names_move_into_app), moveIn, textColor = MaterialTheme.colors.primary, iconColor = MaterialTheme.colors.primary)
      SettingsActionItem(painterResource(MR.images.ic_edit), stringResource(MR.strings.names_edit_by_hand), setByHand, iconColor = MaterialTheme.colors.secondary)
    }
    SectionBottomSpacer()
  }
}

@Composable
fun YourRecoveryKeyView(rhId: Long?) {
  val words = remember { mutableStateOf<List<String>?>(null) }
  fun reveal() {
    authenticate(generalGetString(MR.strings.names_your_recovery_key), "", oneTime = true) { laResult ->
      if (laResult == LAResult.Success || laResult is LAResult.Unavailable) {
        withBGApi {
          when (val r = chatModel.controller.apiExportWalletMnemonic(rhId)) {
            is NameResult.Ok -> withContext(Dispatchers.Main) {
              words.value = r.value.split(" ").filter { it.isNotEmpty() }
              NamesModel.wordsShown.value = true
            }
            is NameResult.Failed -> showNameErrorAlert(r.err)
          }
        }
      }
    }
  }
  YourRecoveryKeyLayout(words, ::reveal)
}

@Composable
internal fun YourRecoveryKeyLayout(words: MutableState<List<String>?>, reveal: () -> Unit) {
  val shown = words.value
  NamesStep(
    title = stringResource(MR.strings.names_your_recovery_key),
    primary = if (shown == null) MR.strings.names_reveal to reveal else MR.strings.hide_verb to { words.value = null }
  ) {
    NamesText(stringResource(MR.strings.names_recovery_key_body))
    if (shown != null) RecoveryWords(shown) else MaskedWords()
    Text(stringResource(MR.strings.names_screen_private), Modifier.fillMaxWidth(), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary, textAlign = TextAlign.Center)
  }
}

@Composable
private fun MaskedWords() {
  Column(Modifier.fillMaxWidth(), verticalArrangement = Arrangement.spacedBy(6.dp)) {
    repeat(8) {
      Row(Modifier.fillMaxWidth(), horizontalArrangement = Arrangement.spacedBy(6.dp)) {
        repeat(3) {
          Box(Modifier.weight(1f).height(22.dp).clip(RoundedCornerShape(4.dp)).background(MaterialTheme.appColors.sentMessage))
        }
      }
    }
  }
}

@Composable
fun NamesWelcomeView(onContinue: () -> Unit) {
  NamesStep(
    title = stringResource(MR.strings.your_simplex_name),
    primary = MR.strings.continue_to_next_step to onContinue
  ) {
    NamesText(stringResource(MR.strings.names_welcome_body))
    NamesText(stringResource(MR.strings.names_welcome_connect))
    Spacer(Modifier.weight(1f))
    NameBadgePicture()
  }
}

@Composable
private fun NameBadgePicture() {
  Box(Modifier.size(width = 140.dp, height = 120.dp), contentAlignment = Alignment.Center) {
    Box(Modifier.size(width = 56.dp, height = 110.dp).clip(RoundedCornerShape(10.dp)).background(MaterialTheme.colors.primary))
    Box(
      Modifier
        .clip(RoundedCornerShape(50))
        .background(MaterialTheme.colors.background)
        .border(3.dp, MaterialTheme.colors.primary, RoundedCornerShape(50))
        .padding(horizontal = 16.dp, vertical = 6.dp)
    ) {
      Text("@ " + stringResource(MR.strings.names_badge_name), color = MaterialTheme.colors.primary, fontWeight = FontWeight.Bold, fontSize = 18.sp)
    }
  }
}

@Composable
fun NameSearchView(
  rhId: Long?,
  user: User,
  code: String?,
  check: NameCodeCheck?,
  ordering: Boolean,
  opens: NameOpens,
  onRegister: (String) -> Unit,
  onRemoveCode: (() -> Unit)?,
  kept: NameOrderKind.Paid? = null,
  initialLabel: String = "",
  canPay: Boolean = true,
  onUseCode: ((String, CheckedNameCode) -> Unit)? = null,
  onUseName: ((String) -> Unit)? = null
) {
  val label = remember { mutableStateOf(TextFieldValue(initialLabel, selection = TextRange(initialLabel.length))) }
  val search = remember { mutableStateOf<NameSearch?>(null) }
  val codeCheck = remember { mutableStateOf<CheckedNameCode?>(null) }
  val searchError = remember { mutableStateOf<String?>(null) }
  val searching = remember { mutableStateOf(false) }
  val scope = rememberCoroutineScope()
  fun searchName() {
    val text = label.value.text
    searching.value = true
    scope.launch {
      val checked = if (onUseCode != null && nameCodeForm(text)) chatModel.controller.apiCheckNameCode(rhId, user.userId, text) else null
      val r = if (checked == null || invalidCode(checked)) searchName(rhId, user.userId, text + nameTLD, opens) else null
      searching.value = false
      if (label.value.text == text) when {
        r is NameResult.Ok -> search.value = r.value
        r is NameResult.Failed -> searchError.value = chatModel.controller.nameErrorText(r.err)
        checked is NameResult.Ok -> codeCheck.value = checked.value
        checked is NameResult.Failed -> searchError.value = chatModel.controller.nameErrorText(checked.err)
      }
    }
  }
  LaunchedEffect(label.value.text) {
    search.value = null
    codeCheck.value = null
    searchError.value = null
  }
  LaunchedEffect(Unit) {
    if (initialLabel.isNotEmpty()) searchName()
  }
  val yourNames = onUseCode != null && NamesModel.userId.value == user.userId && NamesModel.orders.value.any { it.stage !is NameOrderStage.Draft }
  NameSearchLayout(
    label, code, check, search.value, searchError.value, ordering, searching.value, ::searchName, onRegister, onRemoveCode, kept,
    canPay = canPay,
    codeCheck = codeCheck.value,
    onUseCode = { c -> onUseCode?.invoke(label.value.text, c) },
    onYourNames = if (yourNames) {{ showYourNames(user) }} else null,
    investorOffer = canPay && onUseCode != null,
    onUseName = onUseName,
    ownName = NamesModel.userId.value == user.userId && NamesModel.orders.value.any { it.simplexDomain == label.value.text + nameTLD }
  )
}

suspend fun searchName(rhId: Long?, userId: Long, name: String, opens: NameOpens): NameResult<NameSearch> {
  val r = chatModel.controller.apiSearchName(rhId, userId, name)
  return if (r is NameResult.Ok && r.value.availability is NameAvailability.Registered && chatModel.controller.apiNameOpensChat(rhId, userId, name, opens)) {
    NameResult.Ok(r.value.copy(availability = NameAvailability.OpensChat))
  } else r
}

private fun nameCodeForm(text: String): Boolean = text.startsWith("sn") && nameCodeComplete(text)

private fun invalidCode(r: NameResult<CheckedNameCode>): Boolean =
  r is NameResult.Failed && (r.err as? ChatError.ChatErrorChat)?.errorType.let { it is ChatErrorType.CENameOrderError && it.nameOrderError is NameOrderError.InvalidCode }

@Composable
internal fun NameSearchLayout(
  label: MutableState<TextFieldValue>,
  code: String?,
  check: NameCodeCheck?,
  search: NameSearch?,
  searchError: String?,
  ordering: Boolean,
  searching: Boolean,
  onSearch: () -> Unit,
  onRegister: (String) -> Unit,
  onRemoveCode: (() -> Unit)?,
  kept: NameOrderKind.Paid? = null,
  canPay: Boolean = true,
  codeCheck: CheckedNameCode? = null,
  onUseCode: (CheckedNameCode) -> Unit = {},
  onYourNames: (() -> Unit)? = null,
  investorOffer: Boolean = false,
  onUseName: ((String) -> Unit)? = null,
  ownName: Boolean = false
) {
  val name = label.value.text + nameTLD
  val found = search?.takeIf { it.simplexDomain == name }
  val available = found?.takeIf { s -> s.availability.let { it is NameAvailability.Available && (kept == null || it.price <= kept.price) } && (canPay || code != null || kept != null) }
  val usableCode = codeCheck?.takeIf { it !is CheckedNameCode.Prepaid || it.check.state == NameCodeState.Unused }
  val searchable = found == null && codeCheck == null && label.value.text.length >= (check?.minLength ?: 1) && !searching
  ColumnWithScrollBar(
    Modifier.padding(horizontal = DEFAULT_PADDING).padding(bottom = 20.dp),
    verticalArrangement = Arrangement.spacedBy(12.dp),
    maxIntrinsicSize = true
  ) {
    Text(stringResource(MR.strings.your_simplex_name), style = MaterialTheme.typography.h1, fontWeight = FontWeight.Bold)
    Row(
      Modifier.fillMaxWidth().clip(RoundedCornerShape(10.dp)).background(MaterialTheme.appColors.sentMessage).padding(horizontal = 12.dp, vertical = 14.dp),
      verticalAlignment = Alignment.CenterVertically
    ) {
      BasicTextField(
        value = label.value,
        onValueChange = { v -> val l = nameLabel(v.text); label.value = if (l == v.text) v else TextFieldValue(l, selection = TextRange(l.length)) },
        singleLine = true,
        textStyle = TextStyle.Default.copy(color = MaterialTheme.colors.onBackground, fontSize = 16.sp),
        keyboardOptions = KeyboardOptions(autoCorrect = false, imeAction = ImeAction.Search),
        keyboardActions = KeyboardActions(onSearch = { if (searchable) onSearch() }),
        cursorBrush = SolidColor(MaterialTheme.colors.primary),
        modifier = Modifier.weight(1f),
        decorationBox = { inner ->
          Box {
            if (label.value.text.isEmpty()) Text(stringResource(MR.strings.names_name_placeholder), color = MaterialTheme.colors.secondary)
            inner()
          }
        }
      )
      if (codeCheck == null) Text(nameTLD, color = MaterialTheme.colors.secondary)
    }
    Text(
      when {
        check != null -> String.format(stringResource(MR.strings.names_your_code_covers), check.codeShown, check.minLength)
        kept != null -> String.format(stringResource(MR.strings.names_payment_kept), kept.years)
        else -> stringResource(MR.strings.names_enter_name_code_or_key)
      },
      style = MaterialTheme.typography.caption,
      color = MaterialTheme.colors.secondary
    )
    if (onYourNames != null) {
      Row(
        Modifier.fillMaxWidth().clip(RoundedCornerShape(10.dp)).background(MaterialTheme.appColors.sentMessage).clickable(onClick = onYourNames).padding(horizontal = 12.dp, vertical = 12.dp),
        verticalAlignment = Alignment.CenterVertically
      ) {
        Text(stringResource(MR.strings.names_your_names), Modifier.weight(1f))
        Icon(painterResource(MR.images.ic_chevron_right), null, tint = MaterialTheme.colors.secondary)
      }
    }
    when {
      codeCheck is CheckedNameCode.Owner -> NamesText(String.format(stringResource(MR.strings.names_name_key_of), codeCheck.check.simplexDomain), color = SimplexGreen)
      codeCheck is CheckedNameCode.Prepaid && usableCode != null -> NamesText(String.format(stringResource(MR.strings.names_code_covers), codeCheck.check.minLength, codeCheck.check.years), color = SimplexGreen)
      codeCheck is CheckedNameCode.Prepaid -> NamesText(chatModel.controller.nameCodeStateText(codeCheck.check.state), color = MaterialTheme.colors.error)
      found != null -> NameSearchResult(found, check?.years, kept, ownName)
      searchError != null -> Text(searchError, color = MaterialTheme.colors.error)
    }
    if (codeCheck == null && found?.availability is NameAvailability.Available && !canPay && code == null && kept == null) {
      NamesText(stringResource(MR.strings.names_buy_later), color = MaterialTheme.colors.secondary)
    }
    Spacer(Modifier.weight(1f))
    Column(Modifier.fillMaxWidth(), horizontalAlignment = Alignment.CenterHorizontally) {
      when {
        codeCheck != null -> NamesPrimaryButton(if (codeCheck is CheckedNameCode.Owner) MR.strings.continue_to_next_step else MR.strings.names_use_this_code, enabled = usableCode != null) { usableCode?.let(onUseCode) }
        found == null -> NamesPrimaryButton(MR.strings.search_verb, enabled = searchable, onSearch)
        found.availability is NameAvailability.OpensChat && onUseName != null -> NamesPrimaryButton(MR.strings.names_use_this_name, enabled = true) { onUseName(name) }
        else -> NamesPrimaryButton(if (kept != null) MR.strings.names_register_with_payment else MR.strings.names_register, enabled = available != null && !ordering) { onRegister(name) }
      }
      if (investorOffer) {
        InvestorOffer(stringResource(MR.strings.invest_banner_title))
      } else {
        TextButtonBelowOnboardingButton(if (onRemoveCode != null) stringResource(MR.strings.names_remove_code) else "", onRemoveCode)
      }
    }
  }
}

@Composable
private fun NameSearchResult(search: NameSearch, codeYears: Int?, kept: NameOrderKind.Paid? = null, ownName: Boolean = false) {
  val (status, color) = when (val a = search.availability) {
    is NameAvailability.Available -> stringResource(MR.strings.names_available) to SimplexGreen
    is NameAvailability.Registered -> stringResource(MR.strings.names_registered) to MaterialTheme.colors.error
    is NameAvailability.OpensChat -> stringResource(if (ownName) MR.strings.names_your_name_opens_this_chat else MR.strings.names_registered_opens_this_chat) to SimplexGreen
    is NameAvailability.Reserved -> stringResource(MR.strings.names_reserved) to MaterialTheme.colors.error
    is NameAvailability.TooShort -> String.format(stringResource(MR.strings.names_too_short), a.minLength) to MaterialTheme.colors.error
  }
  Row(
    Modifier.fillMaxWidth().clip(RoundedCornerShape(10.dp)).background(MaterialTheme.appColors.sentMessage).padding(horizontal = 12.dp, vertical = 10.dp),
    verticalAlignment = Alignment.CenterVertically
  ) {
    Column(Modifier.weight(1f)) {
      Text(search.simplexDomain, fontWeight = FontWeight.Bold)
      Text(status, style = MaterialTheme.typography.caption, color = color)
    }
    val available = search.availability
    if (available is NameAvailability.Available) {
      Column(Modifier.padding(start = 8.dp).widthIn(max = 120.dp), horizontalAlignment = Alignment.End) {
        when {
          kept != null && available.price <= kept.price -> Text(stringResource(MR.strings.names_covered_by_payment), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary, textAlign = TextAlign.End)
          codeYears == null -> Text(usdText(available.price), fontWeight = FontWeight.Bold)
        }
        if (kept == null) Text(String.format(stringResource(MR.strings.names_years), codeYears ?: available.years), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary)
      }
    }
  }
}

@Composable
fun RecoveryKeyView(rhId: Long?, created: Boolean, onContinue: () -> Unit) {
  val keyCreated = remember { mutableStateOf(created) }
  val creating = remember { mutableStateOf(false) }
  val words = remember { mutableStateOf<List<String>?>(null) }
  fun createKey() {
    if (creating.value) return
    creating.value = true
    withBGApi {
      val r = chatModel.controller.apiCreateWallet(rhId)
      withContext(Dispatchers.Main) {
        creating.value = false
        when (r) {
          is NameResult.Ok -> keyCreated.value = true
          is NameResult.Failed -> showNameErrorAlert(r.err)
        }
      }
    }
  }
  val clipboard = LocalClipboardManager.current
  fun exportWords(use: (List<String>) -> Unit) {
    withBGApi {
      when (val r = chatModel.controller.apiExportWalletMnemonic(rhId)) {
        is NameResult.Ok -> withContext(Dispatchers.Main) {
          use(r.value.split(" ").filter { it.isNotEmpty() })
          NamesModel.wordsShown.value = true
        }
        is NameResult.Failed -> showNameErrorAlert(r.err)
      }
    }
  }
  fun withWords(use: (List<String>) -> Unit) {
    if (created) {
      authenticate(generalGetString(MR.strings.names_save_your_key), "", oneTime = true) { laResult ->
        if (laResult == LAResult.Success || laResult is LAResult.Unavailable) exportWords(use)
      }
    } else {
      exportWords(use)
    }
  }
  RecoveryKeyLayout(
    keyCreated.value,
    overSetUp = !created,
    words,
    ::createKey,
    showWords = { withWords { words.value = it } },
    copyWords = {
      withWords {
        clipboard.copyPrivateText(it.joinToString(" "))
        showToast(generalGetString(MR.strings.copied))
      }
    },
    onContinue
  )
}

@Composable
private fun RecoveryKeyLayout(keyCreated: Boolean, overSetUp: Boolean, words: MutableState<List<String>?>, createKey: () -> Unit, showWords: () -> Unit, copyWords: () -> Unit, onContinue: () -> Unit) {
  when {
    !keyCreated -> SetUpKeyLayout(createKey)
    overSetUp -> ModalBottomSheetLayout(
      scrimColor = Color.Black.copy(alpha = 0.12F),
      sheetContent = {
        NamesSheetContent(if (words.value != null) 640.dp else 380.dp) { KeyCreatedLayout(words, showWords, copyWords, onContinue) }
      },
      sheetState = rememberModalBottomSheetState(initialValue = ModalBottomSheetValue.Expanded, confirmValueChange = { it != ModalBottomSheetValue.Hidden }),
      sheetShape = RoundedCornerShape(topStart = 18.dp, topEnd = 18.dp)
    ) {
      Box(Modifier.fillMaxSize().background(MaterialTheme.colors.background)) { SetUpKeyLayout(createKey = {}) }
    }
    else -> KeyCreatedLayout(words, showWords, copyWords, onContinue)
  }
}

@Composable
internal fun SetUpKeyLayout(createKey: () -> Unit) {
  NamesStep(
    title = stringResource(MR.strings.names_set_up_key),
    primary = MR.strings.names_create_new_key to createKey
  ) {
    NamesText(stringResource(MR.strings.names_set_up_key_body))
    Spacer(Modifier.weight(1f))
    Icon(painterResource(MR.images.ic_vpn_key_filled), null, Modifier.size(120.dp), tint = MaterialTheme.colors.primary)
  }
}

@Composable
internal fun KeyCreatedLayout(words: MutableState<List<String>?>, showWords: () -> Unit, copyWords: () -> Unit, onContinue: () -> Unit) {
  val shown = words.value
  NamesStep(
    title = stringResource(MR.strings.names_key_created),
    primary = MR.strings.continue_to_next_step to onContinue
  ) {
    NamesText(stringResource(if (shown != null) MR.strings.names_key_words_body else MR.strings.names_key_created_body))
    if (shown != null) {
      RecoveryWords(shown)
      TextButton({ words.value = null }) { Text(stringResource(MR.strings.hide_verb), color = MaterialTheme.colors.primary) }
    } else {
      Row(Modifier.fillMaxWidth().clip(RoundedCornerShape(10.dp)).background(MaterialTheme.appColors.sentMessage).padding(14.dp), verticalAlignment = Alignment.CenterVertically) {
        Text("•••••• •••••• ••••••", Modifier.weight(1f), fontFamily = FontFamily.Monospace)
        Icon(painterResource(MR.images.ic_content_copy), stringResource(MR.strings.copy_verb), Modifier.size(20.dp).clickable(onClick = copyWords), tint = MaterialTheme.colors.primary)
      }
      TextButton(showWords) { Text(stringResource(MR.strings.show_verb), color = MaterialTheme.colors.primary) }
    }
  }
}

@Composable
private fun RecoveryWords(words: List<String>) {
  val clipboard = LocalClipboardManager.current
  Column(Modifier.fillMaxWidth().clip(RoundedCornerShape(10.dp)).background(MaterialTheme.appColors.sentMessage).padding(10.dp)) {
    Row(Modifier.fillMaxWidth(), verticalAlignment = Alignment.CenterVertically) {
      Text(String.format(stringResource(MR.strings.names_key_words_count), words.size), Modifier.weight(1f), style = MaterialTheme.typography.caption, color = MaterialTheme.colors.secondary)
      Icon(
        painterResource(MR.images.ic_content_copy),
        stringResource(MR.strings.copy_verb),
        Modifier.size(20.dp).clickable {
          clipboard.copyPrivateText(words.joinToString(" "))
          showToast(generalGetString(MR.strings.copied))
        },
        tint = MaterialTheme.colors.primary
      )
    }
    Spacer(Modifier.height(6.dp))
    words.chunked(3).forEachIndexed { row, rowWords ->
      Row(Modifier.fillMaxWidth()) {
        rowWords.forEachIndexed { col, w ->
          Text("${row * 3 + col + 1} $w", Modifier.weight(1f).padding(vertical = 2.dp), fontFamily = FontFamily.Monospace, fontSize = 13.sp)
        }
      }
    }
  }
}

@Composable
fun NameOrderView(
  user: User,
  order: MutableState<NameOrder>,
  accepted: MutableState<Boolean>,
  changeOpens: suspend (NameOpens) -> NameResult<NameOrder>,
  place: suspend (NameOrder) -> NameResult<NameOrder>,
  onPlaced: (NameOrder) -> Unit,
  remove: (() -> Unit)? = null,
  keptPayment: Boolean = false,
  target: NameOpens = NameOpens.Address
) {
  val submitting = remember { mutableStateOf(false) }
  val uriHandler = LocalUriHandler.current
  fun setOpens(opens: NameOpens) {
    if (submitting.value) return
    submitting.value = true
    withBGApi {
      val r = changeOpens(opens)
      withContext(Dispatchers.Main) {
        submitting.value = false
        when (r) {
          is NameResult.Ok -> {
            if (r.value.terms.termsHash != order.value.terms.termsHash) accepted.value = false
            order.value = r.value
          }
          is NameResult.Failed -> showNameErrorAlert(r.err)
        }
      }
    }
  }
  fun register() {
    if (submitting.value) return
    submitting.value = true
    withBGApi {
      val r = place(order.value)
      withContext(Dispatchers.Main) {
        submitting.value = false
        when (r) {
          is NameResult.Ok -> onPlaced(r.value)
          is NameResult.Failed -> showNameErrorAlert(r.err)
        }
      }
    }
  }
  val conditions = rememberModalBottomSheetState(initialValue = ModalBottomSheetValue.Hidden)
  val scope = rememberCoroutineScope()
  fun showConditions() {
    scope.launch { conditions.show() }
  }
  fun acceptConditions() {
    accepted.value = true
    scope.launch { conditions.hide() }
  }
  NameConditionsSheet(order.value.terms, conditions, openLink = { uriHandler.openExternalLink(order.value.terms.link) }, accept = ::acceptConditions) {
    NameOrderLayout(user.displayName, order.value, accepted, submitting.value, ::setOpens, ::showConditions, ::register, remove, keptPayment, target)
  }
}

@Composable
internal fun NamesSheetContent(height: Dp, content: @Composable () -> Unit) {
  CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler()) {
    Box(Modifier.fillMaxWidth().height(height)) { content() }
  }
}

@Composable
internal fun NameConditionsSheet(terms: NameTermsText, state: ModalBottomSheetState, openLink: () -> Unit, accept: () -> Unit, content: @Composable () -> Unit) {
  ModalBottomSheetLayout(
    scrimColor = Color.Black.copy(alpha = 0.12F),
    sheetContent = {
      NamesSheetContent(420.dp) { NameConditionsView(terms, openLink, accept) }
    },
    sheetState = state,
    sheetShape = RoundedCornerShape(topStart = 18.dp, topEnd = 18.dp)
  ) {
    Box(Modifier.fillMaxSize().background(MaterialTheme.colors.background)) { content() }
  }
}

@Composable
internal fun NameOrderLayout(
  profileName: String,
  order: NameOrder,
  accepted: MutableState<Boolean>,
  submitting: Boolean,
  setOpens: (NameOpens) -> Unit,
  showConditions: () -> Unit,
  register: () -> Unit,
  remove: (() -> Unit)? = null,
  keptPayment: Boolean = false,
  target: NameOpens = NameOpens.Address
) {
  val kind = order.kind
  val waiting = order.stage is NameOrderStage.Browser
  ColumnWithScrollBar(
    Modifier.padding(bottom = 20.dp),
    horizontalAlignment = Alignment.CenterHorizontally,
    maxIntrinsicSize = true
  ) {
    NamesTitle(stringResource(MR.strings.names_check_your_order))
    SectionView {
      NameRow(stringResource(MR.strings.names_order_name), order.simplexDomain)
      when {
        waiting || order.opens is NameOpens.ChannelDeleted -> NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, order.opens))
        order.opens != NameOpens.Empty -> NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, order.opens), action = painterResource(MR.images.ic_close) to { setOpens(NameOpens.Empty) })
        else -> NameRow(stringResource(MR.strings.names_order_opens), stringResource(MR.strings.names_opens_nothing), link = stringResource(if (target is NameOpens.Channel) MR.strings.names_open_channel else MR.strings.names_open_address) to { setOpens(target) })
      }
      NameRow(stringResource(MR.strings.names_order_until), String.format(stringResource(MR.strings.names_until_years), localDate(order.termEnds), kind.orderYears))
      when (kind) {
        is NameOrderKind.Code -> NameRow(stringResource(MR.strings.names_order_code), kind.codeShown)
        is NameOrderKind.Paid -> NameRow(stringResource(MR.strings.names_order_total), if (keptPayment) stringResource(MR.strings.names_covered_by_payment) else usdText(kind.price))
        is NameOrderKind.Moved -> NameRow(stringResource(MR.strings.names_order_name_key), kind.codeShown)
      }
    }
    if (kind is NameOrderKind.Code) {
      Text(stringResource(MR.strings.names_free_name), Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF), color = MaterialTheme.colors.secondary)
    }
    if (waiting) {
      NameNote(String.format(stringResource(MR.strings.names_waiting_payment), order.simplexDomain), MaterialTheme.colors.primary)
    }
    Spacer(Modifier.weight(1f))
    ConditionsCheckbox(order.terms, accepted, waiting, showConditions)
    NamesPrimaryButton(
      when {
        keptPayment -> MR.strings.names_register_with_payment
        kind is NameOrderKind.Paid -> MR.strings.names_pay_in_browser
        else -> MR.strings.names_register_with_code
      },
      enabled = (accepted.value || waiting) && !submitting,
      onClick = register
    )
    if (waiting && remove != null) TextButtonBelowOnboardingButton(stringResource(MR.strings.names_remove_order), remove)
    else TextButtonBelowOnboardingButton("", null)
  }
}

@Composable
private fun ConditionsCheckbox(terms: NameTermsText, accepted: MutableState<Boolean>, locked: Boolean, showConditions: () -> Unit) {
  Row(Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING), verticalAlignment = Alignment.CenterVertically) {
    Checkbox(accepted.value || locked, { accepted.value = it }, enabled = !locked, colors = CheckboxDefaults.colors(checkedColor = MaterialTheme.colors.primary))
    Text(stringResource(MR.strings.names_i_accept) + " ", style = MaterialTheme.typography.body2)
    Text(
      stringResource(if (terms.community) MR.strings.names_community_conditions else MR.strings.names_conditions),
      Modifier.clickable(onClick = showConditions),
      style = MaterialTheme.typography.body2,
      color = MaterialTheme.colors.primary
    )
  }
}

@Composable
fun BringInNameView(rhId: Long?, user: User, code: String, check: NameMoveCheck, onMoved: (NameOrder) -> Unit) {
  val current = remember { mutableStateOf(check) }
  val accepted = remember { mutableStateOf(false) }
  val moving = remember { mutableStateOf(false) }
  val checking = remember { mutableStateOf(false) }
  val leftWhileOff = remember { mutableStateOf(false) }
  val uriHandler = LocalUriHandler.current
  fun checkAgain() {
    if (checking.value) return
    checking.value = true
    withBGApi {
      try {
        when (val r = chatModel.controller.apiCheckNameCode(rhId, user.userId, code)) {
          is NameResult.Ok -> (r.value as? CheckedNameCode.Owner)?.let { withContext(Dispatchers.Main) { current.value = it.check } }
          is NameResult.Failed -> showNameErrorAlert(r.err)
        }
      } finally {
        withContext(Dispatchers.Main) { checking.value = false }
      }
    }
  }
  fun move() {
    if (moving.value) return
    moving.value = true
    withBGApi {
      try {
        withRecoveryKey(rhId, user) {
          when (val r = chatModel.controller.apiMoveName(rhId, user.userId, code, current.value.terms.termsHash)) {
            is NameResult.Ok -> withContext(Dispatchers.Main) { onMoved(r.value) }
            is NameResult.Failed -> showNameErrorAlert(r.err)
          }
        }
      } finally {
        withContext(Dispatchers.Main) { moving.value = false }
      }
    }
  }
  val focused = LocalWindowInfo.current.isWindowFocused
  LaunchedEffect(focused) {
    when {
      !focused && !current.value.movable -> leftWhileOff.value = true
      focused && leftWhileOff.value -> {
        leftWhileOff.value = false
        checkAgain()
      }
    }
  }
  val conditions = rememberModalBottomSheetState(initialValue = ModalBottomSheetValue.Hidden)
  val scope = rememberCoroutineScope()
  fun acceptConditions() {
    accepted.value = true
    scope.launch { conditions.hide() }
  }
  NameConditionsSheet(current.value.terms, conditions, openLink = { uriHandler.openExternalLink(current.value.terms.link) }, accept = ::acceptConditions) {
    BringInNameLayout(
      user.displayName, current.value, accepted, moving.value,
      showConditions = { scope.launch { conditions.show() } },
      move = ::move,
      editLinks = { uriHandler.openUriCatching(namesEditUrl(current.value.registrationId)) },
      checking = checking.value,
      checkAgain = ::checkAgain
    )
  }
}

@Composable
internal fun BringInNameLayout(profileName: String, check: NameMoveCheck, accepted: MutableState<Boolean>, moving: Boolean, showConditions: () -> Unit, move: () -> Unit, editLinks: () -> Unit, checking: Boolean = false, checkAgain: () -> Unit = {}) {
  val moveOff = !check.movable
  ColumnWithScrollBar(
    Modifier.padding(bottom = 20.dp),
    horizontalAlignment = Alignment.CenterHorizontally,
    maxIntrinsicSize = true
  ) {
    NamesTitle(stringResource(MR.strings.names_bring_in_a_name))
    SectionView {
      NameRow(stringResource(MR.strings.names_order_name_key), check.codeShown, checked = true)
      NameRow(stringResource(MR.strings.names_order_name), check.simplexDomain)
      NameRow(stringResource(MR.strings.names_order_until), localDate(check.termEnds))
      when (check.opens) {
        is NameCodeOpens.Address -> NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, NameOpens.Address))
        is NameCodeOpens.Channel -> NameRow(stringResource(MR.strings.names_order_opens), opensText(profileName, NameOpens.Channel(check.opens.groupId)))
        is NameCodeOpens.AnotherAddress -> NameRow(stringResource(MR.strings.names_order_opens), stringResource(MR.strings.names_another_address), valueColor = MaterialTheme.colors.error)
        is NameCodeOpens.AnotherChannel -> NameRow(stringResource(MR.strings.names_order_opens), stringResource(MR.strings.names_another_channel), valueColor = MaterialTheme.colors.error)
        is NameCodeOpens.Empty -> NameRow(stringResource(MR.strings.names_order_opens), stringResource(MR.strings.names_opens_nothing), valueColor = MaterialTheme.colors.error)
      }
    }
    Text(stringResource(MR.strings.names_move_body), Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF), color = MaterialTheme.colors.secondary)
    if (moveOff) {
      NameNote(stringResource(MR.strings.names_set_address_on_site), MaterialTheme.colors.error)
    }
    Spacer(Modifier.weight(1f))
    if (moveOff) {
      NamesPrimaryButton(MR.strings.names_check_again, enabled = !checking, onClick = checkAgain)
    } else {
      ConditionsCheckbox(check.terms, accepted, locked = false, showConditions)
      NamesPrimaryButton(MR.strings.names_move_into_app, enabled = accepted.value && !moving, onClick = move)
    }
    TextButtonBelowOnboardingButton(if (moveOff) stringResource(MR.strings.names_edit_links_on_site) else "", if (moveOff) editLinks else null)
  }
}

@Composable
fun NameConditionsView(terms: NameTermsText, openLink: () -> Unit, accept: () -> Unit) {
  ColumnWithScrollBar(
    Modifier.padding(horizontal = DEFAULT_PADDING).padding(top = 20.dp, bottom = 20.dp),
    verticalArrangement = Arrangement.spacedBy(12.dp),
    horizontalAlignment = Alignment.CenterHorizontally,
    maxIntrinsicSize = true
  ) {
    Text(
      stringResource(if (terms.community) MR.strings.names_community_conditions else MR.strings.names_conditions),
      style = MaterialTheme.typography.h2, fontWeight = FontWeight.Bold, textAlign = TextAlign.Center
    )
    val parentUriHandler = LocalUriHandler.current
    CompositionLocalProvider(LocalUriHandler provides remember { internalUriHandler(parentUriHandler) }) {
      Box(Modifier.fillMaxWidth()) { ConditionsMarkdown(terms.text) }
    }
    Spacer(Modifier.weight(1f))
    TextButton(openLink) { Text(stringResource(MR.strings.names_read_full_conditions), color = MaterialTheme.colors.primary) }
    NamesPrimaryButton(MR.strings.accept, enabled = true, onClick = accept)
  }
}

private enum class StepState { Pending, Running, Done, Failed }

@Composable
fun NameRegistrationView(rhId: Long?, user: User, nameOrderId: Long, close: () -> Unit) {
  val order = NamesModel.orders.value.firstOrNull { it.nameOrderId == nameOrderId } ?: return
  val now = remember { mutableStateOf(Clock.System.now()) }
  LaunchedEffect(order.registration) {
    val r = order.registration
    while (r is RegistrationStage.Waiting) {
      now.value = Clock.System.now()
      if (now.value >= r.registerAfter) break
      delay(1000)
    }
  }
  fun saveKey() {
    ModalManager.start.showModalCloseable { closeKey -> RecoveryKeyView(rhId, created = true, onContinue = closeKey) }
  }
  val uriHandler = LocalUriHandler.current
  val conditions = rememberModalBottomSheetState(initialValue = ModalBottomSheetValue.Hidden)
  val scope = rememberCoroutineScope()
  val askedTerms = remember { mutableStateOf(order.terms) }
  fun acceptTerms(terms: NameTermsText) {
    askedTerms.value = terms
    scope.launch { conditions.show() }
  }
  fun signTerms() {
    val terms = askedTerms.value
    scope.launch { conditions.hide() }
    withBGApi {
      when (val r = chatModel.controller.apiSignNameOrder(rhId, user.userId, order.nameOrderId, terms.termsHash)) {
        is NameResult.Ok -> withContext(Dispatchers.Main) { NamesModel.update(rhId, user.userId, r.value) }
        is NameResult.Failed -> showNameErrorAlert(r.err)
      }
    }
  }
  NameConditionsSheet(askedTerms.value, conditions, openLink = { uriHandler.openExternalLink(askedTerms.value.link) }, accept = ::signTerms) {
    NameRegistrationLayout(user.displayName, order, now.value, NamesModel.wordsShown.value, close, ::saveKey, searchAnother = { showOrderNameSearch(rhId, user, order) }, acceptTerms = ::acceptTerms, developerTools = chatModel.controller.appPrefs.developerTools.get())
  }
}

@Composable
internal fun NameRegistrationLayout(profileName: String, order: NameOrder, now: kotlinx.datetime.Instant, wordsShown: Boolean, close: () -> Unit, saveKey: () -> Unit, searchAnother: (() -> Unit)?, acceptTerms: (NameTermsText) -> Unit = {}, developerTools: Boolean = false) {
  val name = order.simplexDomain
  val stage = order.stage
  val registration = order.registration.let { if (it is RegistrationStage.Waiting && now >= it.registerAfter) RegistrationStage.Registering else it }
  val kind = order.kind
  val reference = when (stage) {
    is NameOrderStage.Placed -> stage.registrationId.takeIf { registration !is RegistrationStage.Registered && (registration !is RegistrationStage.Taken || kind is NameOrderKind.Paid) }
    is NameOrderStage.Refused -> stage.reference
    else -> null
  }
  val clipboard = LocalClipboardManager.current
  ColumnWithScrollBar(
    Modifier.padding(bottom = 20.dp),
    horizontalAlignment = Alignment.CenterHorizontally,
    maxIntrinsicSize = true
  ) {
    when {
      stage is NameOrderStage.Refused && kind is NameOrderKind.Moved -> {
        NamesTitle(stringResource(MR.strings.names_not_moved_title))
        NamesText(stringResource(MR.strings.names_not_moved_text), Modifier.padding(horizontal = DEFAULT_PADDING))
        if (stage.reference != null) {
          NameNote(stringResource(MR.strings.names_not_moved_support), MaterialTheme.colors.error)
        }
      }
      stage is NameOrderStage.Refused -> {
        val otherOwner = stage.refusal == ownedByOther
        NamesTitle(stringResource(if (otherOwner) MR.strings.names_not_registered_title else MR.strings.names_refused_title))
        NamesText(chatModel.controller.nameRefusalText(stage.refusal), Modifier.padding(horizontal = DEFAULT_PADDING))
        if (stage.reference != null) {
          NameNote(stringResource(if (otherOwner) MR.strings.names_other_owner_support else MR.strings.names_refused_contact_support), MaterialTheme.colors.error)
        }
      }
      stage is NameOrderStage.Moving -> {
        NamesTitle(String.format(stringResource(MR.strings.names_moving_title), name))
        NamesText(stringResource(MR.strings.names_registering_body), Modifier.padding(horizontal = DEFAULT_PADDING))
        MoveSteps(stage.progress)
        NameNote(stringResource(MR.strings.names_moving_note), MaterialTheme.colors.primary)
      }
      registration is RegistrationStage.Registered && kind is NameOrderKind.Moved -> {
        NamesTitle(stringResource(MR.strings.names_moved_title))
        NamesText(String.format(stringResource(MR.strings.names_moved_body), name), Modifier.padding(horizontal = DEFAULT_PADDING))
        MoveSteps(null)
        RegisteredNote(profileName, order.opens, wordsShown)
      }
      registration is RegistrationStage.Registered -> {
        NamesTitle(String.format(stringResource(MR.strings.names_yours_title), name))
        NamesText(String.format(stringResource(MR.strings.names_registered_until), localDate(registration.expiresAt)), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
        RegisteredNote(profileName, order.opens, wordsShown)
      }
      registration is RegistrationStage.Taken && kind is NameOrderKind.Paid -> {
        NamesTitle(String.format(stringResource(MR.strings.names_taken_paid_title), name))
        NamesText(stringResource(MR.strings.names_taken_paid_body), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
        val uriHandler = LocalUriHandler.current
        val primary = MaterialTheme.colors.primary
        val note = annotatedStringResource(MR.strings.names_taken_paid_note)
        NameNote(AnnotatedString(note.text, note.spanStyles.map { if (it.item.color == SimplexBlue) it.copy(item = it.item.copy(color = primary)) else it }), MaterialTheme.colors.error) {
          uriHandler.openVerifiedSimplexUri(simplexTeamUri)
        }
      }
      registration is RegistrationStage.Taken -> {
        NamesTitle(stringResource(MR.strings.names_taken_title))
        NamesText(String.format(stringResource(MR.strings.names_taken_body), name), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
        NameNote(stringResource(MR.strings.names_taken_code), MaterialTheme.colors.error)
      }
      registration is RegistrationStage.NotRegistered -> {
        NamesTitle(stringResource(MR.strings.names_not_registered_title))
        NamesText(String.format(stringResource(MR.strings.names_not_registered_body), name, chatModel.controller.notRegisteredText(registration.reason)), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
      }
      registration is RegistrationStage.Cancelled -> {
        NamesTitle(stringResource(MR.strings.names_cancelled))
        NamesText(String.format(stringResource(MR.strings.names_cancelled_body), name), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
      }
      else -> {
        NamesTitle(String.format(stringResource(MR.strings.names_registering_title), name))
        NamesText(stringResource(MR.strings.names_registering_body), Modifier.padding(horizontal = DEFAULT_PADDING))
        RegistrationSteps(registration)
        when (registration) {
          is RegistrationStage.Waiting -> {
            val left = maxOf(0L, (registration.registerAfter - now).inWholeSeconds)
            NameNote("${left / 60}:${(left % 60).toString().padStart(2, '0')}  " + stringResource(MR.strings.names_waiting_text), MaterialTheme.colors.primary)
          }
          is RegistrationStage.Registering -> NameNote(stringResource(MR.strings.names_registering_text), MaterialTheme.colors.primary)
          is RegistrationStage.SignAgain -> NameNote(stringResource(MR.strings.names_conditions_changed), MaterialTheme.colors.primary)
          else -> NameNote(stringResource(if (kind is NameOrderKind.Paid) MR.strings.names_confirming_payment else MR.strings.names_ordering_text), MaterialTheme.colors.primary)
        }
      }
    }
    SectionView {
      when (kind) {
        is NameOrderKind.Code -> NameRow(stringResource(MR.strings.names_order_code), kind.codeShown)
        is NameOrderKind.Paid -> {
          val paid = registration is RegistrationStage.Waiting || registration is RegistrationStage.SignAgain || registration is RegistrationStage.Registering || registration is RegistrationStage.Registered || registration is RegistrationStage.Taken
          NameRow(stringResource(if (paid) MR.strings.names_order_paid else MR.strings.names_order_price), String.format(stringResource(MR.strings.names_price_paid_on_site), usdText(kind.price)))
        }
        is NameOrderKind.Moved -> {}
      }
      when {
        kind is NameOrderKind.Moved -> NameRow(stringResource(MR.strings.names_order_until), localDate(order.termEnds))
        registration is RegistrationStage.Taken -> NameRow(stringResource(if (kind is NameOrderKind.Paid) MR.strings.names_order_kept_for else MR.strings.names_order_covers), String.format(stringResource(MR.strings.names_covers_one_name), kind.orderYears))
        registration is RegistrationStage.Registered -> {}
        else -> NameRow(stringResource(MR.strings.names_order_until), String.format(stringResource(MR.strings.names_until_years), localDate(order.termEnds), kind.orderYears))
      }
      if (reference != null) {
        val address = order.account.address
        val supportDetails = String.format(stringResource(MR.strings.names_support_details), reference, address)
        val copySupportDetails = painterResource(MR.images.ic_content_copy) to {
          clipboard.setText(AnnotatedString(supportDetails))
          showToast(generalGetString(MR.strings.copied))
        }
        if (developerTools) {
          NameRow(stringResource(MR.strings.names_order_reference), reference)
          NameRow(stringResource(MR.strings.names_order_name_address), address.take(6) + "…" + address.takeLast(4), action = copySupportDetails)
        } else {
          NameRow(stringResource(MR.strings.names_order_reference), reference, action = copySupportDetails)
        }
      }
    }
    if (reference != null) {
      SectionTextFooter(stringResource(MR.strings.names_support_footer))
    }
    if (registration !is RegistrationStage.Taken && kind is NameOrderKind.Code) {
      Text(stringResource(MR.strings.names_free_name), Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF), color = MaterialTheme.colors.secondary, textAlign = TextAlign.End)
    }
    Spacer(Modifier.weight(1f))
    when {
      registration is RegistrationStage.Taken && searchAnother != null -> {
        NamesPrimaryButton(if (kind is NameOrderKind.Paid) MR.strings.names_choose_another_name else MR.strings.names_search_another_name, enabled = true, onClick = searchAnother)
        TextButtonBelowOnboardingButton(stringResource(MR.strings.names_close), close)
      }
      registration is RegistrationStage.SignAgain -> {
        NamesPrimaryButton(MR.strings.names_review_conditions, enabled = true, onClick = { acceptTerms(registration.terms) })
        TextButtonBelowOnboardingButton(stringResource(MR.strings.names_close), close)
      }
      registration is RegistrationStage.Registered && !wordsShown -> {
        NamesPrimaryButton(MR.strings.names_close, enabled = true, onClick = close)
        TextButtonBelowOnboardingButton(stringResource(MR.strings.names_save_your_key), saveKey)
      }
      else -> {
        NamesPrimaryButton(MR.strings.names_close, enabled = true, onClick = close)
        TextButtonBelowOnboardingButton("", null)
      }
    }
  }
}

@Composable
private fun RegistrationSteps(registration: RegistrationStage?) {
  val steps: List<Pair<StringResource, StepState>> = when (registration) {
    null, is RegistrationStage.Ordering -> listOf(MR.strings.names_step_ordering to StepState.Running, MR.strings.names_step_waiting to StepState.Pending, MR.strings.names_step_registering to StepState.Pending)
    is RegistrationStage.Waiting -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Running, MR.strings.names_step_registering to StepState.Pending)
    is RegistrationStage.Registering -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Done, MR.strings.names_step_registering to StepState.Running)
    is RegistrationStage.SignAgain -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Running, MR.strings.names_step_registering to StepState.Pending)
    is RegistrationStage.Registered -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Done, MR.strings.names_step_registered to StepState.Done)
    is RegistrationStage.Taken -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Done, MR.strings.names_step_taken to StepState.Failed)
    is RegistrationStage.NotRegistered -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Done, MR.strings.names_step_not_registered to StepState.Failed)
    is RegistrationStage.Cancelled -> listOf(MR.strings.names_step_ordered to StepState.Done, MR.strings.names_step_waiting to StepState.Done, MR.strings.names_cancelled to StepState.Failed)
  }
  StepsRow(steps)
}

@Composable
private fun MoveSteps(progress: NameMoveProgress?) {
  StepsRow(
    when (progress) {
      is NameMoveProgress.Released, is NameMoveProgress.Moving -> listOf(MR.strings.names_step_released to StepState.Done, MR.strings.names_step_moving to StepState.Running, MR.strings.names_step_shown to StepState.Pending)
      is NameMoveProgress.Moved -> listOf(MR.strings.names_step_released to StepState.Done, MR.strings.names_step_moved to StepState.Done, MR.strings.names_step_shown to StepState.Running)
      null -> listOf(MR.strings.names_step_released to StepState.Done, MR.strings.names_step_moved to StepState.Done, MR.strings.names_step_shown to StepState.Done)
    }
  )
}

@Composable
private fun RegisteredNote(profileName: String, opens: NameOpens, wordsShown: Boolean) {
  val shown = when (opens) {
    is NameOpens.Address -> String.format(stringResource(MR.strings.names_shown_on_address), profileName)
    is NameOpens.Channel -> String.format(stringResource(MR.strings.names_shown_on_channel), channelName(opens.groupId))
    else -> stringResource(MR.strings.names_opens_nothing_yet)
  }
  NameNote(if (wordsShown) shown else shown + " " + stringResource(MR.strings.names_key_not_saved_note), SimplexGreen)
}

@Composable
private fun StepsRow(steps: List<Pair<StringResource, StepState>>) {
  Row(Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING)) {
    steps.forEachIndexed { i, (label, state) ->
      Column(Modifier.weight(1f), horizontalAlignment = Alignment.Start) {
        StepIcon(i + 1, state)
        Spacer(Modifier.height(4.dp))
        Text(
          stringResource(label),
          style = MaterialTheme.typography.caption,
          fontWeight = FontWeight.Medium,
          color = if (state == StepState.Running) MaterialTheme.colors.primary else MaterialTheme.colors.onBackground
        )
      }
    }
  }
}

@Composable
private fun StepIcon(number: Int, state: StepState) {
  when (state) {
    StepState.Done -> Icon(painterResource(MR.images.ic_check_circle_filled), null, Modifier.size(24.dp), tint = SimplexGreen)
    StepState.Failed -> Icon(painterResource(MR.images.ic_cancel_filled), null, Modifier.size(24.dp), tint = Color.Red)
    else -> {
      val color = if (state == StepState.Running) MaterialTheme.colors.primary else MaterialTheme.colors.secondary
      Box(Modifier.size(24.dp).border(1.5.dp, color, CircleShape), contentAlignment = Alignment.Center) {
        Text("$number", color = color, fontSize = 12.sp, fontWeight = FontWeight.Medium)
      }
    }
  }
}

@Composable
private fun NameNote(text: String, color: Color) = NameNote(AnnotatedString(text), color)

@Composable
private fun NameNote(text: AnnotatedString, color: Color, onClick: (() -> Unit)? = null) {
  Text(
    text,
    Modifier
      .padding(horizontal = DEFAULT_PADDING, vertical = DEFAULT_PADDING_HALF)
      .fillMaxWidth()
      .clip(RoundedCornerShape(10.dp))
      .background(color.copy(alpha = 0.12f))
      .then(if (onClick != null) Modifier.clickable(onClick = onClick) else Modifier)
      .padding(14.dp),
    style = MaterialTheme.typography.body2
  )
}

@Composable
private fun NameRow(title: String, value: String, action: Pair<androidx.compose.ui.graphics.painter.Painter, () -> Unit>? = null, link: Pair<String, () -> Unit>? = null, valueColor: Color = Color.Unspecified, checked: Boolean = false) {
  SectionItemViewSpaceBetween {
    Text(title, color = MaterialTheme.colors.secondary)
    Row(verticalAlignment = Alignment.CenterVertically) {
      Text(value, color = valueColor)
      if (checked) {
        Icon(painterResource(MR.images.ic_check), null, Modifier.padding(start = 6.dp).size(18.dp), tint = SimplexGreen)
      }
      if (action != null) {
        Icon(action.first, null, Modifier.padding(start = 6.dp).size(18.dp).clickable(onClick = action.second), tint = MaterialTheme.colors.primary)
      }
      if (link != null) {
        Text(link.first, Modifier.padding(start = 8.dp).clickable(onClick = link.second), color = MaterialTheme.colors.primary)
      }
    }
  }
}

@Composable
private fun NamesTitle(text: String) {
  Text(
    text,
    Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING).padding(top = 8.dp, bottom = DEFAULT_PADDING),
    style = MaterialTheme.typography.h1,
    fontWeight = FontWeight.Bold,
    color = MaterialTheme.colors.primary,
    textAlign = TextAlign.Center
  )
}

@Composable
private fun NamesText(text: String, modifier: Modifier = Modifier, color: Color = Color.Unspecified) {
  Text(text, modifier.fillMaxWidth(), style = MaterialTheme.typography.body1, textAlign = TextAlign.Center, color = color)
}

@Composable
private fun NamesPrimaryButton(label: StringResource, enabled: Boolean, onClick: () -> Unit) {
  OnboardingActionButton(
    modifier = if (appPlatform.isAndroid) Modifier.padding(horizontal = DEFAULT_ONBOARDING_HORIZONTAL_PADDING).fillMaxWidth() else Modifier.widthIn(min = 300.dp),
    labelId = label,
    onboarding = null,
    enabled = enabled,
    onclick = onClick
  )
}

@Composable
private fun NamesStep(
  title: String,
  primary: Pair<StringResource, () -> Unit>,
  primaryEnabled: Boolean = true,
  textButtons: List<Pair<String, () -> Unit>> = emptyList(),
  content: @Composable ColumnScope.() -> Unit
) {
  ColumnWithScrollBar(
    Modifier.padding(horizontal = 25.dp).padding(top = 8.dp, bottom = 20.dp),
    verticalArrangement = Arrangement.spacedBy(16.dp),
    horizontalAlignment = Alignment.CenterHorizontally,
    maxIntrinsicSize = true,
  ) {
    Text(title, style = MaterialTheme.typography.h1, fontWeight = FontWeight.Bold, color = MaterialTheme.colors.primary, textAlign = TextAlign.Center, modifier = Modifier.fillMaxWidth())
    content()
    Spacer(Modifier.weight(1f))
    Column(horizontalAlignment = Alignment.CenterHorizontally) {
      NamesPrimaryButton(primary.first, enabled = primaryEnabled, onClick = primary.second)
      if (textButtons.isEmpty()) TextButtonBelowOnboardingButton("", null)
      textButtons.forEach { (text, onClick) -> TextButtonBelowOnboardingButton(text, onClick) }
    }
  }
}

private val previewTerms = NameTermsText(community = false, link = "https://simplex.chat/terms#sha256=00", termsHash = "0x00", text = "You agree not to use a name you control for fraud, to impersonate people or organizations, to store links to illegal content, or to knowingly infringe the rights of others, including trademarks.")

private fun previewOrder(stage: NameOrderStage) = NameOrder(
  nameOrderId = 1,
  simplexDomain = "dynamism.simplex",
  opens = NameOpens.Address,
  account = WalletAddress(accountIndex = 1, keyPath = "m/44'/60'/1'/0/0", address = "0x014f9c09CcEeDEF1B713110d04D3a07d5B5D9b73"),
  kind = NameOrderKind.Code(codeShown = "SN8-4K2P7…8HJ52", minLength = 8, years = 5),
  stage = stage,
  termEnds = previewDate,
  terms = previewTerms,
  createdAt = previewDate
)

@Preview
@Composable
fun PreviewNamesWelcome() {
  SimpleXTheme { NamesWelcomeView(onContinue = {}) }
}

@Preview
@Composable
fun PreviewNameCode() {
  SimpleXTheme {
    NameSearchLayout(
      remember { mutableStateOf(TextFieldValue("sn8-4k2p7-9qw3e-mx6tr-8hj52")) },
      null,
      null,
      null,
      null,
      ordering = false,
      searching = false,
      onSearch = {},
      onRegister = {},
      onRemoveCode = null,
      codeCheck = CheckedNameCode.Prepaid(NameCodeCheck(codeShown = "SN8-4K2P7…8HJ52", minLength = 8, years = 5, state = NameCodeState.Unused))
    )
  }
}

@Preview
@Composable
fun PreviewNameSearch() {
  SimpleXTheme {
    NameSearchLayout(
      remember { mutableStateOf(TextFieldValue("dynamism")) },
      "SN8-4K2P7-9QW3E-MX6TR-8HJ52",
      NameCodeCheck(codeShown = "SN8-4K2P7…8HJ52", minLength = 8, years = 5, state = NameCodeState.Unused),
      NameSearch("dynamism.simplex", NameAvailability.Available(price = 10000, years = 2)),
      null,
      ordering = false,
      searching = false,
      onSearch = {},
      onRegister = {},
      onRemoveCode = {}
    )
  }
}

@Preview
@Composable
fun PreviewRecoveryKey() {
  SimpleXTheme { RecoveryKeyLayout(keyCreated = true, overSetUp = false, words = remember { mutableStateOf(null) }, createKey = {}, showWords = {}, copyWords = {}, onContinue = {}) }
}

@Preview
@Composable
fun PreviewNameOrder() {
  SimpleXTheme {
    NameOrderLayout("Alice", previewOrder(NameOrderStage.Draft), remember { mutableStateOf(true) }, submitting = false, setOpens = {}, showConditions = {}, register = {})
  }
}

@Preview
@Composable
fun PreviewNameRegistering() {
  SimpleXTheme {
    NameRegistrationLayout("Alice", previewOrder(NameOrderStage.Placed("r1", RegistrationStage.Waiting(previewDate + 18.seconds))), previewDate, wordsShown = false, close = {}, saveKey = {}, searchAnother = {})
  }
}

@Preview
@Composable
fun PreviewNameRegistered() {
  SimpleXTheme {
    NameRegistrationLayout("Alice", previewOrder(NameOrderStage.Placed("r1", RegistrationStage.Registered(previewDate, NameShownOn.This))), previewDate, wordsShown = false, close = {}, saveKey = {}, searchAnother = {})
  }
}

@Preview
@Composable
fun PreviewNameTaken() {
  SimpleXTheme {
    NameRegistrationLayout("Alice", previewOrder(NameOrderStage.Placed("r1", RegistrationStage.Taken)), previewDate, wordsShown = true, close = {}, saveKey = {}, searchAnother = {})
  }
}
