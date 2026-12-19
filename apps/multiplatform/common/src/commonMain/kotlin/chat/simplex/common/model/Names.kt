package chat.simplex.common.model

import androidx.compose.runtime.mutableStateOf
import kotlinx.datetime.Instant
import kotlinx.serialization.KSerializer
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import kotlinx.serialization.descriptors.PrimitiveKind
import kotlinx.serialization.descriptors.PrimitiveSerialDescriptor
import kotlinx.serialization.descriptors.SerialDescriptor
import kotlinx.serialization.encoding.Decoder
import kotlinx.serialization.encoding.Encoder

@Serializable
sealed class NameOpens {
  @Serializable @SerialName("address") object Address: NameOpens()
  @Serializable @SerialName("channel") data class Channel(val groupId: Long): NameOpens()
  @Serializable @SerialName("channelDeleted") object ChannelDeleted: NameOpens()
  @Serializable @SerialName("nothing") object Empty: NameOpens()

  val cmdString: String
    get() = when (this) {
      is Address -> "address"
      is Channel -> "channel=$groupId"
      is ChannelDeleted, is Empty -> "nothing"
    }
}

@Serializable(with = NameCodeStateSerializer::class)
sealed class NameCodeState {
  object Unused: NameCodeState()
  object Reserved: NameCodeState()
  object Used: NameCodeState()
  object Revoked: NameCodeState()
  object Expired: NameCodeState()
  object Unpaid: NameCodeState()
  data class Unknown(val state: String): NameCodeState()

  val text: String
    get() = when (this) {
      is Unused -> "unused"
      is Reserved -> "reserved"
      is Used -> "used"
      is Revoked -> "revoked"
      is Expired -> "expired"
      is Unpaid -> "unpaid"
      is Unknown -> state
    }
}

object NameCodeStateSerializer : KSerializer<NameCodeState> {
  override val descriptor: SerialDescriptor = PrimitiveSerialDescriptor("NameCodeState", PrimitiveKind.STRING)
  override fun deserialize(decoder: Decoder): NameCodeState =
    when (val v = decoder.decodeString()) {
      "unused" -> NameCodeState.Unused
      "reserved" -> NameCodeState.Reserved
      "used" -> NameCodeState.Used
      "revoked" -> NameCodeState.Revoked
      "expired" -> NameCodeState.Expired
      "unpaid" -> NameCodeState.Unpaid
      else -> NameCodeState.Unknown(v)
    }
  override fun serialize(encoder: Encoder, value: NameCodeState) = encoder.encodeString(value.text)
}

@Serializable
data class NameCodeCheck(val codeShown: String, val minLength: Int, val years: Int, val state: NameCodeState)

@Serializable
data class NameTermsText(val community: Boolean, val link: String, val termsHash: String, val text: String)

@Serializable
sealed class NameCodeOpens {
  @Serializable @SerialName("address") object Address: NameCodeOpens()
  @Serializable @SerialName("channel") data class Channel(val groupId: Long): NameCodeOpens()
  @Serializable @SerialName("anotherAddress") object AnotherAddress: NameCodeOpens()
  @Serializable @SerialName("anotherChannel") object AnotherChannel: NameCodeOpens()
  @Serializable @SerialName("nothing") object Empty: NameCodeOpens()
}

@Serializable
data class NameMoveCheck(
  val codeShown: String,
  val simplexDomain: String,
  val termEnds: Instant,
  val opens: NameCodeOpens,
  val registrationId: String,
  val terms: NameTermsText
) {
  val movable: Boolean get() = opens is NameCodeOpens.Address || opens is NameCodeOpens.Channel
}

sealed class CheckedNameCode {
  class Prepaid(val check: NameCodeCheck): CheckedNameCode()
  class Owner(val check: NameMoveCheck): CheckedNameCode()
}

@Serializable
sealed class NameMoveProgress {
  @Serializable @SerialName("released") object Released: NameMoveProgress()
  @Serializable @SerialName("moving") object Moving: NameMoveProgress()
  @Serializable @SerialName("moved") object Moved: NameMoveProgress()
}

@Serializable
sealed class NameAvailability {
  @Serializable @SerialName("available") data class Available(val price: Long, val years: Int): NameAvailability()
  @Serializable @SerialName("registered") object Registered: NameAvailability()
  @Serializable @SerialName("opensChat") object OpensChat: NameAvailability()
  @Serializable @SerialName("reserved") object Reserved: NameAvailability()
  @Serializable @SerialName("tooShort") data class TooShort(val minLength: Int): NameAvailability()
}

@Serializable
data class NameSearch(val simplexDomain: String, val availability: NameAvailability)

@Serializable
sealed class NameOrderKind {
  @Serializable @SerialName("code") data class Code(val codeShown: String, val minLength: Int, val years: Int): NameOrderKind()
  @Serializable @SerialName("paid") data class Paid(val price: Long, val years: Int): NameOrderKind()
  @Serializable @SerialName("moved") data class Moved(val codeShown: String): NameOrderKind()

  val orderYears: Int get() = when (this) {
    is Code -> years
    is Paid -> years
    is Moved -> 0
  }
}

fun usdText(cents: Long): String = "$" + (cents / 100) + "." + (cents % 100).toString().padStart(2, '0')

@Serializable
sealed class NotRegisteredReason {
  @Serializable @SerialName("failed") data class Failed(val failReason: String): NotRegisteredReason()
  @Serializable @SerialName("closed") data class Closed(val closedBy: String): NotRegisteredReason()
}

@Serializable
sealed class RegistrationStage {
  @Serializable @SerialName("ordering") object Ordering: RegistrationStage()
  @Serializable @SerialName("waiting") data class Waiting(val registerAfter: Instant): RegistrationStage()
  @Serializable @SerialName("registering") object Registering: RegistrationStage()
  @Serializable @SerialName("registered") data class Registered(val expiresAt: Instant, val shownOn: NameShownOn): RegistrationStage()
  @Serializable @SerialName("signAgain") data class SignAgain(val terms: NameTermsText): RegistrationStage()
  @Serializable @SerialName("taken") object Taken: RegistrationStage()
  @Serializable @SerialName("notRegistered") data class NotRegistered(val reason: NotRegisteredReason): RegistrationStage()
  @Serializable @SerialName("cancelled") object Cancelled: RegistrationStage()
}

@Serializable
sealed class NameShownOn {
  @Serializable @SerialName("this") object This: NameShownOn()
  @Serializable @SerialName("another") data class Another(val simplexDomain: String): NameShownOn()
  @Serializable @SerialName("none") object None: NameShownOn()
}

@Serializable
sealed class NameOrderStage {
  @Serializable @SerialName("draft") object Draft: NameOrderStage()
  @Serializable @SerialName("browser") data class Browser(val linkExpiresAt: Instant): NameOrderStage()
  @Serializable @SerialName("sending") object Sending: NameOrderStage()
  @Serializable @SerialName("moving") data class Moving(val progress: NameMoveProgress): NameOrderStage()
  @Serializable @SerialName("placed") data class Placed(val registrationId: String, val registration: RegistrationStage): NameOrderStage()
  @Serializable @SerialName("refused") data class Refused(val reference: String? = null, val refusal: String): NameOrderStage()
}

@Serializable
data class WalletAddress(val accountIndex: Long, val keyPath: String, val address: String)

@Serializable
data class WalletInfo(val accountIndexes: List<Long>, val nextAccountIndex: Long, val wordsShown: Boolean)

@Serializable
data class NameOrder(
  val nameOrderId: Long,
  val simplexDomain: String,
  val opens: NameOpens,
  val account: WalletAddress,
  val kind: NameOrderKind,
  val stage: NameOrderStage,
  val termEnds: Instant,
  val terms: NameTermsText,
  val createdAt: Instant
) {
  val registration: RegistrationStage? get() = (stage as? NameOrderStage.Placed)?.registration

  val shownElsewhere: Boolean get() = (registration as? RegistrationStage.Registered)?.let { it.shownOn !is NameShownOn.This } ?: false

  val bought: Boolean get() = stage is NameOrderStage.Placed || stage is NameOrderStage.Moving

  val active: Boolean get() = stage is NameOrderStage.Sending || stage is NameOrderStage.Browser || stage is NameOrderStage.Moving || when (registration) {
    is RegistrationStage.Ordering, is RegistrationStage.Waiting, is RegistrationStage.Registering, is RegistrationStage.SignAgain -> true
    else -> false
  }
}

@Serializable
sealed class NameOrderError {
  val string: String get() = when (this) {
    is ServiceNotConfigured -> "serviceNotConfigured"
    is HiddenProfile -> "hiddenProfile"
    is NameNotOrderable -> "nameNotOrderable"
    is NoAddressLink -> "noAddressLink"
    is InvalidCode -> "invalidCode"
    is CodeNotUsable -> "codeNotUsable ${state.text}"
    is CodeNotCovering -> "codeNotCovering $minLength"
    is TermsNotCurrent -> "termsNotCurrent"
    is DeploymentNotPinned -> "deploymentNotPinned"
    is OrderNotDraft -> "orderNotDraft"
    is OrderNotTaken -> "orderNotTaken"
    is NameNotShown -> "nameNotShown"
    is OrderNotPaidInBrowser -> "orderNotPaidInBrowser"
    is OrderPaid -> "orderPaid"
    is SignatureNotAsked -> "signatureNotAsked"
    is NameCodeHoldsNoName -> "nameCodeHoldsNoName"
    is NameOpensNoOwnChat -> "nameOpensNoOwnChat"
    is NotPublicChannel -> "notPublicChannel"
    is ServiceRefused -> "serviceRefused $refusal"
    is InvalidResponse -> "invalidResponse"
  }

  @Serializable @SerialName("serviceNotConfigured") object ServiceNotConfigured: NameOrderError()
  @Serializable @SerialName("hiddenProfile") object HiddenProfile: NameOrderError()
  @Serializable @SerialName("nameNotOrderable") object NameNotOrderable: NameOrderError()
  @Serializable @SerialName("noAddressLink") object NoAddressLink: NameOrderError()
  @Serializable @SerialName("invalidCode") object InvalidCode: NameOrderError()
  @Serializable @SerialName("codeNotUsable") class CodeNotUsable(val state: NameCodeState): NameOrderError()
  @Serializable @SerialName("codeNotCovering") class CodeNotCovering(val minLength: Int): NameOrderError()
  @Serializable @SerialName("termsNotCurrent") object TermsNotCurrent: NameOrderError()
  @Serializable @SerialName("deploymentNotPinned") object DeploymentNotPinned: NameOrderError()
  @Serializable @SerialName("orderNotDraft") object OrderNotDraft: NameOrderError()
  @Serializable @SerialName("orderNotTaken") object OrderNotTaken: NameOrderError()
  @Serializable @SerialName("nameNotShown") object NameNotShown: NameOrderError()
  @Serializable @SerialName("orderNotPaidInBrowser") object OrderNotPaidInBrowser: NameOrderError()
  @Serializable @SerialName("orderPaid") object OrderPaid: NameOrderError()
  @Serializable @SerialName("signatureNotAsked") object SignatureNotAsked: NameOrderError()
  @Serializable @SerialName("nameCodeHoldsNoName") object NameCodeHoldsNoName: NameOrderError()
  @Serializable @SerialName("nameOpensNoOwnChat") object NameOpensNoOwnChat: NameOrderError()
  @Serializable @SerialName("notPublicChannel") object NotPublicChannel: NameOrderError()
  @Serializable @SerialName("serviceRefused") class ServiceRefused(val refusal: String, val retryAfter: Int? = null): NameOrderError()
  @Serializable @SerialName("invalidResponse") class InvalidResponse(val message: String): NameOrderError()
}

sealed class NameResult<out T> {
  class Ok<T>(val value: T): NameResult<T>()
  class Failed(val err: ChatError?): NameResult<Nothing>()
}

object NamesModel {
  val rhId = mutableStateOf<Long?>(null)
  val userId = mutableStateOf<Long?>(null)
  val orders = mutableStateOf<List<NameOrder>>(emptyList())
  val wordsShown = mutableStateOf(false)

  fun set(rhId: Long?, userId: Long, orders: List<NameOrder>, wordsShown: Boolean) {
    this.rhId.value = rhId
    this.userId.value = userId
    this.orders.value = orders
    this.wordsShown.value = wordsShown
    if (orders.any { it.bought }) ChatController.appPrefs.simplexNameBought.set(true)
  }

  fun update(rhId: Long?, userId: Long, order: NameOrder) {
    if (this.rhId.value != rhId || this.userId.value != userId) return
    val others = orders.value.filter { it.nameOrderId != order.nameOrderId }
    orders.value = (others + order).sortedByDescending { it.nameOrderId }
    if (order.bought) ChatController.appPrefs.simplexNameBought.set(true)
  }

  fun remove(rhId: Long?, userId: Long, nameOrderId: Long) {
    if (this.rhId.value != rhId || this.userId.value != userId) return
    orders.value = orders.value.filter { it.nameOrderId != nameOrderId }
  }

  fun order(nameOrderId: Long): NameOrder? = orders.value.firstOrNull { it.nameOrderId == nameOrderId }

  val current: NameOrder? get() = orders.value.firstOrNull { it.active }

  val ended: NameOrder? get() = orders.value.firstOrNull { it.stage !is NameOrderStage.Draft }?.takeIf { !it.active }
}
