package chat.simplex.common.model

import androidx.compose.runtime.mutableStateOf
import kotlinx.datetime.Instant
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable

@Serializable
enum class NameOpens(val cmdString: String) {
  @SerialName("address") Address("address"),
  @SerialName("nothing") Empty("nothing");
}

@Serializable
enum class NameCodeState {
  @SerialName("unused") Unused,
  @SerialName("reserved") Reserved,
  @SerialName("used") Used,
  @SerialName("revoked") Revoked,
  @SerialName("expired") Expired,
  @SerialName("unpaid") Unpaid;
}

@Serializable
data class NameCodeCheck(val minLength: Int, val years: Int, val state: NameCodeState)

@Serializable
data class NameTermsText(val community: Boolean, val link: String, val termsHash: String, val text: String)

@Serializable
sealed class NameAvailability {
  @Serializable @SerialName("available") data class Available(val terms: NameTermsText? = null): NameAvailability()
  @Serializable @SerialName("registered") object Registered: NameAvailability()
  @Serializable @SerialName("reserved") object Reserved: NameAvailability()
  @Serializable @SerialName("tooShort") data class TooShort(val minLength: Int): NameAvailability()
}

@Serializable
data class NameSearch(val simplexDomain: String, val availability: NameAvailability)

@Serializable
sealed class NameOrderKind {
  @Serializable @SerialName("code") data class Code(val codeShown: String, val years: Int): NameOrderKind()
}

@Serializable
sealed class RegistrationStage {
  @Serializable @SerialName("ordering") object Ordering: RegistrationStage()
  @Serializable @SerialName("waiting") data class Waiting(val registerAfter: Instant): RegistrationStage()
  @Serializable @SerialName("registering") object Registering: RegistrationStage()
  @Serializable @SerialName("registered") data class Registered(val expiresAt: Instant): RegistrationStage()
  @Serializable @SerialName("taken") object Taken: RegistrationStage()
  @Serializable @SerialName("notRegistered") data class NotRegistered(val reason: String): RegistrationStage()
}

@Serializable
sealed class NameOrderStage {
  @Serializable @SerialName("draft") object Draft: NameOrderStage()
  @Serializable @SerialName("placed") data class Placed(val registrationId: String, val registration: RegistrationStage): NameOrderStage()
  @Serializable @SerialName("refused") data class Refused(val refusal: String): NameOrderStage()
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

  val active: Boolean get() = when (registration) {
    is RegistrationStage.Ordering, is RegistrationStage.Waiting, is RegistrationStage.Registering -> true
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
    is CodeNotUsable -> "codeNotUsable ${state.name}"
    is CodeNotCovering -> "codeNotCovering $minLength"
    is TermsNotCurrent -> "termsNotCurrent"
    is DeploymentNotPinned -> "deploymentNotPinned"
    is OrderNotDraft -> "orderNotDraft"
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
  }

  fun update(rhId: Long?, userId: Long, order: NameOrder) {
    if (this.rhId.value != rhId || this.userId.value != userId) return
    val others = orders.value.filter { it.nameOrderId != order.nameOrderId }
    orders.value = (others + order).sortedByDescending { it.nameOrderId }
  }

  fun order(nameOrderId: Long): NameOrder? = orders.value.firstOrNull { it.nameOrderId == nameOrderId }

  val placed: NameOrder? get() = orders.value.firstOrNull { it.stage is NameOrderStage.Placed }
}
