package chat.simplex.common.views.helpers

import SectionItemView
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.material.MaterialTheme
import androidx.compose.material.Text
import androidx.compose.runtime.Composable
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.style.TextAlign
import chat.simplex.common.BuildConfigCommon
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.NetworkProxy
import chat.simplex.common.model.NetworkProxyAuth
import chat.simplex.common.model.json
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.WarningOrange
import chat.simplex.common.views.onboarding.ReadMoreButton
import chat.simplex.res.*
import kotlinx.coroutines.*
import kotlinx.coroutines.sync.withLock
import kotlinx.datetime.Clock
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import kotlinx.serialization.Transient
import okhttp3.Call
import okhttp3.OkHttpClient
import okhttp3.Request
import okhttp3.Response
import java.net.Authenticator
import java.net.InetSocketAddress
import java.net.PasswordAuthentication
import java.net.Proxy
import java.security.MessageDigest
import java.util.UUID
import kotlin.time.Duration
import kotlin.time.Duration.Companion.hours

data class SemVer(
  val major: Int,
  val minor: Int,
  val patch: Int,
  val preRelease: String? = null,
  val buildNumber: Int? = null,
): Comparable<SemVer?> {

  val isNotStable: Boolean = preRelease != null

  override fun compareTo(other: SemVer?): Int {
    if (other == null) return 1
    return when {
      major != other.major -> major.compareTo(other.major)
      minor != other.minor -> minor.compareTo(other.minor)
      patch != other.patch -> patch.compareTo(other.patch)
      preRelease != null && other.preRelease != null -> {
        val pr = preRelease.compareTo(other.preRelease, ignoreCase = true)
        when {
          pr != 0 -> pr
          buildNumber != null && other.buildNumber != null -> buildNumber.compareTo(other.buildNumber)
          buildNumber != null -> -1
          other.buildNumber != null -> 1
          else -> 0
        }
      }
      preRelease != null -> -1
      other.preRelease != null -> 1
      else -> 0
    }
  }

  companion object {
    private val regex = Regex("^(\\d+)\\.(\\d+)\\.(\\d+)(?:-([A-Za-z]+)\\.(\\d+))?\$")
    fun from(tagName: String): SemVer? {
      val trimmed = tagName.trimStart { it == 'v' }
      val redacted = when {
        trimmed.contains('-') && trimmed.substringBefore('-').count { it == '.' } == 1 -> "${trimmed.substringBefore('-')}.0-${trimmed.substringAfter('-')}"
        trimmed.substringBefore('-').count { it == '.' } == 1 -> "${trimmed}.0"
        else -> trimmed
      }
      val group = regex.matchEntire(redacted)?.groups
      return if (group != null) {
        SemVer(
          major = group[1]?.value?.toIntOrNull() ?: return null,
          minor = group[2]?.value?.toIntOrNull() ?: return null,
          patch = group[3]?.value?.toIntOrNull() ?: return null,
          preRelease = group[4]?.value,
          buildNumber = group[5]?.value?.toIntOrNull(),
        )
      } else {
        null
      }
    }

    fun fromCurrentVersionName(): SemVer? {
      val currentVersionName = if (appPlatform.isAndroid) BuildConfigCommon.ANDROID_VERSION_NAME else BuildConfigCommon.DESKTOP_VERSION_NAME
      return from(currentVersionName)
    }
  }
}

@Serializable
data class GitHubRelease(
  @SerialName("tag_name")
  val tagName: String,
  @SerialName("html_url")
  val htmlUrl: String,
  val name: String,
  val draft: Boolean,
  @SerialName("prerelease")
  private val preRelease: Boolean,
  val body: String,
  @SerialName("published_at")
  val publishedAt: String,
  val assets: List<GitHubAsset>
) {
  @Transient
  val semVer: SemVer? = SemVer.from(tagName)

  @Transient
  val buildNumber: Int? = tagName.substringAfterLast('-', "").toIntOrNull()

  val isConsideredBeta: Boolean = preRelease || semVer == null || semVer.isNotStable
}

@Serializable
data class GitHubAsset(
  @SerialName("browser_download_url")
  val browserDownloadUrl: String,
  val name: String,
  val size: Long,

  val isAppImage: Boolean = name.lowercase().contains(".appimage")
)

private val UPDATE_CHECK_INTERVAL = 24.hours

private var updateCheckerJob: Job = Job()
fun stopUpdateChecker() = updateCheckerJob.cancel()
fun setupUpdateChecker() = withLongRunningApi {
  updateCheckerJob.cancel()
  if (appPrefs.appUpdateChannel.get() != AppUpdatesChannel.INTERNAL) {
    removeAlphaUiUpdates()
  }
  if (appPrefs.appUpdateChannel.get() == AppUpdatesChannel.DISABLED) {
    return@withLongRunningApi
  }
  checkForUpdate()
  createUpdateJob()
}

fun resumeUpdateChecker() {
  val now = Clock.System.now()
  val checkedAt = appPrefs.appUpdateCheckedAt.get()
  if (checkedAt == null || checkedAt > now || now - checkedAt >= UPDATE_CHECK_INTERVAL) {
    setupUpdateChecker()
  } else if (appPrefs.appUpdateChannel.get() != AppUpdatesChannel.DISABLED) {
    updateCheckerJob.cancel()
    createUpdateJob(checkedAt + UPDATE_CHECK_INTERVAL - now)
  }
}

private fun createUpdateJob(wait: Duration = UPDATE_CHECK_INTERVAL) {
  updateCheckerJob = withLongRunningApi {
    delay(wait)
    checkForUpdate()
    createUpdateJob()
  }
}

expect fun removeAlphaUiUpdates()

expect fun checkForUpdate()

internal fun updateCheckChannel(): AppUpdatesChannel? {
  Log.d(TAG, "Checking for update")
  val channel = appPrefs.appUpdateChannel.get()
  if (channel == AppUpdatesChannel.DISABLED) return null
  appPrefs.appUpdateCheckedAt.set(Clock.System.now())
  return channel
}

internal fun shouldOffer(channel: AppUpdatesChannel, release: GitHubRelease?): Boolean {
  if (release == null || release.tagName == appPrefs.appSkippedUpdate.get()) {
    Log.d(TAG, "Skipping update because of the same version or skipped version")
    return false
  }
  return appPrefs.appUpdateChannel.get() == channel
}

private const val RELEASES_REPO = "simplex-chat/simplex-chat"
private const val INTERNAL_BUILDS_REPO = "simplex-chat/simplex-chat-test"
internal var gitHubApiUrl = "https://api.github.com"

internal fun channelRelease(channel: AppUpdatesChannel, hasBuild: (GitHubRelease) -> Boolean = { true }): GitHubRelease? {
  return when (channel) {
    AppUpdatesChannel.STABLE -> chooseStableRelease(installedSemVer() ?: return null, getGitHubReleases(RELEASES_REPO).filter(hasBuild))
    AppUpdatesChannel.BETA -> chooseBetaRelease(installedSemVer() ?: return null, getGitHubReleases(RELEASES_REPO).filter(hasBuild))
    AppUpdatesChannel.INTERNAL -> chooseInternalRelease(BuildConfigCommon.DESKTOP_VERSION_CODE, getGitHubReleases(INTERNAL_BUILDS_REPO).filter(hasBuild))
    AppUpdatesChannel.DISABLED -> null
  }
}

private fun installedSemVer(): SemVer? {
  val currentSemVer = SemVer.fromCurrentVersionName()
  if (currentSemVer == null) {
    Log.e(TAG, "Current SemVer cannot be parsed")
  }
  return currentSemVer
}

internal fun chooseStableRelease(installed: SemVer, releases: List<GitHubRelease>): GitHubRelease? =
  releases.firstOrNull { r -> !r.isConsideredBeta && installed < r.semVer }

internal fun chooseBetaRelease(installed: SemVer, releases: List<GitHubRelease>): GitHubRelease? =
  releases.firstOrNull { r -> installed < r.semVer }

internal fun chooseInternalRelease(installedCode: Int, releases: List<GitHubRelease>): GitHubRelease? =
  releases
    .mapNotNull { r -> r.buildNumber?.let { code -> r to code } }
    .filter { (_, code) -> code > installedCode }
    .maxByOrNull { (_, code) -> code }
    ?.first

private fun getGitHubReleases(repo: String): List<GitHubRelease> {
  val request = Request.Builder().url("$gitHubApiUrl/repos/$repo/releases").addHeader("User-agent", "curl").build()
  val releases = executeThroughProxy(setupHttpClient().newCall(request)).use { response -> json.decodeFromString<List<GitHubRelease>>(response.body!!.string()) }
  return releases.filter { r -> !r.draft }
}

internal fun setupHttpClient(): OkHttpClient {
  val client = OkHttpClient.Builder().followRedirects(true)
  if (!appPrefs.networkUseSocksProxy.get()) return client.build()
  val proxy = appPrefs.networkProxy.get()
  return client.proxy(Proxy(Proxy.Type.SOCKS, InetSocketAddress(proxyHost(proxy), proxy.port))).build()
}

internal fun executeThroughProxy(call: Call): Response = runBlocking {
  proxyAuthenticatorMutex.withLock {
    try {
      Authenticator.setDefault(proxyAuthenticator())
      call.execute()
    } finally {
      Authenticator.setDefault(null)
    }
  }
}

private fun proxyHost(proxy: NetworkProxy): String = proxy.host.trim(' ', '[', ']')

private fun proxyAuthenticator(): Authenticator? {
  if (!appPrefs.networkUseSocksProxy.get()) return null
  val proxy = appPrefs.networkProxy.get()
  val (username, password) = when (proxy.auth) {
    NetworkProxyAuth.USERNAME -> if (proxy.username.isNotEmpty() && proxy.password.isNotEmpty()) proxy.username to proxy.password else return null
    NetworkProxyAuth.ISOLATE -> UUID.randomUUID().toString() to UUID.randomUUID().toString()
  }
  val host = proxyHost(proxy)
  return object : Authenticator() {
    override fun getPasswordAuthentication(): PasswordAuthentication? =
      if (requestingHost == host && requestingPort == proxy.port) PasswordAuthentication(username, password.toCharArray()) else null
  }
}

private fun skipRelease(release: GitHubRelease) {
  appPrefs.appSkippedUpdate.set(release.tagName)
}

internal fun showReleaseAlert(release: GitHubRelease, downloads: @Composable () -> Unit) {
  val lines = ArrayList<String>()
  for (line in release.body.lines()) {
    if (line == "Commits:") break
    lines.add(line)
  }
  val text = lines.joinToString("\n")
  AlertManager.shared.showAlertDialogButtonsColumn(
    generalGetString(MR.strings.app_check_for_updates_update_available).format(release.name),
    text = text,
    textAlign = TextAlign.Start,
    dismissible = false,
    belowTextContent = {
      ReadMoreButton(release.htmlUrl)
    },
    buttons = {
      Column {
        downloads()

        SectionItemView({
          AlertManager.shared.hideAlert()
          skipRelease(release)
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_button_skip), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = WarningOrange)
        }

        SectionItemView({
          AlertManager.shared.hideAlert()
          appPrefs.appUpdateCheckedAt.set(Clock.System.now())
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_button_remind_later), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
      }
    }
  )
}

internal enum class AppSource(val certificate: String, val checkedChannels: Set<AppUpdatesChannel>) {
  ALPHA_APKS("44:F3:7D:0F:26:CD:85:0E:7F:69:40:AD:F4:84:95:E7:D6:11:DD:E0:BE:C2:66:CB:1D:99:9D:29:31:26:6F:05", setOf(AppUpdatesChannel.INTERNAL)),
  ALPHA_PLAY("0E:F8:E0:64:6D:DC:A0:7E:21:2D:C3:84:D9:AB:19:EB:8A:3E:40:C6:A8:53:C6:35:40:31:7D:10:67:56:C0:17", setOf(AppUpdatesChannel.INTERNAL)),
  RELEASE_APKS("3C:52:C4:FD:3C:AD:1C:07:C9:B0:0A:70:80:E3:58:FA:B9:FE:FC:B8:AF:5A:EC:14:77:65:F1:6D:0F:21:AD:85", setOf(AppUpdatesChannel.STABLE, AppUpdatesChannel.BETA)),
  PLAY_STORE("5E:3E:DC:C2:00:FB:A8:D5:F4:88:F3:CA:4C:32:5B:05:78:C5:6A:9C:03:A1:CC:B5:92:9C:D7:5C:7E:57:E2:4D", setOf()),
  F_DROID("AE:C1:95:DC:FD:46:14:BD:3A:91:EC:26:D1:D5:14:C8:75:71:C5:CC:8D:CF:48:08:3F:92:83:14:3C:A2:B9:A6", setOf());

  val listedChannels: List<AppUpdatesChannel> get() =
    AppUpdatesChannel.entries.filter { it == AppUpdatesChannel.DISABLED || checksUpdates(it) || needsReinstall(it) }

  fun checksUpdates(channel: AppUpdatesChannel): Boolean = channel in checkedChannels

  fun needsReinstall(channel: AppUpdatesChannel): Boolean =
    channel != AppUpdatesChannel.DISABLED && (channel == AppUpdatesChannel.INTERNAL) != checksUpdates(AppUpdatesChannel.INTERNAL)

  fun offer(release: GitHubRelease, apk: String): ReleaseOffer? = when (this) {
    ALPHA_APKS, RELEASE_APKS -> release.assets.firstOrNull { it.name == apk }?.let { asset ->
      ReleaseOffer(
        generalGetString(MR.strings.app_check_for_updates_button_download).format(asset.name, formatBytes(asset.size)),
        asset.browserDownloadUrl,
        if (this == ALPHA_APKS) release.body.substringBeforeLast("\n\n$PLAY_SHARING_NOTES").trimEnd() else release.body
      )
    }
    ALPHA_PLAY -> PLAY_SHARING_LINK.find(release.body)?.let { ReleaseOffer(generalGetString(MR.strings.app_check_for_updates_button_install), it.value, release.body) }
    PLAY_STORE, F_DROID -> null
  }

  companion object {
    fun signedWith(certificate: String): AppSource? = entries.firstOrNull { it.certificate == certificate }
  }
}

internal class ReleaseOffer(val label: String, val url: String, val notes: String)

internal fun certificateFingerprint(certificate: ByteArray): String =
  MessageDigest.getInstance("SHA-256").digest(certificate).joinToString(":") { "%02X".format(it) }

private val PLAY_SHARING_LINK = Regex("https://play\\.google\\.com/apps/test/\\S+")
private const val PLAY_SHARING_NOTES = "Google Play, internal app sharing"
private const val ALPHA_RELEASES_PAGE = "https://github.com/simplex-chat/simplex-chat-test/releases/latest"
private const val BETA_RELEASES_PAGE = "https://github.com/simplex-chat/simplex-chat/releases"
private const val DOWNLOADS_PAGE = "https://simplex.chat/downloads/"

internal fun apkAssetName(is64Bit: Boolean): String = if (is64Bit) "simplex-aarch64.apk" else "simplex-armv7a.apk"

internal fun selectUpdateChannel(source: AppSource, channel: AppUpdatesChannel) {
  if (source.needsReinstall(channel)) {
    showReinstallAlert(channel)
  } else {
    appPrefs.appUpdateChannel.set(channel)
    setupUpdateChecker()
  }
}

private class SourceUpdate(val release: GitHubRelease, val offer: ReleaseOffer)

private fun sourceUpdate(source: AppSource, channel: AppUpdatesChannel, apk: String): SourceUpdate? {
  val release = channelRelease(channel) { source.offer(it, apk) != null } ?: return null
  return SourceUpdate(release, checkNotNull(source.offer(release, apk)) { "the chosen release has the install's build" })
}

internal fun checkForSourceUpdate(source: AppSource, apk: String) {
  try {
    val channel = updateCheckChannel() ?: return
    val update = if (source.checksUpdates(channel)) sourceUpdate(source, channel, apk) else null
    if (!shouldOffer(channel, update?.release) || update == null) return
    val link = update.offer
    showReleaseAlert(update.release.copy(body = link.notes)) {
      val uriHandler = LocalUriHandler.current
      SectionItemView({
        AlertManager.shared.hideAlert()
        uriHandler.openUriCatching(link.url)
      }) {
        Text(link.label, Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
      }
    }
  } catch (e: Exception) {
    Log.e(TAG, "Failed to get the latest release: ${e.stackTraceToString()}")
  }
}

internal fun showReinstallAlert(channel: AppUpdatesChannel) {
  val link = when (channel) {
    AppUpdatesChannel.INTERNAL -> ALPHA_RELEASES_PAGE
    AppUpdatesChannel.BETA -> BETA_RELEASES_PAGE
    else -> DOWNLOADS_PAGE
  }
  AlertManager.shared.showAlertDialogButtonsColumn(
    generalGetString(MR.strings.app_check_for_updates_reinstall_title).format(channel.text),
    text = generalGetString(MR.strings.app_check_for_updates_reinstall_desc).format(link),
    buttons = {
      Column {
        val uriHandler = LocalUriHandler.current
        SectionItemView({
          AlertManager.shared.hideAlert()
          uriHandler.openUriCatching(link)
        }) {
          Text(generalGetString(MR.strings.open_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
        SectionItemView({
          AlertManager.shared.hideAlert()
        }) {
          Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
      }
    }
  )
}
