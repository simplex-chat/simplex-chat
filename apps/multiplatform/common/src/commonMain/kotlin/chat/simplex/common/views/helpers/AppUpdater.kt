package chat.simplex.common.views.helpers

import SectionItemView
import SectionTextFooter
import SectionView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.height
import androidx.compose.foundation.layout.padding
import androidx.compose.material.DropdownMenuItem
import androidx.compose.material.ExposedDropdownMenuBox
import androidx.compose.material.MaterialTheme
import androidx.compose.material.Text
import androidx.compose.runtime.Composable
import androidx.compose.runtime.State
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.BuildConfigCommon
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.NetworkProxy
import chat.simplex.common.model.NetworkProxyAuth
import chat.simplex.common.model.json
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.DEFAULT_PADDING
import chat.simplex.common.ui.theme.MenuTextColor
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.ui.theme.WarningOrange
import chat.simplex.common.views.onboarding.ReadMoreButton
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.stringResource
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
import java.io.IOException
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

internal fun shouldOffer(channel: AppUpdatesChannel, tag: String?): Boolean {
  if (tag == null || tag == appPrefs.appSkippedUpdate.get()) {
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
  val releases = executeThroughProxy(request).use { response -> json.decodeFromString<List<GitHubRelease>>(response.body!!.string()) }
  return releases.filter { r -> !r.draft }
}

internal fun setupHttpClient(settings: NetworkProxy?): OkHttpClient = OkHttpClient.Builder().proxy(settings?.let(::socksProxy)).followRedirects(true).build()

internal fun executeThroughProxy(request: Request): Response {
  val settings = proxySettings()
  return executeThroughProxy(setupHttpClient(settings).newCall(request), settings)
}

internal fun executeThroughProxy(call: Call, settings: NetworkProxy?): Response = runBlocking {
  proxyAuthenticatorMutex.withLock {
    if (settings != proxySettings()) throw IOException("proxy settings changed before the request")
    try {
      Authenticator.setDefault(settings?.let(::proxyAuthenticator))
      call.execute()
    } finally {
      Authenticator.setDefault(null)
    }
  }
}

internal fun proxySettings(): NetworkProxy? = if (appPrefs.networkUseSocksProxy.get()) appPrefs.networkProxy.get() else null

internal fun socksProxy(proxy: NetworkProxy): Proxy = Proxy(Proxy.Type.SOCKS, socksAddress(proxy))

private fun socksAddress(proxy: NetworkProxy): InetSocketAddress = InetSocketAddress(proxy.host.trim(' ', '[', ']'), proxy.port)

internal fun proxyAuthenticator(proxy: NetworkProxy): Authenticator {
  val (username, password) = when (proxy.auth) {
    NetworkProxyAuth.USERNAME -> proxy.username.trim() to proxy.password.trim()
    // Per-call random credentials drive Tor-style stream isolation: each
    // preview gets its own circuit, and previews don't share a circuit
    // with other unauthenticated traffic on the proxy.
    NetworkProxyAuth.ISOLATE -> UUID.randomUUID().toString() to UUID.randomUUID().toString()
  }
  val address = socksAddress(proxy)
  return object : Authenticator() {
    override fun getPasswordAuthentication(): PasswordAuthentication? =
      // Only respond when the SOCKS proxy itself challenges. A destination
      // server returning 401 also triggers RequestorType.SERVER; without
      // this gate, the JDK's auto-retry would post our SOCKS credentials
      // in an Authorization header to the destination.
      if (requestingHost == address.hostString && requestingPort == address.port) PasswordAuthentication(username, password.toCharArray()) else null
  }
}

private fun skipRelease(tag: String) {
  appPrefs.appSkippedUpdate.set(tag)
}

internal fun updateTitle(version: String?): String =
  if (version == null) generalGetString(MR.strings.app_check_for_updates_update_available_in_store)
  else generalGetString(MR.strings.app_check_for_updates_update_available).format(version)

internal fun showReleaseAlert(title: String, notes: String?, readMoreUrl: String?, tag: String, downloads: @Composable () -> Unit) {
  val lines = ArrayList<String>()
  for (line in notes.orEmpty().lines()) {
    if (line == "Commits:") break
    lines.add(line)
  }
  val text = lines.joinToString("\n")
  AlertManager.shared.showAlertDialogButtonsColumn(
    title,
    text = text.ifEmpty { null },
    textAlign = TextAlign.Start,
    dismissible = false,
    belowTextContent = {
      if (readMoreUrl != null) ReadMoreButton(readMoreUrl)
    },
    textMaxLines = 5,
    buttons = {
      Column {
        downloads()

        SectionItemView({
          AlertManager.shared.hideAlert()
          skipRelease(tag)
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

internal enum class AppStore(val label: String, val page: String) {
  GOOGLE_PLAY("Google Play", "https://play.google.com/store/apps/details?id=$APP_ID"),
  F_DROID("F-Droid", "https://f-droid.org/packages/$APP_ID/")
}

internal enum class AppSource(val certificate: String, val checkedChannels: Set<AppUpdatesChannel>, val store: AppStore? = null) {
  ALPHA_APKS("44:F3:7D:0F:26:CD:85:0E:7F:69:40:AD:F4:84:95:E7:D6:11:DD:E0:BE:C2:66:CB:1D:99:9D:29:31:26:6F:05", setOf(AppUpdatesChannel.INTERNAL)),
  ALPHA_PLAY("0E:F8:E0:64:6D:DC:A0:7E:21:2D:C3:84:D9:AB:19:EB:8A:3E:40:C6:A8:53:C6:35:40:31:7D:10:67:56:C0:17", setOf(AppUpdatesChannel.INTERNAL)),
  RELEASE_APKS("3C:52:C4:FD:3C:AD:1C:07:C9:B0:0A:70:80:E3:58:FA:B9:FE:FC:B8:AF:5A:EC:14:77:65:F1:6D:0F:21:AD:85", setOf(AppUpdatesChannel.STABLE, AppUpdatesChannel.BETA)),
  PLAY_STORE("5E:3E:DC:C2:00:FB:A8:D5:F4:88:F3:CA:4C:32:5B:05:78:C5:6A:9C:03:A1:CC:B5:92:9C:D7:5C:7E:57:E2:4D", setOf(AppUpdatesChannel.STABLE), AppStore.GOOGLE_PLAY),
  F_DROID("AE:C1:95:DC:FD:46:14:BD:3A:91:EC:26:D1:D5:14:C8:75:71:C5:CC:8D:CF:48:08:3F:92:83:14:3C:A2:B9:A6", setOf(AppUpdatesChannel.STABLE), AppStore.F_DROID);

  val listedChannels: List<AppUpdatesChannel> get() =
    AppUpdatesChannel.entries.filter { it == AppUpdatesChannel.DISABLED || checksUpdates(it) || needsReinstall(it) }

  fun checksUpdates(channel: AppUpdatesChannel): Boolean = channel in checkedChannels

  fun needsReinstall(channel: AppUpdatesChannel): Boolean =
    channel != AppUpdatesChannel.DISABLED && (channel == AppUpdatesChannel.INTERNAL) != checksUpdates(AppUpdatesChannel.INTERNAL)

  fun channelText(channel: AppUpdatesChannel): String = if (store != null && checksUpdates(channel)) store.label else channel.text

  fun checkText(channel: AppUpdatesChannel): String = generalGetString(
    when {
      !checksUpdates(channel) -> MR.strings.app_check_for_updates_not_checked
      store == AppStore.GOOGLE_PLAY -> MR.strings.app_check_for_updates_checked_by_play
      store == AppStore.F_DROID -> MR.strings.app_check_for_updates_checked_at_fdroid
      else -> MR.strings.app_check_for_updates_checked_at_github
    }
  )

  fun offer(release: GitHubRelease, apk: String): ReleaseOffer? = when (this) {
    ALPHA_APKS -> apkOffer(release, apk, release.body.replace("\r\n", "\n").substringBeforeLast("\n\n$PLAY_SHARING_NOTES").trimEnd())
    RELEASE_APKS -> apkOffer(release, apk, release.body)
    ALPHA_PLAY -> PLAY_SHARING_LINK.find(release.body)?.let { ReleaseOffer(generalGetString(MR.strings.app_check_for_updates_button_install), it.value, release.body) }
    PLAY_STORE, F_DROID -> null
  }

  companion object {
    fun signedWith(certificate: String): AppSource? = entries.firstOrNull { it.certificate == certificate }
  }
}

private fun apkOffer(release: GitHubRelease, apk: String, notes: String): ReleaseOffer? =
  release.assets.firstOrNull { it.name == apk }?.let { asset ->
    ReleaseOffer(generalGetString(MR.strings.app_check_for_updates_button_download).format(asset.name, formatBytes(asset.size)), asset.browserDownloadUrl, notes)
  }

internal class ReleaseOffer(val label: String, val url: String, val notes: String)

internal fun certificateFingerprint(certificate: ByteArray): String =
  MessageDigest.getInstance("SHA-256").digest(certificate).joinToString(":") { "%02X".format(it) }

private const val APP_ID = "chat.simplex.app"
internal var fDroidApiUrl = "https://f-droid.org"
private const val FDROID_RESPONSE_LIMIT = 4_096L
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

internal class SourceUpdate(val release: GitHubRelease, val offer: ReleaseOffer)

internal class StoreUpdate(val tag: String, val version: String?)

@Serializable
private class FDroidPackages(val suggestedVersionCode: Int, val packages: List<FDroidPackage>)

@Serializable
private class FDroidPackage(val versionName: String, val versionCode: Int)

private fun sourceUpdate(source: AppSource, channel: AppUpdatesChannel, apk: String): SourceUpdate? {
  val release = channelRelease(channel) { source.offer(it, apk) != null } ?: return null
  return SourceUpdate(release, checkNotNull(source.offer(release, apk)) { "the chosen release has the install's build" })
}

private fun storeUpdate(store: AppStore): StoreUpdate? = when (store) {
  AppStore.GOOGLE_PLAY -> platform.androidPlayUpdateVersionCode()?.let { StoreUpdate(it.toString(), null) }
  AppStore.F_DROID -> fDroidUpdate()
}

private fun fDroidUpdate(): StoreUpdate? {
  val request = Request.Builder().url("$fDroidApiUrl/api/v1/packages/$APP_ID").build()
  val packages = executeThroughProxy(request).use { response -> json.decodeFromString<FDroidPackages>(response.peekBody(FDROID_RESPONSE_LIMIT).string()) }
  val version = packages.packages.firstOrNull { it.versionCode == packages.suggestedVersionCode }?.versionName ?: return null
  return if ((installedSemVer() ?: return null) < SemVer.from(version)) StoreUpdate(version, version) else null
}

internal fun checkForSourceUpdate(source: AppSource, apk: String) {
  try {
    val channel = updateCheckChannel() ?: return
    if (!source.checksUpdates(channel)) return
    val store = source.store
    if (store == null) {
      val update = sourceUpdate(source, channel, apk)
      if (shouldOffer(channel, update?.release?.tagName) && update != null) showSourceUpdateAlert(update)
    } else {
      val update = storeUpdate(store)
      if (shouldOffer(channel, update?.tag) && update != null) showStoreUpdateAlert(store, update)
    }
  } catch (e: Exception) {
    Log.e(TAG, "Failed to get the latest release: ${e.stackTraceToString()}")
  }
}

internal fun showSourceUpdateAlert(update: SourceUpdate) {
  val release = update.release
  showReleaseAlert(updateTitle(release.name), update.offer.notes, release.htmlUrl, release.tagName) {
    UpdateLinkButton(update.offer.label, update.offer.url)
  }
}

internal fun showStoreUpdateAlert(store: AppStore, update: StoreUpdate) {
  showReleaseAlert(updateTitle(update.version), null, null, update.tag) {
    UpdateLinkButton(generalGetString(MR.strings.app_check_for_updates_button_open_store).format(store.label), store.page)
  }
}

@Composable
private fun UpdateLinkButton(label: String, url: String) {
  val uriHandler = LocalUriHandler.current
  SectionItemView({
    AlertManager.shared.hideAlert()
    uriHandler.openUriCatching(url)
  }) {
    Text(label, Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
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
    text = generalGetString(MR.strings.app_check_for_updates_reinstall_desc).format(channel.text),
    buttons = {
      Column {
        val uriHandler = LocalUriHandler.current
        SectionItemView({
          AlertManager.shared.hideAlert()
          uriHandler.openUriCatching(link)
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_button_download_release).format(channel.text), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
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

@Composable
internal fun UpdateChannelSetting(source: AppSource, selected: State<AppUpdatesChannel>, onSelected: (AppUpdatesChannel) -> Unit) {
  ExposedDropDownSettingRow(stringResource(MR.strings.app_check_for_updates), source.listedChannels.map { it to source.channelText(it) }, selected, onSelected = onSelected)
  SectionTextFooter(source.checkText(selected.value))
}

private val previewRelease = GitHubRelease(
  tagName = "7.2-beta.1-200",
  htmlUrl = "https://github.com/simplex-chat/simplex-chat-test/releases/tag/7.2-beta.1-200",
  name = "7.2-beta.1-200",
  draft = false,
  preRelease = false,
  body = "Alpha build of https://github.com/simplex-chat/simplex-chat/commit/0123456789abcdef\n\nAndroid 7.2-beta.1 (425), desktop 7.2-beta.1 (200), iOS 7.2-beta.1 (380)",
  publishedAt = "2026-12-29T00:00:00Z",
  assets = listOf(GitHubAsset("https://github.com/simplex-chat/simplex-chat-test/releases/download/7.2-beta.1-200/simplex-aarch64.apk", "simplex-aarch64.apk", 46_535_911))
)

@Composable
private fun PreviewUpdateChannelSettings(sources: List<AppSource>) = SimpleXTheme {
  Column {
    for (source in sources) {
      for (channel in listOf(AppUpdatesChannel.DISABLED) + source.checkedChannels) {
        SectionView("$source: ${source.channelText(channel)}") {
          UpdateChannelSetting(source, remember { mutableStateOf(channel) }) {}
        }
      }
    }
  }
}

@Preview
@Composable
fun PreviewUpdateChannelSettingsOfGitHubInstalls() = PreviewUpdateChannelSettings(listOf(AppSource.ALPHA_APKS, AppSource.ALPHA_PLAY, AppSource.RELEASE_APKS))

@Preview
@Composable
fun PreviewUpdateChannelSettingsOfStoreInstalls() = PreviewUpdateChannelSettings(listOf(AppSource.PLAY_STORE, AppSource.F_DROID))

@Composable
private fun PreviewUpdateChannelChoices(sources: List<AppSource>) = SimpleXTheme {
  Column {
    for (source in sources) {
      Box(Modifier.fillMaxWidth().height(280.dp).padding(horizontal = DEFAULT_PADDING)) {
        ExposedDropdownMenuBox(expanded = true, onExpandedChange = {}, modifier = Modifier.align(Alignment.TopEnd)) {
          Text(source.toString(), color = MaterialTheme.colors.secondary, fontSize = 12.sp)
          DefaultExposedDropdownMenu(remember { mutableStateOf(true) }) {
            for (channel in source.listedChannels) {
              DropdownMenuItem({}, contentPadding = PaddingValues(horizontal = DEFAULT_PADDING * 1.5f)) {
                Text(source.channelText(channel), color = MenuTextColor, fontSize = 16.sp)
              }
            }
          }
        }
      }
    }
  }
}

@Preview
@Composable
fun PreviewUpdateChannelChoicesOfGitHubInstalls() = PreviewUpdateChannelChoices(listOf(AppSource.ALPHA_APKS, AppSource.ALPHA_PLAY, AppSource.RELEASE_APKS))

@Preview
@Composable
fun PreviewUpdateChannelChoicesOfStoreInstalls() = PreviewUpdateChannelChoices(listOf(AppSource.PLAY_STORE, AppSource.F_DROID))

@Preview
@Composable
fun PreviewReinstallAlert() = AlertPreview { showReinstallAlert(AppUpdatesChannel.INTERNAL) }

@Preview
@Composable
fun PreviewReinstallAlertForStable() = AlertPreview { showReinstallAlert(AppUpdatesChannel.STABLE) }

@Preview
@Composable
fun PreviewReinstallAlertForBeta() = AlertPreview { showReinstallAlert(AppUpdatesChannel.BETA) }

@Preview
@Composable
fun PreviewUpdateAlertOfApkInstall() = AlertPreview {
  showSourceUpdateAlert(SourceUpdate(previewRelease, checkNotNull(AppSource.ALPHA_APKS.offer(previewRelease, apkAssetName(is64Bit = true)))))
}

@Preview
@Composable
fun PreviewUpdateAlertOfReleaseApkInstall() = AlertPreview {
  val release = GitHubRelease(
    tagName = "v7.1.10",
    htmlUrl = "https://github.com/simplex-chat/simplex-chat/releases/tag/v7.1.10",
    name = "v7.1.10",
    draft = false,
    preRelease = false,
    body = "New in v7.1-7.1.10:\r\n\r\n> [!NOTE]\r\n> New security audit by Trail of Bits!\r\n> The report and our comments about fixes will be published soon: https://simplex.chat/blog/20261121-simplex-chat-security-audit-trail-of-bits-security-process.html\r\n>\r\n> Please ask your contacts to upgrade.\r\n\r\nSupporter badges: larger files, available for longer.\r\n\r\nSimpleX public names: sale starts on December 12.\r\n\r\nSafer channels: add moderators and sign every message.\r\n\r\nFlat layout and markdown: enable in Appearance settings.\r\n\r\nGet your badge: https://simplex.chat/badges/\r\nRead more about SimpleX public names: https://simplex.domains\r\n\r\nCommits:\r\n- core: fixes for groups and channels (#8601)\r\n- 7.1.10: android 409, desktop 181, ios 379\r\n",
    publishedAt = "2026-12-18T15:20:36Z",
    assets = listOf(GitHubAsset("https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.10/simplex-aarch64.apk", "simplex-aarch64.apk", 93_365_929))
  )
  showSourceUpdateAlert(SourceUpdate(release, checkNotNull(AppSource.RELEASE_APKS.offer(release, apkAssetName(is64Bit = true)))))
}

@Preview
@Composable
fun PreviewUpdateAlertOfPlaySharingInstall() = AlertPreview {
  val release = previewRelease.copy(
    body = previewRelease.body +
      "\n\n$PLAY_SHARING_NOTES, valid for 60 days: https://play.google.com/apps/test/RQ9752KDjjM/ahAO29uNTBiFY7E_S6mxL4Cap0mmx4uKnCRzrcHzq7mywwjTF2iLlmcallEz4e1wfynVLL-Lo1B6Gj2_-FXQpOV-pq\n" +
      "Before installing, turn on internal app sharing in the Play Store app: in Settings, About, tap the Play Store version 7 times, then turn on Internal app sharing.\n" +
      "Install it only on a device without SimpleX from the Play Store: Google signs it with another key, and Play removes the installed app, with its data, before installing it."
  )
  showSourceUpdateAlert(SourceUpdate(release, checkNotNull(AppSource.ALPHA_PLAY.offer(release, apkAssetName(is64Bit = true)))))
}

@Preview
@Composable
fun PreviewUpdateAlertOfPlayStoreInstall() = AlertPreview { showStoreUpdateAlert(AppStore.GOOGLE_PLAY, StoreUpdate("425", null)) }

@Preview
@Composable
fun PreviewUpdateAlertOfFDroidInstall() = AlertPreview { showStoreUpdateAlert(AppStore.F_DROID, StoreUpdate("7.1.11", "7.1.11")) }
