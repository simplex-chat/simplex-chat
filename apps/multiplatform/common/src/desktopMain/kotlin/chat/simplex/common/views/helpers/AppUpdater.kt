package chat.simplex.common.views.helpers

import SectionItemView
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.material.MaterialTheme
import androidx.compose.material.Text
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.text.style.TextAlign
import chat.simplex.common.BuildConfigCommon
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatController.getNetCfg
import chat.simplex.common.model.json
import chat.simplex.common.platform.*
import chat.simplex.common.reloadUiOrAlert
import chat.simplex.common.ui.theme.WarningOrange
import chat.simplex.common.views.onboarding.ReadMoreButton
import chat.simplex.res.*
import kotlinx.coroutines.*
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import kotlinx.serialization.Transient
import okhttp3.OkHttpClient
import okhttp3.Request
import java.io.Closeable
import java.io.File
import java.net.InetSocketAddress
import java.net.Proxy
import java.nio.file.Files
import java.nio.file.StandardCopyOption
import kotlin.io.path.ExperimentalPathApi
import kotlin.io.path.deleteRecursively
import kotlin.math.min
import kotlin.system.exitProcess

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

fun showAppUpdateNotice() {
  AlertManager.shared.showAlertDialogButtonsColumn(
    generalGetString(MR.strings.app_check_for_updates_notice_title),
    text = generalGetString(MR.strings.app_check_for_updates_notice_desc),
    buttons = {
      Column {
        SectionItemView({
          AlertManager.shared.hideAlert()
          appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
          setupUpdateChecker()
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_stable), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }

        SectionItemView({
          AlertManager.shared.hideAlert()
          appPrefs.appUpdateChannel.set(AppUpdatesChannel.BETA)
          setupUpdateChecker()
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_beta), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }

        SectionItemView({
          AlertManager.shared.hideAlert()
          appPrefs.appUpdateChannel.set(AppUpdatesChannel.DISABLED)
        }) {
          Text(generalGetString(MR.strings.app_check_for_updates_notice_disable), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
        }
      }
    }
  )
}

private var updateCheckerJob: Job = Job()
fun stopUpdateChecker() = updateCheckerJob.cancel()
fun setupUpdateChecker() = withLongRunningApi {
  updateCheckerJob.cancel()
  if (appPrefs.appUpdateChannel.get() != AppUpdatesChannel.INTERNAL) {
    try {
      removeUiUpdates()
    } catch (e: Exception) {
      Log.e(TAG, "UI updates not removed: ${e.stackTraceToString()}")
    }
  }
  if (appPrefs.appUpdateChannel.get() == AppUpdatesChannel.DISABLED) {
    return@withLongRunningApi
  }
  checkForUpdate()
  createUpdateJob()
}

private fun createUpdateJob() {
  updateCheckerJob = withLongRunningApi {
    delay(24 * 60 * 60 * 1000)
    checkForUpdate()
    createUpdateJob()
  }
}


private const val RELEASES_REPO = "simplex-chat/simplex-chat"
private const val INTERNAL_BUILDS_REPO = "simplex-chat/simplex-chat-test"
internal var gitHubApiUrl = "https://api.github.com"

fun checkForUpdate() {
  Log.d(TAG, "Checking for update")
  try {
    val channel = appPrefs.appUpdateChannel.get()
    val release = when (channel) {
      AppUpdatesChannel.STABLE -> chooseStableRelease(installedSemVer() ?: return, getGitHubReleases(RELEASES_REPO))
      AppUpdatesChannel.BETA -> chooseBetaRelease(installedSemVer() ?: return, getGitHubReleases(RELEASES_REPO))
      AppUpdatesChannel.INTERNAL -> chooseInternalRelease(BuildConfigCommon.DESKTOP_VERSION_CODE, getGitHubReleases(INTERNAL_BUILDS_REPO))
      AppUpdatesChannel.DISABLED -> return
    }

    if (release == null || release.tagName == appPrefs.appSkippedUpdate.get()) {
      Log.d(TAG, "Skipping update because of the same version or skipped version")
      return
    }
    val uiUpdate = if (channel == AppUpdatesChannel.INTERNAL) uiUpdateOffer(release) else null
    if (uiUpdate is UiUpdateOffer.Staged) {
      whenChatRuns { if (appPrefs.appUpdateChannel.get() == channel) showUiUpdateStagedAlert() }
      return
    }
    val assets = chooseGitHubReleaseAssets(release)
    // No need to show an alert if no suitable packages were found. But for Flatpak users it's useful to see release notes anyway
    if (assets.isEmpty() && uiUpdate == null && !isRunningFromFlatpak()) {
      Log.d(TAG, "No assets to download for current system")
      return
    }
    val lines = ArrayList<String>()
    for (line in release.body.lines()) {
      if (line == "Commits:") break
      lines.add(line)
    }
    val text = lines.joinToString("\n")
    if (appPrefs.appUpdateChannel.get() != channel) return
    fun showUpdateAlert(uiDownload: UiUpdateOffer.Download?) {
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
            if (uiDownload != null) {
              SectionItemView({
                AlertManager.shared.hideAlert()
                withLongRunningApi {
                  withContext(Dispatchers.Main) {
                    showToast(generalGetString(MR.strings.app_check_for_updates_download_started))
                  }
                  val staged = uiDownload.downloadAndStage()
                  if (appPrefs.appUpdateChannel.get() != channel) {
                    removeUiUpdates()
                    return@withLongRunningApi
                  }
                  if (staged) whenChatRuns { showUiUpdateStagedAlert() } else showUpdateAlert(null)
                }
              }) {
                Text(
                  generalGetString(MR.strings.app_check_for_updates_button_download_ui).format(formatBytes(uiDownload.asset.size)),
                  Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary
                )
              }
            }
            for (asset in assets) {
              SectionItemView({
                AlertManager.shared.hideAlert()
                chatModel.updatingProgress.value = 0f
                withLongRunningApi {
                  try {
                    downloadAsset(asset)
                  } finally {
                    chatModel.updatingProgress.value = null
                  }
                }
              }) {
                Text(
                  generalGetString(MR.strings.app_check_for_updates_button_download).format(
                    if (asset.name.length > 34) "…" + asset.name.substringAfter("simplex-desktop-") else asset.name,
                    formatBytes(asset.size)), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary
                )
              }
            }

            SectionItemView({
              AlertManager.shared.hideAlert()
              skipRelease(release)
            }) {
              Text(generalGetString(MR.strings.app_check_for_updates_button_skip), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = WarningOrange)
            }

            SectionItemView({
              AlertManager.shared.hideAlert()
            }) {
              Text(generalGetString(MR.strings.app_check_for_updates_button_remind_later), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
            }
          }
        }
      )
    }
    showUpdateAlert(uiUpdate as? UiUpdateOffer.Download)
  } catch (e: Exception) {
    Log.e(TAG, "Failed to get the latest release: ${e.stackTraceToString()}")
  }
}

private fun whenChatRuns(show: () -> Unit) {
  if (chatModel.chatRunning.value == true) {
    show()
  } else {
    withLongRunningApi {
      while (chatModel.chatRunning.value != true) delay(1_000)
      show()
    }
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
  val releases = setupHttpClient().newCall(request).execute().use { response -> json.decodeFromString<List<GitHubRelease>>(response.body!!.string()) }
  return releases.filter { r -> !r.draft }
}

private fun setupHttpClient(): OkHttpClient {
  val netCfg = getNetCfg()
  var proxy: Proxy? = null
  if (netCfg.useSocksProxy && netCfg.socksProxy != null) {
    val hostname = netCfg.socksProxy.substringBefore(":").ifEmpty { "localhost" }
    val port = netCfg.socksProxy.substringAfter(":").toIntOrNull()
    if (port != null) {
      proxy = Proxy(Proxy.Type.SOCKS, InetSocketAddress(hostname, port))
    }
  }
  return OkHttpClient.Builder().proxy(proxy).followRedirects(true).build()
}

private fun skipRelease(release: GitHubRelease) {
  appPrefs.appSkippedUpdate.set(release.tagName)
}

private suspend fun downloadAsset(asset: GitHubAsset) {
  withContext(Dispatchers.Main) {
    showToast(generalGetString(MR.strings.app_check_for_updates_download_started))
  }
  val progressListener = object: ProgressListener {
    override fun update(bytesRead: Long, contentLength: Long, done: Boolean) {
      if (contentLength != -1L) {
        chatModel.updatingProgress.value = if (done) 1f else bytesRead / contentLength.toFloat()
      }
    }
  }
  val client = setupHttpClient().newBuilder()
    .addNetworkInterceptor { chain ->
      val originalResponse = chain.proceed(chain.request())
      val body = originalResponse.body
      if (body != null) {
        originalResponse.newBuilder().body(ProgressResponseBody(body, progressListener)).build()
      } else {
        originalResponse
      }
    }
    .build()

  try {
    val request = Request.Builder().url(asset.browserDownloadUrl).addHeader("User-agent", "curl").build()
    val call = client.newCall(request)
    chatModel.updatingRequest = Closeable {
      call.cancel()
      withApi {
        showToast(generalGetString(MR.strings.app_check_for_updates_canceled))
      }
    }
    call.execute().use { response ->
      response.body?.use { body ->
        body.byteStream().use { stream ->
          val newFile = File(tmpDir, asset.name)
          // On Windows the install path exits the app before it can delete the downloaded file, so a
          // previous update's installer can be left in the temp dir; remove it here at the next
          // download instead of letting it accumulate. Other platforms delete the file after install.
          if (desktopPlatform.isWindows()) newFile.delete()
          val partFile = File(tmpDir, "${asset.name}.part")
          partFile.parentFile.mkdirs()
          partFile.deleteOnExit()
          try {
            // It's important to close output stream (with use{}), otherwise, Windows cannot rename the file
            partFile.outputStream().use { output ->
              stream.copyTo(output)
            }
            // Moving instead of renameTo: a bare rename can silently fail (returns false, ignored),
            // leaving the user with an empty download dir. Files.move performs the same in-place rename
            // when possible, falls back to copy when it can't, and throws (handled below) on real failure.
            Files.move(partFile.toPath(), newFile.toPath(), StandardCopyOption.REPLACE_EXISTING)

            AlertManager.shared.showAlertDialogButtonsColumn(
              generalGetString(MR.strings.app_check_for_updates_download_completed_title),
              dismissible = false,
              buttons = {
                Column {
                  // It's problematic to install .deb package because it requires either root or GUI package installer which is not available on
                  // Debian by default. Let the user install it manually only
                  if (!asset.name.lowercase().endsWith(".deb")) {
                    SectionItemView({
                      AlertManager.shared.hideAlert()
                      chatModel.updatingProgress.value = -1f
                      withLongRunningApi {
                        try {
                          installAppUpdate(newFile)
                        } finally {
                          chatModel.updatingProgress.value = null
                        }
                      }
                    }) {
                      Text(generalGetString(MR.strings.app_check_for_updates_button_install), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
                    }
                  }

                  SectionItemView({
                    desktopOpenDir(newFile.parentFile)
                  }) {
                    Text(generalGetString(MR.strings.app_check_for_updates_button_open), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = MaterialTheme.colors.primary)
                  }

                  SectionItemView({
                    AlertManager.shared.hideAlert()
                    newFile.delete()
                  }) {
                    Text(generalGetString(MR.strings.cancel_verb), Modifier.fillMaxWidth(), textAlign = TextAlign.Center, color = Color.Red)
                  }
                }
              }
            )
          } finally {
            partFile.delete()
          }
        }
      }
    }
  } catch (e: Exception) {
    Log.e(TAG, "Failed to download the asset from release: ${e.stackTraceToString()}")
  }
}

private fun isRunningFromAppImage(): Boolean = System.getenv("APPIMAGE") != null

private fun isRunningFromFlatpak(): Boolean = System.getenv("container") == "flatpak"

internal fun chooseGitHubReleaseAssets(release: GitHubRelease, platform: DesktopPlatform = desktopPlatform, backend: String = databaseBackend): List<GitHubAsset> {
  val suffix = if (backend == "postgres") "-postgres" else ""
  val res = if (isRunningFromFlatpak()) {
    // No need to show download options for Flatpak users
    emptyList()
  } else if (platform.isLinux() && !isRunningFromAppImage() && Runtime.getRuntime().exec("which dpkg").onExit().join().exitValue() == 0) {
    // Show desktop .deb packages for the current architecture and user will choose the one that works on his system (for Debian derivatives)
    val arch = if (platform == DesktopPlatform.LINUX_AARCH64) "aarch64" else "x86_64"
    release.assets.filter { asset ->
      val name = asset.name.lowercase()
      name.startsWith("simplex-desktop-") && name.endsWith("$arch$suffix.deb")
    }
  } else {
    val file = platform.githubAssetName
    release.assets.filter { it.name == "${file.substringBeforeLast('.')}$suffix.${file.substringAfterLast('.')}" }
  }
  return res
}

private suspend fun installAppUpdate(file: File) = withContext(Dispatchers.IO) {
  when {
    desktopPlatform.isLinux() -> {
      val appImagePath = System.getenv("APPIMAGE")
      if (appImagePath != null) {
        // Replace the running AppImage crash-safely: copy onto the target's own
        // filesystem first (an atomic rename only works within one filesystem, and
        // the download lives in the temp dir which is usually a different one),
        // then atomically move the staged file onto $APPIMAGE.
        val target = File(appImagePath)
        val staging = File(target.parentFile, ".${target.name}.update")
        try {
          Files.copy(file.toPath(), staging.toPath(), StandardCopyOption.REPLACE_EXISTING)
          staging.setExecutable(true, false)
          Files.move(staging.toPath(), target.toPath(), StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
          file.delete()
          AlertManager.shared.showAlertMsg(
            title = generalGetString(MR.strings.app_check_for_updates_installed_successfully_title),
            text = generalGetString(MR.strings.app_check_for_updates_installed_successfully_desc)
          )
        } catch (e: Exception) {
          Log.e(TAG, "Failed to replace AppImage: ${e.stackTraceToString()}")
          staging.delete()
          desktopOpenDir(file.parentFile)
        }
      } else {
        val process = Runtime.getRuntime().exec("xdg-open ${file.absolutePath}").onExit().join()
        val startedInstallation = process.exitValue() == 0 && process.children().count() > 0
        if (!startedInstallation) {
          Log.e(TAG, "Error starting installation: ${process.inputReader().use { it.readLines().joinToString("\n") }}${process.errorStream.use { String(it.readAllBytes()) }}")
          // Failed to start installation. show directory with the file for manual installation
          desktopOpenDir(file.parentFile)
        } else {
          AlertManager.shared.showAlertMsg(
            title = generalGetString(MR.strings.app_check_for_updates_installed_successfully_title),
            text = generalGetString(MR.strings.app_check_for_updates_installed_successfully_desc)
          )
          file.delete()
        }
      }
    }
    desktopPlatform.isWindows() -> {
      // Launch the installer, then exit so our files are no longer locked. While the app runs it
      // holds SimpleX.exe/JRE/DLLs open, which forces the MSI to defer replacement to a reboot and
      // corrupts the upgrade (the app then fails to launch). Array form passes the path as a single
      // argument so a space in the temp path does not break the command.
      Runtime.getRuntime().exec(arrayOf("msiexec", "/i", file.absolutePath))
      exitProcess(0)
    }
    desktopPlatform.isMac() -> installMacApp(file)
  }
  Unit
}

@OptIn(ExperimentalPathApi::class)
internal fun installMacApp(file: File, applicationsDir: File = File("/Applications"), exec: (Array<String>) -> Process = { Runtime.getRuntime().exec(it) }) {
  // Default mount point if no other DMGs were mounted before
  var volume = "/Volumes/SimpleX"
  val app = File(applicationsDir, "SimpleX.app")
  val newApp = File(applicationsDir, "SimpleX-new.app")
  val oldApp = File(applicationsDir, "SimpleX-old.app")
  var copiedSuccessfully = false
  try {
    val process = exec(arrayOf("hdiutil", "mount", file.absolutePath)).onExit().join()
    val startedInstallation = process.exitValue() == 0
    val lines = process.inputReader().use { it.readLines() }
    // This is needed for situations when mount point has non-default path.
    // For example, when a user already had mounted SimpleX.dmg before and default mount point is not available.
    // Mac will make volume like /Volumes/SimpleX 1
    val lastLine = lines.lastOrNull()?.substringAfterLast('\t')
    if (!startedInstallation || lastLine == null || !lastLine.lowercase().contains("/volumes/")) {
      Log.e(TAG, "Error starting installation: ${process.inputReader().use { it.readLines().joinToString("\n") }}${process.errorStream.use { String(it.readAllBytes()) }}")
      // Failed to start installation. show directory with the file for manual installation
      desktopOpenDir(file.parentFile)
      return
    }
    volume = lastLine
    newApp.toPath().deleteRecursively()
    val process2 = exec(arrayOf("cp", "-R", "${volume}/SimpleX.app", newApp.path)).onExit().join()
    copiedSuccessfully = process2.exitValue() == 0
    if (!copiedSuccessfully) {
      Log.e(TAG, "Error copying the app: ${process2.inputReader().use { it.readLines().joinToString("\n") }}${process2.errorStream.use { String(it.readAllBytes()) }}")
      // Failed to start installation. show directory with the file for manual installation
      desktopOpenDir(file.parentFile)
    }
  } finally {
    exec(arrayOf("hdiutil", "unmount", volume)).onExit().join()
  }
  if (copiedSuccessfully) {
    val relaunch = startRelaunch(arrayOf("open", app.path), exec = exec)
    oldApp.toPath().deleteRecursively()
    app.renameTo(oldApp)
    if (newApp.renameTo(app)) {
      showInstalledAlert(relaunch)
      file.delete()
      oldApp.toPath().deleteRecursively()
    } else {
      Log.e(TAG, "Error replacing the app")
      relaunch?.let { answerRelaunch(it, restart = false) }
      oldApp.renameTo(app)
      desktopOpenDir(file.parentFile)
    }
  }
  newApp.toPath().deleteRecursively()
}

internal fun startRelaunch(command: Array<String>, pid: Long = ProcessHandle.current().pid(), exec: (Array<String>) -> Process = { Runtime.getRuntime().exec(it) }): Process? =
  try {
    exec(arrayOf("sh", "-c", "read a && [ \"\$a\" = restart ] || exit 0; while kill -0 \"\$1\" 2>/dev/null; do sleep 0.2; done; shift; exec \"\$@\" </dev/null >/dev/null 2>&1", "sh", pid.toString(), *command))
  } catch (e: Exception) {
    Log.e(TAG, "Failed to prepare the restart: ${e.stackTraceToString()}")
    null
  }

internal fun answerRelaunch(relaunch: Process, restart: Boolean): Boolean =
  try {
    relaunch.outputStream.use { if (restart) it.write("restart\n".toByteArray()) }
    true
  } catch (e: Exception) {
    Log.e(TAG, "Failed to answer the restart: ${e.stackTraceToString()}")
    false
  }

private fun showInstalledAlert(relaunch: Process?) {
  if (relaunch == null) {
    AlertManager.shared.showAlertMsg(
      title = generalGetString(MR.strings.app_check_for_updates_installed_successfully_title),
      text = generalGetString(MR.strings.app_check_for_updates_installed_successfully_desc)
    )
    return
  }
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.app_check_for_updates_installed_successfully_title),
    text = generalGetString(MR.strings.app_check_for_updates_installed_successfully_desc),
    confirmText = generalGetString(MR.strings.settings_restart_app),
    onConfirm = {
      if (answerRelaunch(relaunch, restart = true)) {
        keepConfirmedUiUpdate()
        exitProcess(0)
      }
    },
    dismissText = generalGetString(MR.strings.ok),
    onDismiss = { answerRelaunch(relaunch, restart = false) },
    onDismissRequest = { answerRelaunch(relaunch, restart = false) }
  )
}

private const val UI_UPDATE_ASSET_PREFIX = "simplex-desktop-ui-"

private sealed class UiUpdateOffer {
  object Staged : UiUpdateOffer()
  class Download(val asset: GitHubAsset, val base: String) : UiUpdateOffer()
}

private fun uiUpdateOffer(release: GitHubRelease): UiUpdateOffer? {
  try {
    val base = installedUiUpdateBase() ?: return null
    val asset = release.assets.firstOrNull { it.name == "$UI_UPDATE_ASSET_PREFIX$base.zip" && it.size <= UI_UPDATE_MAX_SIZE } ?: return null
    val dir = uiUpdateDir(release.buildNumber ?: return null)
    if (dir.exists()) return if (uiUpdateState(dir) == UiUpdateState.STAGED) UiUpdateOffer.Staged else null
    return UiUpdateOffer.Download(asset, base)
  } catch (e: Exception) {
    Log.e(TAG, "UI update not offered: ${e.stackTraceToString()}")
    return null
  }
}

private fun UiUpdateOffer.Download.downloadAndStage(): Boolean {
  try {
    tmpDir.mkdirs()
    val zip = File(tmpDir, asset.name)
    try {
      val request = Request.Builder().url(asset.browserDownloadUrl).addHeader("User-agent", "curl").build()
      val downloaded = setupHttpClient().newCall(request).execute().use { response ->
        val body = response.body
        response.isSuccessful && body != null && zip.outputStream().use { copyLimited(body.byteStream(), it, asset.size) } != null
      }
      return downloaded && stageDownloadedUiUpdate(zip, base)
    } finally {
      zip.delete()
    }
  } catch (e: Exception) {
    Log.e(TAG, "UI update not staged: ${e.stackTraceToString()}")
    return false
  }
}

private fun showUiUpdateStagedAlert() {
  AlertManager.shared.showAlertDialog(
    title = generalGetString(MR.strings.app_check_for_updates_installed_successfully_title),
    text = generalGetString(MR.strings.app_check_for_updates_installed_successfully_desc),
    confirmText = generalGetString(MR.strings.app_check_for_updates_button_reload),
    onConfirm = { withApi { reloadUiOrAlert() } },
    dismissText = generalGetString(MR.strings.ok)
  )
}
