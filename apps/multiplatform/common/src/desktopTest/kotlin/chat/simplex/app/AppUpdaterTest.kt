package chat.simplex.app

import androidx.compose.foundation.layout.Column
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.semantics.SemanticsActions
import androidx.compose.ui.test.ComposeUiTest
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.SemanticsNodeInteraction
import androidx.compose.ui.test.assertCountEquals
import androidx.compose.ui.test.filter
import androidx.compose.ui.test.hasText
import androidx.compose.ui.test.isToggleable
import androidx.compose.ui.test.onAllNodesWithText
import androidx.compose.ui.test.onFirst
import androidx.compose.ui.test.onNodeWithText
import androidx.compose.ui.test.performClick
import androidx.compose.ui.test.performScrollTo
import androidx.compose.ui.test.runComposeUiTest
import androidx.compose.ui.text.TextLayoutResult
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.BuildConfigCommon
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.Contact
import chat.simplex.common.model.NetworkProxy
import chat.simplex.common.model.NetworkProxyAuth
import chat.simplex.common.platform.AppUpdatesChannel
import chat.simplex.common.platform.DesktopPlatform
import chat.simplex.common.platform.PlatformInterface
import chat.simplex.common.platform.desktopPlatform
import chat.simplex.common.platform.isUiUpdateRunning
import chat.simplex.common.platform.platform
import chat.simplex.common.platform.reloadedChatCtrl
import chat.simplex.common.platform.tmpDir
import chat.simplex.common.platform.uiReloadRequested
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.SimpleXTheme
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.usersettings.AdvancedSettingsAppSection
import chat.simplex.common.views.usersettings.DeveloperView
import com.sun.net.httpserver.HttpServer
import kotlinx.coroutines.Job
import kotlinx.coroutines.runBlocking
import kotlinx.datetime.Clock
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.addJsonObject
import kotlinx.serialization.json.buildJsonObject
import kotlinx.serialization.json.jsonArray
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import kotlinx.serialization.json.put
import kotlinx.serialization.json.putJsonArray
import java.io.ByteArrayOutputStream
import java.io.Closeable
import java.io.DataInputStream
import java.io.File
import java.io.IOException
import java.net.InetAddress
import java.net.InetSocketAddress
import java.net.ServerSocket
import java.net.Socket
import java.nio.file.Files
import java.security.KeyPairGenerator
import java.security.MessageDigest
import java.security.PrivateKey
import java.security.Signature
import java.util.Base64
import java.util.Locale
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.TimeUnit
import java.util.zip.ZipEntry
import java.util.zip.ZipOutputStream
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertNotNull
import kotlin.test.assertNull
import kotlin.test.assertTrue
import kotlin.concurrent.thread
import kotlin.time.Duration.Companion.hours
import kotlin.time.Duration.Companion.seconds

private const val APP_RELEASES = "/repos/simplex-chat/simplex-chat/releases"
private const val TEST_RELEASES = "/repos/simplex-chat/simplex-chat-test/releases"
private const val RESOURCES_DIR = "compose.application.resources.dir"
private const val RUNNING_UI_UPDATE = "simplex.ui_update"
private const val PLAY_SHARING = "https://play.google.com/apps/test/RQ9752KDjjM/ahAO29uNTBiFY7E_S6mxL4Cap0mmx4uKnCRzrcHzq7mywwjTF2iLlmcallEz4e1wfynVLL-Lo1B6Gj2_-FXQpOV-pq"
private const val FDROID_PACKAGE = "/api/v1/packages/chat.simplex.app"
private val fDroidPackages = File("src/desktopTest/fixtures/fdroid/chat.simplex.app.json").readBytes()

@OptIn(ExperimentalTestApi::class)
class AppUpdaterTest {
  private fun release(tag: String, preRelease: Boolean = false) =
    GitHubRelease(
      tagName = tag,
      htmlUrl = "https://github.com/simplex-chat/simplex-chat/releases/tag/$tag",
      name = tag,
      draft = false,
      preRelease = preRelease,
      body = "",
      publishedAt = "2026-11-17T00:00:00Z",
      assets = emptyList()
    )

  @Test
  fun testInternalRelease() {
    val newest = release("7.1.4-175005")
    val older = release("7.1.4-175004")
    assertEquals(newest, chooseInternalRelease(175, listOf(newest, older)))
    assertEquals(newest, chooseInternalRelease(175004, listOf(older, newest)))
    assertNull(chooseInternalRelease(175005, listOf(newest, older)))
    assertNull(chooseInternalRelease(175006, listOf(newest, older)))
    assertNull(chooseInternalRelease(175, listOf(release("v7.1.4"), release("7.1-beta.10"), release("7.1.4-internal.3"))))
    assertNull(chooseInternalRelease(175, emptyList()))
  }

  @Test
  fun testStableRelease() {
    val beta = release("v7.2.0-beta.1", preRelease = true)
    val stable = release("v7.1.4")
    val releases = listOf(beta, stable, release("v7.1.3"))
    assertEquals(stable, chooseStableRelease(SemVer(7, 1, 3), releases))
    assertNull(chooseStableRelease(SemVer(7, 1, 4), releases))
    assertNull(chooseStableRelease(SemVer(7, 2, 0, "beta", 1), releases))
  }

  @Test
  fun testBetaRelease() {
    val beta = release("v7.2.0-beta.1", preRelease = true)
    val releases = listOf(beta, release("v7.1.4"), release("v7.1.3"))
    assertEquals(beta, chooseBetaRelease(SemVer(7, 1, 3), releases))
    assertEquals(beta, chooseBetaRelease(SemVer(7, 1, 4), releases))
    assertNull(chooseBetaRelease(SemVer(7, 2, 0, "beta", 1), releases))
  }

  @Test
  fun appsAreOfferedOnlyThePackagesOfTheirDatabase() {
    val names = listOf("simplex-desktop-macos-aarch64.dmg", "simplex-desktop-macos-aarch64-postgres.dmg", "simplex-desktop-ubuntu-22_04-x86_64.deb", "simplex-desktop-x86_64.AppImage")
    val release = release("7.1.4-175005").copy(assets = names.map { GitHubAsset("https://github.com/simplex-chat/simplex-chat-test/releases/download/7.1.4-175005/$it", it, 1) })
    fun offered(platform: DesktopPlatform, backend: String) = chooseGitHubReleaseAssets(release, platform, backend).map { it.name }
    assertEquals(listOf("simplex-desktop-macos-aarch64-postgres.dmg"), offered(DesktopPlatform.MAC_AARCH64, "postgres"))
    assertEquals(listOf("simplex-desktop-macos-aarch64.dmg"), offered(DesktopPlatform.MAC_AARCH64, "sqlite"))
    assertEquals(listOf(), offered(DesktopPlatform.LINUX_X86_64, "postgres"))
    assertEquals(listOf(), offered(DesktopPlatform.WINDOWS_X86_64, "postgres"))
  }

  @Test
  fun macUpdateStartsEveryProcessBeforeTheRunningAppIsReplaced() {
    val applications = testRoot.resolve("Applications")
    val volume = testRoot.resolve("Volumes/SimpleX")
    applications.resolve("SimpleX.app").apply { mkdirs() }.resolve("version").writeText("old")
    volume.resolve("SimpleX.app").apply { mkdirs() }.resolve("version").writeText("new")
    val dmg = testRoot.resolve("simplex-desktop-macos-aarch64.dmg").apply { writeText("dmg") }
    val started = mutableListOf<String>()
    var relaunched: List<String>? = null
    installMacApp(dmg, applications) { command ->
      val running = applications.resolve("SimpleX.app/version")
      assertEquals("old", if (running.exists()) running.readText() else null, "${command.joinToString(" ")} is started by the Java runtime of the running app")
      started += command.take(2).joinToString(" ")
      when (command[0]) {
        "hdiutil" -> Runtime.getRuntime().exec(arrayOf("printf", "/dev/disk4\tApple_HFS\t%s\n", volume.path))
        "sh" -> Runtime.getRuntime().exec(arrayOf("true")).also { relaunched = command.drop(5) }
        else -> Runtime.getRuntime().exec(command)
      }
    }
    assertEquals(listOf("hdiutil mount", "cp -R", "hdiutil unmount", "sh -c"), started)
    assertEquals(listOf("open", applications.resolve("SimpleX.app").path), relaunched)
    assertEquals(listOf("SimpleX.app"), applications.list()?.toList())
    assertEquals("new", applications.resolve("SimpleX.app/version").readText())
    assertFalse(dmg.exists())
    assertTrue(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun restartStartsTheAppAfterTheRunningOneExits() {
    val restarted = testRoot.resolve("restarted")
    val running = ProcessBuilder("cat").start()
    val relaunch = assertNotNull(startRelaunch(arrayOf("touch", restarted.path), running.pid()))
    assertTrue(answerRelaunch(relaunch, restart = true))
    assertFalse(relaunch.waitFor(500, TimeUnit.MILLISECONDS), "the restart waits while the app runs")
    assertFalse(restarted.exists())
    running.outputStream.close()
    assertTrue(relaunch.waitFor(10, TimeUnit.SECONDS))
    assertTrue(restarted.exists())
  }

  @Test
  fun okStartsNothing() {
    val restarted = testRoot.resolve("restarted")
    val relaunch = assertNotNull(startRelaunch(arrayOf("touch", restarted.path)))
    assertTrue(answerRelaunch(relaunch, restart = false))
    assertTrue(relaunch.waitFor(10, TimeUnit.SECONDS))
    assertFalse(restarted.exists())
  }

  private val keys = KeyPairGenerator.getInstance("Ed25519").generateKeyPair()
  private val otherKeys = KeyPairGenerator.getInstance("Ed25519").generateKeyPair()
  private val base = uiBase("core-1", listOf("a-2.jar"), listOf("JAVA_VERSION=\"17\""), emptyList())
  private val otherBase = uiBase("core-2", listOf("a-2.jar"), listOf("JAVA_VERSION=\"17\""), emptyList())
  private val jar = byteArrayOf(1, 2, 3)

  private fun sha256(bytes: ByteArray) = MessageDigest.getInstance("SHA-256").digest(bytes).joinToString("") { "%02x".format(it) }

  private fun bundle(code: Int, signedBase: String = base, key: PrivateKey = keys.private, jarName: String = "ui-1.jar"): Map<String, ByteArray> {
    val manifest = """{"version_code":$code,"base":"$signedBase","jars":{"$jarName":"${sha256(jar)}"}}""".toByteArray()
    val signature = Signature.getInstance("Ed25519").run {
      initSign(key)
      update(manifest)
      sign()
    }
    return mapOf("ui.json" to manifest, "ui.json.sig" to signature, jarName to jar)
  }

  private fun bundleDir(code: Int, signedBase: String = base, root: File = Files.createTempDirectory("ui-updates").toFile()): File {
    val dir = root.resolve("$code")
    dir.mkdirs()
    bundle(code, signedBase).forEach { (name, bytes) -> dir.resolve(name).writeBytes(bytes) }
    return dir
  }

  private fun bundleZip(root: File, files: Map<String, ByteArray>): File {
    val zip = root.resolve("ui.zip")
    ZipOutputStream(zip.outputStream()).use { out ->
      files.forEach { (name, bytes) ->
        out.putNextEntry(ZipEntry(name))
        out.write(bytes)
        out.closeEntry()
      }
    }
    return zip
  }

  @Test
  fun testUiBase() {
    val jars = listOf("c-3-1234567890abcdef.jar", "b-1.0-0123456789abcdef0123456789abcdef.jar", "a-2.jar")
    val runtime = listOf("JAVA_VERSION=\"17.0.13\"", "MODULES=\"java.base\"")
    val options = listOf("-Djpackage.app-version=7.1.4", "-Dcompose.application.resources.dir=\$APPDIR/resources")
    assertEquals("920b1c4905c17ebda03c93a8f659b3ef21d7041f7a0149250da18ae328ad01f6", uiBase("core-1", jars, runtime, options))
  }

  @Test
  fun testCopyLimited() {
    val out = ByteArrayOutputStream()
    assertEquals(sha256(jar), copyLimited(jar.inputStream(), out, 3))
    assertContentEquals(jar, out.toByteArray())
    assertNull(copyLimited(jar.inputStream(), ByteArrayOutputStream(), 2))
  }

  @Test
  fun testUiUpdateVerification() {
    val dir = bundleDir(176)
    assertEquals(listOf(dir.resolve("ui-1.jar")), verifiedUiUpdate(dir, keys.public, base, 175)?.jars)
    assertNull(verifiedUiUpdate(dir, keys.public, base, 176))
    assertNull(verifiedUiUpdate(dir, keys.public, otherBase, 175))
    assertNull(verifiedUiUpdate(dir, otherKeys.public, base, 175))
    assertNull(verifiedUiUpdate(bundleDir(176, signedBase = otherBase), keys.public, base, 175))
    dir.resolve("ui-1.jar").appendBytes(byteArrayOf(4))
    assertNull(verifiedUiUpdate(dir, keys.public, base, 175))
  }

  @Test
  fun testUiUpdateTrial() {
    val dir = bundleDir(176)
    assertEquals(UiUpdateState.STAGED, uiUpdateState(dir))
    assertNotNull(startableUiUpdate(dir, keys.public, base, 175))
    assertEquals(UiUpdateState.STARTED, uiUpdateState(dir))
    assertNull(startableUiUpdate(dir, keys.public, base, 175))
    assertEquals(UiUpdateState.FAILED, uiUpdateState(dir))
    assertNull(startableUiUpdate(dir, keys.public, base, 175))
    assertEquals(UiUpdateState.FAILED, uiUpdateState(dir))

    val confirmed = bundleDir(177)
    setUiUpdateState(confirmed, UiUpdateState.CONFIRMED)
    assertNotNull(startableUiUpdate(confirmed, keys.public, base, 175))
    assertEquals(UiUpdateState.RESTARTED, uiUpdateState(confirmed))
    setUiUpdateState(confirmed, UiUpdateState.CONFIRMED)
    assertNotNull(startableUiUpdate(confirmed, keys.public, base, 175))
    assertNull(startableUiUpdate(confirmed, keys.public, base, 175))
    assertEquals(UiUpdateState.FAILED, uiUpdateState(confirmed))

    val superseded = bundleDir(178)
    assertNull(startableUiUpdate(superseded, keys.public, base, 178))
    assertFalse(superseded.exists())

    val removed = bundleDir(179)
    setUiUpdateState(removed, UiUpdateState.REMOVED)
    assertNull(startableUiUpdate(removed, keys.public, base, 175))
    assertFalse(removed.exists())
  }

  @Test
  fun testStageUiUpdate() {
    val root = Files.createTempDirectory("ui-updates").toFile()
    val files = bundle(176) + mapOf("state" to "CONFIRMED".toByteArray(), "ui-2.jar" to jar, "lib/ui-3.jar" to jar)
    assertTrue(stageUiUpdate(bundleZip(root, files), root, keys.public, base, 175))
    val dir = root.resolve("176")
    assertEquals(setOf("ui.json", "ui.json.sig", "ui-1.jar"), dir.list()!!.toSet())
    assertEquals(UiUpdateState.STAGED, uiUpdateState(dir))
    assertEquals(setOf("ui.zip", "176"), root.list()!!.toSet())

    val traversal = Files.createTempDirectory("ui-updates").toFile()
    assertFalse(stageUiUpdate(bundleZip(traversal, bundle(176, jarName = "../ui-2.jar")), traversal, keys.public, base, 175))
    assertEquals(setOf("ui.zip"), traversal.list()!!.toSet())

    val changed = Files.createTempDirectory("ui-updates").toFile()
    assertFalse(stageUiUpdate(bundleZip(changed, bundle(176) + mapOf("ui-1.jar" to byteArrayOf(4))), changed, keys.public, base, 175))
    assertEquals(setOf("ui.zip"), changed.list()!!.toSet())

    val other = Files.createTempDirectory("ui-updates").toFile()
    assertFalse(stageUiUpdate(bundleZip(other, bundle(176, key = otherKeys.private)), other, keys.public, base, 175))
    assertEquals(setOf("ui.zip"), other.list()!!.toSet())
  }

  private val server = HttpServer.create(InetSocketAddress("127.0.0.1", 0), 0)
  private val serverUrl get() = "http://127.0.0.1:${server.address.port}"
  private val served = ConcurrentHashMap<String, () -> ByteArray>()
  private val requests = CopyOnWriteArrayList<String>()
  private val testRoot = Files.createTempDirectory("app-updates").toFile()
  private val nextCode = BuildConfigCommon.DESKTOP_VERSION_CODE + 1
  private val internalTag = "${BuildConfigCommon.DESKTOP_VERSION_NAME}-$nextCode"
  private val installedBase by lazy { assertNotNull(installedUiUpdateBase()) }
  private val packages = listOf(desktopPlatform.githubAssetName, "simplex-desktop-ubuntu-22_04-x86_64.deb", "simplex-desktop-ubuntu-22_04-aarch64.deb").map { it to 1L }
  private val androidApks = listOf("simplex-aarch64.apk" to 46_535_911L, "simplex-armv7a.apk" to 51_328_241L)
  private val opened = CopyOnWriteArrayList<String>()
  private val apiUrl = gitHubApiUrl
  private val fDroidUrl = fDroidApiUrl
  private val updatesDir = uiUpdatesDir
  private val updateKey = uiUpdateKeyBase64
  private val uiJars = installedUiJars
  private val resourcesDir: String? = System.getProperty(RESOURCES_DIR)
  private val runningUiUpdate: String? = System.getProperty(RUNNING_UI_UPDATE)
  private val savedPlatform = platform
  private val toasts = simplexWindowState.toasts.toList()
  private val chatCtrl = ChatController.getChatCtrl()
  private val chatRunning = ChatModel.chatRunning.value
  private val appBarHeight = AppBarHandler.appBarMaxHeightPx
  private val locale = Locale.getDefault()
  private val updateChannel = appPrefs.appUpdateChannel.get()
  private val skippedUpdate = appPrefs.appSkippedUpdate.get()
  private val updateCheckedAt = appPrefs.appUpdateCheckedAt.get()
  private val socksProxy = appPrefs.networkUseSocksProxy.get()
  private val allowInternalBuilds = appPrefs.allowInternalBuilds.get()
  private val developerTools = appPrefs.developerTools.get()

  @BeforeTest
  fun setUp() {
    takeEarlierUncaughtExceptions()
    Locale.setDefault(Locale.US)
    simplexWindowState.windowState = WindowState(size = DpSize(1200.dp, 800.dp))
    server.createContext("/") { exchange ->
      val path = exchange.requestURI.path
      requests += path
      val body = served[path]?.invoke()
      exchange.sendResponseHeaders(if (body == null) 404 else 200, body?.size?.toLong() ?: -1L)
      exchange.responseBody.use { out -> if (body != null) out.write(body) }
    }
    server.start()
    gitHubApiUrl = serverUrl
    fDroidApiUrl = serverUrl
    uiUpdatesDir = testRoot.resolve("ui_updates")
    uiUpdateKeyBase64 = Base64.getEncoder().encodeToString(keys.public.encoded)
    val app = testRoot.resolve("app").apply { mkdirs() }
    app.resolve("SimpleX.cfg").writeText("[JavaOptions]\njava-options=-D$RESOURCES_DIR=\$APPDIR/resources\n")
    installedUiJars = { listOf(app.resolve("common.jar")) }
    val resources = testRoot.resolve("resources").apply { mkdirs() }
    resources.resolve("core-hash").writeText("core-1\n")
    System.setProperty(RESOURCES_DIR, resources.path)
    appPrefs.appSkippedUpdate.set("")
    appPrefs.appUpdateCheckedAt.set(null)
    appPrefs.networkUseSocksProxy.set(false)
    ChatModel.chatRunning.value = true
  }

  @AfterTest
  fun tearDown() {
    stopUpdateChecker()
    server.stop(0)
    AlertManager.shared.hideAllAlerts()
    gitHubApiUrl = apiUrl
    fDroidApiUrl = fDroidUrl
    uiUpdatesDir = updatesDir
    uiUpdateKeyBase64 = updateKey
    installedUiJars = uiJars
    restoreProperty(RESOURCES_DIR, resourcesDir)
    restoreProperty(RUNNING_UI_UPDATE, runningUiUpdate)
    platform = savedPlatform
    simplexWindowState.toasts.clear()
    simplexWindowState.toasts.addAll(toasts)
    ChatController.setChatCtrl(chatCtrl)
    ChatModel.chatRunning.value = chatRunning
    ChatModel.activeCall.value = null
    AppBarHandler.appBarMaxHeightPx = appBarHeight
    appPrefs.appUpdateChannel.set(updateChannel)
    appPrefs.appSkippedUpdate.set(skippedUpdate)
    appPrefs.appUpdateCheckedAt.set(updateCheckedAt)
    appPrefs.networkUseSocksProxy.set(socksProxy)
    appPrefs.allowInternalBuilds.set(allowInternalBuilds)
    appPrefs.developerTools.set(developerTools)
    Locale.setDefault(locale)
    testRoot.deleteRecursively()
  }

  @Test
  fun stableChannelOffersTheAppRelease() {
    served[APP_RELEASES] = { releases(releaseJson("v999.1.0-beta.1", preRelease = true), releaseJson("v999.0.0")) }
    updateCheck(AppUpdatesChannel.STABLE) {
      assertEquals(listOf(APP_RELEASES), requests.toList())
      onNodeWithText("Update available: v999.0.0").assertExists()
    }
  }

  @Test
  fun betaChannelOffersTheAppPreRelease() {
    served[APP_RELEASES] = { releases(releaseJson("v999.1.0-beta.1", preRelease = true), releaseJson("v999.0.0")) }
    updateCheck(AppUpdatesChannel.BETA) {
      assertEquals(listOf(APP_RELEASES), requests.toList())
      onNodeWithText("Update available: v999.1.0-beta.1").assertExists()
    }
  }

  @Test
  fun internalChannelOffersTheTestBuild() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag)) }
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertEquals(listOf(TEST_RELEASES), requests.toList())
      onNodeWithText("Update available: $internalTag").assertExists()
    }
  }

  @Test
  fun disabledChannelRequestsNothing() {
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.DISABLED)
    runBlocking { setupUpdateChecker().join() }
    checkForUpdate()
    assertEquals(listOf(), requests.toList())
    assertNull(appPrefs.appUpdateCheckedAt.get())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun channelChangedDuringTheCheckShowsNoUpdate() {
    served[APP_RELEASES] = {
      appPrefs.appUpdateChannel.set(AppUpdatesChannel.BETA)
      releases(releaseJson("v999.0.0"))
    }
    updateCheck(AppUpdatesChannel.STABLE) {
      assertEquals(listOf(APP_RELEASES), requests.toList())
      assertFalse(AlertManager.shared.hasAlertsShown())
    }
  }

  @Test
  fun uiUpdateIsOfferedBeforeItIsDownloaded() {
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Update available: $internalTag").assertExists()
      onNodeWithText(uiDownloadButton(zip.size.toLong())).assertExists()
      onAllNodesWithText("Reload now").assertCountEquals(0)
      assertEquals(listOf(TEST_RELEASES), requests.toList())
      assertEquals(listOf(), uiUpdatesDir.list().orEmpty().toList())
    }
  }

  @Test
  fun uiUpdateIsOfferedWithoutAPackage() {
    val zip = uiZip(bundle(nextCode, installedBase))
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = listOf(uiZipName(installedBase) to zip.size.toLong()))) }
    updateCheck(AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Update available: $internalTag").assertExists()
      onNodeWithText(uiDownloadButton(zip.size.toLong())).assertExists()
    }
  }

  @Test
  fun downloadedUiUpdateIsStagedAndReloadOffered() {
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      press(uiDownloadButton(zip.size.toLong()))
      awaitText("Reload now")
      val staged = uiUpdatesDir.resolve("$nextCode")
      assertEquals(listOf("$nextCode"), uiUpdatesDir.list()!!.toList())
      assertEquals(setOf("ui.json", "ui.json.sig", "ui-1.jar"), staged.list()!!.toSet())
      assertEquals(UiUpdateState.STAGED, uiUpdateState(staged))
      assertFalse(tmpDir.resolve(uiZipName(installedBase)).exists())
      assertReloadOffered()
      assertEquals(listOf(TEST_RELEASES, "/${uiZipName(installedBase)}"), requests.toList())
      assertEquals(toasts.map { it.first } + "Downloading app update, don't close the app", simplexWindowState.toasts.map { it.first })
    }
  }

  @Test
  fun uiUpdateDownloadedWhileTheChatStartsOffersReloadOnceItRuns() {
    ChatModel.chatRunning.value = null
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      press(uiDownloadButton(zip.size.toLong()))
      val staged = uiUpdatesDir.resolve("$nextCode")
      waitUntil(timeoutMillis = 5_000) { staged.list()?.toSet() == setOf("ui.json", "ui.json.sig", "ui-1.jar") && !tmpDir.resolve(uiZipName(installedBase)).exists() }
      Thread.sleep(1_500)
      waitForIdle()
      onAllNodesWithText("Reload now").assertCountEquals(0)
      ChatModel.chatRunning.value = true
      awaitText("Reload now")
      assertReloadOffered()
    }
  }

  @Test
  fun uiUpdateStagedBeforeTheChatStartsOffersReloadOnceItRuns() {
    ChatModel.chatRunning.value = null
    bundleDir(nextCode, installedBase, root = uiUpdatesDir)
    serveUiUpdate(uiZip(bundle(nextCode, installedBase)))
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertFalse(AlertManager.shared.hasAlertsShown())
      ChatModel.chatRunning.value = true
      awaitText("Reload now")
      assertReloadOffered()
    }
  }

  @Test
  fun stagedUiUpdateOffersReloadWithoutAsking() {
    bundleDir(nextCode, installedBase, root = uiUpdatesDir)
    serveUiUpdate(uiZip(bundle(nextCode, installedBase)))
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertReloadOffered()
      assertEquals(listOf(TEST_RELEASES), requests.toList())
    }
  }

  @Test
  fun refusedReloadNowShowsTheReasonAndKeepsTheChat() {
    ChatController.setChatCtrl(1003)
    ChatModel.chatRunning.value = true
    ChatModel.activeCall.value = call(Contact.sampleData)
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      press(uiDownloadButton(zip.size.toLong()))
      awaitText("Reload now")
      press("Reload now")
      awaitText("Reload the UI after the call ends.")
      onNodeWithText("UI not reloaded").assertExists()
      onAllNodesWithText("Reload now").assertCountEquals(0)
      assertEquals(1003L, ChatController.getChatCtrl())
      assertNull(reloadedChatCtrl)
      assertFalse(uiReloadRequested)
    }
  }

  @Test
  fun uiUpdateLargerThanItsAssetIsNotStaged() {
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip, size = zip.size - 1L)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertUiDownloadRefused(zip.size - 1L)
      assertEquals(listOf(TEST_RELEASES, "/${uiZipName(installedBase)}"), requests.toList())
    }
  }

  @Test
  fun uiUpdateOverTheSizeLimitIsNotDownloaded() {
    serveUiUpdate(uiZip(bundle(nextCode, installedBase)), size = UI_UPDATE_MAX_SIZE + 1)
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertPackageOffered()
      assertEquals(listOf(TEST_RELEASES), requests.toList())
    }
  }

  @Test
  fun uiUpdateWithAChangedJarIsNotStaged() {
    val zip = uiZip(bundle(nextCode, installedBase) + ("ui-1.jar" to byteArrayOf(4)))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) { assertUiDownloadRefused(zip.size.toLong()) }
  }

  @Test
  fun uiUpdateSignedByAnotherKeyIsNotStaged() {
    val zip = uiZip(bundle(nextCode, installedBase, key = otherKeys.private))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) { assertUiDownloadRefused(zip.size.toLong()) }
  }

  @Test
  fun uiUpdateSignedForAnotherBaseIsNotStaged() {
    val zip = uiZip(bundle(nextCode, otherBase))
    serveUiUpdate(zip)
    updateCheck(AppUpdatesChannel.INTERNAL) { assertUiDownloadRefused(zip.size.toLong()) }
  }

  @Test
  fun uiUpdateOfAnotherBaseIsNotDownloaded() {
    serveUiUpdate(uiZip(bundle(nextCode, otherBase)), name = uiZipName(otherBase))
    updateCheck(AppUpdatesChannel.INTERNAL) {
      assertPackageOffered()
      assertEquals(listOf(TEST_RELEASES), requests.toList())
    }
  }

  @Test
  fun channelChangedDuringTheDownloadRemovesTheUiUpdatesAndShowsNoReload() {
    val other = bundleDir(nextCode + 1, root = uiUpdatesDir)
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    served["/${uiZipName(installedBase)}"] = {
      appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
      zip
    }
    updateCheck(AppUpdatesChannel.INTERNAL) {
      press(uiDownloadButton(zip.size.toLong()))
      waitUntil(timeoutMillis = 5_000) { !other.exists() && !uiUpdatesDir.resolve("$nextCode").exists() }
      waitForIdle()
      assertFalse(AlertManager.shared.hasAlertsShown())
    }
  }

  @Test
  fun leavingInternalRemovesUiUpdates() {
    val older = bundleDir(nextCode, root = uiUpdatesDir)
    val running = bundleDir(nextCode + 1, root = uiUpdatesDir)
    System.setProperty(RUNNING_UI_UPDATE, running.path)
    served[APP_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    runBlocking { setupUpdateChecker().join() }
    assertFalse(older.exists())
    assertEquals(UiUpdateState.REMOVED, uiUpdateState(running))
    assertEquals(listOf(APP_RELEASES), requests.toList())
  }

  @Test
  fun internalChannelKeepsUiUpdates() {
    val staged = bundleDir(nextCode, root = uiUpdatesDir)
    served[TEST_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    runBlocking { setupUpdateChecker().join() }
    assertEquals(UiUpdateState.STAGED, uiUpdateState(staged))
    assertEquals(listOf(TEST_RELEASES), requests.toList())
  }

  @Test
  fun confirmingAStartedUiUpdateKeepsTheOlderOnes() {
    val older = bundleDir(nextCode, root = uiUpdatesDir)
    val running = runningUiUpdate(nextCode + 1, UiUpdateState.STARTED)
    confirmUiUpdate()
    assertEquals(UiUpdateState.CONFIRMED, uiUpdateState(running))
    assertTrue(older.exists())
  }

  @Test
  fun confirmingARestartedUiUpdateRemovesTheOlderOnes() {
    val older = bundleDir(nextCode, root = uiUpdatesDir)
    val running = runningUiUpdate(nextCode + 1, UiUpdateState.RESTARTED)
    val newer = bundleDir(nextCode + 2, root = uiUpdatesDir)
    confirmUiUpdate()
    assertEquals(UiUpdateState.CONFIRMED, uiUpdateState(running))
    assertFalse(older.exists())
    assertTrue(newer.exists())
  }

  @Test
  fun confirmingKeepsAFailedUiUpdateFailed() {
    val running = runningUiUpdate(nextCode, UiUpdateState.FAILED)
    confirmUiUpdate()
    assertEquals(UiUpdateState.FAILED, uiUpdateState(running))
  }

  @Test
  fun closingTheAppKeepsAConfirmedUiUpdateConfirmed() {
    val running = runningUiUpdate(nextCode, UiUpdateState.RESTARTED)
    keepConfirmedUiUpdate()
    assertEquals(UiUpdateState.CONFIRMED, uiUpdateState(running))
  }

  @Test
  fun closingTheAppKeepsTheFirstStartOfAUiUpdateOnTrial() {
    for (state in listOf(UiUpdateState.STARTED, UiUpdateState.FAILED)) {
      val running = runningUiUpdate(nextCode, state)
      keepConfirmedUiUpdate()
      assertEquals(state, uiUpdateState(running))
    }
  }

  @Test
  fun aSecondCrashFailsOnlyAnUnconfirmedUiUpdate() {
    for ((state, after) in listOf(
      UiUpdateState.STARTED to UiUpdateState.FAILED,
      UiUpdateState.RESTARTED to UiUpdateState.FAILED,
      UiUpdateState.CONFIRMED to UiUpdateState.CONFIRMED
    )) {
      val running = runningUiUpdate(nextCode, state)
      failUnconfirmedUiUpdate()
      assertEquals(after, uiUpdateState(running), "$state")
    }
  }

  @Test
  fun failingADeletedUiUpdateWritesNothing() {
    val running = runningUiUpdate(nextCode, UiUpdateState.STARTED)
    running.deleteRecursively()
    failRunningUiUpdate()
    assertFalse(running.exists())
  }

  @Test
  fun failingMarksOnlyTheRunningUiUpdate() {
    val other = bundleDir(nextCode, root = uiUpdatesDir)
    val running = runningUiUpdate(nextCode + 1, UiUpdateState.STARTED)
    failRunningUiUpdate()
    assertEquals(UiUpdateState.FAILED, uiUpdateState(running))
    assertEquals(UiUpdateState.STAGED, uiUpdateState(other))
  }

  @Test
  fun withoutARunningUiUpdateConfirmingAndFailingChangeNothing() {
    System.clearProperty(RUNNING_UI_UPDATE)
    val started = bundleDir(nextCode, root = uiUpdatesDir)
    setUiUpdateState(started, UiUpdateState.STARTED)
    confirmUiUpdate()
    failRunningUiUpdate()
    assertEquals(UiUpdateState.STARTED, uiUpdateState(started))
  }

  @Test
  fun theAppKnowsWhenItRunsAUiUpdate() {
    System.clearProperty(RUNNING_UI_UPDATE)
    assertFalse(isUiUpdateRunning())
    runningUiUpdate(nextCode, UiUpdateState.STARTED)
    assertTrue(isUiUpdateRunning())
  }

  @Test
  fun usingTheInstalledUiRemovesTheOtherUpdatesAndFailsTheRunningOne() {
    val older = bundleDir(nextCode, root = uiUpdatesDir)
    val running = runningUiUpdate(nextCode + 1, UiUpdateState.CONFIRMED)
    val newer = bundleDir(nextCode + 2, root = uiUpdatesDir)
    useInstalledUi()
    assertFalse(older.exists())
    assertFalse(newer.exists())
    assertEquals(UiUpdateState.FAILED, uiUpdateState(running))
  }

  @Test
  fun channelsLackInternalWhileItIsNotAllowed() = runComposeUiTest {
    appPrefs.allowInternalBuilds.set(false)
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    showSettings { AdvancedSettingsAppSection(showSettingsModal = { { } }, withAuth = { _, _, block -> block() }) }
    press("Stable")
    onNodeWithText("Beta").assertExists()
    onAllNodesWithText("Alpha").assertCountEquals(0)
  }

  @Test
  fun allowingInternalBuildsListsTheInternalChannel() = runComposeUiTest {
    appPrefs.developerTools.set(true)
    appPrefs.allowInternalBuilds.set(false)
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    showSettings {
      Column {
        AdvancedSettingsAppSection(showSettingsModal = { { } }, withAuth = { _, _, block -> block() })
        DeveloperView { _, _, block -> block() }
      }
    }
    switchBeside("Allow alpha builds").performClick()
    waitForIdle()
    assertTrue(appPrefs.allowInternalBuilds.get())
    press("Stable")
    onAllNodesWithText("Alpha").assertCountEquals(1)
  }

  @Test
  fun disallowingInternalBuildsMovesInternalToStable() {
    val checks = CopyOnWriteArrayList<Job>()
    platform = object : PlatformInterface {
      override fun desktopSetupUpdateChecker() {
        checks += setupUpdateChecker()
      }
    }
    served[APP_RELEASES] = { releases() }
    disallowInternalBuilds(AppUpdatesChannel.INTERNAL)
    runBlocking { checks.single().join() }
    assertEquals(AppUpdatesChannel.STABLE, appPrefs.appUpdateChannel.get())
    assertEquals(listOf(APP_RELEASES), requests.toList())
  }

  @Test
  fun disallowingInternalBuildsKeepsAnotherChannel() {
    var checks = 0
    platform = object : PlatformInterface {
      override fun desktopSetupUpdateChecker() {
        checks++
      }
    }
    disallowInternalBuilds(AppUpdatesChannel.BETA)
    assertEquals(0, checks)
    assertEquals(AppUpdatesChannel.BETA, appPrefs.appUpdateChannel.get())
  }

  @Test
  fun androidInstallsAreToldApartByTheirSigningCertificates() {
    val appLinks = Json.parseToJsonElement(File("../../../website/src/.well-known/assetlinks.json").readText())
      .jsonArray.single().jsonObject["target"]!!.jsonObject["sha256_cert_fingerprints"]!!.jsonArray.map { it.jsonPrimitive.content }
    assertEquals(appLinks.toSet(), AppSource.entries.map { it.certificate }.toSet())
    assertEquals(AppSource.ALPHA_APKS, AppSource.signedWith("44:F3:7D:0F:26:CD:85:0E:7F:69:40:AD:F4:84:95:E7:D6:11:DD:E0:BE:C2:66:CB:1D:99:9D:29:31:26:6F:05"))
    assertEquals(AppSource.ALPHA_PLAY, AppSource.signedWith("0E:F8:E0:64:6D:DC:A0:7E:21:2D:C3:84:D9:AB:19:EB:8A:3E:40:C6:A8:53:C6:35:40:31:7D:10:67:56:C0:17"))
    assertEquals(AppSource.RELEASE_APKS, AppSource.signedWith("3C:52:C4:FD:3C:AD:1C:07:C9:B0:0A:70:80:E3:58:FA:B9:FE:FC:B8:AF:5A:EC:14:77:65:F1:6D:0F:21:AD:85"))
    assertEquals(AppSource.PLAY_STORE, AppSource.signedWith("5E:3E:DC:C2:00:FB:A8:D5:F4:88:F3:CA:4C:32:5B:05:78:C5:6A:9C:03:A1:CC:B5:92:9C:D7:5C:7E:57:E2:4D"))
    assertEquals(AppSource.F_DROID, AppSource.signedWith("AE:C1:95:DC:FD:46:14:BD:3A:91:EC:26:D1:D5:14:C8:75:71:C5:CC:8D:CF:48:08:3F:92:83:14:3C:A2:B9:A6"))
    val unknown = certificateFingerprint(byteArrayOf())
    assertEquals("E3:B0:C4:42:98:FC:1C:14:9A:FB:F4:C8:99:6F:B9:24:27:AE:41:E4:64:9B:93:4C:A4:95:99:1B:78:52:B8:55", unknown)
    assertNull(AppSource.signedWith(unknown))
  }

  @Test
  fun alphaApkInstallIsOfferedTheApkOfItsProcessor() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks)) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Update available: $internalTag").assertExists()
      press(apkButton("simplex-aarch64.apk"))
      assertEquals(listOf("$serverUrl/simplex-aarch64.apk"), opened.toList())
      assertEquals(listOf(TEST_RELEASES), requests.toList())
    }
  }

  @Test
  fun armv7aAlphaApkInstallIsOfferedTheArmv7aApk() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks)) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = false), AppUpdatesChannel.INTERNAL) {
      press(apkButton("simplex-armv7a.apk"))
      assertEquals(listOf("$serverUrl/simplex-armv7a.apk"), opened.toList())
    }
  }

  @Test
  fun playSharingInstallIsOfferedThePlayLink() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks, body = "Alpha build\n\nGoogle Play, internal app sharing, valid for 60 days: $PLAY_SHARING\nBefore installing, turn on internal app sharing.")) }
    sourceCheck(AppSource.ALPHA_PLAY, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onAllNodes(hasText("Download", substring = true)).assertCountEquals(0)
      onNodeWithText("Before installing", substring = true).assertExists()
      press("Install update")
      assertEquals(listOf(PLAY_SHARING), opened.toList())
    }
  }

  @Test
  fun theNewestAlphaIsOffered() {
    val newest = "${BuildConfigCommon.DESKTOP_VERSION_NAME}-${nextCode + 1}"
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks), releaseJson(newest, assets = androidApks)) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Update available: $newest").assertExists()
    }
  }

  @Test
  fun theInstalledAlphaIsNotOffered() {
    served[TEST_RELEASES] = { releases(releaseJson("${BuildConfigCommon.DESKTOP_VERSION_NAME}-${BuildConfigCommon.DESKTOP_VERSION_CODE}", assets = androidApks)) }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    checkForSourceUpdate(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true))
    assertEquals(listOf(TEST_RELEASES), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun alphaWithoutTheBuildOfTheInstallIsNotOffered() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag)) }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    checkForSourceUpdate(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true))
    checkForSourceUpdate(AppSource.ALPHA_PLAY, apkAssetName(is64Bit = true))
    assertEquals(listOf(TEST_RELEASES, TEST_RELEASES), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun releaseApkInstallIsOfferedTheApkOfTheStableRelease() {
    served[APP_RELEASES] = { releases(releaseJson("v999.1.0-beta.1", preRelease = true, assets = androidApks), releaseJson("v999.0.0", assets = androidApks)) }
    sourceCheck(AppSource.RELEASE_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.STABLE) {
      onNodeWithText("Update available: v999.0.0").assertExists()
      press(apkButton("simplex-aarch64.apk"))
      assertEquals(listOf("$serverUrl/simplex-aarch64.apk"), opened.toList())
      assertEquals(listOf(APP_RELEASES), requests.toList())
    }
  }

  @Test
  fun releaseApkInstallIsOfferedTheApkOfTheBetaRelease() {
    served[APP_RELEASES] = { releases(releaseJson("v999.1.0-beta.1", preRelease = true, assets = androidApks), releaseJson("v999.0.0", assets = androidApks)) }
    sourceCheck(AppSource.RELEASE_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.BETA) {
      onNodeWithText("Update available: v999.1.0-beta.1").assertExists()
    }
  }

  @Test
  fun storeInstallsRequestNothingFromGitHub() {
    served[APP_RELEASES] = { releases(releaseJson("v999.0.0", assets = androidApks)) }
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks)) }
    served[FDROID_PACKAGE] = { fDroidPackages }
    for (source in listOf(AppSource.PLAY_STORE, AppSource.F_DROID)) {
      for (channel in AppUpdatesChannel.entries) {
        appPrefs.appUpdateChannel.set(channel)
        checkForSourceUpdate(source, apkAssetName(is64Bit = true))
      }
    }
    assertEquals(listOf(FDROID_PACKAGE), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun playStoreInstallIsOfferedTheUpdateOfGooglePlay() {
    platform = object : PlatformInterface {
      override fun androidPlayUpdateVersionCode(): Int = 425
    }
    sourceCheck(AppSource.PLAY_STORE, apkAssetName(is64Bit = true), AppUpdatesChannel.STABLE) {
      onNodeWithText("Update available").assertExists()
      press("Open Google Play")
      assertEquals(listOf("https://play.google.com/store/apps/details?id=chat.simplex.app"), opened.toList())
      assertEquals(listOf(), requests.toList())
    }
  }

  @Test
  fun playStoreInstallWithoutAPlayUpdateIsOfferedNothing() {
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    checkForSourceUpdate(AppSource.PLAY_STORE, apkAssetName(is64Bit = true))
    assertNotNull(appPrefs.appUpdateCheckedAt.get())
    assertEquals(listOf(), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun fDroidInstallIsOfferedTheNewerVersionOfFDroid() {
    served[FDROID_PACKAGE] = { fDroidPackages.decodeToString().replace("\"7.1.10\"", "\"999.1.0\"").toByteArray() }
    sourceCheck(AppSource.F_DROID, apkAssetName(is64Bit = true), AppUpdatesChannel.STABLE) {
      onNodeWithText("Update available: 999.1.0").assertExists()
      press("Open F-Droid")
      assertEquals(listOf("https://f-droid.org/packages/chat.simplex.app/"), opened.toList())
      assertEquals(listOf(FDROID_PACKAGE), requests.toList())
    }
  }

  @Test
  fun fDroidInstallNewerThanTheSuggestedVersionIsOfferedNothing() {
    served[FDROID_PACKAGE] = { fDroidPackages }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    checkForSourceUpdate(AppSource.F_DROID, apkAssetName(is64Bit = true))
    assertEquals(listOf(FDROID_PACKAGE), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun fDroidInstallWithoutTheSuggestedVersionInTheListIsOfferedNothing() {
    served[FDROID_PACKAGE] = { fDroidPackages.decodeToString().replace("\"7.1.10\"", "\"999.1.0\"").replace("\"suggestedVersionCode\":410", "\"suggestedVersionCode\":411").toByteArray() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    checkForSourceUpdate(AppSource.F_DROID, apkAssetName(is64Bit = true))
    assertEquals(listOf(FDROID_PACKAGE), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun fDroidResponseOverTheSizeLimitOffersNothing() {
    served[FDROID_PACKAGE] = { fDroidPackages.decodeToString().replace("\"7.1.10\"", "\"999.1.0\"").replaceFirst("{", "{" + " ".repeat(4_096)).toByteArray() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
    checkForSourceUpdate(AppSource.F_DROID, apkAssetName(is64Bit = true))
    assertEquals(listOf(FDROID_PACKAGE), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun storeInstallsListTheirStoreAsTheChannelOfStableBuilds() {
    assertEquals(
      mapOf(
        AppSource.ALPHA_APKS to listOf("Disabled", "Stable", "Beta", "Alpha"),
        AppSource.ALPHA_PLAY to listOf("Disabled", "Stable", "Beta", "Alpha"),
        AppSource.RELEASE_APKS to listOf("Disabled", "Stable", "Beta", "Alpha"),
        AppSource.PLAY_STORE to listOf("Disabled", "Google Play", "Alpha"),
        AppSource.F_DROID to listOf("Disabled", "F-Droid", "Alpha")
      ),
      AppSource.entries.associateWith { source -> source.listedChannels.map(source::channelText) }
    )
  }

  @Test
  fun eachChoiceSaysHowUpdatesAreChecked() {
    val github = "Checked at api.github.com once a day."
    val off = "Updates are not checked."
    assertEquals(
      mapOf(
        AppSource.ALPHA_APKS to listOf(off, off, off, github),
        AppSource.ALPHA_PLAY to listOf(off, off, off, github),
        AppSource.RELEASE_APKS to listOf(off, github, github, off),
        AppSource.PLAY_STORE to listOf(off, "Checked by Google Play on this device once a day.", off, off),
        AppSource.F_DROID to listOf(off, "Checked at f-droid.org once a day.", off, off)
      ),
      AppSource.entries.associateWith { source -> AppUpdatesChannel.entries.map(source::checkText) }
    )
  }

  @Test
  fun channelsListedAndCheckedForEachSource() {
    val all = AppUpdatesChannel.entries
    assertEquals(
      mapOf(
        AppSource.ALPHA_APKS to setOf(AppUpdatesChannel.INTERNAL),
        AppSource.ALPHA_PLAY to setOf(AppUpdatesChannel.INTERNAL),
        AppSource.RELEASE_APKS to setOf(AppUpdatesChannel.STABLE, AppUpdatesChannel.BETA),
        AppSource.PLAY_STORE to setOf(AppUpdatesChannel.STABLE),
        AppSource.F_DROID to setOf(AppUpdatesChannel.STABLE)
      ),
      AppSource.entries.associateWith { source -> all.filter(source::checksUpdates).toSet() }
    )
    assertEquals(
      mapOf(
        AppSource.ALPHA_APKS to all,
        AppSource.ALPHA_PLAY to all,
        AppSource.RELEASE_APKS to all,
        AppSource.PLAY_STORE to listOf(AppUpdatesChannel.DISABLED, AppUpdatesChannel.STABLE, AppUpdatesChannel.INTERNAL),
        AppSource.F_DROID to listOf(AppUpdatesChannel.DISABLED, AppUpdatesChannel.STABLE, AppUpdatesChannel.INTERNAL)
      ),
      AppSource.entries.associateWith { it.listedChannels }
    )
  }

  @Test
  fun selectingAChannelOfTheInstallSavesItAndChecks() {
    served[APP_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.DISABLED)
    selectUpdateChannel(AppSource.RELEASE_APKS, AppUpdatesChannel.STABLE)
    assertEquals(AppUpdatesChannel.STABLE, appPrefs.appUpdateChannel.get())
    awaitCondition { requests.isNotEmpty() }
    assertEquals(listOf(APP_RELEASES), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun selectingAnotherKindOfBuildKeepsTheChannel() {
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    selectUpdateChannel(AppSource.ALPHA_APKS, AppUpdatesChannel.STABLE)
    assertEquals(AppUpdatesChannel.INTERNAL, appPrefs.appUpdateChannel.get())
    assertTrue(AlertManager.shared.hasAlertsShown())
    assertEquals(listOf(), requests.toList())
  }

  @Test
  fun theNewestAlphaWithTheBuildOfTheInstallIsOffered() {
    served[TEST_RELEASES] = { releases(releaseJson("${BuildConfigCommon.DESKTOP_VERSION_NAME}-${nextCode + 1}"), releaseJson(internalTag, assets = androidApks)) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Update available: $internalTag").assertExists()
    }
  }

  @Test
  fun aStartChecksAtMostOncePerDay() {
    served[TEST_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    resumeUpdateChecker()
    awaitCondition { requests.isNotEmpty() }
    resumeUpdateChecker()
    Thread.sleep(1_000)
    assertEquals(listOf(TEST_RELEASES), requests.toList())
  }

  @Test
  fun remindLaterPostponesTheNextCheck() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks)) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      appPrefs.appUpdateCheckedAt.set(null)
      press("Remind later")
      assertNotNull(appPrefs.appUpdateCheckedAt.get())
      assertFalse(AlertManager.shared.hasAlertsShown())
      resumeUpdateChecker()
      Thread.sleep(1_000)
      assertEquals(listOf(TEST_RELEASES), requests.toList())
    }
  }

  @Test
  fun aFailedCheckIsRetriedADayLater() {
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    resumeUpdateChecker()
    awaitCondition { requests.isNotEmpty() }
    resumeUpdateChecker()
    Thread.sleep(1_000)
    assertEquals(listOf(TEST_RELEASES), requests.toList())
  }

  @Test
  fun aCheckTimeInTheFutureIsDue() {
    served[TEST_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    appPrefs.appUpdateCheckedAt.set(Clock.System.now() + 1.hours)
    resumeUpdateChecker()
    awaitCondition { requests.isNotEmpty() }
    assertEquals(listOf(TEST_RELEASES), requests.toList())
  }

  @Test
  fun aStartWaitsForTheRestOfTheDay() {
    served[TEST_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    appPrefs.appUpdateCheckedAt.set(Clock.System.now() - 24.hours + 2.seconds)
    resumeUpdateChecker()
    Thread.sleep(500)
    assertEquals(listOf(), requests.toList())
    awaitCondition { requests.isNotEmpty() }
    assertEquals(listOf(TEST_RELEASES), requests.toList())
  }

  @Test
  fun aStartWhileDisabledSchedulesNoCheck() {
    served[TEST_RELEASES] = { releases() }
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.DISABLED)
    appPrefs.appUpdateCheckedAt.set(Clock.System.now() - 24.hours + 1.seconds)
    resumeUpdateChecker()
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    Thread.sleep(2_000)
    assertEquals(listOf(), requests.toList())
  }

  @Test
  fun aSkippedAlphaIsNotOffered() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks)) }
    appPrefs.appSkippedUpdate.set(internalTag)
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    checkForSourceUpdate(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true))
    assertEquals(listOf(TEST_RELEASES), requests.toList())
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun aSkippedStoreVersionIsNotOfferedAgain() {
    served[FDROID_PACKAGE] = { fDroidPackages.decodeToString().replace("\"7.1.10\"", "\"999.1.0\"").toByteArray() }
    platform = object : PlatformInterface {
      override fun androidPlayUpdateVersionCode(): Int = 425
    }
    for (source in listOf(AppSource.PLAY_STORE, AppSource.F_DROID)) {
      sourceCheck(source, apkAssetName(is64Bit = true), AppUpdatesChannel.STABLE) {
        press("Skip this version")
        checkForSourceUpdate(source, apkAssetName(is64Bit = true))
        waitForIdle()
        assertFalse(AlertManager.shared.hasAlertsShown())
      }
    }
  }

  @Test
  fun apkInstallsAreShownTheNotesWithoutThePlayInstructions() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks, body = "Alpha build\n\nGoogle Play, internal app sharing, valid for 60 days: $PLAY_SHARING\nBefore installing, turn on internal app sharing.")) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Alpha build", substring = true).assertExists()
      onAllNodes(hasText("Google Play", substring = true)).assertCountEquals(0)
    }
  }

  @Test
  fun apkInstallsAreShownTheNotesWithWindowsLineEndingsWithoutThePlayInstructions() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks, body = "Alpha build\r\n\r\nGoogle Play, internal app sharing, valid for 60 days: $PLAY_SHARING\r\nBefore installing, turn on internal app sharing.")) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("Alpha build", substring = true).assertExists()
      onAllNodes(hasText("Google Play", substring = true)).assertCountEquals(0)
    }
  }

  @Test
  fun apkInstallsAreShownAChangeThatNamesThePlayInstructions() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = androidApks, body = "Alpha build\n\n- android: Google Play, internal app sharing link in the notes (#8500)")) }
    sourceCheck(AppSource.ALPHA_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.INTERNAL) {
      onNodeWithText("- android: Google Play, internal app sharing link in the notes (#8500)", substring = true).assertExists()
    }
  }

  @Test
  fun releaseApkInstallsAreShownTheWholeNotes() {
    served[APP_RELEASES] = { releases(releaseJson("v999.0.0", assets = androidApks, body = "New release\n\nGoogle Play, internal app sharing is used only for alpha builds.")) }
    sourceCheck(AppSource.RELEASE_APKS, apkAssetName(is64Bit = true), AppUpdatesChannel.STABLE) {
      onNodeWithText("Google Play, internal app sharing is used only for alpha builds.", substring = true).assertExists()
    }
  }

  @Test
  fun updateAlertShowsFiveLinesOfTheNotesWithReadMore() = runComposeUiTest {
    showAlerts()
    showReleaseAlert("Update available: v999.0.0", (1..20).joinToString("\n") { "Change $it" }, "https://github.com/simplex-chat/simplex-chat/releases/tag/v999.0.0", "v999.0.0") {}
    waitForIdle()
    val layouts = mutableListOf<TextLayoutResult>()
    onNode(hasText("Change 20", substring = true), useUnmergedTree = true).fetchSemanticsNode().config[SemanticsActions.GetTextLayoutResult].action!!(layouts)
    assertEquals(5, layouts.single().lineCount)
    assertTrue(layouts.single().hasVisualOverflow)
    onNodeWithText("Read more").assertExists()
  }

  @Test
  fun choosingBetaOnAnAlphaInstallLinksTheBetaReleases() = runComposeUiTest {
    appPrefs.appUpdateChannel.set(AppUpdatesChannel.INTERNAL)
    showAlerts()
    selectUpdateChannel(AppSource.ALPHA_APKS, AppUpdatesChannel.BETA)
    waitForIdle()
    onNodeWithText("Cannot switch to Beta release").assertExists()
    press("Download Beta release")
    assertEquals(listOf("https://github.com/simplex-chat/simplex-chat/releases"), opened.toList())
    assertEquals(AppUpdatesChannel.INTERNAL, appPrefs.appUpdateChannel.get())
  }

  @Test
  fun updateChecksUseTheProxyOfTheNetworkSettings() {
    served[APP_RELEASES] = { releases() }
    val networkProxy = appPrefs.networkProxy.get()
    try {
      appPrefs.networkUseSocksProxy.set(true)
      appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
      for (proxy in listOf(
        NetworkProxy(host = "127.0.0.1"),
        NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password"),
        NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = 1080)
      )) {
        appPrefs.networkProxy.set(proxy)
        checkForUpdate()
      }
      assertEquals(listOf(), requests.toList())
      appPrefs.networkUseSocksProxy.set(false)
      checkForUpdate()
      assertEquals(listOf(APP_RELEASES), requests.toList())
    } finally {
      appPrefs.networkProxy.set(networkProxy)
    }
  }

  @Test
  fun updateChecksAuthenticateToTheProxyAsConfigured() {
    served[APP_RELEASES] = { releases() }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
        appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = socks.port))
        checkForUpdate()
        appPrefs.networkProxy.set(NetworkProxy(host = "127.0.0.1", port = socks.port))
        checkForUpdate()
        checkForUpdate()
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf(APP_RELEASES, APP_RELEASES, APP_RELEASES), requests.toList())
      val (named, isolated, isolatedAgain) = socks.credentials
      assertEquals("user" to "password", named)
      assertTrue(isolated.first.isNotEmpty() && isolated.second.isNotEmpty())
      assertTrue(isolated != isolatedAgain && isolated != named)
    }
  }

  @Test
  fun updateChecksAuthenticateWithEmptyCredentialsAsConfigured() {
    served[APP_RELEASES] = { releases() }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
        for ((username, password) in listOf("" to "", " user " to "", "" to "password")) {
          appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = username, password = password, host = "127.0.0.1", port = socks.port))
          checkForUpdate()
        }
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf(APP_RELEASES, APP_RELEASES, APP_RELEASES), requests.toList())
      assertEquals(listOf("" to "", "user" to "", "" to "password"), socks.credentials.toList())
    }
  }

  @Test
  fun updateChecksAuthenticateToAnIPv6ProxyAsConfigured() {
    served[APP_RELEASES] = { releases() }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy(InetAddress.getByName("::1")).use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
        for (host in listOf("::1", "[::1]", " [::1] ")) {
          appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = host, port = socks.port))
          checkForUpdate()
        }
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf(APP_RELEASES, APP_RELEASES, APP_RELEASES), requests.toList())
      assertEquals(listOf("user" to "password", "user" to "password", "user" to "password"), socks.credentials.toList())
    }
  }

  @Test
  fun linkPreviewsSendTheProxyCredentialsOnlyToTheProxy() {
    val authorizations = CopyOnWriteArrayList<String>()
    server.createContext("/login") { exchange ->
      authorizations += exchange.requestHeaders.getFirst("Authorization") ?: ""
      exchange.responseHeaders.add("WWW-Authenticate", "Basic realm=\"login\"")
      exchange.sendResponseHeaders(401, -1)
      exchange.close()
    }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = socks.port))
        assertNull(runBlocking { getLinkPreview("$serverUrl/login") })
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf("user" to "password"), socks.credentials.toList())
      assertEquals(listOf(""), authorizations.toList())
    }
  }

  @Test
  fun uiUpdateDownloadsUseTheProxyOfTheNetworkSettings() {
    val zip = uiZip(bundle(nextCode, installedBase))
    serveUiUpdate(zip)
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = socks.port))
        updateCheck(AppUpdatesChannel.INTERNAL) {
          press(uiDownloadButton(zip.size.toLong()))
          awaitText("Reload now")
        }
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf(TEST_RELEASES, "/${uiZipName(installedBase)}"), requests.toList())
      assertEquals(listOf("user" to "password", "user" to "password"), socks.credentials.toList())
    }
  }

  @Test
  fun installerDownloadsUseTheProxyOfTheNetworkSettings() {
    served[TEST_RELEASES] = { releases(releaseJson(internalTag)) }
    for ((name, _) in packages) served["/$name"] = { byteArrayOf(1) }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = socks.port))
        updateCheck(AppUpdatesChannel.INTERNAL) {
          onAllNodes(hasText("Download ", substring = true)).onFirst().performClick()
          awaitText("App update is downloaded")
        }
      } finally {
        appPrefs.networkProxy.set(networkProxy)
        for ((name, _) in packages) tmpDir.resolve(name).delete()
      }
      assertEquals(TEST_RELEASES, requests.first())
      assertEquals(2, requests.size)
      assertEquals(listOf("user" to "password", "user" to "password"), socks.credentials.toList())
    }
  }

  @Test
  fun aCheckWaitingWhileTheProxySettingsChangeSendsNothing() {
    served[APP_RELEASES] = { releases() }
    val networkProxy = appPrefs.networkProxy.get()
    FakeSocksProxy().use { socks ->
      try {
        appPrefs.networkUseSocksProxy.set(true)
        appPrefs.appUpdateChannel.set(AppUpdatesChannel.STABLE)
        appPrefs.networkProxy.set(NetworkProxy(auth = NetworkProxyAuth.USERNAME, username = "user", password = "password", host = "127.0.0.1", port = socks.port))
        runBlocking { proxyAuthenticatorMutex.lock() }
        val check = try {
          thread { checkForUpdate() }.also { check ->
            awaitCondition { check.state == Thread.State.TIMED_WAITING || check.state == Thread.State.WAITING }
            appPrefs.networkUseSocksProxy.set(false)
          }
        } finally {
          proxyAuthenticatorMutex.unlock()
        }
        check.join()
      } finally {
        appPrefs.networkProxy.set(networkProxy)
      }
      assertEquals(listOf(), requests.toList())
      assertEquals(listOf(), socks.credentials.toList())
    }
  }

  @Test
  fun anotherKindOfBuildIsRefusedWithItsLink() {
    val refused = AppSource.entries.flatMap { source -> AppUpdatesChannel.entries.filter(source::needsReinstall).map { source to it } }.toSet()
    assertEquals(
      setOf(
        AppSource.ALPHA_APKS to AppUpdatesChannel.STABLE,
        AppSource.ALPHA_APKS to AppUpdatesChannel.BETA,
        AppSource.ALPHA_PLAY to AppUpdatesChannel.STABLE,
        AppSource.ALPHA_PLAY to AppUpdatesChannel.BETA,
        AppSource.RELEASE_APKS to AppUpdatesChannel.INTERNAL,
        AppSource.PLAY_STORE to AppUpdatesChannel.INTERNAL,
        AppSource.F_DROID to AppUpdatesChannel.INTERNAL
      ),
      refused
    )
    for ((channel, link) in listOf(AppUpdatesChannel.INTERNAL to "https://github.com/simplex-chat/simplex-chat-test/releases/latest", AppUpdatesChannel.STABLE to "https://simplex.chat/downloads/")) {
      runComposeUiTest {
        opened.clear()
        showAlerts()
        showReinstallAlert(channel)
        waitForIdle()
        onNodeWithText("Cannot switch to ${channel.text} release").assertExists()
        onNodeWithText("3. Install ${channel.text} release", substring = true).assertExists()
        press("Download ${channel.text} release")
        assertEquals(listOf(link), opened.toList())
        assertFalse(AlertManager.shared.hasAlertsShown())
      }
    }
  }

  private fun updateCheck(channel: AppUpdatesChannel, test: ComposeUiTest.() -> Unit) = runComposeUiTest {
    appPrefs.appUpdateChannel.set(channel)
    setContent { AlertManager.shared.showInView() }
    checkForUpdate()
    waitForIdle()
    test()
  }

  private fun sourceCheck(source: AppSource, apk: String, channel: AppUpdatesChannel, test: ComposeUiTest.() -> Unit) = runComposeUiTest {
    appPrefs.appUpdateChannel.set(channel)
    showAlerts()
    checkForSourceUpdate(source, apk)
    waitForIdle()
    test()
  }

  private fun ComposeUiTest.showAlerts() = setContent {
    val uriHandler = object : UriHandler {
      override fun openUri(uri: String) {
        opened += uri
      }
    }
    CompositionLocalProvider(LocalUriHandler provides uriHandler) { AlertManager.shared.showInView() }
  }

  private fun apkButton(name: String) = "Download $name (${formatBytes(androidApks.toMap().getValue(name))})"

  private fun awaitCondition(condition: () -> Boolean) {
    val deadline = System.currentTimeMillis() + 5_000
    while (!condition()) {
      assertTrue(System.currentTimeMillis() < deadline, "the condition is not met within 5 seconds")
      Thread.sleep(50)
    }
  }

  private fun disallowInternalBuilds(channel: AppUpdatesChannel) = runComposeUiTest {
    appPrefs.developerTools.set(true)
    appPrefs.allowInternalBuilds.set(true)
    appPrefs.appUpdateChannel.set(channel)
    showSettings { DeveloperView { _, _, block -> block() } }
    switchBeside("Allow alpha builds").performClick()
    waitForIdle()
    assertFalse(appPrefs.allowInternalBuilds.get())
  }

  private fun releaseJson(tag: String, preRelease: Boolean = false, assets: List<Pair<String, Long>> = packages, body: String = "") = buildJsonObject {
    put("tag_name", tag)
    put("html_url", "https://github.com/simplex-chat/simplex-chat/releases/tag/$tag")
    put("name", tag)
    put("draft", false)
    put("prerelease", preRelease)
    put("body", body)
    put("published_at", "2026-11-28T00:00:00Z")
    putJsonArray("assets") {
      for ((name, size) in assets) addJsonObject {
        put("browser_download_url", "$serverUrl/$name")
        put("name", name)
        put("size", size)
      }
    }
  }

  private fun releases(vararg release: JsonObject): ByteArray = JsonArray(release.toList()).toString().toByteArray()

  private fun uiZipName(base: String) = "simplex-desktop-ui-$base.zip"

  private fun uiZip(files: Map<String, ByteArray>): ByteArray = bundleZip(testRoot, files).readBytes()

  private fun runningUiUpdate(code: Int, state: UiUpdateState): File =
    bundleDir(code, root = uiUpdatesDir).also { dir ->
      setUiUpdateState(dir, state)
      System.setProperty(RUNNING_UI_UPDATE, dir.path)
    }

  private fun serveUiUpdate(zip: ByteArray, name: String = uiZipName(installedBase), size: Long = zip.size.toLong()) {
    served["/$name"] = { zip }
    served[TEST_RELEASES] = { releases(releaseJson(internalTag, assets = packages + (name to size))) }
  }

  private fun ComposeUiTest.assertReloadOffered() {
    onNodeWithText("Reload now").assertExists()
    onNodeWithText("Reload the app's interface to use it.").assertExists()
    onAllNodesWithText("Update available: $internalTag").assertCountEquals(0)
  }

  private fun ComposeUiTest.assertPackageOffered() {
    onNodeWithText("Update available: $internalTag").assertExists()
    onAllNodes(hasText("Download UI update", substring = true)).assertCountEquals(0)
    onAllNodesWithText("Reload now").assertCountEquals(0)
    assertEquals(listOf(), uiUpdatesDir.list().orEmpty().toList())
  }

  private fun ComposeUiTest.assertUiDownloadRefused(size: Long) {
    press(uiDownloadButton(size))
    awaitText("Update available: $internalTag")
    assertPackageOffered()
  }

  private fun uiDownloadButton(size: Long) = "Download UI update (${formatBytes(size)})"

  private fun ComposeUiTest.awaitText(text: String) =
    waitUntil(timeoutMillis = 5_000) { onAllNodesWithText(text).fetchSemanticsNodes().isNotEmpty() }

  private fun ComposeUiTest.showSettings(content: @Composable () -> Unit) = setContent {
    SimpleXTheme {
      AppBarHandler.appBarMaxHeightPx = with(LocalDensity.current) { AppBarHeight.roundToPx() }
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler(), content = content)
    }
  }

  private fun ComposeUiTest.press(text: String) {
    onNodeWithText(text).performClick()
    waitForIdle()
  }

  private fun ComposeUiTest.switchBeside(text: String): SemanticsNodeInteraction {
    onNodeWithText(text).performScrollTo()
    val row = onNodeWithText(text).fetchSemanticsNode().boundsInRoot
    return onAllNodes(isToggleable())
      .filter(SemanticsMatcher("a switch beside $text") { it.boundsInRoot.center.y in row.top..row.bottom })
      .assertCountEquals(1)
      .onFirst()
  }

  private fun restoreProperty(name: String, value: String?) {
    if (value == null) System.clearProperty(name) else System.setProperty(name, value)
  }
}

private class FakeSocksProxy(address: InetAddress = InetAddress.getLoopbackAddress()) : Closeable {
  private val server = ServerSocket(0, 50, address)
  val port: Int = server.localPort
  val credentials = CopyOnWriteArrayList<Pair<String, String>>()

  init {
    thread(isDaemon = true) {
      while (!server.isClosed) {
        val client = try { server.accept() } catch (e: IOException) { break }
        thread(isDaemon = true) { runCatching { client.use(::relay) } }
      }
    }
  }

  private fun relay(client: Socket) {
    val input = DataInputStream(client.getInputStream())
    val output = client.getOutputStream()
    input.readUnsignedByte()
    val methods = ByteArray(input.readUnsignedByte()).also(input::readFully)
    if (2.toByte() !in methods) {
      output.write(byteArrayOf(5, 0xFF.toByte()))
      return
    }
    output.write(byteArrayOf(5, 2))
    input.readUnsignedByte()
    val username = String(ByteArray(input.readUnsignedByte()).also(input::readFully))
    val password = String(ByteArray(input.readUnsignedByte()).also(input::readFully))
    credentials += username to password
    output.write(byteArrayOf(1, 0))
    input.readFully(ByteArray(3))
    val host = when (input.readUnsignedByte()) {
      1 -> InetAddress.getByAddress(ByteArray(4).also(input::readFully)).hostAddress
      3 -> String(ByteArray(input.readUnsignedByte()).also(input::readFully))
      else -> InetAddress.getByAddress(ByteArray(16).also(input::readFully)).hostAddress
    }
    Socket(host, input.readUnsignedShort()).use { target ->
      output.write(byteArrayOf(5, 0, 0, 1, 0, 0, 0, 0, 0, 0))
      thread(isDaemon = true) { runCatching { client.getInputStream().copyTo(target.getOutputStream()) } }
      runCatching { target.getInputStream().copyTo(output) }
    }
  }

  override fun close() = server.close()
}
