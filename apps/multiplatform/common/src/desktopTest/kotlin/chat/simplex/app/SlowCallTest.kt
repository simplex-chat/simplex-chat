package chat.simplex.app

import androidx.compose.ui.semantics.SemanticsProperties
import androidx.compose.ui.test.ExperimentalTestApi
import androidx.compose.ui.test.SemanticsMatcher
import androidx.compose.ui.test.runComposeUiTest
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.views.helpers.AlertManager
import chat.simplex.common.views.helpers.withLongRunningApi
import kotlinx.coroutines.delay
import kotlinx.coroutines.runBlocking
import java.io.ByteArrayOutputStream
import java.io.PrintStream
import kotlin.test.*

@OptIn(ExperimentalTestApi::class)
class SlowCallTest {
  private val developerTools = appPrefs.developerTools.get()
  private val showSlowApiCalls = appPrefs.showSlowApiCalls.get()
  private val out = System.out
  private val printed = ByteArrayOutputStream()

  @BeforeTest
  fun setUp() {
    System.setOut(PrintStream(printed, true))
    appPrefs.showSlowApiCalls.set(true)
    AlertManager.shared.hideAllAlerts()
  }

  @AfterTest
  fun tearDown() {
    System.setOut(out)
    appPrefs.developerTools.set(developerTools)
    appPrefs.showSlowApiCalls.set(showSlowApiCalls)
    AlertManager.shared.hideAllAlerts()
  }

  @Test
  fun slowCallIsLoggedWithItsDurationWithoutDeveloperTools() {
    appPrefs.developerTools.set(false)
    runBlocking { withLongRunningApi(slow = 0) { delay(10) }.join() }
    assertTrue(printed.toString().lines().any { it.startsWith("E: Possible problem with execution of the thread, took ") && it.endsWith("s:") })
    assertFalse(printed.toString().contains("UtilsKt.withLongRunningApi"))
    assertFalse(AlertManager.shared.hasAlertsShown())
  }

  @Test
  fun slowCallAlertShowsTheCallSiteWithDeveloperTools() = runComposeUiTest {
    appPrefs.developerTools.set(true)
    setContent { AlertManager.shared.showInView() }
    val job = withLongRunningApi(slow = 0) { delay(10) }
    waitUntil(timeoutMillis = 5_000) { job.isCompleted }
    val callSite = "slowCallAlertShowsTheCallSiteWithDeveloperTools"
    waitUntil(timeoutMillis = 5_000) {
      onAllNodes(SemanticsMatcher.keyIsDefined(SemanticsProperties.Text), useUnmergedTree = true)
        .fetchSemanticsNodes()
        .any { node -> node.config[SemanticsProperties.Text].any { it.text.contains(callSite) } }
    }
    assertTrue(printed.toString().contains(callSite))
  }
}
