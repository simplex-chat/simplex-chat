package chat.simplex.app

import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.preferencesDir
import java.io.File
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

class ThemeStartupTest {
  @Test
  fun emptyThemesFileDoesNotReenterPreferencesInitialization() = checkStartup("")

  @Test
  fun malformedThemesFileDoesNotReenterPreferencesInitialization() = checkStartup("themes: [")

  private fun checkStartup(yaml: String) = withTempDir { dir ->
    // appPrefs is lazy and may already have been initialized by another test.
    val output = dir.resolve("output.log")
    val process = ProcessBuilder(
      Path.of(System.getProperty("java.home"), "bin", "java").toString(),
      "-Djava.awt.headless=true", "-Xmx256m", "-cp", System.getProperty("java.class.path"),
      ThemeStartupCheck::class.java.name, dir.toString(), yaml
    ).directory(dir.toFile()).redirectErrorStream(true).redirectOutput(output.toFile()).apply {
      environment()["XDG_CONFIG_HOME"] = dir.resolve("config").toString()
      environment()["XDG_DATA_HOME"] = dir.resolve("data").toString()
      environment()["AppData"] = dir.resolve("appdata").toString()
    }.start()
    if (!process.waitFor(30, TimeUnit.SECONDS)) {
      process.destroyForcibly().waitFor()
      error("Timed out loading preferences with an invalid themes file")
    }
    val log = Files.newBufferedReader(output).use { it.lineSequence().take(30).joinToString("\n") }
    assertEquals(0, process.exitValue(), log)
    val loggedError = Files.newBufferedReader(output).use { reader ->
      reader.lineSequence().any { it.startsWith("E: ") && "themes file" in it }
    }
    assertTrue(loggedError, log)
  }
}

object ThemeStartupCheck {
  @JvmStatic
  fun main(args: Array<String>) {
    check(preferencesDir.canonicalFile.toPath().startsWith(File(args[0]).canonicalFile.toPath()))
    preferencesDir.mkdirs()
    File(preferencesDir, "themes.yaml").writeText(args[1])
    check(appPrefs.themeOverrides.get().isEmpty())
  }
}
