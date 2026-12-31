package chat.simplex.app

import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.preferencesDir
import java.io.File
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import kotlin.test.Test
import kotlin.test.assertContains
import kotlin.test.assertEquals

class ThemeStartupTest {
  @Test
  fun emptyThemesFileDoesNotReenterPreferencesInitialization() = withTempDir { dir ->
    // appPrefs is lazy and may already have been initialized by another test.
    val output = dir.resolve("output.log")
    val process = ProcessBuilder(
      Path.of(System.getProperty("java.home"), "bin", "java").toString(),
      "-Djava.awt.headless=true", "-Xmx256m", "-cp", System.getProperty("java.class.path"),
      ThemeStartupCheck::class.java.name, dir.toString()
    ).directory(dir.toFile()).redirectErrorStream(true).redirectOutput(output.toFile()).apply {
      environment()["XDG_CONFIG_HOME"] = dir.resolve("config").toString()
      environment()["XDG_DATA_HOME"] = dir.resolve("data").toString()
      environment()["AppData"] = dir.resolve("appdata").toString()
    }.start()
    if (!process.waitFor(30, TimeUnit.SECONDS)) {
      process.destroyForcibly().waitFor()
      error("Timed out loading preferences with an empty themes file")
    }
    val log = Files.newBufferedReader(output).use { it.lineSequence().take(30).joinToString("\n") }
    assertEquals(0, process.exitValue(), log)
    assertContains(log, "Error while reading themes file")
  }
}

object ThemeStartupCheck {
  @JvmStatic
  fun main(args: Array<String>) {
    check(preferencesDir.canonicalFile.toPath().startsWith(File(args.single()).canonicalFile.toPath()))
    preferencesDir.mkdirs()
    check(File(preferencesDir, "themes.yaml").createNewFile())
    check(appPrefs.themeOverrides.get().isEmpty())
  }
}
