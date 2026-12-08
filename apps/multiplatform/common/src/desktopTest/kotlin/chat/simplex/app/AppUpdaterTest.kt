package chat.simplex.app

import chat.simplex.common.views.helpers.macAppBundlePath
import java.nio.file.Files
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertNull

class AppUpdaterTest {
  @Test
  fun findsTheAppBundleContainingTheJpackageExecutable() {
    val root = Files.createTempDirectory("simplex-app-updater")
    try {
      val bundle = root.resolve("External Drive/Messaging/SimpleX.app")
      val executable = bundle.resolve("Contents/MacOS/SimpleX")
      Files.createDirectories(executable.parent)
      Files.createFile(executable)

      assertEquals(bundle.toFile(), macAppBundlePath(executable.toString()))
    } finally {
      root.toFile().deleteRecursively()
    }
  }

  @Test
  fun acceptsTheBundlePathItself() {
    val root = Files.createTempDirectory("simplex-app-updater")
    try {
      val bundle = root.resolve("SimpleX.app")
      Files.createDirectories(bundle)

      assertEquals(bundle.toFile(), macAppBundlePath(bundle.toString()))
    } finally {
      root.toFile().deleteRecursively()
    }
  }

  @Test
  fun returnsNullWhenTheJpackagePathIsNotInsideAnAppBundle() {
    val root = Files.createTempDirectory("simplex-app-updater")
    try {
      val executable = root.resolve("bin/SimpleX")
      Files.createDirectories(executable.parent)
      Files.createFile(executable)

      assertNull(macAppBundlePath(executable.toString()))
      assertNull(macAppBundlePath(null))
      assertNull(macAppBundlePath(""))
    } finally {
      root.toFile().deleteRecursively()
    }
  }
}
