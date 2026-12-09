package chat.simplex.app

import androidx.compose.ui.graphics.toAwtImage
import chat.simplex.common.model.CIFile
import chat.simplex.common.model.CIFileStatus
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.model.FileProtocol
import chat.simplex.common.platform.PREVIEW_PICTURE_SIZE
import chat.simplex.common.platform.PictureResult
import chat.simplex.common.platform.appFilesDir
import chat.simplex.common.platform.dataDir
import chat.simplex.common.platform.ntfManager
import chat.simplex.common.platform.preferencesDir
import chat.simplex.common.views.database.deleteChatDatabaseFilesAndState
import chat.simplex.common.views.helpers.clearImageCaches
import chat.simplex.common.views.helpers.getLoadedImage
import kotlinx.coroutines.runBlocking
import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.io.File
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import javax.imageio.ImageIO
import kotlin.system.exitProcess
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertTrue

private const val CHECK_WAIT_SECONDS = 60L

class ImageCacheTest {
  @Test
  fun testClearImageCachesDropsLoadedImages() = runCheck("clear")

  @Test
  fun testDeletingTheDatabaseDropsLoadedImages() = runCheck("delete")

  private fun runCheck(step: String) = withTempDir { dir ->
    Files.createDirectory(dir.resolve("tmp"))
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString()
    val process = ProcessBuilder(
      java, "-Djava.awt.headless=true", "-Djava.io.tmpdir=${dir.resolve("tmp")}",
      "-cp", System.getProperty("java.class.path"), ImageCacheCheck::class.java.name, dir.toString(), step
    )
      .directory(File(System.getProperty("user.dir")))
      .redirectErrorStream(true)
      .redirectOutput(dir.resolve("output.log").toFile())
      .apply {
        environment()["XDG_DATA_HOME"] = dir.resolve("data").toString()
        environment()["XDG_CONFIG_HOME"] = dir.resolve("config").toString()
        environment()["AppData"] = dir.resolve("appdata").toString()
      }
      .start()
    val finished = process.waitFor(CHECK_WAIT_SECONDS, TimeUnit.SECONDS)
    if (!finished) process.destroyForcibly()
    assertTrue(finished, "the check must end within $CHECK_WAIT_SECONDS s")
    assertEquals(0, process.exitValue(), Files.readString(dir.resolve("output.log")))
  }
}

object ImageCacheCheck {
  @JvmStatic
  fun main(args: Array<String>) {
    try {
      checkCache(File(args[0]).canonicalFile, args[1])
    } catch (e: Throwable) {
      e.printStackTrace()
      exitProcess(1)
    }
    exitProcess(0)
  }

  private fun checkCache(root: File, step: String) {
    for (dir in listOf(dataDir, preferencesDir, File(System.getProperty("java.io.tmpdir")))) {
      check(dir.canonicalFile.startsWith(root)) { "$dir is outside $root" }
    }
    ntfManager = recordingNtfManager {}
    FakeCoreImages().install()
    val name = "image.png"
    val image = File(appFilesDir, name).also { it.parentFile.mkdirs() }
    val first = png(Color.RED)
    val second = png(Color.BLUE)
    check(first.size == second.size) { "the images have one length" }
    val file = CIFile(fileId = 1, fileName = name, fileSize = 1, fileSource = CryptoFile(name, null), fileStatus = CIFileStatus.RcvComplete, fileProtocol = FileProtocol.XFTP)
    fun loaded(): Int? = (runBlocking { getLoadedImage(file, PREVIEW_PICTURE_SIZE) } as? PictureResult.Opened)?.value?.decoded?.bitmap?.toAwtImage()?.getRGB(0, 0)
    image.writeBytes(first)
    val modified = image.lastModified()
    fun rewrite() {
      image.also { it.parentFile.mkdirs() }.writeBytes(second)
      check(image.setLastModified(modified)) { "the file keeps its time" }
    }
    check(loaded() == Color.RED.rgb) { "the first image is loaded" }
    rewrite()
    check(loaded() == Color.RED.rgb) { "the first image is cached" }
    when (step) {
      "clear" -> clearImageCaches()
      "delete" -> {
        deleteChatDatabaseFilesAndState()
        rewrite()
      }
    }
    check(loaded() == Color.BLUE.rgb) { "the cache is emptied" }
  }

  private fun png(color: Color): ByteArray {
    val image = BufferedImage(2, 2, BufferedImage.TYPE_INT_RGB)
    image.createGraphics().apply {
      this.color = color
      fillRect(0, 0, 2, 2)
      dispose()
    }
    return ByteArrayOutputStream().also { ImageIO.write(image, "png", it) }.toByteArray()
  }
}
