package chat.simplex.app

import chat.simplex.common.platform.rejectWebFonts
import org.jetbrains.skia.FontMgr
import org.jetbrains.skia.paragraph.FontCollection
import org.jetbrains.skia.paragraph.ParagraphBuilder
import org.jetbrains.skia.paragraph.ParagraphStyle
import org.jetbrains.skia.paragraph.TextStyle
import org.junit.Assume.assumeNoException
import org.junit.Assume.assumeTrue
import java.io.File
import java.io.IOException
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import kotlin.test.Test
import kotlin.test.assertEquals
import kotlin.test.assertFalse
import kotlin.test.assertTrue

private const val LAYOUT_WAIT_SECONDS = 60L
private const val HANG_WAIT_SECONDS = 10L
private const val INTER_FONT = "src/commonMain/moko-resources/fonts/Inter-Regular.ttf"
private const val DELETE_WOFF_FAMILY =
  """<match target="scan"><test name="file" compare="contains"><string>.woff</string></test><edit name="family" mode="delete_all"/></match>"""

private const val SNOWMAN_BDF = """STARTFONT 2.1
FONT -misc-snowman-medium-r-normal--8-80-75-75-c-80-iso10646-1
SIZE 8 75 75
FONTBOUNDINGBOX 8 8 0 0
STARTPROPERTIES 5
FAMILY_NAME "Snowman"
FONT_ASCENT 8
FONT_DESCENT 0
CHARSET_REGISTRY "ISO10646"
CHARSET_ENCODING "1"
ENDPROPERTIES
CHARS 1
STARTCHAR snowman
ENCODING 9731
SWIDTH 1000 0
DWIDTH 8 0
BBX 8 8 0 0
BITMAP
3C
42
3C
42
81
81
42
3C
ENDCHAR
ENDFONT
"""

class FallbackFontTest {
  @Test
  fun textIsLaidOutWhenTheOnlyFallbackFontIsBitmap() = withTempDir { dir ->
    Files.createDirectory(dir.resolve("fonts"))
    Files.writeString(dir.resolve("fonts/snowman.bdf"), SNOWMAN_BDF)
    cacheFonts(dir)
    assertLaysOut(dir, LayOutSnowman::class.java)
  }

  @Test
  fun textIsLaidOutWhenAWebFontHasNoFamily() = withTempDir { dir ->
    cacheWebFontWithoutFamily(dir)
    assertLaysOut(dir, LayOutWithoutWebFonts::class.java, dir.toString())
  }

  @Test
  fun layoutHangsWhenAWebFontWithoutFamilyIsLoaded() = withTempDir { dir ->
    cacheWebFontWithoutFamily(dir)
    val layout = startLayOut(dir, LayOutSnowman::class.java)
    val finished = layout.waitFor(HANG_WAIT_SECONDS, TimeUnit.SECONDS)
    layout.destroyForcibly().waitFor()
    assertFalse(finished, "Skia lays out text with a font without a family, so rejectWebFonts can be removed\n" + Files.readString(dir.resolve("output.log")))
  }

  private fun cacheWebFontWithoutFamily(dir: Path) {
    Files.createDirectory(dir.resolve("fonts"))
    Files.copy(Path.of(INTER_FONT), dir.resolve("fonts/inter.ttf"))
    Files.copy(Path.of(INTER_FONT), dir.resolve("fonts/inter.woff"))
    cacheFonts(dir, DELETE_WOFF_FAMILY)
  }

  private fun cacheFonts(dir: Path, rules: String = "") {
    assumeTrue("fontconfig selects fallback fonts only on Linux", System.getProperty("os.name") == "Linux")
    Files.writeString(dir.resolve("fonts.conf"), "<fontconfig><dir>$dir/fonts</dir><cachedir>$dir/cache</cachedir>$rules</fontconfig>")
    val fcCache = try {
      startWithFonts(dir, "fc-cache").waitFor()
    } catch (e: IOException) {
      assumeNoException("fc-cache is not installed", e)
      return
    }
    assumeTrue("fc-cache indexes the fonts, as it does for installed fonts", fcCache == 0)
  }

  private fun assertLaysOut(dir: Path, main: Class<*>, vararg args: String) {
    val layout = startLayOut(dir, main, *args)
    val finished = layout.waitFor(LAYOUT_WAIT_SECONDS, TimeUnit.SECONDS)
    if (!finished) layout.destroyForcibly()
    assertTrue(finished, "layout must end within $LAYOUT_WAIT_SECONDS s")
    assertEquals(0, layout.exitValue(), Files.readString(dir.resolve("output.log")))
  }

  private fun startLayOut(dir: Path, main: Class<*>, vararg args: String): Process {
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString()
    return startWithFonts(dir, java, "-cp", System.getProperty("java.class.path"), main.name, *args)
  }

  private fun startWithFonts(dir: Path, vararg command: String): Process =
    ProcessBuilder(*command)
      .directory(dir.toFile())
      .redirectErrorStream(true)
      .redirectOutput(dir.resolve("output.log").toFile())
      .apply {
        environment().remove("FONTCONFIG_FILE")
        environment()["FONTCONFIG_PATH"] = dir.toString()
      }
      .start()
}

object LayOutSnowman {
  @JvmStatic
  fun main(args: Array<String>) {
    val fonts = FontCollection().setDefaultFontManager(FontMgr.default)
    ParagraphBuilder(ParagraphStyle(), fonts).pushStyle(TextStyle()).addText("☃").build().layout(100f)
  }
}

object LayOutWithoutWebFonts {
  @JvmStatic
  fun main(args: Array<String>) {
    rejectWebFonts(File(args[0]))
    LayOutSnowman.main(args)
  }
}
