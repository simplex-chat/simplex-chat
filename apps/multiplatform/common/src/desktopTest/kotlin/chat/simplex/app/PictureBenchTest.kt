package chat.simplex.app

import androidx.compose.ui.graphics.ImageBitmap
import androidx.compose.ui.graphics.toComposeImageBitmap
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.IntSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.platform.*
import chat.simplex.common.simplexWindowState
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.jsonObject
import kotlinx.serialization.json.jsonPrimitive
import org.jetbrains.skia.Bitmap
import org.jetbrains.skia.Codec
import org.jetbrains.skia.ColorAlphaType
import org.jetbrains.skia.Data
import org.junit.Assume.assumeTrue
import java.awt.Color
import java.awt.GradientPaint
import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.io.File
import java.nio.file.Path
import java.util.Base64
import java.util.concurrent.TimeUnit
import javax.imageio.ImageIO
import kotlin.random.Random
import kotlin.system.exitProcess
import kotlin.test.Test

class PictureBenchTest {
  @Test
  fun benchPictures() {
    val libs = System.getenv("PICTURE_SANDBOX_LIBS")
    val report = System.getenv("PICTURE_BENCH")?.takeIf { it.isNotEmpty() }
    assumeTrue("PICTURE_SANDBOX_LIBS and PICTURE_BENCH are not set", libs != null && report != null)
    PictureSandboxTest().loadCore()
    withTempDir { dir ->
      val pictures = benchPictures(dir)
      val gif = File(dir.toFile(), "animation.gif").apply { writeBytes(benchGif()) }.path
      val preview = previewUri(pictures[1])
      val lines = mutableListOf("### Pictures shown on desktop: master's ImageIO decode against the core", "")
      lines += "| Picture | Shown as | Master, ms | Core, ms | Master's size | Core's size |"
      lines += "|---|---|---|---|---|---|"
      for (row in displayRows(pictures)) lines += row
      lines += ""
      lines += "Peak RSS of a process that shows every picture above once, as the chat, the full screen and the previews do:"
      lines += ""
      lines += "| Decoder | Peak RSS, MB |"
      lines += "|---|---|"
      for (variant in listOf("master", "core")) lines += "| $variant | ${child(dir, "display", variant)} |"
      lines += ""
      lines += "### A preview decoded, as base64ToBitmap decodes it in composition, while the core's host threads are busy"
      lines += ""
      lines += "| Load | Median, ms | 95th percentile, ms | Max, ms |"
      lines += "|---|---|---|---|"
      lines += "| none | ${previewWaits(preview, 0, null)} |"
      lines += "| 4 threads opening the 4032 x 3024 photo at full size | ${previewWaits(preview, 4) { coreDecode(pictures[0].file.path, sourceBox) }} |"
      lines += "| 4 threads opening test.jpg in the chat | ${previewWaits(preview, 4) { coreDecode(pictures[1].file.path, coverBox(1000, IntSize(2, 1))) }} |"
      lines += "| 5 threads playing animations without delay | ${previewWaits(preview, 5) { playedFrames(gif) }} |"
      lines += ""
      lines += "### Memory of animations shown at once: $BENCH_ANIMATION_WIDTH x $BENCH_ANIMATION_HEIGHT, $BENCH_ANIMATION_FRAMES frames, ${File(gif).length() / 1024} KB, played for $BENCH_SECONDS s"
      lines += ""
      lines += "| Animations | Master's Skia player, MB | Core's player, MB |"
      lines += "|---|---|---|"
      for (count in listOf(10, 20, 40)) lines += "| $count | ${child(dir, "animations-$count", "master")} | ${child(dir, "animations-$count", "core")} |"
      File(report!!).writeText(lines.joinToString("\n", postfix = "\n"))
      println(lines.joinToString("\n"))
    }
  }

  private fun child(dir: Path, case: String, variant: String): String {
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString()
    val output = dir.resolve("$case-$variant.log").toFile()
    val process = ProcessBuilder(java, "-Djava.awt.headless=true", "-cp", System.getProperty("java.class.path"), PictureBenchCheck::class.java.name, dir.toString(), case, variant)
      .redirectErrorStream(true)
      .redirectOutput(output)
      .start()
    if (!process.waitFor(180, TimeUnit.SECONDS)) process.destroyForcibly()
    return output.readLines().lastOrNull { it.startsWith("RSS ") }?.removePrefix("RSS ") ?: "failed: ${output.readText().takeLast(2000)}"
  }
}

class BenchPicture(val name: String, val file: File, val landscape: Boolean)

fun benchPictures(dir: Path): List<BenchPicture> {
  fun written(name: String, image: BufferedImage, format: String) =
    File(dir.toFile(), name).also { if (!it.exists()) ImageIO.write(image, format, it) }
  fun photo(width: Int, height: Int): BufferedImage {
    val random = Random(1)
    return BufferedImage(width, height, BufferedImage.TYPE_INT_RGB).apply {
      createGraphics().apply {
        paint = GradientPaint(0f, 0f, Color(40, 90, 160), width.toFloat(), height.toFloat(), Color(230, 180, 90))
        fillRect(0, 0, width, height)
        repeat(400) {
          color = Color(random.nextInt(256), random.nextInt(256), random.nextInt(256))
          fillOval(random.nextInt(width), random.nextInt(height), random.nextInt(40, 400), random.nextInt(40, 400))
        }
        dispose()
      }
    }
  }
  fun screenshot(width: Int, height: Int) = BufferedImage(width, height, BufferedImage.TYPE_INT_RGB).apply {
    createGraphics().apply {
      color = Color.WHITE
      fillRect(0, 0, width, height)
      color = Color.DARK_GRAY
      for (y in 40 until height step 48) for (x in 30 until width - 200 step 37) fillRect(x, y, 24, 18)
      dispose()
    }
  }
  val fixtures = File("../../../tests/fixtures")
  return listOf(
    BenchPicture("photo 4032 x 3024 JPEG", written("photo.jpg", photo(4032, 3024), "jpg"), true),
    BenchPicture("test.jpg 1280 x 720 JPEG", fixtures.resolve("test.jpg"), true),
    BenchPicture("screenshot 1179 x 2556 PNG", written("screenshot.png", screenshot(1179, 2556), "png"), false),
    BenchPicture("logo-large-rgba.png 1630 x 466 PNG", fixtures.resolve("logo-large-rgba.png"), true),
  )
}

fun previewUri(picture: BenchPicture): String =
  Json.parseToJsonElement(chatPrepareImage(picture.file.path, -1, """{"picked":true,"square":false,"previewMaxSize":14000}"""))
    .jsonObject.getValue("preview").jsonPrimitive.content

fun masterDecode(data: ByteArray, maxDimension: Int): BufferedImage {
  val stream = ImageIO.createImageInputStream(ByteArrayInputStream(data))
  stream.use {
    val reader = ImageIO.getImageReaders(it).next()
    try {
      reader.input = it
      val width = reader.getWidth(0)
      val height = reader.getHeight(0)
      var sampleSize = 1
      if (height > maxDimension || width > maxDimension) {
        while (height / 2 / sampleSize >= maxDimension && width / 2 / sampleSize >= maxDimension) sampleSize *= 2
      }
      while ((width / sampleSize) * (height / sampleSize) > MAX_PICTURE_SIDE * MAX_PICTURE_SIDE) sampleSize *= 2
      val param = reader.defaultReadParam.apply { if (sampleSize > 1) setSourceSubsampling(sampleSize, sampleSize, 0, 0) }
      return reader.read(0, param)
    } finally {
      reader.dispose()
    }
  }
}

private fun masterPreview(preview: String): ImageBitmap =
  ImageIO.read(ByteArrayInputStream(Base64.getDecoder().decode(preview.substringAfter(";base64,")))).toComposeImageBitmap()

private fun timed(action: () -> ImageBitmap): Pair<Double, ImageBitmap> {
  repeat(2) { action() }
  var result = action()
  val times = List(7) {
    val start = System.nanoTime()
    result = action()
    (System.nanoTime() - start) / 1e6
  }
  return times.sorted()[times.size / 2] to result
}

private fun displayRows(pictures: List<BenchPicture>): List<String> = pictures.flatMap { picture ->
  val bytes = picture.file.readBytes()
  val preview = previewUri(picture)
  val shown = if (picture.landscape) IntSize(2, 1) else IntSize(1, 2)
  listOf(
    Triple("chat", { masterDecode(bytes, 1000).toComposeImageBitmap() }, { coreDecode(picture.file.path, coverBox(1000, shown)) }),
    Triple("full screen", { masterDecode(bytes, MAX_PICTURE_SIDE).toComposeImageBitmap() }, { coreDecode(picture.file.path, sourceBox) }),
    Triple("its preview, ${preview.length} characters", { masterPreview(preview) }, { coreDecode(preview, pictureBox) }),
  ).map { (shownAs, master, core) ->
    val (masterMs, masterImage) = timed(master)
    val (coreMs, coreImage) = timed(core)
    "| ${picture.name} | $shownAs | ${"%.1f".format(masterMs)} | ${"%.1f".format(coreMs)} | ${masterImage.width} x ${masterImage.height} | ${coreImage.width} x ${coreImage.height} |"
  }
}

object PictureBenchCheck {
  @JvmStatic
  fun main(args: Array<String>) {
    try {
      System.load(File(System.getenv("PICTURE_SANDBOX_LIBS"), "libapp-lib.so").absolutePath)
      initHS()
      val dir = Path.of(args[0])
      val (case, variant) = args[1] to args[2]
      if (case == "display") display(dir, variant) else animations(dir, case.removePrefix("animations-").toInt(), variant)
    } catch (e: Throwable) {
      e.printStackTrace()
      exitProcess(1)
    }
    exitProcess(0)
  }

  private fun display(dir: Path, variant: String) {
    val kept = mutableListOf<ImageBitmap>()
    for (picture in benchPictures(dir)) {
      val preview = previewUri(picture)
      if (variant == "master") {
        val bytes = picture.file.readBytes()
        kept += masterDecode(bytes, 1000).toComposeImageBitmap()
        kept += masterDecode(bytes, MAX_PICTURE_SIDE).toComposeImageBitmap()
        kept += masterPreview(preview)
      } else {
        val shown = if (picture.landscape) IntSize(2, 1) else IntSize(1, 2)
        kept += coreDecode(picture.file.path, coverBox(1000, shown))
        kept += coreDecode(picture.file.path, sourceBox)
        kept += coreDecode(preview, pictureBox)
      }
    }
    println("kept ${kept.size} pictures")
    println("RSS ${residentMB("VmHWM")}")
  }

  private fun animations(dir: Path, count: Int, variant: String) {
    val gif = benchGif()
    val files = List(count) { CryptoFile(File(dir.toFile(), "animation-$it.gif").apply { writeBytes(gif) }.path, null) }
    val box = coverBox(1000, IntSize(4, 3))
    val before = residentMB("VmRSS")
    if (variant == "master") {
      val stills = files.map { masterDecode(File(it.filePath).readBytes(), 1000).toComposeImageBitmap() }
      val players = files.map {
        val codec = Codec.makeFromData(Data.makeFromBytes(File(it.filePath).readBytes()))
        codec to Bitmap().apply { allocPixels(codec.imageInfo.withColorAlphaType(ColorAlphaType.PREMUL)) }
      }
      val end = System.nanoTime() + BENCH_SECONDS * 1_000_000_000L
      var frame = 0
      while (System.nanoTime() < end) {
        val i = frame % BENCH_ANIMATION_FRAMES
        players.forEach { (codec, bitmap) -> codec.readPixels(bitmap, i, if (i == 0) -1 else i - 1) }
        frame++
        Thread.sleep(40)
      }
      println("played ${stills.size} stills and ${players.size} animations")
    } else {
      simplexWindowState.windowState = WindowState(size = DpSize(800.dp, 600.dp))
      playAnimations(files, box)
    }
    println("RSS ${residentMB("VmRSS") - before}")
  }
}
