package chat.simplex.app

import java.io.File
import kotlin.test.Test
import kotlin.test.assertEquals

class PlatformDecodersTest {
  @Test
  fun testPicturesAreDecodedByThePlatformOnlyAtTheseSites() {
    assertEquals((bundledPictures + pickedPicturesOfOtherFormats + pastedAndDroppedBitmaps + videoFrames).sorted(), platformDecodes().sorted())
  }

  private fun platformDecodes(): List<String> {
    val apps = File("..").canonicalFile
    return apps.walk()
      .onEnter { it.name !in setOf("build", "desktopTest", "commonTest", "androidTest", "test") }
      .filter { it.isFile && it.extension == "kt" }
      .flatMap { source -> platformDecode.findAll(source.readText()).map { "${source.relativeTo(apps).invariantSeparatorsPath}: ${it.value}" } }
      .toList()
  }

  private val platformDecode = Regex(
    """BitmapFactory\.decode\w*|ImageDecoder\.(?:decode\w*|createSource)|ImageIO\.(?:read|createImageInputStream|getImageReaders\w*)|makeFromEncoded|Codec\.makeFromData|Drawable\.createFrom\w*|loadThumbnail|ThumbnailUtils|\.(?:getFrameAtTime|getScaledFrameAtTime|frameAtTime|getImageAtIndex|getPrimaryImage)\b|DataFlavor\.imageFlavor"""
  )

  private val bundledPictures = listOf(
    "android/src/main/java/chat/simplex/app/CallService.kt: BitmapFactory.decodeResource",
    "android/src/main/java/chat/simplex/app/model/NtfManager.android.kt: BitmapFactory.decodeResource",
    "android/src/main/java/chat/simplex/app/model/NtfManager.android.kt: BitmapFactory.decodeResource",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/GetImageView.android.kt: BitmapFactory.decodeByteArray",
    "common/src/desktopMain/kotlin/chat/simplex/common/platform/Images.desktop.kt: ImageIO.read",
  )

  private val pickedPicturesOfOtherFormats = listOf(
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: ImageDecoder.createSource",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: ImageDecoder.decodeBitmap",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: BitmapFactory.decodeFile",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: ImageDecoder.createSource",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: ImageDecoder.decodeDrawable",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: Drawable.createFromPath",
    "common/src/desktopMain/kotlin/chat/simplex/common/views/helpers/Utils.desktop.kt: ImageIO.read",
  )

  private val pastedAndDroppedBitmaps = listOf(
    "common/src/desktopMain/kotlin/chat/simplex/common/platform/PlatformTextField.desktop.kt: DataFlavor.imageFlavor",
    "common/src/desktopMain/kotlin/chat/simplex/common/platform/Modifier.desktop.kt: DataFlavor.imageFlavor",
    "common/src/desktopMain/kotlin/chat/simplex/common/platform/Modifier.desktop.kt: DataFlavor.imageFlavor",
  )

  private val videoFrames = listOf(
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: .getFrameAtTime",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: .frameAtTime",
    "common/src/androidMain/kotlin/chat/simplex/common/views/helpers/Utils.android.kt: .getFrameAtTime",
  )
}
