package chat.simplex.app

import androidx.compose.runtime.mutableStateOf
import chat.simplex.common.platform.chatPrepareImage
import chat.simplex.common.platform.toFile
import chat.simplex.common.views.chat.ComposePreview
import chat.simplex.common.views.chat.ComposeState
import chat.simplex.common.views.chat.processPickedMedia
import chat.simplex.common.views.helpers.UploadContent
import chat.simplex.common.views.helpers.profileImageFromUri
import kotlinx.coroutines.runBlocking
import kotlinx.serialization.json.Json
import java.io.File
import java.util.Base64
import kotlin.test.AfterTest
import kotlin.test.BeforeTest
import kotlin.test.Test
import kotlin.test.assertContentEquals
import kotlin.test.assertEquals

class PickedPicturesTest {
  private val prepare = chatPrepareImage
  private val options = mutableListOf<String>()
  private val png = byteArrayOf(0x89.toByte(), 0x50, 0x4E, 0x47)
  private val preview = "data:image/png;base64,AA=="
  private var prepared = """{"type": "prepared", "picture": "${Base64.getEncoder().encodeToString(png)}", "preview": "$preview"}"""

  @BeforeTest
  fun fakeCore() {
    chatPrepareImage = { _, _, o -> options += o; prepared }
  }

  @AfterTest
  fun restoreCore() {
    chatPrepareImage = prepare
  }

  @Test
  fun aPickedPictureIsSentAsThePictureAndPreviewThatTheCorePrepared() = withPicked { picked ->
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertContentEquals(png, (content.single() as UploadContent.PreparedImage).uri.toFile().readBytes())
    assertEquals(
      Json.parseToJsonElement("""{"picked": true, "square": false, "picture": {"maxSize": 261120, "format": "auto"}, "previewMaxSize": 14000}"""),
      Json.parseToJsonElement(options.single())
    )
  }

  @Test
  fun aPickedAnimationIsSentAsItsFile() = withPicked { picked ->
    prepared = """{"type": "animation", "preview": "$preview"}"""
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertEquals(listOf<UploadContent>(UploadContent.AnimatedImage(picked.toURI())), content)
  }

  @Test
  fun aPickedAnimationBeyondTheLimitsOfPicturesFromOthersIsSentAsAFileAttachment() = withPicked { picked ->
    prepared = """{"type": "animationBeyondOthers", "preview": "$preview"}"""
    val (images, content) = pickMedia(picked)
    assertEquals(listOf(preview), images)
    assertEquals(listOf<UploadContent>(UploadContent.File(picked.toURI())), content)
  }

  @Test
  fun aProfilePictureIsTheSquarePreviewThatTheCorePrepared() = withPicked { picked ->
    assertEquals(preview, profileImageFromUri(picked.toURI()))
    assertEquals(Json.parseToJsonElement("""{"picked": true, "square": true, "previewMaxSize": 12500}"""), Json.parseToJsonElement(options.single()))
  }

  private fun pickMedia(picked: File): Pair<List<String>, List<UploadContent>> {
    val state = mutableStateOf(ComposeState(useLinkPreviews = false))
    runBlocking { state.processPickedMedia(listOf(picked.toURI()), null) }
    val media = state.value.preview as ComposePreview.MediaPreview
    return media.images to media.content
  }

  private fun withPicked(test: (File) -> Unit) = withTempDir { dir ->
    test(File(dir.toFile(), "picked.png").apply { writeBytes(png) })
  }
}
