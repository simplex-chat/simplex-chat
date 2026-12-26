package chat.simplex.common.platform

import androidx.compose.foundation.contextMenuOpenDetector
import androidx.compose.foundation.draganddrop.dragAndDropTarget
import androidx.compose.runtime.Composable
import androidx.compose.runtime.remember
import androidx.compose.ui.*
import androidx.compose.ui.autofill.ContentType
import androidx.compose.ui.draganddrop.*
import androidx.compose.ui.draganddrop.DragData
import androidx.compose.ui.input.pointer.*
import chat.simplex.common.views.helpers.showPictureFormatAlert
import java.io.File
import java.net.URI

@Composable
actual fun Modifier.desktopOnExternalDrag(
  enabled: Boolean,
  onFiles: (List<File>) -> Unit,
  onImage: (File) -> Unit,
  onText: (String) -> Unit
): Modifier {
  val callback = remember {
    object : DragAndDropTarget {
      override fun onDrop(event: DragAndDropEvent): Boolean {
        fun takePicture(): Boolean {
          val picture = transferredPictureFile(event.awtTransferable)
          when {
            picture != null -> onImage(picture)
            offersPicture(event.awtTransferable) -> showPictureFormatAlert()
            else -> return false
          }
          return true
        }
        when (val data = event.dragData()) {
          // data.readFiles() returns filePath in URI format (where spaces replaces with %20). But it's an error-prone idea to work later
          // with such format when everywhere we use absolutePath in File() format
          is DragData.FilesList -> {
            val files = data.readFiles()
            // When dragging and dropping an image from browser, it comes to FilesList section but no files inside
            if (files.isNotEmpty()) {
              onFiles(files.map { URI.create(it).toFile() })
            } else {
              try {
                if (!takePicture()) return false
              } catch (e: Exception) {
                Log.e(TAG, e.stackTraceToString())
                return false
              }
            }
          }
          is DragData.Image -> if (!takePicture()) return false
          is DragData.Text -> onText(data.readText())
        }
        return true
      }
    }
  }
  return dragAndDropTarget(shouldStartDragAndDrop = { true }, target = callback)
}

actual fun Modifier.onRightClick(action: () -> Unit): Modifier = contextMenuOpenDetector { action() }

actual fun Modifier.desktopPointerHoverIconHand(): Modifier = Modifier.pointerHoverIcon(PointerIcon.Hand)

actual fun Modifier.desktopOnHovered(action: (Boolean) -> Unit): Modifier =
  this then Modifier
    .onPointerEvent(PointerEventType.Enter) { action(true) }
    .onPointerEvent(PointerEventType.Exit) { action(false) }

actual fun newPasswordContentType(): ContentType = ContentType.NewPassword
