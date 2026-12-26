package chat.simplex.common.views.helpers

import androidx.compose.runtime.*
import chat.simplex.common.platform.*
import chat.simplex.res.*
import java.net.URI

@Composable
expect fun GetImageBottomSheet(
  imageBitmap: MutableState<URI?>,
  onImageChange: (String) -> Unit,
  hideBottomSheet: () -> Unit
)

fun profileImageFromUri(uri: URI): String? =
  when (val picture = prepareImageFile(uri, PrepareImageOptions(picked = true, square = true, previewMaxSize = 12500))) {
    is PreparedPicture.Prepared -> picture.preview
    is PreparedPicture.Animation -> picture.preview
    is PreparedPicture.AnimationBeyondOthers -> picture.preview
    PreparedPicture.Unsupported -> getBitmapFromUri(uri)?.let { resizeImageToStrSize(cropToSquare(it), maxDataSize = 12500) }
    PreparedPicture.UnknownFormat -> null.also { AlertManager.shared.showAlertMsg(MR.strings.picture_format_cannot_be_used, MR.strings.picture_format_cannot_be_used_desc) }
    else -> null.also { showImageDecodingException() }
  }
