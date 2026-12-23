package chat.simplex.common.views.chat.item

import androidx.compose.foundation.*
import androidx.compose.foundation.interaction.HoverInteraction
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.layout.IntrinsicMeasurable
import androidx.compose.ui.layout.IntrinsicMeasureScope
import androidx.compose.ui.layout.LayoutModifier
import androidx.compose.ui.layout.Measurable
import androidx.compose.ui.layout.MeasureResult
import androidx.compose.ui.layout.MeasureScope
import androidx.compose.ui.layout.layout
import androidx.compose.ui.layout.layoutId
import androidx.compose.ui.layout.onSizeChanged
import androidx.compose.ui.platform.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import chat.simplex.common.views.helpers.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.DEFAULT_MAX_IMAGE_WIDTH
import chat.simplex.common.views.chat.chatViewScrollState
import chat.simplex.common.views.chatlist.smallContentPreviewSide
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import kotlinx.coroutines.*
import kotlin.math.roundToInt

@Composable
fun CIImageView(
  image: String,
  file: CIFile?,
  media: CIMedia?,
  imageProvider: () -> ImageGalleryProvider,
  showMenu: MutableState<Boolean>,
  smallView: Boolean,
  receiveFile: (Long) -> Unit
) {
  val blurred = remember { mutableStateOf(appPrefs.privacyMediaBlurRadius.get() > 0) }
  val preview = rememberPreview(image, if (smallView) previewCoverBox(smallContentPreviewSide(), image) else pictureBox)
  val previewBitmap = preview ?: emptyPicture
  val shownSize = media?.size ?: rememberPreviewSize(image, preview)
  var shownWidth by remember { mutableStateOf(0) }
  val decodeBox = with(LocalDensity.current) {
    if (smallView) squarePictureBox(smallContentPreviewSide().roundToPx(), shownSize)
    else chatPictureBox(shownWidth.takeIf { it > 0 } ?: (imageViewFullWidth() * if (isTallMedia(shownSize.width, shownSize.height)) 0.75f else 1f).roundToPx())
  }
  val laidOut = smallView || shownWidth > 0
  val pictureScope = LocalPictureScope.current
  @Composable
  fun progressIndicator() {
    CircularProgressIndicator(
      Modifier.size(16.dp),
      color = Color.White,
      strokeWidth = 2.dp
    )
  }

  @Composable
  fun fileIcon(icon: Painter, stringId: StringResource) {
    Icon(
      icon,
      stringResource(stringId),
      Modifier.fillMaxSize(),
      tint = Color.White
    )
  }

  @Composable
  fun loadingIndicator() {
    if (file != null) {
      Box(
        Modifier
          .padding(if (smallView) 0.dp else 8.dp)
          .size(20.dp),
        contentAlignment = Alignment.Center
      ) {
        when (file.fileStatus) {
          is CIFileStatus.SndStored ->
            when (file.fileProtocol) {
              FileProtocol.XFTP -> progressIndicator()
              FileProtocol.SMP -> {}
              FileProtocol.LOCAL -> {}
            }
          is CIFileStatus.SndTransfer -> progressIndicator()
          is CIFileStatus.SndComplete -> fileIcon(painterResource(MR.images.ic_check_filled), MR.strings.icon_descr_image_snd_complete)
          is CIFileStatus.SndCancelled -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
          is CIFileStatus.SndError -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
          is CIFileStatus.SndWarning -> fileIcon(painterResource(MR.images.ic_warning_filled), MR.strings.icon_descr_file)
          is CIFileStatus.RcvInvitation ->
            if (file.expired && fileSizeValid(file))
              fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
            else
              fileIcon(painterResource(MR.images.ic_arrow_downward), MR.strings.icon_descr_asked_to_receive)
          is CIFileStatus.RcvAccepted -> fileIcon(painterResource(MR.images.ic_more_horiz), MR.strings.icon_descr_waiting_for_image)
          is CIFileStatus.RcvTransfer -> progressIndicator()
          is CIFileStatus.RcvComplete -> {}
          is CIFileStatus.RcvAborted -> fileIcon(painterResource(MR.images.ic_sync_problem), MR.strings.icon_descr_file)
          is CIFileStatus.RcvCancelled -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
          is CIFileStatus.RcvError -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
          is CIFileStatus.RcvWarning -> fileIcon(painterResource(MR.images.ic_warning_filled), MR.strings.icon_descr_file)
          is CIFileStatus.Invalid -> fileIcon(painterResource(MR.images.ic_question_mark), MR.strings.icon_descr_file)
        }
      }
    }
  }

  @Composable
  fun imageView(imageBitmap: ImageBitmap, onClick: () -> Unit) {
    Image(
      imageBitmap,
      contentDescription = stringResource(MR.strings.image_descr),
      // .width(DEFAULT_MAX_IMAGE_WIDTH) is a hack for image to increase IntrinsicSize of FramedItemView
      // if text is short and take all available width if text is long
      modifier = Modifier
        .mediaContentWidth(fixedMediaWidth(tall = isTallMedia(shownSize.width, shownSize.height)))
        .combinedClickable(
          onLongClick = { showMenu.value = true },
          onClick = onClick
        )
        .onRightClick { showMenu.value = true }
        .privacyBlur(!smallView, imageBitmap, blurred, scrollState = chatViewScrollState.collectAsState(), onLongClick = { showMenu.value = true }),
      contentScale = if (smallView) ContentScale.Crop else if (imageBitmap === errorPicture) ContentScale.Fit else ContentScale.FillWidth,
    )
  }

  @Composable
  fun ImageView(painter: Painter, image: String, onClick: () -> Unit) {
    // On my Android device Compose fails to display 6000x6000 px WebP image with exception:
    // IllegalStateException: Recording currently in progress - missing #endRecording() call?
    // but can display 5000px image. Using even lower value here just to feel safer.
    // It happens to WebP because it's not compressed while sending since it can be animated.
    if (painter.intrinsicSize != Size.Unspecified && painter.intrinsicSize.width <= maxDrawnSide && painter.intrinsicSize.height <= maxDrawnSide
      && painter.intrinsicSize.width * painter.intrinsicSize.height <= MAX_PICTURE_SIDE.toFloat() * MAX_PICTURE_SIDE) {
      Image(
        painter,
        contentDescription = stringResource(MR.strings.image_descr),
        // .width(DEFAULT_MAX_IMAGE_WIDTH) is a hack for image to increase IntrinsicSize of FramedItemView
        // if text is short and take all available width if text is long
        modifier = Modifier
          .mediaContentWidth(fixedMediaWidth(tall = isTallMedia(painter.intrinsicSize.width, painter.intrinsicSize.height)))
          .combinedClickable(
            onLongClick = { showMenu.value = true },
            onClick = onClick
          )
          .onRightClick { showMenu.value = true }
          .privacyBlur(!smallView, previewBitmap, blurred, scrollState = chatViewScrollState.collectAsState(), onLongClick = { showMenu.value = true }),
        contentScale = if (smallView) ContentScale.Crop else ContentScale.FillWidth,
      )
    } else {
      Box(Modifier
        .mediaContentWidth(fixedMediaWidth(tall = painter.intrinsicSize != Size.Unspecified && isTallMedia(painter.intrinsicSize.width, painter.intrinsicSize.height)))
        .combinedClickable(
          onLongClick = { showMenu.value = true },
          onClick = {}
        )
        .onRightClick { showMenu.value = true }
        .privacyBlur(!smallView, previewBitmap, blurred, scrollState = chatViewScrollState.collectAsState(), onLongClick = { showMenu.value = true }),
        contentAlignment = Alignment.Center
      ) {
        imageView(previewBitmap, onClick = onClick)
        Icon(
          painterResource(MR.images.ic_open_in_new),
          contentDescription = stringResource(MR.strings.image_descr),
          modifier = Modifier.size(30.dp),
          tint = MaterialTheme.colors.primary,
        )
      }
    }
  }

  fun withFilePath(file: CIFile?, res: Pair<ImageBitmap, Boolean>?): Triple<ImageBitmap, Boolean, String>? {
    if (res != null) {
      val (imageBitmap: ImageBitmap, animated: Boolean) = res
      val filePath = getLoadedFilePath(file)!!
      return Triple(imageBitmap, animated, filePath)
    }
    return null
  }

  suspend fun imageAndFilePath(file: CIFile?): Triple<ImageBitmap, Boolean, String>? {
    val filePath = getLoadedFilePath(file) ?: return null
    return withFilePath(file, cachedLoadedImage(file, smallView, decodeBox) ?: PictureDecoder.decoded(PictureDecoder.pictures, "${file?.fileId} $filePath${if (smallView) " small" else ""} $decodeBox", pictureScope) { getLoadedImage(file, decodeBox, it, smallView) })
  }

  suspend fun refresh(res: MutableState<Triple<ImageBitmap, Boolean, String>?>) {
    val shown = res.value
    if (shown == null || shown.third != getLoadedFilePath(file)) {
      res.value = imageAndFilePath(file)
    } else if (!pictureCovers(shown.first, decodeBox)) {
      imageAndFilePath(file)?.let { res.value = it }
    }
  }

  val view = LocalMultiplatformView()
  if (file != null) {
    OpenWhenReceivedEffect(file, smallView) {
      hideKeyboard(view)
      ModalManager.fullscreen.showCustomModal(animated = false) { close ->
        ImageFullScreenView(imageProvider, close)
      }
    }
  }
  Box(
    Modifier.layoutId(CHAT_IMAGE_LAYOUT_ID)
      .then(
        if (!smallView) {
          val tall = isTallMedia(shownSize.width, shownSize.height)
          val fixed = fixedMediaWidth(tall)
          val w = fixed ?: DEFAULT_MAX_IMAGE_WIDTH
          // Height follows the measured (clamped) width, not nominal w, else wide images get an empty strip below.
          Modifier.mediaWidth(fixed, tall).layout { measurable, constraints ->
            val width = constraints.maxWidth.coerceAtMost(w.roundToPx().coerceAtLeast(0))
            val height = (width * (shownSize.height.toFloat() / shownSize.width.toFloat()).coerceAtMost(2.33f)).roundToInt().coerceAtMost(constraints.maxHeight)
            val placeable = measurable.measure(Constraints.fixed(width, height))
            layout(width, height) { placeable.place(0, 0) }
          }.onSizeChanged { shownWidth = it.width }
        } else Modifier
      )
      .desktopModifyBlurredState(blurred, showMenu),
    contentAlignment = Alignment.TopEnd
  ) {
    val res: MutableState<Triple<ImageBitmap, Boolean, String>?> = remember { mutableStateOf(withFilePath(file, cachedLoadedImage(file, smallView, decodeBox.takeIf { laidOut }))) }
    // Hidden media is not worth reading, decoding at full size and caching.
    val revealed = !blurHidesMedia(!smallView, blurred)
    if (revealed && laidOut) {
      if (chatModel.connectedToRemote()) {
        LaunchedEffect(file, decodeBox, CIFile.cachedRemoteFileRequests.toList()) {
          withBGApi {
            file?.loadRemoteFile(false)
            refresh(res)
          }
        }
      } else {
        LaunchedEffect(file, decodeBox) {
          refresh(res)
        }
      }
    }
    val loaded = if (revealed) res.value else null
    if (loaded != null && file != null) {
      val (imageBitmap, animated, filePath) = loaded
      SimpleAndAnimatedImageView(CryptoFile(filePath, file.fileSource?.cryptoArgs).takeIf { animated }, imageBitmap, file, imageProvider, smallView, blurred, @Composable { painter, onClick -> ImageView(painter, image, onClick) })
    } else {
      imageView(previewBitmap, onClick = {
        if (file != null) {
          when {
            file.fileStatus is CIFileStatus.RcvInvitation || file.fileStatus is CIFileStatus.RcvAborted ->
              if (file.fileProhibited != null) {
                showProhibitedFileAlert(file, file.fileProhibited)
              } else {
                chatModel.openWhenReceived(file, smallView)
                receiveFile(file.fileId)
              }
            file.fileStatus is CIFileStatus.RcvAccepted ->
              when (file.fileProtocol) {
                FileProtocol.XFTP ->
                  AlertManager.shared.showAlertMsg(
                    generalGetString(MR.strings.waiting_for_image),
                    generalGetString(MR.strings.image_will_be_received_when_contact_completes_uploading)
                  )
                FileProtocol.SMP ->
                  AlertManager.shared.showAlertMsg(
                    generalGetString(MR.strings.waiting_for_image),
                    generalGetString(MR.strings.image_will_be_received_when_contact_is_online)
                  )
                FileProtocol.LOCAL -> {}
              }
            file.fileStatus is CIFileStatus.RcvError ->
              showFileErrorAlert(file.fileStatus.rcvFileError, file)
            file.fileStatus is CIFileStatus.RcvWarning ->
              showFileErrorAlert(file.fileStatus.rcvFileError, temporary = true)
            file.fileStatus is CIFileStatus.SndError ->
              showFileErrorAlert(file.fileStatus.sndFileError)
            file.fileStatus is CIFileStatus.SndWarning ->
              showFileErrorAlert(file.fileStatus.sndFileError, temporary = true)
            file.fileStatus is CIFileStatus.RcvTransfer -> {} // ?
            file.fileStatus is CIFileStatus.RcvComplete -> {} // ?
            file.fileStatus is CIFileStatus.RcvCancelled -> {} // TODO
            else -> {}
          }
        }
      })
    }
    // Do not show download icon when the view is blurred
    if (!smallView && (!showDownloadButton(file?.fileStatus) || !blurred.value)) {
      loadingIndicator()
    } else if (smallView && file?.showStatusIconInSmallView == true) {
      Box(Modifier.matchParentSize(), contentAlignment = Alignment.Center) {
        loadingIndicator()
      }
    }
  }
}

@Composable
fun imageViewFullWidth(): Dp {
  val approximatePadding = 100.dp
  return with(LocalDensity.current) { minOf(DEFAULT_MAX_IMAGE_WIDTH, LocalWindowWidth() - approximatePadding) }
}

fun isTallMedia(width: Number, height: Number): Boolean =
  width.toDouble() * 0.97 <= height.toDouble()

@Composable
fun fixedMediaWidth(tall: Boolean, fullWidth: Dp? = null): Dp? =
  if (LocalChatLayout.current == ChatLayoutMode.Terminal) null else if (tall) (fullWidth ?: imageViewFullWidth()) * 0.75f else DEFAULT_MAX_IMAGE_WIDTH

fun Modifier.mediaWidth(fixed: Dp?, tall: Boolean): Modifier =
  if (fixed == null) then(FlatMediaWidth(tall)) else width(fixed)

fun Modifier.mediaContentWidth(fixed: Dp?): Modifier =
  if (fixed == null) fillMaxWidth() else width(fixed)

fun flatMediaWidth(given: Dp, tall: Boolean): Dp =
  minOf(DEFAULT_MAX_IMAGE_WIDTH, given) * (if (tall) 0.75f else 1f)

private data class FlatMediaWidth(val tall: Boolean) : LayoutModifier {
  override fun MeasureScope.measure(measurable: Measurable, constraints: Constraints): MeasureResult {
    val width = flatMediaWidth(constraints.maxWidth.toDp(), tall).roundToPx()
    val placeable = measurable.measure(constraints.copy(minWidth = width, maxWidth = width))
    return layout(placeable.width, placeable.height) { placeable.placeRelative(0, 0) }
  }

  override fun IntrinsicMeasureScope.maxIntrinsicWidth(measurable: IntrinsicMeasurable, height: Int): Int =
    DEFAULT_MAX_IMAGE_WIDTH.roundToPx()
}

private fun showDownloadButton(status: CIFileStatus?): Boolean =
  status is CIFileStatus.RcvInvitation || status is CIFileStatus.RcvAborted

@Composable
expect fun SimpleAndAnimatedImageView(
  animation: CryptoFile?,
  imageBitmap: ImageBitmap,
  file: CIFile?,
  imageProvider: () -> ImageGalleryProvider,
  smallView: Boolean,
  blurred: State<Boolean>,
  ImageView: @Composable (painter: Painter, onClick: () -> Unit) -> Unit
)
