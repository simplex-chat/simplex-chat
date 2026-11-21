package chat.simplex.common.views.chat.item

import androidx.compose.foundation.*
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.shape.CornerSize
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.*
import androidx.compose.ui.draw.clip
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.painter.Painter
import androidx.compose.ui.layout.*
import androidx.compose.ui.platform.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.unit.*
import chat.simplex.res.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.model.*
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*
import chat.simplex.common.views.chat.chatViewScrollState
import dev.icerock.moko.resources.StringResource
import java.io.File
import java.net.URI
import kotlin.math.roundToInt

@Composable
fun CIVideoView(
  image: String,
  duration: Int,
  file: CIFile?,
  imageProvider: () -> ImageGalleryProvider,
  showMenu: MutableState<Boolean>,
  smallView: Boolean = false,
  videoNote: Boolean = false,
  receiveFile: (Long) -> Unit
) {
  val blurred = remember { mutableStateOf(appPrefs.privacyMediaBlurRadius.get() > 0) }
  val preview = remember(image) { base64ToBitmap(image) }
  Box(
    Modifier.layoutId(CHAT_IMAGE_LAYOUT_ID)
      .then(
        when {
          videoNote -> if (smallView) Modifier.fillMaxSize().clip(CircleShape) else Modifier.size(VIDEO_NOTE_SIZE).clip(CircleShape)
          !smallView -> {
            val tall = isTallMedia(preview.width, preview.height)
            val fixed = fixedMediaWidth(tall)
            val w = fixed ?: DEFAULT_MAX_IMAGE_WIDTH
            // Size the media box from the preview aspect ratio (as CIImageView does), else the unprepared player surface
            // expands to PriorityLayout's max height and shows as a black strip; height tracks the clamped width (#7223).
            Modifier.mediaWidth(fixed, tall).layout { measurable, constraints ->
              val width = constraints.maxWidth.coerceAtMost(w.roundToPx().coerceAtLeast(0))
              val height = (width * (preview.height.toFloat() / preview.width.toFloat()).coerceAtMost(2.33f)).roundToInt().coerceAtMost(constraints.maxHeight)
              val placeable = measurable.measure(Constraints.fixed(width, height))
              layout(width, height) { placeable.place(0, 0) }
            }
          }
          else -> Modifier
        }
      )
      .desktopModifyBlurredState(blurred, showMenu),
    contentAlignment = Alignment.TopEnd
  ) {
    val filePath = remember(file, CIFile.cachedRemoteFileRequests.toList()) { mutableStateOf(getLoadedFilePath(file)) }
    val sizeMultiplier = if (smallView) 0.38f else 1f
    if (chatModel.connectedToRemote()) {
      LaunchedEffect(file) {
        withLongRunningApi(slow = 600_000) {
          if (file != null && file.loaded && getLoadedFilePath(file) == null) {
            file.loadRemoteFile(false)
            filePath.value = getLoadedFilePath(file)
          }
        }
      }
    }
    val f = filePath.value
    val autoPlay = remember { mutableStateOf(false) }
    if (file != null) OpenWhenReceivedEffect(file, smallView) { autoPlay.value = true }
    if (file != null && f != null) {
      val view = LocalMultiplatformView()
      val openFullscreen = {
        hideKeyboard(view)
        ModalManager.fullscreen.showCustomModal(animated = false) { close ->
          ImageFullScreenView(imageProvider, close)
        }
      }

      val uri = remember(filePath) { getAppFileUri(f.substringAfterLast(File.separator))  }
      val uriDecrypted = remember(filePath) { mutableStateOf(if (file.fileSource?.cryptoArgs == null) uri else file.fileSource.decryptedGet()) }
      val decrypted = uriDecrypted.value
      if (decrypted != null && smallView) {
        SmallVideoView(decrypted, file, preview, duration * 1000L, autoPlay, blurred, sizeMultiplier, openFullscreen = openFullscreen, videoNote = videoNote)
      } else if (decrypted != null) {
        VideoView(decrypted, file, preview, duration * 1000L, autoPlay, showMenu, blurred, openFullscreen = openFullscreen, videoNote = videoNote)
      } else if (smallView) {
        SmallVideoViewEncrypted(uriDecrypted, file, preview, autoPlay, showMenu, blurred, sizeMultiplier, openFullscreen = openFullscreen, videoNote = videoNote)
      } else {
        VideoViewEncrypted(uriDecrypted, file, preview, duration * 1000L, autoPlay, showMenu, blurred, openFullscreen = openFullscreen, videoNote = videoNote)
      }
    } else {
      Box {
        VideoPreviewImageView(preview, blurred = blurred, onClick = {
          if (file != null) {
            when (file.fileStatus) {
              CIFileStatus.RcvInvitation, CIFileStatus.RcvAborted ->
                receiveFileIfValidSize(file, smallView, receiveFile)
              CIFileStatus.RcvAccepted ->
                when (file.fileProtocol) {
                  FileProtocol.XFTP ->
                    AlertManager.shared.showAlertMsg(
                      generalGetString(MR.strings.waiting_for_video),
                      generalGetString(MR.strings.video_will_be_received_when_contact_completes_uploading)
                    )
                  FileProtocol.SMP ->
                    AlertManager.shared.showAlertMsg(
                      generalGetString(MR.strings.waiting_for_video),
                      generalGetString(MR.strings.video_will_be_received_when_contact_is_online)
                    )
                  FileProtocol.LOCAL -> {}
                }
              CIFileStatus.RcvTransfer(rcvProgress = 7, rcvTotal = 10) -> {} // ?
              CIFileStatus.RcvComplete -> {} // ?
              CIFileStatus.RcvCancelled -> {} // TODO
              else -> {}
            }
          }
        },
          smallView = smallView,
          videoNote = videoNote,
          onLongClick = {
            showMenu.value = true
          })
        if (file != null && !smallView && !videoNote) {
          DurationProgress(file, remember { mutableStateOf(false) }, remember { mutableStateOf(duration * 1000L) }, remember { mutableStateOf(0L) }/*, soundEnabled*/)
        }
        if (showDownloadButton(file?.fileStatus) && !blurred.value && file != null) {
          PlayButton(error = false, sizeMultiplier, { showMenu.value = true }) { receiveFileIfValidSize(file, smallView, receiveFile) }
        }
      }
    }
    // Do not show download icon when the view is blurred
    if (!smallView && (!showDownloadButton(file?.fileStatus) || !blurred.value)) {
      fileStatusIcon(file, false)
    } else if (smallView && file?.showStatusIconInSmallView == true) {
      Box(Modifier.align(Alignment.Center)) {
        fileStatusIcon(file, true)
      }
    }
  }
}

@Composable
private fun VideoViewEncrypted(
  uriUnencrypted: MutableState<URI?>,
  file: CIFile,
  defaultPreview: ImageBitmap,
  defaultDuration: Long,
  autoPlay: MutableState<Boolean>,
  showMenu: MutableState<Boolean>,
  blurred: MutableState<Boolean>,
  openFullscreen: () -> Unit,
  videoNote: Boolean = false,
) {
  var decryptionInProgress by rememberSaveable(file.fileName) { mutableStateOf(false) }
  val onLongClick = { showMenu.value = true }
  val play: () -> Unit = {
    decryptionInProgress = true
    withBGApi {
      try {
        uriUnencrypted.value = file.fileSource?.decryptedGetOrCreate()
        autoPlay.value = uriUnencrypted.value != null
      } finally {
        decryptionInProgress = false
      }
    }
  }
  LaunchedEffect(autoPlay.value) {
    if (autoPlay.value) play()
  }
  Box {
    VideoPreviewImageView(defaultPreview, smallView = false, blurred = blurred, if (decryptionInProgress) {{}} else openFullscreen, onLongClick, videoNote = videoNote)
    if (decryptionInProgress) {
      VideoDecryptionProgress(1f, onLongClick = onLongClick)
    } else if (!blurred.value) {
      PlayButton(false, 1f, onLongClick = onLongClick, onClick = play)
    }
    if (!videoNote) {
      DurationProgress(file, remember { mutableStateOf(false) }, remember { mutableStateOf(defaultDuration) }, remember { mutableStateOf(0L) })
    }
  }
}

@Composable
private fun SmallVideoViewEncrypted(
  uriUnencrypted: MutableState<URI?>,
  file: CIFile,
  defaultPreview: ImageBitmap,
  autoPlay: MutableState<Boolean>,
  showMenu: MutableState<Boolean>,
  blurred: MutableState<Boolean>,
  sizeMultiplier: Float,
  openFullscreen: () -> Unit,
  videoNote: Boolean = false,
) {
  var decryptionInProgress by rememberSaveable(file.fileName) { mutableStateOf(false) }
  val onLongClick = { showMenu.value = true }
  val play: () -> Unit = {
    decryptionInProgress = true
    withBGApi {
      try {
        uriUnencrypted.value = file.fileSource?.decryptedGetOrCreate()
        autoPlay.value = uriUnencrypted.value != null
      } finally {
        decryptionInProgress = false
      }
    }
  }
  LaunchedEffect(autoPlay.value) {
    if (autoPlay.value) play()
  }
  Box {
    VideoPreviewImageView(defaultPreview, smallView = true, blurred = blurred, onClick = if (decryptionInProgress) {{}} else openFullscreen, onLongClick = onLongClick, videoNote = videoNote)
    if (decryptionInProgress) {
      VideoDecryptionProgress(sizeMultiplier, onLongClick = onLongClick)
    } else if (!file.showStatusIconInSmallView && !blurHidesMedia(true, blurred)) {
      PlayButton(false, sizeMultiplier, onLongClick = onLongClick, onClick = play)
    }
  }
}

@Composable
private fun SmallVideoView(
  uri: URI,
  file: CIFile,
  defaultPreview: ImageBitmap,
  defaultDuration: Long,
  autoPlay: MutableState<Boolean>,
  blurred: MutableState<Boolean>,
  sizeMultiplier: Float,
  openFullscreen: () -> Unit,
  videoNote: Boolean = false
) {
  val player = remember(uri) { VideoPlayerHolder.getOrCreate(uri, true, defaultPreview, defaultDuration, true) }
  val preview by remember { player.preview }
  //  val soundEnabled by rememberSaveable(uri.path) { player.soundEnabled }
  val brokenVideo by rememberSaveable(uri.path) { player.brokenVideo }
  Box {
    val windowWidth = LocalWindowWidth()
    val fullWidth = remember(preview) { videoViewFullWidth(windowWidth) }
    PlayerView(
      player,
      if (videoNote) Modifier.fillMaxSize() else Modifier.mediaContentWidth(fixedMediaWidth(isTallMedia(preview.width, preview.height), fullWidth)),
      onClick = openFullscreen,
      onLongClick = {},
      {}
    )
    VideoPreviewImageView(preview, smallView = true, blurred = blurred, onClick = openFullscreen, onLongClick = {}, videoNote = videoNote)
    if (!file.showStatusIconInSmallView && !blurHidesMedia(true, blurred)) {
      PlayButton(brokenVideo, sizeMultiplier, onLongClick = {}, onClick = openFullscreen)
    }
  }
  LaunchedEffect(uri, autoPlay.value) {
    if (autoPlay.value) openFullscreen()
  }
}

@Composable
private fun VideoView(
  uri: URI,
  file: CIFile,
  defaultPreview: ImageBitmap,
  defaultDuration: Long,
  autoPlay: MutableState<Boolean>,
  showMenu: MutableState<Boolean>,
  blurred: MutableState<Boolean>,
  openFullscreen: () -> Unit,
  videoNote: Boolean = false
) {
  val player = remember(uri) { VideoPlayerHolder.getOrCreate(uri, false, defaultPreview, defaultDuration, true) }
  val videoPlaying = remember(uri.path) { player.videoPlaying }
  val progress = remember(uri.path) { player.progress }
  val duration = remember(uri.path) { player.duration }
  val preview by remember { player.preview }
  //  val soundEnabled by rememberSaveable(uri.path) { player.soundEnabled }
  val brokenVideo by rememberSaveable(uri.path) { player.brokenVideo }
  val play = {
    player.enableSound(true)
    player.play(true)
  }
  val stop = {
    player.enableSound(false)
    player.stop()
  }
  val showPreview = remember { derivedStateOf { !videoPlaying.value || progress.value == 0L } }
  LaunchedEffect(uri, autoPlay.value) {
    if (autoPlay.value) play()
  }
  // Drop autoPlay only when show preview changes to prevent blinking of the view
  KeyChangeEffect(showPreview.value) {
    autoPlay.value = false
  }
  DisposableEffect(Unit) {
    onDispose {
      stop()
    }
  }
  val onLongClick = { showMenu.value = true }
  Box {
    val windowWidth = LocalWindowWidth()
    val fullWidth = remember(preview) { videoViewFullWidth(windowWidth) }
    PlayerView(
      player,
      if (videoNote) Modifier.fillMaxSize() else Modifier.mediaContentWidth(fixedMediaWidth(isTallMedia(preview.width, preview.height), fullWidth)),
      onClick = openFullscreen,
      onLongClick = onLongClick,
      stop
    )
    if (showPreview.value) {
      VideoPreviewImageView(preview, smallView = false, blurred = blurred, openFullscreen, onLongClick, videoNote = videoNote)
      if (!autoPlay.value && !blurred.value) {
        PlayButton(brokenVideo, onLongClick = onLongClick, onClick = play)
      }
    }
    if (!videoNote) {
      DurationProgress(file, videoPlaying, duration, progress/*, soundEnabled*/)
    }
  }
}

@Composable
expect fun PlayerView(player: VideoPlayer, modifier: Modifier, onClick: () -> Unit, onLongClick: () -> Unit, stop: () -> Unit)

@Composable
private fun BoxScope.PlayButton(error: Boolean = false, sizeMultiplier: Float = 1f, onLongClick: () -> Unit, onClick: () -> Unit) {
  Surface(
    Modifier.align(if (sizeMultiplier != 1f) Alignment.TopStart else Alignment.Center),
    color = Color.Black.copy(alpha = 0.25f),
    shape = RoundedCornerShape(percent = 50),
    contentColor = LocalContentColor.current
  ) {
    Box(
      Modifier
        .defaultMinSize(minWidth = if (sizeMultiplier != 1f) 40.sp.toDp() * sizeMultiplier else 40.sp.toDp(), minHeight = if (sizeMultiplier != 1f) 40.sp.toDp() * sizeMultiplier else 40.sp.toDp())
        .combinedClickable(onClick = onClick, onLongClick = onLongClick)
        .onRightClick { onLongClick.invoke() },
      contentAlignment = Alignment.Center
    ) {
      Icon(
        painterResource(MR.images.ic_play_arrow_filled),
        contentDescription = null,
        Modifier.size(if (sizeMultiplier != 1f) 24.sp.toDp() * sizeMultiplier * 1.6f else 24.sp.toDp()),
        tint = if (error) WarningOrange else Color.White
      )
    }
  }
}

@Composable
fun BoxScope.VideoDecryptionProgress(sizeMultiplier: Float = 1f, onLongClick: () -> Unit) {
  Surface(
    Modifier.align(if (sizeMultiplier != 1f) Alignment.TopStart else Alignment.Center),
    color = Color.Black.copy(alpha = 0.25f),
    shape = RoundedCornerShape(percent = 50),
    contentColor = LocalContentColor.current
  ) {
    Box(
      Modifier
        .defaultMinSize(minWidth = if (sizeMultiplier != 1f) 40.sp.toDp() * sizeMultiplier else 40.sp.toDp(), minHeight = if (sizeMultiplier != 1f) 40.sp.toDp() * sizeMultiplier else 40.sp.toDp())
        .combinedClickable(onClick = {}, onLongClick = onLongClick)
        .onRightClick { onLongClick.invoke() },
      contentAlignment = Alignment.Center
    ) {
      CircularProgressIndicator(
        Modifier
          .size(if (sizeMultiplier != 1f) 30.sp.toDp() * sizeMultiplier else 30.sp.toDp()),
        color = Color.White,
        strokeWidth = 2.5.sp.toDp() * sizeMultiplier
      )
    }
  }
}

@Composable
private fun DurationProgress(file: CIFile, playing: MutableState<Boolean>, duration: MutableState<Long>, progress: MutableState<Long>/*, soundEnabled: MutableState<Boolean>*/) {
  if (duration.value > 0L || progress.value > 0) {
    Row {
      Box(
        Modifier
          .padding(DEFAULT_PADDING_HALF)
          .background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50))
          .padding(vertical = 2.dp, horizontal = 4.dp)
      ) {
        val time = if (progress.value > 0) progress.value else duration.value
        val timeStr = durationText((time / 1000).toInt())
        val width = if (timeStr.length <= 5) 44 else 50
        Text(
          timeStr,
          Modifier.widthIn(min = with(LocalDensity.current) { width.sp.toDp() }).padding(horizontal = 4.dp),
          fontSize = 13.sp,
          color = Color.White
        )
        /*if (!soundEnabled.value) {
        Icon(painterResource(MR.images.ic_volume_off_filled), null,
          Modifier.padding(start = 5.dp).size(10.dp),
          tint = Color.White
        )
      }*/
      }
      if (!playing.value) {
        Box(
          Modifier
            .padding(top = DEFAULT_PADDING_HALF)
            .background(Color.Black.copy(alpha = 0.35f), RoundedCornerShape(percent = 50))
            .padding(vertical = 2.dp, horizontal = 4.dp)
        ) {
          Text(
            formatBytes(file.fileSize),
            Modifier.padding(horizontal = 4.dp),
            fontSize = 13.sp,
            color = Color.White
          )
        }
      }
    }
  }
}

@Composable
fun VideoPreviewImageView(
  preview: ImageBitmap,
  smallView: Boolean,
  blurred: MutableState<Boolean>,
  onClick: () -> Unit,
  onLongClick: () -> Unit,
  videoNote: Boolean = false
) {
  val windowWidth = LocalWindowWidth()
  val fullWidth = remember(preview) { videoViewFullWidth(windowWidth) }
  Image(
    preview,
    contentDescription = stringResource(MR.strings.video_descr),
    modifier = (if (videoNote) Modifier.fillMaxSize() else Modifier.mediaContentWidth(fixedMediaWidth(isTallMedia(preview.width, preview.height), fullWidth)))
      .combinedClickable(
        onLongClick = onLongClick,
        onClick = onClick
      )
      .onRightClick(onLongClick)
      .privacyBlur(!smallView, preview, blurred, scrollState = chatViewScrollState.collectAsState(), onLongClick = onLongClick),
    contentScale = if (smallView || videoNote) ContentScale.Crop else ContentScale.FillWidth,
  )
}

@Composable
fun VideoPreviewImageViewFullScreen(preview: ImageBitmap, onClick: () -> Unit, onLongClick: () -> Unit) {
  Image(
    preview,
    contentDescription = stringResource(MR.strings.video_descr),
    modifier = Modifier
      .fillMaxSize()
      .combinedClickable(
        onLongClick = onLongClick,
        onClick = onClick
      )
      .onRightClick(onLongClick),
    contentScale = ContentScale.FillWidth,
  )
}

@Composable
expect fun LocalWindowWidth(): Dp

@Composable
expect fun LocalWindowHeight(): Dp

@Composable
private fun progressIndicator() {
  CircularProgressIndicator(
    Modifier.size(16.dp),
    color = Color.White,
    strokeWidth = 2.dp
  )
}

@Composable
private fun fileIcon(icon: Painter, stringId: StringResource, onClick: (() -> Unit)? = null) {
  var modifier = Modifier.fillMaxSize()
  modifier = if (onClick != null) { modifier.clickable { onClick() } } else { modifier }
  Icon(
    icon,
    stringResource(stringId),
    modifier,
    tint = Color.White
  )
}

@Composable
private fun progressCircle(progress: Long, total: Long) {
  val angle = 360f * (progress.toDouble() / total.toDouble()).toFloat()
  val strokeWidth = with(LocalDensity.current) { 2.dp.toPx() }
  val strokeColor = Color.White
  Surface(
    Modifier.drawRingModifier(angle, strokeColor, strokeWidth),
    color = Color.Transparent,
    shape = MaterialTheme.shapes.small.copy(CornerSize(percent = 50)),
    contentColor = LocalContentColor.current
  ) {
    Box(Modifier.size(16.dp))
  }
}

@Composable
private fun fileStatusIcon(file: CIFile?, smallView: Boolean) {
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
        is CIFileStatus.SndTransfer ->
          when (file.fileProtocol) {
            FileProtocol.XFTP -> progressCircle(file.fileStatus.sndProgress, file.fileStatus.sndTotal)
            FileProtocol.SMP -> progressIndicator()
            FileProtocol.LOCAL -> {}
          }
        is CIFileStatus.SndComplete -> fileIcon(painterResource(MR.images.ic_check_filled), MR.strings.icon_descr_video_snd_complete)
        is CIFileStatus.SndCancelled -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
        is CIFileStatus.SndError ->
          fileIcon(
            painterResource(MR.images.ic_close),
            MR.strings.icon_descr_file,
            onClick = {
              showFileErrorAlert(file.fileStatus.sndFileError)
            }
          )
        is CIFileStatus.SndWarning ->
          fileIcon(
            painterResource(MR.images.ic_warning_filled),
            MR.strings.icon_descr_file,
            onClick = {
              showFileErrorAlert(file.fileStatus.sndFileError, temporary = true)
            }
          )
        is CIFileStatus.RcvInvitation ->
          if (file.expired && fileSizeValid(file))
            fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
          else
            fileIcon(painterResource(MR.images.ic_arrow_downward), MR.strings.icon_descr_video_asked_to_receive)
        is CIFileStatus.RcvAccepted -> fileIcon(painterResource(MR.images.ic_more_horiz), MR.strings.icon_descr_waiting_for_video)
        is CIFileStatus.RcvTransfer ->
          if (file.fileProtocol == FileProtocol.XFTP && file.fileStatus.rcvProgress < file.fileStatus.rcvTotal) {
            progressCircle(file.fileStatus.rcvProgress, file.fileStatus.rcvTotal)
          } else {
            progressIndicator()
          }
        is CIFileStatus.RcvAborted -> fileIcon(painterResource(MR.images.ic_sync_problem), MR.strings.icon_descr_file)
        is CIFileStatus.RcvComplete -> {}
        is CIFileStatus.RcvCancelled -> fileIcon(painterResource(MR.images.ic_close), MR.strings.icon_descr_file)
        is CIFileStatus.RcvError ->
          fileIcon(
            painterResource(MR.images.ic_close),
            MR.strings.icon_descr_file,
            onClick = {
              showFileErrorAlert(file.fileStatus.rcvFileError, file)
            }
          )
        is CIFileStatus.RcvWarning ->
          fileIcon(
            painterResource(MR.images.ic_warning_filled),
            MR.strings.icon_descr_file,
            onClick = {
              showFileErrorAlert(file.fileStatus.rcvFileError, temporary = true)
            }
          )
        is CIFileStatus.Invalid -> fileIcon(painterResource(MR.images.ic_question_mark), MR.strings.icon_descr_file)
      }
    }
  }
}

private fun showDownloadButton(status: CIFileStatus?): Boolean =
  status is CIFileStatus.RcvInvitation || status is CIFileStatus.RcvAborted

private fun receiveFileIfValidSize(file: CIFile, smallView: Boolean, receiveFile: (Long) -> Unit) {
  if (file.fileProhibited != null) {
    showProhibitedFileAlert(file, file.fileProhibited)
  } else {
    chatModel.openWhenReceived(file, smallView)
    receiveFile(file.fileId)
  }
}

private fun videoViewFullWidth(windowWidth: Dp): Dp {
  val approximatePadding = 100.dp
  return minOf(DEFAULT_MAX_IMAGE_WIDTH, windowWidth - approximatePadding)
}

private val VIDEO_NOTE_SIZE = 200.dp
