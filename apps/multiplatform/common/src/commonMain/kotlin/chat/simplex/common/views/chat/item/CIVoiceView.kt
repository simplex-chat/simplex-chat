package chat.simplex.common.views.chat.item

import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.combinedClickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CornerSize
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.*
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.layout.Layout
import androidx.compose.ui.platform.*
import androidx.compose.ui.semantics.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.unit.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource
import kotlinx.coroutines.flow.*
import kotlinx.datetime.Instant
import kotlin.math.*
import kotlin.time.Duration.Companion.minutes

// TODO refactor https://github.com/simplex-chat/simplex-chat/pull/1451#discussion_r1033429901

@Composable
fun CIVoiceView(
  providedDurationSec: Int,
  file: CIFile?,
  edited: Boolean,
  sent: Boolean,
  hasText: Boolean,
  ci: ChatItem,
  timedMessagesTTL: Int?,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  smallView: Boolean = false,
  playback: VoicePlayback? = null,
  longClick: () -> Unit,
  receiveFile: (Long) -> Unit,
) {
  VoiceItemRow(ci, hasText, smallView) { sizeMultiplier, classicWithText ->
    if (file != null) {
      val f = file.fileSource?.filePath
      val fileSource = remember(f, file.fileStatus, CIFile.cachedRemoteFileRequests.toList()) { mutableStateOf(getLoadedFileSource(file)) }
      var brokenAudio by rememberSaveable(f) { mutableStateOf(false) }
      val voicePlayback = playback ?: rememberVoicePlayback(file, providedDurationSec)
      val audioPlaying = voicePlayback.audioPlaying
      val progress = voicePlayback.progress
      val duration = voicePlayback.duration
      val speed = voicePlayback.speed
      val play: () -> Unit = {
        val playIfExists = {
          if (fileSource.value != null) {
            AudioPlayer.play(fileSource.value!!, audioPlaying, progress, duration, speed, resetOnEnd = true, smallView = smallView)
            brokenAudio = !audioPlaying.value
          }
        }
        if (chatModel.connectedToRemote() && fileSource.value == null) {
          withBGApi {
            file.loadRemoteFile(true)
            fileSource.value = getLoadedFileSource(file)
            playIfExists()
          }
        } else playIfExists()
      }
      val pause = {
        AudioPlayer.pause(audioPlaying, progress)
      }
      val text = remember(ci.file?.fileId, ci.file?.fileStatus) {
        derivedStateOf {
          val time = when {
            audioPlaying.value || progress.value != 0 -> progress.value
            else -> duration.value
          }
          durationText(time / 1000)
        }
      }
      VoiceLayout(
        file, ci, text, voicePlayback, brokenAudio, sent, hasText, classicWithText, timedMessagesTTL, showViaProxy, showTimestamp, sizeMultiplier, play, pause, longClick,
        { chatModel.openWhenReceived(file, smallView); receiveFile(it) },
        onSpeedChanged = { AudioPlayer.setSpeed(it, speed, fileSource.value?.filePath) },
        onProgressChanged = { AudioPlayer.seekTo(it, progress, fileSource.value?.filePath) },
        sentBubble = sent && !smallView && LocalChatLayout.current != ChatLayoutMode.Terminal
      )
      if (smallView) {
        KeyChangeEffect(chatModel.chatId.value, chatModel.currentUser.value?.userId, chatModel.currentRemoteHost.value) {
          AudioPlayer.stop()
        }
      }
      OpenWhenReceivedEffect(file, smallView, play)
    } else if (smallView) {
      VoiceMsgIndicator(null, false, sent, hasText, null, null, false, sizeMultiplier, {}, {}, longClick, receiveFile)
    } else {
      VoiceMsgIndicator(null, false, sent, hasText, null, null, false, 1f, {}, {}, longClick, receiveFile)
      val metaReserve = if (edited)
        "                     "
      else
        "                 "
      Text(metaReserve)
    }
  }
}

class VoicePlayback(
  val audioPlaying: MutableState<Boolean>,
  val progress: MutableState<Int>,
  val duration: MutableState<Int>,
  val speed: MutableState<PlaybackSpeed>,
) {
  val inProgress: Boolean get() = audioPlaying.value || progress.value > 0
}

@Composable
fun rememberVoicePlayback(file: CIFile?, durationSec: Int): VoicePlayback {
  val f = file?.fileSource?.filePath
  return VoicePlayback(
    rememberSaveable(f) { mutableStateOf(false) },
    rememberSaveable(f) { mutableStateOf(0) },
    rememberSaveable(f) { mutableStateOf(durationSec * 1000) },
    rememberSaveable(f) { mutableStateOf(PlaybackSpeed.X1) },
  )
}

@Composable
private fun VoiceItemRow(ci: ChatItem, hasText: Boolean, smallView: Boolean, content: @Composable RowScope.(sizeMultiplier: Float, classicWithText: Boolean) -> Unit) {
  val sizeMultiplier = if (smallView) voiceMessageSizeBasedOnSquareSize(36f) / 56f else 1f
  val classicWithText = hasText && LocalChatLayout.current != ChatLayoutMode.Terminal
  val padding = when {
    smallView -> PaddingValues()
    classicWithText -> PaddingValues(top = 14.sp.toDp() * sizeMultiplier, bottom = 14.sp.toDp() * sizeMultiplier, start = 6.sp.toDp() * sizeMultiplier, end = 6.sp.toDp() * sizeMultiplier)
    LocalChatLayout.current == ChatLayoutMode.Terminal -> PaddingValues(start = CHAT_ITEM_TEXT_PADDING, top = terminalCardTop(ci).toDp())
    else -> PaddingValues(top = 4.sp.toDp() * sizeMultiplier, bottom = 6.sp.toDp() * sizeMultiplier)
  }
  Row(
    Modifier.padding(padding),
    verticalAlignment = Alignment.CenterVertically
  ) {
    content(sizeMultiplier, classicWithText)
  }
}

@Composable
private fun VoiceLayout(
  file: CIFile,
  ci: ChatItem,
  text: State<String>,
  playback: VoicePlayback,
  brokenAudio: Boolean,
  sent: Boolean,
  hasText: Boolean,
  classicWithText: Boolean,
  timedMessagesTTL: Int?,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  sizeMultiplier: Float,
  play: () -> Unit,
  pause: () -> Unit,
  longClick: () -> Unit,
  receiveFile: (Long) -> Unit,
  onSpeedChanged: (PlaybackSpeed) -> Unit,
  onProgressChanged: (Int) -> Unit,
  sentBubble: Boolean = false,
) {
  val audioPlaying = playback.audioPlaying
  val progress = playback.progress
  val duration = playback.duration
  val bubbleTextColor = messageTextColor(sentBubble)
  val bubbleSecondaryColor = messageSecondaryColor(sentBubble)
  @Composable
  fun RowScope.Slider(backgroundColor: Color, padding: PaddingValues = PaddingValues(horizontal = DEFAULT_PADDING_HALF), onSentBubble: Boolean = false) {
    var movedManuallyTo by rememberSaveable(file.fileId) { mutableStateOf(-1) }
    if (audioPlaying.value || progress.value > 0 || movedManuallyTo == progress.value) {
      val dp4 = with(LocalDensity.current) { 4.dp.toPx() }
      val primary = if (onSentBubble) bubbleTextColor else MaterialTheme.colors.primary
      val inactiveTrackColor = if (onSentBubble) {
        bubbleTextColor.copy(alpha = 0.3f)
      } else {
        MaterialTheme.colors.primary.mixWith(
          backgroundColor.copy(1f).mixWith(MaterialTheme.colors.background, backgroundColor.alpha),
          0.24f)
      }
      val width = LocalWindowWidth()
      // Built-in slider has rounded corners but we need square corners, so drawing a track manually
      val colors = SliderDefaults.colors(
        inactiveTrackColor = Color.Transparent,
        activeTrackColor = Color.Transparent
      )
      Slider(
        progress.value.toFloat(),
        onValueChange = {
          onProgressChanged(it.toInt())
          movedManuallyTo = it.toInt()
        },
        Modifier
          .size(width, VOICE_SLIDER_LINE_HEIGHT.toDp())
          .weight(1f)
          .padding(padding)
          .drawBehind {
            drawRect(inactiveTrackColor, Offset(0f, (size.height - dp4) / 2), size = Size(size.width, dp4))
            drawRect(primary, Offset(0f, (size.height - dp4) / 2), size = Size(progress.value.toFloat() / max(0.00001f, duration.value.toFloat()) * size.width, dp4))
          },
        valueRange = 0f..duration.value.toFloat(),
        colors = colors
      )
      LaunchedEffect(Unit) {
        snapshotFlow { audioPlaying.value }
          .distinctUntilChanged()
          .collect {
            movedManuallyTo = -1
          }
      }
    }
  }
  when {
    sizeMultiplier != 1f -> {
      Row(verticalAlignment = Alignment.CenterVertically) {
        VoiceMsgIndicator(file, audioPlaying.value, sent, hasText, progress, duration, brokenAudio, sizeMultiplier, play, pause, longClick, receiveFile, sentBubble = false)
        Row(Modifier.weight(1f, false), verticalAlignment = Alignment.CenterVertically) {
          DurationText(text, PaddingValues(start = 8.sp.toDp()), true)
          Slider(MaterialTheme.colors.background, PaddingValues(start = 7.sp.toDp()))
        }
      }
    }
    classicWithText -> {
      val sentColor = MaterialTheme.appColors.sentMessage
      val receivedColor = MaterialTheme.appColors.receivedMessage
      val sliderPadding = PaddingValues(horizontal = DEFAULT_PADDING_HALF)
      VoiceControlsLayout(sliderPadding, keepsSliderLine = false) {
        Spacer(Modifier.width(6.sp.toDp() * sizeMultiplier))
        VoiceMsgIndicator(file, audioPlaying.value, sent, hasText, progress, duration, brokenAudio, 1f, play, pause, longClick, receiveFile, sentBubble = sentBubble)
        DurationText(text, PaddingValues(start = 12.sp.toDp() * sizeMultiplier), color = if (sentBubble) bubbleSecondaryColor else MaterialTheme.colors.secondary)
        Row { Slider(if (sent) sentColor else receivedColor, sliderPadding, onSentBubble = sentBubble) }
      }
    }
    sent && LocalChatLayout.current != ChatLayoutMode.Terminal -> {
      Column(horizontalAlignment = Alignment.End) {
        Row {
          Row(Modifier.weight(1f, false), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.End) {
            Spacer(Modifier.height(56.sp.toDp() * sizeMultiplier))
            Slider(MaterialTheme.colors.background, PaddingValues(end = DEFAULT_PADDING_HALF + 3.dp), onSentBubble = sentBubble)
            DurationText(text, PaddingValues(end = 12.sp.toDp() * sizeMultiplier), color = if (sentBubble) bubbleSecondaryColor else MaterialTheme.colors.secondary)
          }
          VoiceMsgIndicator(file, audioPlaying.value, sent, hasText, progress, duration, brokenAudio, 1f, play, pause, longClick, receiveFile, sentBubble = sentBubble)
        }
        Row(Modifier.padding(top = 6.sp.toDp() * sizeMultiplier, end = 6.sp.toDp() * sizeMultiplier), verticalAlignment = Alignment.CenterVertically) {
          if (playback.inProgress) {
            PlaybackSpeedButton(playback.speed, Alignment.CenterEnd, onSpeedChanged, color = if (sentBubble) bubbleTextColor else MaterialTheme.colors.primary) { AllSpeeds() }
          }
          CIMetaView(ci, timedMessagesTTL, metaColor = if (sentBubble) bubbleSecondaryColor else MaterialTheme.colors.secondary, showViaProxy = showViaProxy, showTimestamp = showTimestamp, primaryColor = if (sentBubble) bubbleTextColor else MaterialTheme.colors.primary, errorColor = messageErrorColor(sentBubble))
        }
      }
    }
    else -> {
      @Composable
      fun VoiceRow(inlineMeta: (@Composable () -> Unit)?) {
        Column(Modifier.messageCard(), horizontalAlignment = Alignment.Start) {
          val sliderPadding = PaddingValues(start = DEFAULT_PADDING_HALF + 3.dp)
          val metaGrowth: (@Composable () -> Unit)? = if (LocalChatLayout.current == ChatLayoutMode.Terminal && !hasText && !showTimestamp && !playback.inProgress) {
            { AllSpeeds() }
          } else null
          VoiceControlsLayout(sliderPadding, keepsSliderLine = LocalChatLayout.current == ChatLayoutMode.Terminal && !hasText, metaGrowth) {
            VoiceMsgIndicator(file, audioPlaying.value, sent, false, progress, duration, brokenAudio, 1f, play, pause, longClick, receiveFile, sentBubble = sentBubble)
            DurationText(text, PaddingValues(start = 12.sp.toDp() * sizeMultiplier))
            Row { Slider(MaterialTheme.colors.background, sliderPadding) }
          }
          if (inlineMeta != null) {
            Row(Modifier.padding(top = 6.sp.toDp() * sizeMultiplier), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.spacedBy(8.dp)) {
              inlineMeta()
              if (playback.inProgress) {
                PlaybackSpeedButton(playback.speed, Alignment.CenterStart, onSpeedChanged) { AllSpeeds() }
              }
            }
          }
        }
      }
      val layout = LocalChatLayout.current
      if (hasText) VoiceRow(null) else ItemWithMeta(meta = {
        if (layout == ChatLayoutMode.Terminal) {
          TerminalVoiceMeta(ci, timedMessagesTTL, showViaProxy, showTimestamp, playback, onSpeedChanged)
        } else {
          CIMetaView(ci, timedMessagesTTL, metaColor = if (sentBubble) bubbleSecondaryColor else MaterialTheme.colors.secondary, showViaProxy = showViaProxy, showTimestamp = showTimestamp, primaryColor = if (sentBubble) bubbleTextColor else MaterialTheme.colors.primary, errorColor = messageErrorColor(sentBubble))
        }
      }, gapBelowCard = terminalReactionsGap(ci).toDp()) { VoiceRow(it) }
    }
  }
}

private val VOICE_SLIDER_MIN_WIDTH = 44.dp
private val VOICE_SLIDER_LINE_HEIGHT = 48.sp

@Composable
private fun VoiceControlsLayout(sliderPadding: PaddingValues, keepsSliderLine: Boolean, metaGrowth: (@Composable () -> Unit)? = null, content: @Composable () -> Unit) {
  Layout({ content(); metaGrowth?.invoke() }) { allMeasurables, constraints ->
    val loose = constraints.copy(minWidth = 0, minHeight = 0)
    val measurables = if (metaGrowth != null) allMeasurables.dropLast(1) else allMeasurables
    val growth = if (metaGrowth != null) allMeasurables.last().measure(loose).width else 0
    var controlsWidth = 0
    val controls = measurables.dropLast(1).map { measurable ->
      measurable.measure(loose.offset(horizontal = -controlsWidth)).also { controlsWidth += it.width }
    }
    val besideControls = loose.offset(horizontal = -controlsWidth)
    val sliderMinWidth = VOICE_SLIDER_MIN_WIDTH + sliderPadding.calculateLeftPadding(layoutDirection) + sliderPadding.calculateRightPadding(layoutDirection)
    val beside = besideControls.maxWidth - growth >= sliderMinWidth.roundToPx()
    val slider = measurables.last().measure(if (beside) besideControls else loose)
    val lineHeight = maxOf(controls.maxOf { it.height }, if (beside) slider.height else 0)
    val width = if (beside) controlsWidth + slider.width else max(controlsWidth, slider.width)
    val sliderLineHeight = if (keepsSliderLine) max(slider.height, VOICE_SLIDER_LINE_HEIGHT.toDp().roundToPx()) else slider.height
    layout(constraints.constrainWidth(width), constraints.constrainHeight(if (beside) lineHeight else lineHeight + sliderLineHeight)) {
      var x = 0
      controls.forEach {
        it.placeRelative(x, Alignment.CenterVertically.align(it.height, lineHeight))
        x += it.width
      }
      if (beside) {
        slider.placeRelative(x, Alignment.CenterVertically.align(slider.height, lineHeight))
      } else {
        slider.placeRelative(0, lineHeight)
      }
    }
  }
}

@Composable
private fun DurationText(
  text: State<String>,
  padding: PaddingValues,
  smallView: Boolean = false,
  color: Color = MaterialTheme.colors.secondary,
) {
  val minWidth = with(LocalDensity.current) { 45.sp.toDp() }
  Text(
    text.value,
    Modifier
      .padding(padding)
      .widthIn(min = minWidth),
    color = color,
    fontSize = if (smallView) 15.sp else 16.sp,
    maxLines = 1
  )
}

@Composable
fun PlaybackSpeedButton(speed: State<PlaybackSpeed>, alignment: Alignment, onSpeedChanged: (PlaybackSpeed) -> Unit, color: Color = MaterialTheme.colors.primary, reserve: @Composable () -> Unit) {
  val current = speed.value
  val showMenu = remember { mutableStateOf(false) }
  val showAllSpeeds = remember { mutableStateOf(false) }
  val description = stringResource(MR.strings.voice_playback_speed)
  Box {
    Layout({
      Box(Modifier.clearAndSetSemantics {}) { reserve() }
      Box(
        Modifier
          .combinedClickable(role = Role.Button, onClick = { onSpeedChanged(current.next) }, onLongClick = { showMenu.value = true })
          .onRightClick { showMenu.value = true }
          .semantics { contentDescription = description; stateDescription = current.text },
        contentAlignment = alignment
      ) {
        Box(Modifier.clearAndSetSemantics {}) { SpeedText(current, color) }
      }
    }) { measurables, constraints ->
      val box = measurables[0].measure(constraints.copy(minWidth = 0, minHeight = 0))
      val width = max(box.width, measurables[1].maxIntrinsicWidth(box.height))
      val label = measurables[1].measure(Constraints.fixed(width, box.height))
      layout(box.width, box.height) {
        box.place(0, 0)
        label.place(alignment.align(IntSize(width, box.height), IntSize(box.width, box.height), layoutDirection))
      }
    }
    DefaultDropdownMenu(showMenu) {
      PlaybackSpeed.main.forEach { SpeedItemAction(it, current, showMenu, onSpeedChanged) }
      ItemAction(stringResource(MR.strings.voice_playback_speed_more), onClick = {
        showMenu.value = false
        showAllSpeeds.value = true
      })
    }
    DefaultDropdownMenu(showAllSpeeds) {
      PlaybackSpeed.entries.forEach { SpeedItemAction(it, current, showAllSpeeds, onSpeedChanged) }
    }
  }
}

@Composable
fun AllSpeeds() {
  Box {
    PlaybackSpeed.entries.forEach { SpeedText(it, Color.Transparent) }
  }
}

@Composable
fun TerminalVoiceMeta(ci: ChatItem, timedMessagesTTL: Int?, showViaProxy: Boolean, showTimestamp: Boolean, playback: VoicePlayback, onSpeedChanged: (PlaybackSpeed) -> Unit, keepsWidth: Boolean = false) {
  when {
    playback.inProgress && showTimestamp -> Row(verticalAlignment = Alignment.CenterVertically) {
      CIMetaView(ci, timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp, timestampReplaced = true)
      Spacer(Modifier.width(4.dp))
      PlaybackSpeedButton(playback.speed, Alignment.CenterStart, onSpeedChanged) {
        Text(ci.meta.timestampText, color = Color.Transparent, fontSize = 12.sp, maxLines = 1)
      }
    }
    !showTimestamp && (playback.inProgress || keepsWidth) -> Row(verticalAlignment = Alignment.CenterVertically) {
      if (playback.inProgress) {
        PlaybackSpeedButton(playback.speed, Alignment.CenterEnd, onSpeedChanged) { AllSpeeds() }
      } else {
        Box(Modifier.clearAndSetSemantics {}) { AllSpeeds() }
      }
      CIMetaView(ci, timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
    }
    else -> CIMetaView(ci, timedMessagesTTL, showViaProxy = showViaProxy, showTimestamp = showTimestamp)
  }
}

@Composable
private fun SpeedText(speed: PlaybackSpeed, color: Color) {
  Text(speed.text, color = color, fontSize = 12.sp, maxLines = 1, softWrap = false)
}

@Composable
private fun SpeedItemAction(speed: PlaybackSpeed, current: PlaybackSpeed, showMenu: MutableState<Boolean>, onSpeedChanged: (PlaybackSpeed) -> Unit) {
  val select = {
    onSpeedChanged(speed)
    showMenu.value = false
  }
  if (speed == current) {
    ItemAction(speed.text, painterResource(MR.images.ic_check), color = MaterialTheme.colors.primary, onClick = select)
  } else {
    ItemAction(speed.text, onClick = select)
  }
}

@Composable
private fun PlayPauseButton(
  audioPlaying: Boolean,
  sent: Boolean,
  angle: Float,
  strokeWidth: Float,
  strokeColor: Color,
  enabled: Boolean,
  error: Boolean,
  sizeMultiplier: Float = 1f,
  play: () -> Unit,
  pause: () -> Unit,
  longClick: () -> Unit,
  icon: ImageResource = MR.images.ic_play_arrow_filled,
) {
  val layout = LocalChatLayout.current
  val sentColor = if (layout == ChatLayoutMode.Terminal) MaterialTheme.appColors.sentQuote else MaterialTheme.appColors.sentMessage
  val receivedColor = if (layout == ChatLayoutMode.Terminal) MaterialTheme.appColors.receivedQuote else MaterialTheme.appColors.receivedMessage
  val background = if (sent) sentColor else receivedColor
  val fallbackTint = if (!enabled) MaterialTheme.colors.secondary else MaterialTheme.colors.primary
  Surface(
    Modifier.drawRingModifier(angle, strokeColor, strokeWidth),
    color = background,
    shape = MaterialTheme.shapes.small.copy(CornerSize(percent = 50)),
    contentColor = bubbleContentColor(background, fallbackTint)
  ) {
    Box(
      Modifier
        .defaultMinSize(minWidth = 56.sp.toDp() * sizeMultiplier, minHeight = 56.sp.toDp() * sizeMultiplier)
        .combinedClickable(
          onClick = { if (!audioPlaying) play() else pause() },
          onLongClick = longClick
        )
        .onRightClick { longClick() },
      contentAlignment = Alignment.Center
    ) {
      Icon(
        if (audioPlaying) painterResource(MR.images.ic_pause_filled) else painterResource(icon),
        contentDescription = null,
        Modifier.size(36.sp.toDp() * sizeMultiplier),
        tint = if (error) WarningOrange else bubbleContentColor(background, fallbackTint)
      )
    }
  }
}

@Composable
private fun PlayablePlayPauseButton(
  audioPlaying: Boolean,
  sent: Boolean,
  hasText: Boolean,
  progress: State<Int>,
  duration: State<Int>,
  strokeWidth: Float,
  strokeColor: Color,
  error: Boolean,
  sizeMultiplier: Float = 1f,
  play: () -> Unit,
  pause: () -> Unit,
  longClick: () -> Unit,
  sentBubble: Boolean = false,
) {
  val angle = 360f * (progress.value.toDouble() / duration.value).toFloat()
  if (hasText) {
    Box(
      Modifier
        .defaultMinSize(minWidth = 56.sp.toDp() * sizeMultiplier, minHeight = 56.sp.toDp() * sizeMultiplier)
        .clip(MaterialTheme.shapes.small.copy(CornerSize(percent = 50)))
        .combinedClickable(onClick = { if (!audioPlaying) play() else pause() } )
        .drawRingModifier(angle, strokeColor, strokeWidth),
      contentAlignment = Alignment.Center
    ) {
      Icon(
        if (audioPlaying) painterResource(MR.images.ic_pause_filled) else painterResource(MR.images.ic_play_arrow_filled),
        contentDescription = null,
        Modifier.size(36.sp.toDp() * sizeMultiplier),
        tint = if (sentBubble) messageTextColor(true) else MaterialTheme.colors.primary
      )
    }
  } else {
    PlayPauseButton(audioPlaying, sent, angle, strokeWidth, strokeColor, true, error, sizeMultiplier, play, pause, longClick = longClick)
  }
}

@Composable
private fun VoiceMsgLoadingProgressIndicator(sizeMultiplier: Float, color: Color = if (isInDarkTheme()) FileDark else FileLight) {
  Box(
    Modifier
      .size(56.sp.toDp() * sizeMultiplier)
      .clip(RoundedCornerShape(4.sp.toDp() * sizeMultiplier)),
    contentAlignment = Alignment.Center
  ) {
    ProgressIndicator(sizeMultiplier, color)
  }
}

@Composable
private fun FileStatusIcon(
  sent: Boolean,
  icon: ImageResource,
  sizeMultiplier: Float,
  longClick: () -> Unit,
  onClick: () -> Unit,
) {
  val layout = LocalChatLayout.current
  val sentColor = if (layout == ChatLayoutMode.Terminal) MaterialTheme.appColors.sentQuote else MaterialTheme.appColors.sentMessage
  val receivedColor = if (layout == ChatLayoutMode.Terminal) MaterialTheme.appColors.receivedQuote else MaterialTheme.appColors.receivedMessage
  val background = if (sent) sentColor else receivedColor
  Surface(
    color = background,
    shape = MaterialTheme.shapes.small.copy(CornerSize(percent = 50)),
    contentColor = bubbleContentColor(background, MaterialTheme.colors.secondary)
  ) {
    Box(
      Modifier
        .defaultMinSize(minWidth = 56.sp.toDp() * sizeMultiplier, minHeight = 56.sp.toDp() * sizeMultiplier)
        .combinedClickable(
          onClick = onClick,
          onLongClick = longClick
        )
        .onRightClick { longClick() },
      contentAlignment = Alignment.Center
    ) {
      Icon(
        painterResource(icon),
        contentDescription = null,
        Modifier.size(36.sp.toDp() * sizeMultiplier),
        tint = bubbleContentColor(background, MaterialTheme.colors.secondary)
      )
    }
  }
}

@Composable
private fun VoiceMsgIndicator(
  file: CIFile?,
  audioPlaying: Boolean,
  sent: Boolean,
  hasText: Boolean,
  progress: State<Int>?,
  duration: State<Int>?,
  error: Boolean,
  sizeMultiplier: Float,
  play: () -> Unit,
  pause: () -> Unit,
  longClick: () -> Unit,
  receiveFile: (Long) -> Unit,
  sentBubble: Boolean = false,
) {
  val strokeWidth = with(LocalDensity.current) { 3.sp.toPx() } * sizeMultiplier
  val strokeColor = if (sentBubble) messageTextColor(true) else MaterialTheme.colors.primary
  when {
    file?.fileStatus is CIFileStatus.SndStored ->
      if (file.fileProtocol == FileProtocol.LOCAL && progress != null && duration != null) {
        PlayablePlayPauseButton(audioPlaying, sent, hasText, progress, duration, strokeWidth, strokeColor, error, sizeMultiplier, play, pause, longClick = longClick, sentBubble = sentBubble)
      } else {
        VoiceMsgLoadingProgressIndicator(sizeMultiplier, if (sentBubble) messageTextColor(true) else if (isInDarkTheme()) FileDark else FileLight)
      }
    file?.fileStatus is CIFileStatus.SndTransfer ->
      VoiceMsgLoadingProgressIndicator(sizeMultiplier, if (sentBubble) messageTextColor(true) else if (isInDarkTheme()) FileDark else FileLight)
    file != null && file.fileStatus is CIFileStatus.SndError ->
      FileStatusIcon(
        sent,
        MR.images.ic_close,
        sizeMultiplier,
        longClick,
        onClick = {
          showFileErrorAlert(file.fileStatus.sndFileError)
        }
      )
    file != null && file.fileStatus is CIFileStatus.SndWarning ->
      FileStatusIcon(
        sent,
        MR.images.ic_warning_filled,
        sizeMultiplier,
        longClick,
        onClick = {
          showFileErrorAlert(file.fileStatus.sndFileError, temporary = true)
        }
      )
    file?.fileStatus is CIFileStatus.RcvInvitation ->
      PlayPauseButton(audioPlaying, sent, 0f, strokeWidth, strokeColor, true, error, sizeMultiplier, { receiveFile(file.fileId) }, {}, longClick = longClick, icon = if (file.expired) MR.images.ic_close else MR.images.ic_play_arrow_filled)
    file?.fileStatus is CIFileStatus.RcvTransfer || file?.fileStatus is CIFileStatus.RcvAccepted ->
      VoiceMsgLoadingProgressIndicator(sizeMultiplier, if (sentBubble) messageTextColor(true) else if (isInDarkTheme()) FileDark else FileLight)
    file?.fileStatus is CIFileStatus.RcvAborted ->
      PlayPauseButton(audioPlaying, sent, 0f, strokeWidth, strokeColor, true, error, sizeMultiplier, { receiveFile(file.fileId) }, {}, longClick = longClick, icon = MR.images.ic_sync_problem)
    file != null && file.fileStatus is CIFileStatus.RcvError ->
      FileStatusIcon(
        sent,
        MR.images.ic_close,
        sizeMultiplier,
        longClick,
        onClick = {
          showFileErrorAlert(file.fileStatus.rcvFileError, file)
        }
      )
    file != null && file.fileStatus is CIFileStatus.RcvWarning ->
      FileStatusIcon(
        sent,
        MR.images.ic_warning_filled,
        sizeMultiplier,
        longClick,
        onClick = {
          showFileErrorAlert(file.fileStatus.rcvFileError, temporary = true)
        }
      )
    file != null && file.loaded && progress != null && duration != null ->
      PlayablePlayPauseButton(audioPlaying, sent, hasText, progress, duration, strokeWidth, strokeColor, error, sizeMultiplier, play, pause, longClick = longClick, sentBubble = sentBubble)
    else ->
      PlayPauseButton(audioPlaying, sent, 0f, strokeWidth, strokeColor, false, false, sizeMultiplier, {}, {}, longClick)
  }
}

fun Modifier.drawRingModifier(angle: Float, color: Color, strokeWidth: Float) = drawWithCache {
  val brush = Brush.linearGradient(
    0f to Color.Transparent,
    0f to color,
    start = Offset(0f, 0f),
    end = Offset(strokeWidth, strokeWidth),
    tileMode = TileMode.Clamp
  )
  onDrawWithContent {
    drawContent()
    drawArc(
      brush = brush,
      startAngle = -90f,
      sweepAngle = angle,
      useCenter = false,
      topLeft = Offset(strokeWidth / 2, strokeWidth / 2),
      size = Size(size.width - strokeWidth, size.height - strokeWidth),
      style = Stroke(width = strokeWidth, cap = StrokeCap.Square)
    )
  }
}

fun voiceMessageSizeBasedOnSquareSize(squareSize: Float): Float {
  val squareToCircleRatio = 0.935f
  return squareSize + squareSize * (1 - squareToCircleRatio)
}

@Composable
private fun ProgressIndicator(sizeMultiplier: Float, color: Color = if (isInDarkTheme()) FileDark else FileLight) {
  CircularProgressIndicator(
    Modifier.size(32.sp.toDp() * sizeMultiplier),
    color = color,
    strokeWidth = 4.sp.toDp() * sizeMultiplier
  )
}

@Composable
internal fun PreviewVoiceMessage(sent: Boolean, playing: Boolean, progressMs: Int, speed: PlaybackSpeed, hasText: Boolean = false, small: Boolean = false, itemTs: Instant = previewDate, showTimestamp: Boolean = true, status: CIStatus = if (sent) CIStatus.SndSent(SndCIStatusProgress.Complete) else CIStatus.RcvRead()) {
  val durationMs = 21_000
  val ci = ChatItem.getSampleData(1, if (sent) CIDirection.DirectSnd() else CIDirection.DirectRcv(), itemTs, "", status)
    .copy(content = if (sent) CIContent.SndMsgContent(MsgContent.MCVoice("", durationMs / 1000)) else CIContent.RcvMsgContent(MsgContent.MCVoice("", durationMs / 1000)))
  val file = CIFile.getSample(fileName = "voice.m4a", filePath = null, fileStatus = if (sent) CIFileStatus.SndComplete else CIFileStatus.RcvComplete)
  VoiceItemRow(ci, hasText, small) { sizeMultiplier, classicWithText ->
    VoiceLayout(
      file,
      ci,
      text = remember { mutableStateOf(durationText((if (playing || progressMs != 0) progressMs else durationMs) / 1000)) },
      playback = VoicePlayback(
        remember { mutableStateOf(playing) },
        remember { mutableStateOf(progressMs) },
        remember { mutableStateOf(durationMs) },
        remember { mutableStateOf(speed) },
      ),
      brokenAudio = false,
      sent = sent,
      hasText = hasText,
      classicWithText = classicWithText,
      timedMessagesTTL = null,
      showViaProxy = false,
      showTimestamp = showTimestamp,
      sizeMultiplier = sizeMultiplier,
      play = {},
      pause = {},
      longClick = {},
      receiveFile = {},
      onSpeedChanged = {},
      onProgressChanged = {},
      sentBubble = sent && !small && LocalChatLayout.current != ChatLayoutMode.Terminal
    )
  }
}

internal fun previewFramedVoiceItem(sent: Boolean, quote: String = "Hi", status: CIStatus = if (sent) CIStatus.SndSent(SndCIStatusProgress.Complete) else CIStatus.RcvRead()): ChatItem =
  ChatItem.getSampleData(
    1, if (sent) CIDirection.DirectSnd() else CIDirection.DirectRcv(), previewDate, "", status,
    quotedItem = CIQuote.getSample(1, previewDate, quote, chatDir = if (sent) CIDirection.DirectRcv() else CIDirection.DirectSnd()),
    file = CIFile.getSample(fileName = "voice.m4a", filePath = null, fileStatus = if (sent) CIFileStatus.SndComplete else CIFileStatus.RcvComplete)
  ).copy(content = if (sent) CIContent.SndMsgContent(MsgContent.MCVoice("", 21)) else CIContent.RcvMsgContent(MsgContent.MCVoice("", 21)))

@Composable
internal fun PreviewFramedVoice(sent: Boolean, playing: Boolean, quote: String = "Hi", showTimestamp: Boolean = true, status: CIStatus = if (sent) CIStatus.SndSent(SndCIStatusProgress.Complete) else CIStatus.RcvRead()) {
  val ci = previewFramedVoiceItem(sent, quote, status)
  val playback = VoicePlayback(
    remember { mutableStateOf(playing) },
    remember { mutableStateOf(if (playing) 8_000 else 0) },
    remember { mutableStateOf(21_000) },
    remember { mutableStateOf(PlaybackSpeed.X1_4) },
  )
  Box(Modifier.widthIn(max = if (LocalChatLayout.current == ChatLayoutMode.Terminal) Dp.Unspecified else 300.dp)) {
    FramedItemView(
      remember { ChatModel.ChatsContext(secondaryContextFilter = null) }, Chat.sampleData, ci,
      linkMode = SimplexLinkMode.DESCRIPTION, showViaProxy = false, showMenu = remember { mutableStateOf(false) }, showTimestamp = showTimestamp,
      receiveFile = {}, scrollToItemId = remember { mutableStateOf(null) }, voicePlayback = playback
    )
  }
}

@Preview
@Composable
fun PreviewFramedVoiceSpeed() {
  SimpleXTheme {
    BubblePreview {
      Column(Modifier.padding(12.dp), verticalArrangement = Arrangement.spacedBy(8.dp)) {
        for (sent in listOf(false, true)) {
          for (playing in listOf(false, true)) {
            Box(Modifier.fillMaxWidth(), contentAlignment = if (sent) Alignment.CenterEnd else Alignment.CenterStart) {
              PreviewFramedVoice(sent, playing)
            }
          }
        }
      }
    }
  }
}

@Preview
@Composable
fun PreviewVoiceMessages() {
  SimpleXTheme {
    BubblePreview {
      Column(Modifier.padding(horizontal = 12.dp), verticalArrangement = Arrangement.spacedBy(8.dp)) {
        PreviewVoiceMessage(sent = false, playing = false, progressMs = 0, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4)
        PreviewVoiceMessage(sent = false, playing = false, progressMs = 8_000, speed = PlaybackSpeed.X0_7)
        Box(Modifier.fillMaxWidth(), contentAlignment = Alignment.CenterEnd) {
          PreviewVoiceMessage(sent = true, playing = false, progressMs = 0, speed = PlaybackSpeed.X1)
        }
        Box(Modifier.fillMaxWidth(), contentAlignment = Alignment.CenterEnd) {
          PreviewVoiceMessage(sent = true, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4)
        }
      }
    }
  }
}

@Preview
@Composable
fun PreviewVoiceMessagesFramedAndSmall() {
  SimpleXTheme {
    BubblePreview {
      Column(Modifier.padding(horizontal = 12.dp), verticalArrangement = Arrangement.spacedBy(8.dp)) {
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4, hasText = true)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4, small = true)
      }
    }
  }
}

@Preview
@Composable
fun PreviewVoiceMessagesTerminalShortTime() {
  val itemTs = previewDate - 70.minutes
  SimpleXTheme {
    CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
      Column(verticalArrangement = Arrangement.spacedBy(8.dp)) {
        PreviewVoiceMessage(sent = false, playing = false, progressMs = 0, speed = PlaybackSpeed.X1, itemTs = itemTs)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X0_85, itemTs = itemTs)
        PreviewVoiceMessage(sent = true, playing = false, progressMs = 0, speed = PlaybackSpeed.X1, itemTs = itemTs)
        PreviewVoiceMessage(sent = true, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X0_85, itemTs = itemTs)
      }
    }
  }
}

@Preview
@Composable
fun PreviewVoiceMessagesTerminal() {
  SimpleXTheme {
    CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) {
      Column(verticalArrangement = Arrangement.spacedBy(8.dp)) {
        PreviewVoiceMessage(sent = false, playing = false, progressMs = 0, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = false, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4)
        PreviewVoiceMessage(sent = true, playing = false, progressMs = 0, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = true, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1)
        PreviewVoiceMessage(sent = true, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4)
        PreviewVoiceMessage(sent = true, playing = true, progressMs = 8_000, speed = PlaybackSpeed.X1_4, showTimestamp = false, status = CIStatus.SndSent(SndCIStatusProgress.Partial))
        PreviewFramedVoice(sent = false, playing = true)
      }
    }
  }
}
