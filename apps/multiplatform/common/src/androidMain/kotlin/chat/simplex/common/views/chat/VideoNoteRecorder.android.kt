package chat.simplex.common.views.chat

import android.Manifest
import android.content.pm.PackageManager
import android.net.Uri
import android.util.Log
import android.view.ViewGroup
import androidx.camera.core.CameraSelector
import androidx.camera.core.Preview
import androidx.camera.lifecycle.ProcessCameraProvider
import androidx.camera.video.*
import androidx.camera.view.PreviewView
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.background
import androidx.compose.foundation.border
import androidx.compose.foundation.clickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.geometry.Size
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.platform.LocalLifecycleOwner
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import androidx.compose.ui.viewinterop.AndroidView
import androidx.core.content.ContextCompat
import chat.simplex.common.helpers.toURI
import chat.simplex.common.model.durationText
import chat.simplex.common.platform.TAG
import chat.simplex.common.platform.resizeImageToStrSize
import chat.simplex.common.platform.tmpDir
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import com.google.common.util.concurrent.ListenableFuture
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import kotlinx.coroutines.withContext
import java.io.File
import java.net.URI

private const val VIDEO_NOTE_MAX_MS = 60_000L
private const val VIDEO_NOTE_MIN_MS = 1_000L
private val VIDEO_NOTE_SIZE = 240.dp

@Composable
fun VideoNoteRecorder(close: () -> Unit, onRecorded: (URI, String, Int) -> Unit) {
  val context = LocalContext.current
  val lifecycleOwner = LocalLifecycleOwner.current
  val scope = rememberCoroutineScope()
  val previewView = remember {
    PreviewView(context).apply {
      scaleType = PreviewView.ScaleType.FILL_CENTER
      layoutParams = ViewGroup.LayoutParams(ViewGroup.LayoutParams.MATCH_PARENT, ViewGroup.LayoutParams.MATCH_PARENT)
      implementationMode = PreviewView.ImplementationMode.COMPATIBLE
    }
  }
  val cameraProviderFuture by produceState<ListenableFuture<ProcessCameraProvider>?>(initialValue = null) {
    value = ProcessCameraProvider.getInstance(context)
  }
  var lensFacing by remember { mutableStateOf(CameraSelector.LENS_FACING_FRONT) }
  val cameraSelector = remember(lensFacing) {
    CameraSelector.Builder().requireLensFacing(lensFacing).build()
  }
  val recorder = remember {
    Recorder.Builder()
      .setQualitySelector(QualitySelector.from(Quality.SD, FallbackStrategy.lowerQualityOrHigherThan(Quality.SD)))
      .build()
  }
  val videoCapture = remember(recorder) { VideoCapture.withOutput(recorder) }
  var recording by remember { mutableStateOf<Recording?>(null) }
  var startedAt by remember { mutableStateOf(0L) }
  var elapsed by remember { mutableStateOf(0L) }
  val outputFile = remember { File.createTempFile("videoNote_", ".mp4", tmpDir).apply { deleteOnExit() } }
  val currentRecording by rememberUpdatedState(recording)
  var closing by remember { mutableStateOf(false) }

  DisposableEffect(Unit) {
    onDispose {
      closing = true
      currentRecording?.stop()
      runCatching { cameraProviderFuture?.get()?.unbindAll() }
    }
  }

  LaunchedEffect(cameraProviderFuture, cameraSelector) {
    val future = cameraProviderFuture ?: return@LaunchedEffect
    val provider = withContext(Dispatchers.IO) { runCatching { future.get() }.getOrNull() } ?: return@LaunchedEffect
    val preview = Preview.Builder().build().also { it.surfaceProvider = previewView.surfaceProvider }
    try {
      provider.unbindAll()
      provider.bindToLifecycle(lifecycleOwner, cameraSelector, preview, videoCapture)
    } catch (e: Exception) {
      Log.e(TAG, "VideoNoteRecorder: unable to bind camera: ${e.message}")
      AlertManager.shared.showAlertMsg(MR.strings.video_message_recording_failed, null)
    }
  }

  LaunchedEffect(recording) {
    if (recording == null) return@LaunchedEffect
    while (true) {
      delay(100)
      elapsed = System.currentTimeMillis() - startedAt
      if (elapsed >= VIDEO_NOTE_MAX_MS) {
        recording?.stop()
      }
    }
  }

  fun startRecording() {
    if (recording != null) return
    outputFile.delete()
    var pending = recorder.prepareRecording(context, FileOutputOptions.Builder(outputFile).build())
    if (ContextCompat.checkSelfPermission(context, Manifest.permission.RECORD_AUDIO) == PackageManager.PERMISSION_GRANTED) {
      pending = runCatching { pending.withAudioEnabled() }.getOrDefault(pending)
    }
    startedAt = System.currentTimeMillis()
    elapsed = 0
    val started = runCatching {
      pending.start(ContextCompat.getMainExecutor(context)) { event ->
        if (event is VideoRecordEvent.Finalize) {
          val wasRecording = recording != null
          val closeAfter = closing
          recording = null
          elapsed = System.currentTimeMillis() - startedAt
          val failed = event.hasError()
          if (failed) Log.e(TAG, "VideoNoteRecorder: recording failed: ${event.error} ${event.cause?.message}")
          when {
            !wasRecording -> outputFile.delete()
            closeAfter -> {
              outputFile.delete()
              close()
            }
            failed -> {
              outputFile.delete()
              AlertManager.shared.showAlertMsg(MR.strings.video_message_recording_failed, null)
            }
            elapsed < VIDEO_NOTE_MIN_MS -> {
              outputFile.delete()
              AlertManager.shared.showAlertMsg(MR.strings.video_message_too_short, null)
            }
            else -> scope.launch {
              val uri = Uri.fromFile(outputFile).toURI()
              val res = getBitmapFromVideo(uri, timestamp = 0L, random = false, withAlertOnException = true)
              val preview = res.preview?.let { resizeImageToStrSize(it, maxDataSize = 14000) }
              if (preview == null) {
                showVideoDecodingException()
              } else {
                val durationMs = res.duration?.takeIf { it > 0 } ?: elapsed
                onRecorded(uri, preview, (durationMs / 1000).toInt())
                close()
              }
            }
          }
        }
      }
    }.getOrNull()
    if (started == null) {
      AlertManager.shared.showAlertMsg(MR.strings.video_message_recording_failed, null)
    }
    recording = started
  }

  val recordingNow = recording != null
  Box(Modifier.fillMaxSize().background(Color.Black)) {
    Box(Modifier.fillMaxWidth().fillMaxHeight(0.85f), contentAlignment = Alignment.Center) {
      Box(Modifier.size(VIDEO_NOTE_SIZE + 24.dp), contentAlignment = Alignment.Center) {
        Box(Modifier.size(VIDEO_NOTE_SIZE).clip(CircleShape)) {
          AndroidView(factory = { previewView }, modifier = Modifier.fillMaxSize())
        }
        if (recordingNow) {
          Canvas(Modifier.size(VIDEO_NOTE_SIZE + 24.dp)) {
            val stroke = 6.dp.toPx()
            val progress = (elapsed.toFloat() / VIDEO_NOTE_MAX_MS).coerceIn(0f, 1f)
            drawArc(
              Color.Red,
              startAngle = -90f,
              sweepAngle = 360f * progress,
              useCenter = false,
              topLeft = Offset(stroke / 2, stroke / 2),
              size = Size(size.width - stroke, size.height - stroke),
              style = Stroke(width = stroke)
            )
          }
        }
      }
    }
    Text(
      if (recordingNow) durationText((elapsed / 1000).toInt()) else stringResource(MR.strings.video_message_start_recording),
      color = Color.White,
      fontSize = 15.sp,
      modifier = Modifier.align(Alignment.TopCenter).padding(top = 24.dp).padding(horizontal = 56.dp)
    )
    Row(
      Modifier.align(Alignment.BottomCenter).padding(bottom = 40.dp).fillMaxWidth(),
      horizontalArrangement = Arrangement.Center,
      verticalAlignment = Alignment.CenterVertically
    ) {
      if (!recordingNow) {
        IconButton({ lensFacing = if (lensFacing == CameraSelector.LENS_FACING_FRONT) CameraSelector.LENS_FACING_BACK else CameraSelector.LENS_FACING_FRONT }) {
          Icon(painterResource(MR.images.ic_flip_camera_android_filled), stringResource(MR.strings.video_message_flip_camera), tint = Color.White)
        }
        Spacer(Modifier.width(32.dp))
      }
      Box(
        Modifier
          .size(72.dp)
          .border(4.dp, Color.White, CircleShape)
          .padding(6.dp)
          .clip(CircleShape)
          .background(if (recordingNow) Color.White else Color.Red)
          .clickable { if (recordingNow) recording?.stop() else startRecording() },
        contentAlignment = Alignment.Center
      ) {
        if (recordingNow) {
          Icon(painterResource(MR.images.ic_stop_filled), stringResource(MR.strings.video_message_recording), tint = Color.Red)
        }
      }
    }
    IconButton(
      onClick = {
        if (recordingNow) {
          closing = true
          recording?.stop()
        } else {
          close()
        }
      },
      modifier = Modifier.align(Alignment.TopStart).padding(8.dp)
    ) {
      Icon(painterResource(MR.images.ic_close), null, tint = Color.White)
    }
  }
}