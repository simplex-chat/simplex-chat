package chat.simplex.common.views.chat.item

import android.view.View
import androidx.compose.foundation.Image
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.painter.BitmapPainter
import androidx.compose.ui.layout.ContentScale
import androidx.compose.ui.viewinterop.AndroidView
import androidx.core.view.isVisible
import chat.simplex.common.model.CryptoFile
import chat.simplex.common.platform.VideoPlayer
import chat.simplex.common.platform.rememberAnimatedImage
import chat.simplex.res.*
import com.google.android.exoplayer2.ui.AspectRatioFrameLayout
import com.google.android.exoplayer2.ui.StyledPlayerView
import dev.icerock.moko.resources.compose.stringResource

@Composable
actual fun FullScreenImageView(modifier: Modifier, file: CryptoFile, animated: Boolean, imageBitmap: ImageBitmap, onZoom: (Float) -> Unit) {
  Image(
    BitmapPainter(if (animated) rememberAnimatedImage(file, imageBitmap) else imageBitmap),
    contentDescription = stringResource(MR.strings.image_descr),
    contentScale = ContentScale.Fit,
    modifier = modifier,
  )
}

@Composable
actual fun FullScreenVideoView(player: VideoPlayer, modifier: Modifier, close: () -> Unit) {
  AndroidView(
    factory = { ctx ->
      StyledPlayerView(ctx).apply {
        resizeMode = if (ctx.resources.configuration.screenWidthDp > ctx.resources.configuration.screenHeightDp) {
          AspectRatioFrameLayout.RESIZE_MODE_FIXED_HEIGHT
        } else {
          AspectRatioFrameLayout.RESIZE_MODE_FIXED_WIDTH
        }
        setShowPreviousButton(false)
        setShowNextButton(false)
        setShowSubtitleButton(false)
        setShowVrButton(false)
        controllerAutoShow = false
        findViewById<View>(com.google.android.exoplayer2.R.id.exo_controls_background).setBackgroundColor(Color.Black.copy(alpha = 0.3f).toArgb())
        findViewById<View>(com.google.android.exoplayer2.R.id.exo_settings).isVisible = false
        this.player = player.player
      }
    },
    modifier
  )
}
