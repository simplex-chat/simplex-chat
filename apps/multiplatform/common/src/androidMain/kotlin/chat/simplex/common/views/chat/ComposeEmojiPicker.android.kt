package chat.simplex.common.views.chat

import android.view.ViewGroup
import androidx.compose.foundation.clickable
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.clip
import androidx.compose.ui.unit.dp
import androidx.compose.ui.viewinterop.AndroidView
import androidx.emoji2.emojipicker.EmojiPickerView
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.ui.theme.DEFAULT_PADDING_HALF
import chat.simplex.common.ui.theme.onSurfaceVariantColor
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource

@Composable
actual fun ComposeEmojiButton(pickerShown: MutableState<Boolean>, enabled: Boolean, onEmoji: (String) -> Unit) {
  val interactionSource = remember { MutableInteractionSource() }
  val tint = onSurfaceVariantColor()
  Box(
    Modifier
      .size(44.dp)
      .clip(CircleShape)
      .clickable(
        onClick = {
          if (enabled) {
            pickerShown.value = true
            ModalManager.start.showModalCloseable { close ->
              DisposableEffect(Unit) {
                onDispose { pickerShown.value = false }
              }
              ComposeEmojiPickerModal { emoji ->
                onEmoji(emoji)
                close()
              }
            }
          }
        },
        enabled = enabled,
        interactionSource = interactionSource,
        indication = ripple(bounded = true)
      ),
    contentAlignment = Alignment.Center
  ) {
    Icon(
      painterResource(MR.images.ic_emoji),
      contentDescription = stringResource(MR.strings.icon_descr_emoji),
      tint = if (enabled) tint else tint.copy(alpha = 0.38f),
      modifier = Modifier.size(24.dp)
    )
  }
}

@Composable
private fun ComposeEmojiPickerModal(onEmoji: (String) -> Unit) {
  val oneHandUI = remember { appPrefs.oneHandUI.state }
  val topPaddingToContent = topPaddingToContent(false)

  Column(
    modifier = Modifier.fillMaxSize().navigationBarsPadding().padding(
      start = DEFAULT_PADDING_HALF,
      end = DEFAULT_PADDING_HALF,
      top = if (oneHandUI.value) WindowInsets.statusBars.asPaddingValues().calculateTopPadding() else topPaddingToContent,
      bottom = if (oneHandUI.value) WindowInsets.navigationBars.asPaddingValues().calculateBottomPadding() + AppBarHeight * fontSizeSqrtMultiplier else 0.dp
    ),
  ) {
    AndroidView(
      factory = { context ->
        EmojiPickerView(context).apply {
          emojiGridColumns = 10
          layoutParams = ViewGroup.LayoutParams(
            ViewGroup.LayoutParams.MATCH_PARENT,
            ViewGroup.LayoutParams.MATCH_PARENT
          )
          setOnEmojiPickedListener { pickedEmoji ->
            onEmoji(pickedEmoji.emoji)
          }
        }
      }
    )
  }
}
