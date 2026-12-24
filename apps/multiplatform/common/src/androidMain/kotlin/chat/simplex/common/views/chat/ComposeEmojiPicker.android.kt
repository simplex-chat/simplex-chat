package chat.simplex.common.views.chat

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
import chat.simplex.common.ui.theme.onSurfaceVariantColor
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource

// Android keyboards have their own emoji panel; keep Molly's emoji toggle in place and let it
// return focus to the compose field.
@Composable
actual fun ComposeEmojiButton(pickerShown: MutableState<Boolean>, enabled: Boolean, onEmoji: (String) -> Unit) {
  val interactionSource = remember { MutableInteractionSource() }
  val tint = onSurfaceVariantColor()
  Box(
    Modifier
      .size(44.dp)
      .clip(CircleShape)
      .clickable(
        onClick = { pickerShown.value = !pickerShown.value },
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
