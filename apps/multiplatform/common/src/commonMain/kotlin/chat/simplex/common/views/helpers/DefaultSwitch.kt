package chat.simplex.common.views.helpers

import androidx.compose.animation.animateColorAsState
import androidx.compose.animation.core.animateDpAsState
import androidx.compose.foundation.background
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.offset
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.selection.toggleable
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.material.MaterialTheme
import androidx.compose.material.ripple
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.remember
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.alpha
import androidx.compose.ui.draw.clip
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.CornerRadius
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.unit.dp
import chat.simplex.common.ui.theme.onSurfaceVariantColor
import chat.simplex.common.ui.theme.outlineColor
import chat.simplex.common.ui.theme.surfaceVariantColor

// Material 3 switch matching Molly's SwitchDefaults styling.
@Composable
fun DefaultSwitch(
  checked: Boolean,
  onCheckedChange: ((Boolean) -> Unit)?,
  modifier: Modifier = Modifier,
  enabled: Boolean = true,
  interactionSource: MutableInteractionSource = remember { MutableInteractionSource() },
  colors: SwitchColors? = null,
) {
  val trackColor by animateColorAsState(
    if (checked) MaterialTheme.colors.primary else surfaceVariantColor()
  )
  val thumbColor by animateColorAsState(
    if (checked) MaterialTheme.colors.onPrimary else outlineColor()
  )
  val borderColor by animateColorAsState(
    if (checked) Color.Transparent else outlineColor()
  )
  val thumbSize by animateDpAsState(if (checked) 24.dp else 16.dp)
  val thumbOffset by animateDpAsState(if (checked) 24.dp else 8.dp)
  val trackWidth = 52.dp
  val trackHeight = 32.dp

  Box(
    modifier
      .size(trackWidth, trackHeight)
      .alpha(if (enabled) 1f else 0.38f)
      .toggleable(
        value = checked,
        enabled = enabled && onCheckedChange != null,
        role = Role.Switch,
        interactionSource = interactionSource,
        indication = ripple(bounded = false, radius = 24.dp)
      ) { onCheckedChange?.invoke(it) }
      .drawBehind {
        val corner = CornerRadius(size.height / 2, size.height / 2)
        drawRoundRect(color = trackColor, cornerRadius = corner)
        if (borderColor != Color.Transparent) {
          val stroke = 2.dp.toPx()
          drawRoundRect(
            color = borderColor,
            topLeft = Offset(stroke / 2, stroke / 2),
            size = androidx.compose.ui.geometry.Size(size.width - stroke, size.height - stroke),
            cornerRadius = CornerRadius((size.height - stroke) / 2, (size.height - stroke) / 2),
            style = Stroke(stroke)
          )
        }
      },
    contentAlignment = Alignment.CenterStart
  ) {
    Box(
      Modifier
        .offset(x = thumbOffset)
        .size(thumbSize)
        .clip(CircleShape)
        .background(thumbColor)
    )
  }
}

// Kept for source compatibility with existing callers that passed SwitchDefaults.colors(...).
typealias SwitchColors = androidx.compose.material.SwitchColors
