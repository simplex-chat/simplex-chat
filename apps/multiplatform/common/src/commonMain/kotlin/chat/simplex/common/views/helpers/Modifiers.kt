package chat.simplex.common.views.helpers

import androidx.compose.foundation.focusGroup
import androidx.compose.foundation.gestures.Orientation
import androidx.compose.foundation.layout.offset
import androidx.compose.foundation.layout.size
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.focusProperties
import androidx.compose.ui.focus.onFocusChanged
import androidx.compose.ui.layout.layout
import androidx.compose.ui.platform.LocalFocusManager
import androidx.compose.ui.platform.LocalLayoutDirection
import androidx.compose.ui.unit.Constraints
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.IntOffset
import androidx.compose.ui.unit.LayoutDirection
import kotlin.math.roundToInt

fun Modifier.centeredIn(size: Dp): Modifier =
  size(size).layout { measurable, constraints ->
    val box = constraints.maxWidth
    val inset = box / 12
    val placeable = measurable.measure(Constraints.fixed(box - 2 * inset, box - 2 * inset))
    layout(box, box) {
      placeable.place(inset, inset)
    }
  }

fun Modifier.badgeLayout() =
  layout { measurable, constraints ->
    val placeable = measurable.measure(constraints)

    // based on the expectation of only one line of text
    val minPadding = placeable.height / 4

    val width = maxOf(placeable.width + minPadding, placeable.height)
    layout(width, placeable.height) {
      placeable.place((width - placeable.width) / 2, 0)
    }
  }

@Composable
fun Modifier.unfocusableWhile(hidden: Boolean): Modifier {
  val focusManager = LocalFocusManager.current
  val hasFocus = remember { mutableStateOf(false) }
  LaunchedEffect(hidden) { if (hidden && hasFocus.value) focusManager.clearFocus() }
  return onFocusChanged { hasFocus.value = it.hasFocus }
    .focusProperties { onEnter = { if (hidden) cancelFocusChange() } }
    .focusGroup()
}

@Composable
fun SwipeToDismissModifier(
  state: DismissState,
  directions: Set<DismissDirection> = setOf(DismissDirection.EndToStart, DismissDirection.StartToEnd),
  swipeDistance: Float,
): Modifier {
  val isRtl = LocalLayoutDirection.current == LayoutDirection.Rtl
  val anchors = mutableMapOf(0f to DismissValue.Default)
  if (DismissDirection.StartToEnd in directions) anchors += swipeDistance to DismissValue.DismissedToEnd
  if (DismissDirection.EndToStart in directions) anchors += -swipeDistance to DismissValue.DismissedToStart
  return Modifier.swipeable(
    state = state,
    anchors = anchors,
    thresholds = { _, _ -> FractionalThreshold(0.99f) },
    orientation = Orientation.Horizontal,
    reverseDirection = isRtl,
  ).offset { IntOffset(state.offset.value.roundToInt(), 0) }
}
