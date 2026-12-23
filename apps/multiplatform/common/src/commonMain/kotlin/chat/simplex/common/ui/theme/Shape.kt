package chat.simplex.common.ui.theme

import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.material.Shapes
import androidx.compose.ui.unit.dp

// Material 3 shape scale used by Molly: 4 / 8 / 12 / 16 / 28 dp.
val Shapes = Shapes(
  small = RoundedCornerShape(8.dp),
  medium = RoundedCornerShape(12.dp),
  large = RoundedCornerShape(16.dp)
)

val ExtraLargeShape = RoundedCornerShape(28.dp)
