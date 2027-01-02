package chat.simplex.common.ui.theme

import androidx.compose.material.Colors
import androidx.compose.ui.graphics.Color

// Material You surface container roles derived from the platform dynamic palette.
data class DynamicSurfaceColors(
  val containerLowest: Color,
  val containerLow: Color,
  val container: Color,
  val containerHigh: Color,
  val containerHighest: Color,
  val surfaceVariant: Color,
  val onSurfaceVariant: Color,
  val outline: Color,
  val outlineVariant: Color,
)

class DynamicColorPalette(
  val colors: Colors,
  val appColors: AppColors,
  val surfaces: DynamicSurfaceColors,
)

// True only on platforms that expose a wallpaper-based Material You palette (Android 12+).
expect fun isDynamicColorsAvailable(): Boolean

// Returns null when dynamic colors are unavailable, so callers fall back to the stock SimpleX palette.
expect fun dynamicColorPalette(isDark: Boolean): DynamicColorPalette?
