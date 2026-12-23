package chat.simplex.common.ui.theme

import android.os.Build
import androidx.compose.material.darkColors
import androidx.compose.material.lightColors
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.lerp
import chat.simplex.common.platform.androidAppContext

actual fun isDynamicColorsAvailable(): Boolean = Build.VERSION.SDK_INT >= Build.VERSION_CODES.S

private fun systemColor(resId: Int): Color = Color(androidAppContext.getColor(resId))

actual fun dynamicColorPalette(isDark: Boolean): DynamicColorPalette? {
  if (Build.VERSION.SDK_INT < Build.VERSION_CODES.S) return null
  return try {
    val primary: Color
    val primaryContainer: Color
    val onPrimaryContainer: Color
    val secondary: Color
    val secondaryContainer: Color
    val onSecondaryContainer: Color
    val background: Color
    val onBackground: Color
    val surfaceVariant: Color
    val onSurfaceVariant: Color
    val outline: Color
    val outlineVariant: Color
    val onPrimary: Color
    val onSecondary: Color
    val error: Color
    val onError: Color

    if (!isDark) {
      primary = systemColor(android.R.color.system_accent1_600)
      primaryContainer = systemColor(android.R.color.system_accent1_100)
      onPrimaryContainer = systemColor(android.R.color.system_accent1_900)
      secondary = systemColor(android.R.color.system_accent2_600)
      secondaryContainer = systemColor(android.R.color.system_accent2_100)
      onSecondaryContainer = systemColor(android.R.color.system_accent2_900)
      background = systemColor(android.R.color.system_neutral1_50)
      onBackground = systemColor(android.R.color.system_neutral1_900)
      surfaceVariant = systemColor(android.R.color.system_neutral2_100)
      onSurfaceVariant = systemColor(android.R.color.system_neutral2_700)
      outline = systemColor(android.R.color.system_neutral2_500)
      outlineVariant = systemColor(android.R.color.system_neutral2_300)
      onPrimary = Color.White
      onSecondary = Color.White
      error = MollyErrorLight
      onError = MollyOnErrorLight
    } else {
      primary = systemColor(android.R.color.system_accent1_200)
      primaryContainer = systemColor(android.R.color.system_accent1_700)
      onPrimaryContainer = systemColor(android.R.color.system_accent1_100)
      secondary = systemColor(android.R.color.system_accent2_200)
      secondaryContainer = systemColor(android.R.color.system_accent2_700)
      onSecondaryContainer = systemColor(android.R.color.system_accent2_100)
      background = systemColor(android.R.color.system_neutral1_900)
      onBackground = systemColor(android.R.color.system_neutral1_100)
      surfaceVariant = systemColor(android.R.color.system_neutral2_700)
      onSurfaceVariant = systemColor(android.R.color.system_neutral2_200)
      outline = systemColor(android.R.color.system_neutral2_400)
      outlineVariant = systemColor(android.R.color.system_neutral2_600)
      onPrimary = systemColor(android.R.color.system_accent1_800)
      onSecondary = systemColor(android.R.color.system_accent2_800)
      error = MollyErrorDark
      onError = MollyOnErrorDark
    }

    // Derive the five surface container levels from the dynamic neutral surface so
    // cards, sheets, bubbles and inputs keep their M3 tonal separation.
    val surface = background
    val containerLowest: Color
    val containerLow: Color
    val container: Color
    val containerHigh: Color
    val containerHighest: Color
    if (!isDark) {
      containerLowest = systemColor(android.R.color.system_neutral1_0)
      containerLow = lerp(surface, onBackground, 0.035f)
      container = lerp(surface, onBackground, 0.055f)
      containerHigh = lerp(surface, onBackground, 0.08f)
      containerHighest = lerp(surface, onBackground, 0.10f)
    } else {
      containerLowest = lerp(surface, Color.Black, 0.22f)
      containerLow = lerp(surface, onBackground, 0.035f)
      container = lerp(surface, onBackground, 0.065f)
      containerHigh = lerp(surface, onBackground, 0.095f)
      containerHighest = lerp(surface, onBackground, 0.125f)
    }

    val colors = if (!isDark) {
      lightColors(
        primary = primary,
        primaryVariant = primary,
        secondary = secondary,
        secondaryVariant = secondary,
        background = background,
        surface = surface,
        error = error,
        onPrimary = onPrimary,
        onSecondary = onSecondary,
        onBackground = onBackground,
        onSurface = onBackground,
        onError = onError,
      )
    } else {
      darkColors(
        primary = primary,
        primaryVariant = primary,
        secondary = secondary,
        secondaryVariant = secondary,
        background = background,
        surface = surface,
        error = error,
        onPrimary = onPrimary,
        onSecondary = onSecondary,
        onBackground = onBackground,
        onSurface = onBackground,
        onError = onError,
      )
    }

    // Bubble colors follow the dynamic roles: outgoing bubbles use the saturated
    // container in dark mode so message text stays readable, and the accent in light.
    val sentMessage = if (isDark) containerHigh else primary
    val sentQuote = if (isDark) lerp(containerHigh, onBackground, 0.10f) else lerp(primary, Color.Black, 0.18f)
    val receivedMessage = containerHigh
    val receivedQuote = lerp(containerHigh, onBackground, if (isDark) 0.09f else 0.06f)

    val appColors = AppColors(
      title = primary,
      primaryVariant2 = primaryContainer,
      sentMessage = sentMessage,
      sentQuote = sentQuote,
      receivedMessage = receivedMessage,
      receivedQuote = receivedQuote,
    )
    val surfaces = DynamicSurfaceColors(
      containerLowest = containerLowest,
      containerLow = containerLow,
      container = container,
      containerHigh = containerHigh,
      containerHighest = containerHighest,
      surfaceVariant = surfaceVariant,
      onSurfaceVariant = onSurfaceVariant,
      outline = outline,
      outlineVariant = outlineVariant,
    )
    DynamicColorPalette(colors, appColors, surfaces)
  } catch (e: Exception) {
    null
  }
}
