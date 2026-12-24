package chat.simplex.common.ui.theme

import androidx.compose.material.LocalContentColor
import androidx.compose.material.MaterialTheme
import androidx.compose.runtime.Composable
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.colorspace.ColorSpaces
import kotlin.math.cos
import kotlin.math.sin

fun oklch(L: Float, C: Float, H: Float, alpha: Float = 1f): Color {
  val hRad = H * (Math.PI.toFloat() / 180f)
  return Color(L, C * cos(hRad), C * sin(hRad), alpha, ColorSpaces.Oklab)
}

val Indigo = Color(0xFF9966FF)
val SimplexBlue = Color(0, 136, 255, 255)  // If this value changes also need to update #0088ff in string resource files

// Material Design 3 color scheme with SimpleX blue accent palette.
val M3PrimaryLight = Color(0xFF2C58C3)
val M3OnPrimaryLight = Color(0xFFFFFFFF)
val M3PrimaryContainerLight = Color(0xFFD2DFFB)
val M3OnPrimaryContainerLight = Color(0xFF051845)
val M3SecondaryLight = Color(0xFF586071)
val M3OnSecondaryLight = Color(0xFFFFFFFF)
val M3SecondaryContainerLight = Color(0xFFDCE5F9)
val M3OnSecondaryContainerLight = Color(0xFF151D2C)
val M3BackgroundLight = Color(0xFFFBFCFF)
val M3SurfaceLight = Color(0xFFFBFCFF)
val M3SurfaceVariantLight = Color(0xFFE7EBF3)
val M3SurfaceContainerLowestLight = Color(0xFFFFFFFF)
val M3SurfaceContainerLowLight = Color(0xFFF2F5F9)
val M3SurfaceContainerLight = Color(0xFFEDF0F6)
val M3SurfaceContainerHighLight = Color(0xFFE8ECF4)
val M3SurfaceContainerHighestLight = Color(0xFFE6EAF3)
val M3OnBackgroundLight = Color(0xFF1B1D1D)
val M3OnSurfaceLight = Color(0xFF1B1B1D)
val M3OnSurfaceVariantLight = Color(0xFF545863)
val M3OutlineLight = Color(0xFF808389)
val M3OutlineVariantLight = Color(0xFFBBBFC8)
val M3ErrorLight = Color(0xFFBA1B1B)
val M3OnErrorLight = Color(0xFFFFFFFF)
val M3ErrorContainerLight = Color(0xFFFFDAD4)
val M3OnErrorContainerLight = Color(0xFF410002)

val M3PrimaryDark = Color(0xFFB6C5FA)
val M3OnPrimaryDark = Color(0xFF1E2438)
val M3PrimaryContainerDark = Color(0xFF464B5C)
val M3OnPrimaryContainerDark = Color(0xFFDBE1FC)
val M3SecondaryDark = Color(0xFFC1C6DD)
val M3OnSecondaryDark = Color(0xFF2A3042)
val M3SecondaryContainerDark = Color(0xFF414659)
val M3OnSecondaryContainerDark = Color(0xFFDCE1F9)
val M3BackgroundDark = Color(0xFF1B1C1F)
val M3SurfaceDark = Color(0xFF1B1C1F)
val M3SurfaceVariantDark = Color(0xFF303133)
val M3SurfaceContainerLowestDark = Color(0xFF151618)
val M3SurfaceContainerLowDark = Color(0xFF23242A)
val M3SurfaceContainerDark = Color(0xFF272A31)
val M3SurfaceContainerHighDark = Color(0xFF2C2F37)
val M3SurfaceContainerHighestDark = Color(0xFF2E3039)
val M3OnBackgroundDark = Color(0xFFE2E1E5)
val M3OnSurfaceDark = Color(0xFFE2E1E5)
val M3OnSurfaceVariantDark = Color(0xFFBEBFC5)
val M3OutlineDark = Color(0xFF5C5E65)
val M3OutlineVariantDark = Color(0xFF4D5059)
val M3ErrorDark = Color(0xFFFFB4A9)
val M3OnErrorDark = Color(0xFF690005)
val M3ErrorContainerDark = Color(0xFF930006)
val M3OnErrorContainerDark = Color(0xFFFFDAD6)

val M3SentBubbleLight = Color(0xFF2C58C3)
val M3SentQuoteLight = Color(0xFF2349A6)
val M3ReceivedBubbleLight = Color(0xFFE8ECF4)
val M3ReceivedQuoteLight = Color(0xFFD7DFEA)
val M3SentBubbleDark = Color(0xFF315FD1)
val M3SentQuoteDark = Color(0xFF2547A0)
val M3ReceivedBubbleDark = Color(0xFF2C2F37)
val M3ReceivedQuoteDark = Color(0xFF393E4D)
val SimplexGreen = Color(77, 218, 103, 255)
val SecretColor = Color(0x40808080)
val LightGray = Color(241, 242, 246, 255)
val DarkGray = Color(43, 44, 46, 255)
val HighOrLowlight = Color(139, 135, 134, 255)
val MessagePreviewDark = Color(179, 175, 174, 255)
val MessagePreviewLight = Color(49, 45, 44, 255)
val ToolbarLight = Color(220, 220, 220, 12)
val ToolbarDark = Color(80, 80, 80, 12)
val SettingsSecondaryLight = Color(200, 196, 195, 90)
val GroupDark = Color(80, 80, 80, 60)
val IncomingCallLight = Color(239, 237, 236, 255)
val WarningOrange = Color(255, 127, 0, 255)
val WarningYellow = Color(255, 192, 0, 255)
val FileLight = Color(191, 194, 199, 255)
val FileDark = Color(94, 94, 98, 255)

val MenuTextColor: Color @Composable get () = if (isInDarkTheme()) LocalContentColor.current.copy(alpha = 0.8f) else Color.Black
val NoteFolderIconColor: Color @Composable get() = MaterialTheme.appColors.primaryVariant2
