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

// Molly design language, SimpleX blue palette (based on Molly's stock blue scheme).
val MollyPrimaryLight = Color(0xFF2C58C3)
val MollyOnPrimaryLight = Color(0xFFFFFFFF)
val MollyPrimaryContainerLight = Color(0xFFD2DFFB)
val MollyOnPrimaryContainerLight = Color(0xFF051845)
val MollySecondaryLight = Color(0xFF586071)
val MollyOnSecondaryLight = Color(0xFFFFFFFF)
val MollySecondaryContainerLight = Color(0xFFDCE5F9)
val MollyOnSecondaryContainerLight = Color(0xFF151D2C)
val MollyBackgroundLight = Color(0xFFFBFCFF)
val MollySurfaceLight = Color(0xFFFBFCFF)
val MollySurfaceVariantLight = Color(0xFFE7EBF3)
val MollySurfaceContainerLowestLight = Color(0xFFFFFFFF)
val MollySurfaceContainerLowLight = Color(0xFFF2F5F9)
val MollySurfaceContainerLight = Color(0xFFEDF0F6)
val MollySurfaceContainerHighLight = Color(0xFFE8ECF4)
val MollySurfaceContainerHighestLight = Color(0xFFE6EAF3)
val MollyOnBackgroundLight = Color(0xFF1B1D1D)
val MollyOnSurfaceLight = Color(0xFF1B1B1D)
val MollyOnSurfaceVariantLight = Color(0xFF545863)
val MollyOutlineLight = Color(0xFF808389)
val MollyOutlineVariantLight = Color(0xFFBBBFC8)
val MollyErrorLight = Color(0xFFBA1B1B)
val MollyOnErrorLight = Color(0xFFFFFFFF)
val MollyErrorContainerLight = Color(0xFFFFDAD4)
val MollyOnErrorContainerLight = Color(0xFF410002)

val MollyPrimaryDark = Color(0xFFB6C5FA)
val MollyOnPrimaryDark = Color(0xFF1E2438)
val MollyPrimaryContainerDark = Color(0xFF464B5C)
val MollyOnPrimaryContainerDark = Color(0xFFDBE1FC)
val MollySecondaryDark = Color(0xFFC1C6DD)
val MollyOnSecondaryDark = Color(0xFF2A3042)
val MollySecondaryContainerDark = Color(0xFF414659)
val MollyOnSecondaryContainerDark = Color(0xFFDCE1F9)
val MollyBackgroundDark = Color(0xFF1B1C1F)
val MollySurfaceDark = Color(0xFF1B1C1F)
val MollySurfaceVariantDark = Color(0xFF303133)
val MollySurfaceContainerLowestDark = Color(0xFF151618)
val MollySurfaceContainerLowDark = Color(0xFF23242A)
val MollySurfaceContainerDark = Color(0xFF272A31)
val MollySurfaceContainerHighDark = Color(0xFF2C2F37)
val MollySurfaceContainerHighestDark = Color(0xFF2E3039)
val MollyOnBackgroundDark = Color(0xFFE2E1E5)
val MollyOnSurfaceDark = Color(0xFFE2E1E5)
val MollyOnSurfaceVariantDark = Color(0xFFBEBFC5)
val MollyOutlineDark = Color(0xFF5C5E65)
val MollyOutlineVariantDark = Color(0xFF4D5059)
val MollyErrorDark = Color(0xFFFFB4A9)
val MollyOnErrorDark = Color(0xFF690005)
val MollyErrorContainerDark = Color(0xFF930006)
val MollyOnErrorContainerDark = Color(0xFFFFDAD6)

val MollySentBubbleLight = Color(0xFF2C58C3)
val MollySentQuoteLight = Color(0xFF2349A6)
val MollyReceivedBubbleLight = Color(0xFFE8ECF4)
val MollyReceivedQuoteLight = Color(0xFFD7DFEA)
val MollySentBubbleDark = Color(0xFF315FD1)
val MollySentQuoteDark = Color(0xFF2547A0)
val MollyReceivedBubbleDark = Color(0xFF2C2F37)
val MollyReceivedQuoteDark = Color(0xFF393E4D)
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
