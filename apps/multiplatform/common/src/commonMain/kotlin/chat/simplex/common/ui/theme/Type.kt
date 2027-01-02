package chat.simplex.common.ui.theme

import androidx.compose.material.Typography
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.font.*
import androidx.compose.ui.unit.sp

// Material 3 typography scale and metrics.
val M3FontFamily: FontFamily = FontFamily.SansSerif

val Typography = Typography(
  h1 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 32.sp,
    lineHeight = 40.sp,
    letterSpacing = 0.sp
  ),
  h2 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 28.sp,
    lineHeight = 36.sp,
    letterSpacing = 0.sp
  ),
  h3 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 22.sp,
    lineHeight = 28.sp,
    letterSpacing = 0.sp
  ),
  h4 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 18.sp,
    lineHeight = 24.sp,
    letterSpacing = 0.0125.sp
  ),
  h5 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 16.sp,
    lineHeight = 22.sp,
    letterSpacing = 0.0125.sp
  ),
  h6 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Medium,
    fontSize = 14.sp,
    lineHeight = 20.sp,
    letterSpacing = 0.0107.sp
  ),
  subtitle1 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 16.sp,
    lineHeight = 22.sp,
    letterSpacing = 0.0125.sp
  ),
  subtitle2 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Medium,
    fontSize = 14.sp,
    lineHeight = 20.sp,
    letterSpacing = 0.0107.sp
  ),
  body1 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 16.sp,
    lineHeight = 22.sp,
    letterSpacing = 0.0125.sp
  ),
  body2 = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 14.sp,
    lineHeight = 20.sp,
    letterSpacing = 0.0107.sp
  ),
  button = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Medium,
    fontSize = 14.sp,
    lineHeight = 20.sp,
    letterSpacing = 0.0107.sp
  ),
  caption = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Normal,
    fontSize = 13.sp,
    lineHeight = 16.sp,
    letterSpacing = 0.0192.sp
  ),
  overline = TextStyle(
    fontFamily = M3FontFamily,
    fontWeight = FontWeight.Medium,
    fontSize = 12.sp,
    lineHeight = 16.sp,
    letterSpacing = 0.025.sp
  )
)
