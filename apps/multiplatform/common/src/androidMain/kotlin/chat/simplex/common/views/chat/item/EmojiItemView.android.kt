package chat.simplex.common.views.chat.item

import androidx.compose.material.Text
import androidx.compose.runtime.Composable
import androidx.compose.ui.graphics.Color

@Composable
actual fun EmojiText(text: String, color: Color) {
  val s = text.trim()
  Text(s, color = color, style = if (s.codePoints().count() < 4) largeEmojiFont else mediumEmojiFont)
}
