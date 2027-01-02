package chat.simplex.common.views.chat.item

import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.Composable
import androidx.compose.runtime.collectAsState
import androidx.compose.ui.Modifier
import androidx.compose.ui.layout.LastBaseline
import androidx.compose.ui.text.*
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.ui.unit.TextUnit
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.ChatItem
import chat.simplex.common.ui.theme.*

@Composable
fun DeletedItemView(ci: ChatItem, timedMessagesTTL: Int?, showViaProxy: Boolean, showTimestamp: Boolean) {
  val sent = ci.chatDir.sent
  val secondaryColor = messageSecondaryColor(sent)
  ItemWithMeta(meta = {
    CIMetaView(ci, timedMessagesTTL, metaColor = secondaryColor, showViaProxy = showViaProxy, showTimestamp = showTimestamp, primaryColor = if (sent) messageTextColor(true) else MaterialTheme.colors.primary)
  }) { inlineMeta ->
    ItemTextCard(ci, 16.sp, inlineMeta) {
      Text(
        buildAnnotatedString {
          withStyle(SpanStyle(fontStyle = FontStyle.Italic, color = secondaryColor)) { append(ci.content.text) }
        },
        style = MaterialTheme.typography.body1.copy(lineHeight = 22.sp).merge(bubbleTextStyle(16.sp, secondaryColor)),
        modifier = Modifier.padding(end = if (inlineMeta != null) 8.dp else 0.dp).alignBy(LastBaseline)
      )
    }
  }
}

@Composable
fun ItemTextCard(ci: ChatItem, firstLineFontSize: TextUnit, inlineMeta: (@Composable () -> Unit)?, modifier: Modifier = Modifier, text: @Composable RowScope.() -> Unit) {
  val sent = ci.chatDir.sent
  val color = if (sent) MaterialTheme.appColors.sentMessage else MaterialTheme.appColors.receivedMessage
  val contentColor = messageTextColor(sent)
  if (inlineMeta != null) {
    Surface(modifier, color = color, contentColor = contentColor) {
      Row(Modifier.bubbleTextPadding(firstLineFontSize)) {
        text()
        Box(bubbleMetaOnBaseline()) {
          inlineMeta()
        }
      }
    }
  } else {
    Surface(Modifier.padding(start = terminalPillStart()).then(modifier).messageCard(), shape = terminalCardShape(), color = color, contentColor = contentColor) {
      Row(Modifier.padding(horizontal = 12.dp, vertical = 6.dp)) {
        text()
      }
    }
  }
}

@Preview/*(
  uiMode = Configuration.UI_MODE_NIGHT_YES,
  name = "Dark Mode"
)*/
@Composable
fun PreviewDeletedItemView() = BubblePreview {
  SimpleXTheme {
    val ci = ChatItem.getDeletedContentSampleData(ts = previewDate)
    Box(Modifier.clipChatItem(ci)) {
      DeletedItemView(
        ci,
        null,
        showViaProxy = false,
        showTimestamp = true
      )
    }
  }
}
