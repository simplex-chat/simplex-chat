package chat.simplex.common.views.chat.group

import SectionBottomSpacer
import SectionDividerSpaced
import SectionItemView
import SectionItemViewSpaceBetween
import SectionTextFooter
import SectionView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.unit.dp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource

private const val MAX_REPORT_LENGTH = 300
private const val MAX_REPORT_LINES = 8

private fun reportTextFits(text: String): Boolean = text.length <= MAX_REPORT_LENGTH && text.split("\n").size <= MAX_REPORT_LINES

private val channelReportReasons = listOf(ReportReason.Spam, ReportReason.Content, ReportReason.Other)

fun channelReportReasonText(reason: ReportReason): String = when (reason) {
  ReportReason.Content -> generalGetString(MR.strings.channel_report_reason_content)
  ReportReason.Other -> generalGetString(MR.strings.channel_report_reason_other)
  else -> reason.text
}

@Composable
fun ReportChannelView(reason: MutableState<ReportReason?>, text: MutableState<String>, send: () -> Unit, close: () -> Unit) {
  ModalView(close) {
    ColumnWithScrollBar {
      AppBarTitle(stringResource(MR.strings.report_channel_to_operators))
      SectionView {
        channelReportReasons.forEach { r ->
          SectionItemViewSpaceBetween({ reason.value = r }) {
            Text(channelReportReasonText(r))
            if (reason.value == r) {
              Icon(painterResource(MR.images.ic_check), null, tint = MaterialTheme.colors.primary)
            }
          }
        }
      }
      SectionDividerSpaced()
      TextEditor(text, Modifier.height(140.dp), stringResource(MR.strings.channel_report_text_placeholder), isValid = ::reportTextFits)
      if (!reportTextFits(text.value)) {
        SectionTextFooter(stringResource(MR.strings.message_too_large), color = Color.Red)
      }
      SectionTextFooter(stringResource(MR.strings.channel_report_footer))
      SectionDividerSpaced(maxBottomPadding = false)
      SectionView {
        val disabled = reason.value == null || !reportTextFits(text.value)
        SectionItemView(send, disabled = disabled) {
          Text(stringResource(MR.strings.send_verb), color = if (disabled) MaterialTheme.colors.secondary else MaterialTheme.colors.primary)
        }
      }
      SectionBottomSpacer()
    }
  }
}

@Preview
@Composable
fun PreviewReportChannelView() {
  SimpleXTheme {
    ReportChannelView(remember { mutableStateOf<ReportReason?>(null) }, remember { mutableStateOf("") }, send = {}, close = {})
  }
}

@Preview
@Composable
fun PreviewReportChannelViewFilled() {
  SimpleXTheme {
    ReportChannelView(remember { mutableStateOf<ReportReason?>(ReportReason.Spam) }, remember { mutableStateOf("Test report.") }, send = {}, close = {})
  }
}

@Preview
@Composable
fun PreviewReportChannelViewTooLarge() {
  SimpleXTheme {
    ReportChannelView(remember { mutableStateOf<ReportReason?>(ReportReason.Other) }, remember { mutableStateOf((1..9).joinToString("\n") { "Line $it" }) }, send = {}, close = {})
  }
}
