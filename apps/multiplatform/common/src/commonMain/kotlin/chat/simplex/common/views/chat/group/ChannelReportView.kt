package chat.simplex.common.views.chat.group

import SectionBottomSpacer
import SectionDividerSpaced
import SectionItemView
import SectionTextFooter
import SectionView
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.text.InlineTextContent
import androidx.compose.foundation.text.appendInlineContent
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.text.Placeholder
import androidx.compose.ui.text.PlaceholderVerticalAlign
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.chat.MemberDeliveryStatusView
import chat.simplex.common.views.chat.item.previewDate
import chat.simplex.common.views.helpers.*
import chat.simplex.res.*
import dev.icerock.moko.resources.ImageResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext

fun showChannelReport(rhId: Long?, groupInfo: GroupInfo) {
  withBGApi {
    val (gInfo, report) = chatModel.controller.apiGetPublicGroupReport(rhId, groupInfo.groupId) ?: return@withBGApi
    withContext(Dispatchers.Main) {
      chatModel.chatsContext.updateGroup(rhId, gInfo)
      PublicGroupReportModel.set(gInfo.groupId, report)
    }
    ModalManager.end.showCustomModal { close ->
      ChannelReportModal(rhId, gInfo, close)
    }
  }
}

@Composable
private fun ChannelReportModal(rhId: Long?, groupInfo: GroupInfo, close: () -> Unit) {
  val report = PublicGroupReportModel.report.value
  val reportAgain = remember { mutableStateOf(false) }
  val reason = remember { mutableStateOf<ReportReason?>(null) }
  val text = remember { mutableStateOf("") }
  if (report != null && !reportAgain.value) {
    ChannelReportView(report, { chatModel.getGroupMember(it) }, reportAgain = { reportAgain.value = true }, close = close)
  } else {
    ReportChannelView(reason, text, send = {
      val r = reason.value
      if (r != null) {
        withBGApi {
          val (gInfo, sentReport) = chatModel.controller.apiReportPublicGroup(rhId, groupInfo.groupId, r, text.value) ?: return@withBGApi
          withContext(Dispatchers.Main) {
            chatModel.chatsContext.updateGroup(rhId, gInfo)
            PublicGroupReportModel.set(gInfo.groupId, sentReport)
            reportAgain.value = false
          }
        }
      }
    }, close = close)
  }
}

@Composable
fun ChannelReportView(report: PublicGroupReport, relayMember: (Long) -> GroupMember?, reportAgain: () -> Unit, close: () -> Unit) {
  ModalView(close) {
    ColumnWithScrollBar {
      AppBarTitle(stringResource(MR.strings.you_reported_this_channel))
      SectionView(contentPadding = PaddingValues(horizontal = DEFAULT_PADDING)) {
        SectionItemView(padding = PaddingValues(horizontal = 0.dp)) {
          Text("${channelReportReasonText(report.reason)} · ${localTimestamp(report.sentAt)}")
        }
        if (report.text.isNotEmpty()) {
          SectionItemView(padding = PaddingValues(horizontal = 0.dp)) {
            Text(report.text)
          }
        }
        report.relays.forEach { r ->
          val member = relayMember(r.groupMemberId)
          if (member != null) {
            MemberDeliveryStatusView(member, reportStatusIcon(r.memberDeliveryStatus), r.memberDeliveryStatus.statusInto, sentViaProxy = null)
          }
        }
      }
      if (report.reportAgain) {
        SectionTextFooter(stringResource(MR.strings.channel_report_not_received))
        SectionDividerSpaced(maxBottomPadding = false)
        SectionView {
          SectionItemView(reportAgain) {
            Text(stringResource(MR.strings.channel_report_again), color = MaterialTheme.colors.primary)
          }
        }
      } else {
        ReportStatusLegend()
      }
      SectionBottomSpacer()
    }
  }
}

@Composable
private fun reportStatusIcon(status: GroupSndStatus): Pair<ImageResource, Color>? =
  if (status is GroupSndStatus.New) null else status.statusIcon(MaterialTheme.colors.primary, MaterialTheme.colors.secondary)

@Composable
private fun ReportStatusLegend() {
  val statuses = listOf(
    GroupSndStatus.Sent() to stringResource(MR.strings.channel_report_status_sent),
    GroupSndStatus.Rcvd(MsgReceiptStatus.Ok) to stringResource(MR.strings.channel_report_status_received)
  )
  val text = buildAnnotatedString {
    statuses.forEachIndexed { i, (_, label) ->
      if (i > 0) append(" · ")
      appendInlineContent(i.toString())
      append(" $label")
    }
  }
  val inlineContent = statuses.withIndex().associate { (i, s) ->
    val (icon, color) = s.first.statusIcon(MaterialTheme.colors.primary, MaterialTheme.colors.secondary)
    i.toString() to InlineTextContent(Placeholder(16.sp, 16.sp, PlaceholderVerticalAlign.TextCenter)) {
      Icon(painterResource(icon), null, tint = color)
    }
  }
  Text(
    text,
    Modifier.padding(start = DEFAULT_PADDING, end = DEFAULT_PADDING, top = DEFAULT_PADDING_HALF).fillMaxWidth(0.9F),
    color = MaterialTheme.colors.secondary,
    lineHeight = 18.sp,
    fontSize = 14.sp,
    inlineContent = inlineContent
  )
}

private fun previewRelayStatus(groupMemberId: Long, status: GroupSndStatus) = MemberDeliveryStatus(groupMemberId, status, sentViaProxy = null)

val previewChannelReport = PublicGroupReport(
  reason = ReportReason.Spam,
  text = "Repeated advertising posts.",
  sentAt = previewDate,
  relays = listOf(
    previewRelayStatus(previewChannelRelayMembers[0].groupMemberId, GroupSndStatus.Rcvd(MsgReceiptStatus.Ok)),
    previewRelayStatus(previewChannelRelayMembers[1].groupMemberId, GroupSndStatus.Rcvd(MsgReceiptStatus.Ok)),
    previewRelayStatus(previewChannelRelayMembers[2].groupMemberId, GroupSndStatus.Sent())
  ),
  reportAgain = false
)

private fun previewRelayMember(groupMemberId: Long): GroupMember? = previewChannelRelayMembers.firstOrNull { it.groupMemberId == groupMemberId }

@Preview
@Composable
fun PreviewChannelReportView() {
  SimpleXTheme {
    ChannelReportView(previewChannelReport, ::previewRelayMember, reportAgain = {}, close = {})
  }
}

@Preview
@Composable
fun PreviewChannelReportViewReportAgain() {
  val report = previewChannelReport.copy(
    relays = listOf(
      previewRelayStatus(previewChannelRelayMembers[0].groupMemberId, GroupSndStatus.Sent()),
      previewRelayStatus(previewChannelRelayMembers[1].groupMemberId, GroupSndStatus.Sent()),
      previewRelayStatus(previewChannelRelayMembers[2].groupMemberId, GroupSndStatus.New())
    ),
    reportAgain = true
  )
  SimpleXTheme {
    ChannelReportView(report, ::previewRelayMember, reportAgain = {}, close = {})
  }
}
