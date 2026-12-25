import SwiftUI
import SimpleXChat

struct ChannelReportView: View {
    @EnvironmentObject var theme: AppTheme
    var report: PublicGroupReport
    var relayMember: (Int64) -> GroupMember?
    var reportAgain: () -> Void

    var body: some View {
        List {
            Section {
                Text(channelReportReasonText(report.reason) + " · " + localTimestamp(report.sentAt))
                if !report.text.isEmpty {
                    Text(report.text)
                }
                ForEach(report.relays, id: \.groupMemberId) { r in
                    if let member = relayMember(r.groupMemberId) {
                        MemberDeliveryStatusView(
                            member: member,
                            statusIcon: reportStatusIcon(r.memberDeliveryStatus),
                            statusInfo: r.memberDeliveryStatus.statusInfo,
                            sentViaProxy: nil
                        ) { title, text in
                            showAlert(title, message: text)
                        }
                    }
                }
            } footer: {
                if report.reportAgain {
                    Text("No relay received the report in 24 hours.")
                        .foregroundColor(theme.colors.secondary)
                } else {
                    reportStatusLegend()
                }
            }
            if report.reportAgain {
                Section {
                    Button("Report again") {
                        reportAgain()
                    }
                }
            }
        }
        .navigationTitle("You reported this channel")
    }

    private func reportStatusIcon(_ status: GroupSndStatus) -> (Image, Color)? {
        if case .new = status { nil } else { status.statusIcon(theme.colors.secondary, theme.colors.primary) }
    }

    private func reportStatusLegend() -> some View {
        let (sentIcon, sentColor) = GroupSndStatus.sent.statusIcon(theme.colors.secondary, theme.colors.primary)
        let (rcvdIcon, rcvdColor) = GroupSndStatus.rcvd(msgRcptStatus: .ok).statusIcon(theme.colors.secondary, theme.colors.primary)
        return (
            Text(sentIcon).foregroundColor(sentColor)
            + Text(" ")
            + Text("sent")
            + Text(" · ")
            + Text(rcvdIcon).foregroundColor(rcvdColor)
            + Text(" ")
            + Text("recorded by the relay")
        )
        .foregroundColor(theme.colors.secondary)
    }
}

private func previewRelayMember(_ groupMemberId: Int64) -> GroupMember? {
    previewChannelRelayMembers.first { $0.groupMemberId == groupMemberId }
}

let previewChannelRelayMembers: [GroupMember] = (1...3).map { i in
    var m = GroupMember.sampleData
    m.groupMemberId = Int64(10 + i)
    m.memberId = "relay\(i)"
    m.memberRole = .relay
    m.localDisplayName = "SimpleX Chat Relay \(i)"
    m.memberProfile = LocalProfile(profileId: Int64(10 + i), displayName: "SimpleX Chat Relay \(i)", fullName: "", localAlias: "")
    return m
}

let previewChannelReport = PublicGroupReport(
    reason: .spam,
    text: "Repeated advertising posts.",
    sentAt: previewDate,
    relays: [
        MemberDeliveryStatus(groupMemberId: 11, memberDeliveryStatus: .rcvd(msgRcptStatus: .ok), sentViaProxy: nil),
        MemberDeliveryStatus(groupMemberId: 12, memberDeliveryStatus: .rcvd(msgRcptStatus: .ok), sentViaProxy: nil),
        MemberDeliveryStatus(groupMemberId: 13, memberDeliveryStatus: .sent, sentViaProxy: nil)
    ],
    reportAgain: false
)

struct ChannelReportView_Previews: PreviewProvider {
    static var previews: some View {
        var reportAgain = previewChannelReport
        reportAgain.relays = [
            MemberDeliveryStatus(groupMemberId: 11, memberDeliveryStatus: .sent, sentViaProxy: nil),
            MemberDeliveryStatus(groupMemberId: 12, memberDeliveryStatus: .sent, sentViaProxy: nil),
            MemberDeliveryStatus(groupMemberId: 13, memberDeliveryStatus: .new, sentViaProxy: nil)
        ]
        reportAgain.reportAgain = true
        return VStack(spacing: 0) {
            ChannelReportView(report: previewChannelReport, relayMember: previewRelayMember, reportAgain: {})
            ChannelReportView(report: reportAgain, relayMember: previewRelayMember, reportAgain: {})
        }
    }
}
