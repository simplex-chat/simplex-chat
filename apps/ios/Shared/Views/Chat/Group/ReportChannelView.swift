import SwiftUI
import SimpleXChat

let MAX_CHANNEL_REPORT_LENGTH = 300

private let channelReportReasons: [ReportReason] = [.spam, .content, .other]

func channelReportReasonText(_ reason: ReportReason) -> String {
    switch reason {
    case .content: NSLocalizedString("Content", comment: "channel report reason")
    case .other: NSLocalizedString("Other", comment: "channel report reason")
    default: reason.text
    }
}

struct ReportChannelView: View {
    @EnvironmentObject var theme: AppTheme
    @Binding var reason: ReportReason?
    @Binding var text: String
    var send: () -> Void

    var body: some View {
        List {
            Section {
                ForEach(channelReportReasons, id: \.self) { r in
                    Button {
                        reason = r
                    } label: {
                        HStack {
                            Text(channelReportReasonText(r))
                                .foregroundColor(theme.colors.onBackground)
                            Spacer()
                            if reason == r {
                                Image(systemName: "checkmark")
                                    .resizable().scaledToFit().frame(width: 16)
                                    .foregroundColor(theme.colors.primary)
                            }
                        }
                    }
                }
            }
            Section {
                ZStack {
                    Group {
                        if text.isEmpty {
                            TextEditor(text: Binding.constant(NSLocalizedString("Your report", comment: "placeholder")))
                                .foregroundColor(theme.colors.secondary)
                                .disabled(true)
                        }
                        TextEditor(text: $text)
                            .foregroundColor(text.count > MAX_CHANNEL_REPORT_LENGTH ? .red : theme.colors.onBackground)
                    }
                    .padding(.horizontal, -5)
                    .padding(.top, -8)
                    .frame(height: 130, alignment: .topLeading)
                    .frame(maxWidth: .infinity, alignment: .leading)
                }
            } footer: {
                Text("The report is sent to chat relay operators.")
                    .foregroundColor(theme.colors.secondary)
            }
            Section {
                Button("Send") {
                    send()
                }
                .disabled(reason == nil || text.count > MAX_CHANNEL_REPORT_LENGTH)
            }
        }
        .navigationTitle("Report channel to operators")
    }
}

struct ReportChannelView_Previews: PreviewProvider {
    static var previews: some View {
        VStack(spacing: 0) {
            ReportChannelView(reason: Binding.constant(nil), text: Binding.constant(""), send: {})
            ReportChannelView(reason: Binding.constant(.spam), text: Binding.constant("Repeated advertising posts."), send: {})
        }
    }
}
