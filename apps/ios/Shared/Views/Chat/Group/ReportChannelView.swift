import SwiftUI
import SimpleXChat

let MAX_CHANNEL_REPORT_LENGTH = 300
let MAX_CHANNEL_REPORT_LINES = 8

func channelReportTextFits(_ text: String) -> Bool {
    text.unicodeScalars.count <= MAX_CHANNEL_REPORT_LENGTH && text.components(separatedBy: "\n").count <= MAX_CHANNEL_REPORT_LINES
}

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
                            .foregroundColor(channelReportTextFits(text) ? theme.colors.onBackground : .red)
                    }
                    .padding(.horizontal, -5)
                    .padding(.top, -8)
                    .frame(height: 130, alignment: .topLeading)
                    .frame(maxWidth: .infinity, alignment: .leading)
                }
            } footer: {
                VStack(alignment: .leading, spacing: 4) {
                    if !channelReportTextFits(text) {
                        Text("Message too large")
                            .foregroundColor(.red)
                    }
                    Text("The report is sent to chat relay operators.")
                        .foregroundColor(theme.colors.secondary)
                }
            }
            Section {
                Button("Send") {
                    send()
                }
                .disabled(reason == nil || !channelReportTextFits(text))
            }
        }
        .navigationTitle("Report channel to operators")
    }
}

struct ReportChannelView_Previews: PreviewProvider {
    static var previews: some View {
        VStack(spacing: 0) {
            ReportChannelView(reason: Binding.constant(nil), text: Binding.constant(""), send: {})
            ReportChannelView(reason: Binding.constant(.spam), text: Binding.constant("Test report."), send: {})
        }
    }
}

struct ReportChannelView_TooLarge_Previews: PreviewProvider {
    static var previews: some View {
        ReportChannelView(reason: Binding.constant(.other), text: Binding.constant((1...9).map { "Line \($0)" }.joined(separator: "\n")), send: {})
    }
}
