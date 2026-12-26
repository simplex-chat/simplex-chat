import XCTest
import SwiftUI
@testable import SimpleX
@testable import SimpleXChat

final class EditCommandTests: XCTestCase {
    func testRecordedCommandsAreDrawnWithTheirTaps() throws {
        let r = try recordedMessageText()
        XCTAssertEqual(r.string.string, "Change /filter 2\u{2060}\u{FFFC} or keep /filter 1")
        XCTAssertTrue(r.handleTaps)
        XCTAssertEqual(taps(r.string), ["edit: /filter 2\u{2060}\u{FFFC} -> /filter 2", "send: /filter 1 -> /filter 1"])
    }

    @MainActor
    func testTapsAreMeasuredOnTheDrawnWidth() throws {
        let r = try recordedMessageText()
        let measured = CGFloat(CTLineGetTypographicBounds(CTLineCreateWithAttributedString(r.string), nil, nil, nil))
        let unbounded = CGSize(width: CGFloat.greatestFiniteMagnitude, height: .greatestFiniteMagnitude)
        let drawn = UIHostingController(rootView: textWithSymbols(r.string).fixedSize()).sizeThatFits(in: unbounded).width
        XCTAssertEqual(measured, drawn, accuracy: 1)
    }

    func testCommandReplacesDraftUnlessLiveRecordingOrSending() throws {
        let item = ChatItem.getSample(1, .directRcv, .now, "Which one is faster?")
        let live = ComposeState(message: "Which", liveMessage: LiveMessage(chatItem: item, typedMsg: "Which", sentMsg: "Which"))
        let recording = ComposeState(preview: .voicePreview(recordingFileName: "voice.m4a", duration: 1), voiceMessageRecordingState: .recording)
        let recorded = ComposeState(preview: .voicePreview(recordingFileName: "voice.m4a", duration: 1), voiceMessageRecordingState: .finished)
        let reply = ComposeState(message: "Which one is faster?", contextItem: .quotedItem(chatItem: item))
        var sending = ComposeState(message: "Which one is faster?")
        sending.inProgress = true
        XCTAssertEqual([ComposeState(), reply, recorded, live, recording, sending].map(\.commandReplacesDraft), [true, true, true, false, false, false])
    }

    @MainActor
    func testSheetsTakeTheEditActionOfTheirView() async throws {
        let state = EditSheetState()
        let window = UIWindow(windowScene: try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first))
        window.rootViewController = UIHostingController(rootView: EditSheetHost(state: state).environment(\.editCommand, { state.edited.append($0); return true }))
        window.isHidden = false
        defer { window.isHidden = true }
        try await Task.sleep(nanoseconds: 100_000_000)
        state.shown = true
        try await waitFor { !state.edited.isEmpty }
        XCTAssertEqual(state.edited, ["/filter 2"])
        state.shown = false
        try await waitFor { window.rootViewController?.presentedViewController == nil }
    }

    private func recordedMessageText() throws -> MsgTextResult {
        let event = try XCTUnwrap(try recordedEvents("commands/edit-flag").first)
        let chatItems: [AChatItem]? = if case let .newChatItems(_, items) = event { items } else { nil }
        let item = try XCTUnwrap(chatItems?.first)
        XCTAssertTrue(item.chatInfo.useCommands)
        return messageText(item.chatItem.text, item.chatItem.formattedText, sender: nil, mentions: nil, userMemberId: nil, showSecrets: nil, commands: true, backgroundColor: .white)
    }

    private func taps(_ s: NSAttributedString) -> [String] {
        var taps: [String] = []
        for (tap, key) in [("edit", "chat.simplex.app.editCommand"), ("send", "chat.simplex.app.command")] {
            s.enumerateAttribute(NSAttributedString.Key(key), in: NSRange(location: 0, length: s.length)) { cmd, range, _ in
                if let cmd = cmd as? String { taps.append("\(tap): \(s.attributedSubstring(from: range).string) -> \(cmd)") }
            }
        }
        return taps
    }
}

private final class EditSheetState: ObservableObject {
    @Published var shown = false
    var edited: [String] = []
}

private struct EditSheetHost: View {
    @ObservedObject var state: EditSheetState

    var body: some View {
        Color.clear.appSheet(isPresented: $state.shown) { EditProbe() }
    }
}

private struct EditProbe: View {
    @Environment(\.editCommand) private var editCommand

    var body: some View {
        Color.clear.onAppear { _ = editCommand?("/filter 2") }
    }
}
