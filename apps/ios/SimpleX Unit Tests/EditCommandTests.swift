import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class EditCommandTests: XCTestCase {
    func testRecordedCommandsAreDrawnWithTheirTaps() throws {
        let event = try XCTUnwrap(try recordedEvents("commands/edit-flag").first)
        let chatItems: [AChatItem]? = if case let .newChatItems(_, items) = event { items } else { nil }
        let item = try XCTUnwrap(chatItems?.first)
        XCTAssertTrue(item.chatInfo.useCommands)
        let r = messageText(item.chatItem.text, item.chatItem.formattedText, sender: nil, mentions: nil, userMemberId: nil, showSecrets: nil, commands: true, backgroundColor: .white)
        XCTAssertEqual(r.string.string, "Change /filter 2\u{00A0}✎ or keep /filter 1")
        XCTAssertTrue(r.handleTaps)
        XCTAssertEqual(taps(r.string), ["edit: /filter 2\u{00A0}✎ -> /filter 2", "send: /filter 1 -> /filter 1"])
    }

    private func taps(_ s: NSAttributedString) -> [String] {
        var taps: [String] = []
        s.enumerateAttributes(in: NSRange(location: 0, length: s.length)) { attrs, range, _ in
            let drawn = s.attributedSubstring(from: range).string
            if let cmd = attrs[NSAttributedString.Key("chat.simplex.app.editCommand")] as? String { taps.append("edit: \(drawn) -> \(cmd)") }
            if let cmd = attrs[NSAttributedString.Key("chat.simplex.app.command")] as? String { taps.append("send: \(drawn) -> \(cmd)") }
        }
        return taps
    }
}
