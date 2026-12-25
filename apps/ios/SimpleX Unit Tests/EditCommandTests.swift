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

    func testTapsAreMeasuredOnTheDrawnWidth() throws {
        let r = try recordedMessageText()
        let measured = CGFloat(CTLineGetTypographicBounds(CTLineCreateWithAttributedString(r.string), nil, nil, nil))
        let unbounded = CGSize(width: CGFloat.greatestFiniteMagnitude, height: .greatestFiniteMagnitude)
        let drawn = UIHostingController(rootView: attributedText(r.string).fixedSize()).sizeThatFits(in: unbounded).width
        XCTAssertEqual(measured, drawn, accuracy: 1)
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
