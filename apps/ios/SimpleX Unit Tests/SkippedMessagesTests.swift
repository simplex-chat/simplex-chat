import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class SkippedMessagesTests: RecordedAPITestCase {
    func testSkippedMessagesText() {
        XCTAssertEqual(ChatItem.getIntegrityErrorSample(fromMsgId: 2, toMsgId: 9).text, "8 skipped message(s)")
        XCTAssertTrue(ChatItem.getIntegrityErrorSample(fromMsgId: Int64.min + 1, toMsgId: 99).text.hasSuffix(" skipped message(s)"))
    }

    func testSkippedMessagesTextOfRecordedItems() async throws {
        try recorded("messages/skipped-messages")
        let (chat, _) = try await apiGetChat(chatId: "@2", scope: nil, pagination: .last(count: 2))
        let texts = chat.chatItems.map(\.content.text)
        XCTAssertEqual(texts.count, 2)
        XCTAssertEqual(texts.first, "8 skipped message(s)")
        XCTAssertTrue(texts.last?.hasSuffix(" skipped message(s)") ?? false, "\(texts)")
    }
}
