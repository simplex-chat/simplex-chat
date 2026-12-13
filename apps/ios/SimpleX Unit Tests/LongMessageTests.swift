import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class LongMessageTests: RecordedAPITestCase {
    @MainActor
    func testSendWithOlderRelay() async throws {
        let response = try XCTUnwrap((try fixtureJSON("long-messages/older-relay") as? [String: [String: Any]])?["commands"]?.values.first)
        sendSimpleXCmdStr = { _, _, _ in try? JSONSerialization.data(withJSONObject: singleFieldJSON(response)) }
        _ = await apiSendMessages(type: .group, id: 1, scope: nil, sendAsGroup: true, composedMessages: [ComposedMessage(msgContent: .text("long"))])
        try await assertTexts(["Long message not sent", "Relay bob of this channel uses an older version.", "OK"])
    }
}
