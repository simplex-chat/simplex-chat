import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class SendTextAsFileTests: RecordedAPITestCase {
    @MainActor
    func testSendTextAsFileAlert() async throws {
        var sentAsFile = false
        showSendTextAsFileAlert { sentAsFile = true }
        try await assertTexts(["Message is too large!", "Send the text as a file?", "Cancel", "Send as file"])
        try await press("Send as file")
        XCTAssertTrue(sentAsFile)
    }

    @MainActor
    func testSendTextAsFileAlertUnencrypted() async throws {
        let encryptFiles = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encryptFiles) }
        showSendTextAsFileAlert {}
        try await assertTexts(["Message is too large!", "Send the text as a file?\nIt will be saved unencrypted: Encrypt local files is off.", "Cancel", "Send as file"])
        try await press("Send as file")
    }

    @MainActor
    func testLargeMessageRefusalOffersTextAsFile() async throws {
        let text = String(repeating: "a", count: 16_001)
        try recorded("files/send-large-text", recordedKey: { _ in "/_send @2 json [{\"msgContent\": {\"type\": \"text\", \"text\": \"\(text)\"}}]" })
        var offered = false
        let sent = await apiSendMessages(type: .direct, id: 2, scope: nil, composedMessages: [ComposedMessage(msgContent: .text(text))], onLargeMsg: { offered = true })
        XCTAssertNil(sent)
        XCTAssertTrue(offered)
        try await assertTexts([])
    }
}
