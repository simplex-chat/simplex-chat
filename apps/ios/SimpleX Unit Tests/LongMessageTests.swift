import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class LongMessageTests: RecordedAPITestCase {
    @MainActor
    func testTextOverLimitAlert() async throws {
        var sentAsFile = false
        showSendTextAsFileAlert { sentAsFile = true }
        try await assertTexts(["Message is too long", "Over 16,000 characters. Send the text as a file?", "Cancel", "Send as file"])
        try await press("Send as file")
        XCTAssertTrue(sentAsFile)
    }

    @MainActor
    func testTextOverLimitAlertUnencrypted() async throws {
        let encryptFiles = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encryptFiles) }
        showSendTextAsFileAlert {}
        try await assertTexts(["Message is too long", "Over 16,000 characters. Send the text as a file?\nIt will be saved unencrypted: Encrypt local files is off.", "Cancel", "Send as file"])
        try await press("Send as file")
    }
}
