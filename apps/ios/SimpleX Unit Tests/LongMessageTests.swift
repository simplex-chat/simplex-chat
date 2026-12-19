import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class LongMessageTests: RecordedAPITestCase {
    @MainActor
    func testImageWithTextOverLimit() async throws {
        var sentAsFile = false
        showSendTextAsFileAlert(.mediaPreviews(mediaPreviews: [("", nil)])) { sentAsFile = true }
        try await assertTexts(["Message is too long", "Over 16,000 characters. Send the image, and the text as a file?", "Cancel", "Send as file"])
        try await press("Send as file")
        XCTAssertTrue(sentAsFile)
    }
}
