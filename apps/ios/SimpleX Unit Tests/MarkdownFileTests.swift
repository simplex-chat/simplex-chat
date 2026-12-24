import XCTest
import UIKit
@testable import SimpleX
@testable import SimpleXChat

final class MarkdownFileTests: XCTestCase {
    func testTextAndLogFilesOpenInViewer() {
        for name in ["notes.md", "notes.markdown", "notes.txt", "app.LOG"] {
            XCTAssertTrue(isTextFile(CIFile.getSample(fileName: name)), name)
        }
        XCTAssertFalse(isTextFile(CIFile.getSample(fileName: "notes.pdf")))
        XCTAssertFalse(isTextFile(CIFile.getSample(fileName: "notes.txt", fileSize: 1_048_577)))
    }

    func testTextAndLogFilesAreNotFormatted() {
        let text = "# title"
        XCTAssertNotNil(formattedHTML(CIFile.getSample(fileName: "notes.md"), text, [text]))
        for name in ["notes.txt", "app.LOG"] {
            XCTAssertNil(formattedHTML(CIFile.getSample(fileName: name), text, [text]), name)
        }
    }

    func testUTF16FilesWithByteOrderMarkAreDecoded() {
        XCTAssertEqual(decodedText(Data([0xFF, 0xFE, 0x61, 0x00, 0xB2, 0x03])), "a\u{3B2}")
        XCTAssertEqual(decodedText(Data([0xFE, 0xFF, 0x00, 0x61, 0x03, 0xB2])), "a\u{3B2}")
        XCTAssertEqual(decodedText(Data("a\u{3B2}".utf8)), "a\u{3B2}")
    }

    func testLeadingByteOrderMarkIsNotPartOfTheText() throws {
        let text = decodedText(Data("\u{FEFF}# title".utf8))
        XCTAssertEqual(Array(text.unicodeScalars), Array("# title".unicodeScalars))
        let html = try XCTUnwrap(formattedHTML(CIFile.getSample(fileName: "notes.md"), text, [text]))
        XCTAssertTrue(html.hasPrefix("<h1>"), html)
    }

    @MainActor
    func testCopyAsksAbove128KB() async throws {
        let text = "alpha\n\ngamma"
        defer { UIPasteboard.general.items = [] }
        UIPasteboard.general.string = "unchanged"
        copyMarkdownFile(CIFile.getSample(fileSize: 131_072), text)
        XCTAssertEqual(UIPasteboard.general.string, text)
        UIPasteboard.general.string = "unchanged"
        copyMarkdownFile(CIFile.getSample(fileSize: 131_073), text)
        try await waitFor { (getTopViewController() as? UIAlertController)?.isBeingPresented == false }
        let alert = try XCTUnwrap(getTopViewController() as? UIAlertController)
        XCTAssertEqual(alert.title, "File too large")
        XCTAssertEqual(alert.message, "Your file is 128 KB. Do you want to copy it?")
        XCTAssertEqual(UIPasteboard.general.string, "unchanged")
        let copy = try XCTUnwrap(alert.actions.first { $0.title == "Copy" })
        let handler = unsafeBitCast(copy.value(forKey: "handler") as AnyObject, to: (@convention(block) (UIAlertAction) -> Void).self)
        await withCheckedContinuation { done in alert.dismiss(animated: false) { done.resume() } }
        handler(copy)
        XCTAssertEqual(UIPasteboard.general.string, text)
    }
}
