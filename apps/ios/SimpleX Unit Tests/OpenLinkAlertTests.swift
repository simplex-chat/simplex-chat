import XCTest
import UIKit
@testable import SimpleX
@testable import SimpleXChat

final class OpenLinkAlertTests: RecordedAPITestCase {
    @MainActor
    func testCopyCopiesTheLink() async throws {
        try await copiesLink("https://simplex.chat/blog", actions: ["Cancel", "Open", "Copy"])
    }

    @MainActor
    func testCopyBesideCleanLinkCopiesTheFullLink() async throws {
        try await copiesLink("https://simplex.chat/blog?utm_source=newsletter", actions: ["Cancel", "Open full link", "Open clean link", "Copy"])
    }

    @MainActor
    private func copiesLink(_ uri: String, actions: [String]) async throws {
        try recorded("links/web")
        UIPasteboard.general.string = "unchanged"
        openBrowserAlert(uri: uri)
        try await assertTexts(["Open link?", uri] + actions)
        try await press("Copy")
        XCTAssertEqual(UIPasteboard.general.string, uri)
    }
}
