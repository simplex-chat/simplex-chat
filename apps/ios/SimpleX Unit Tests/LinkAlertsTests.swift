import XCTest
import SwiftUI
import UIKit
@testable import SimpleX
@testable import SimpleXChat

final class LinkAlertsTests: RecordedAPITestCase {
    @MainActor
    func testShortLinkShownInFull() async throws {
        try await assertAlert(shortLink, "Open link?", shortLink, ["Cancel", "Open"])
    }

    @MainActor
    func testLongPathShortened() async throws {
        try await assertAlert(longPathLink, "Open link?", "\(longPathLink.prefix(160))…", ["Cancel", "Open"])
    }

    @MainActor
    func testLongHostShownInFull() async throws {
        try await assertAlert(longHostLink, "Open link?", "https://\(longHost)…", ["Cancel", "Open"])
    }

    @MainActor
    func testLongUserInfoShownInFull() async throws {
        try await assertAlert(longUserInfoLink, "Open link?", "https://\(longUserInfo)@example.com…", ["Cancel", "Open"])
    }

    @MainActor
    func testCleanLinkKeepsReceivedHost() async throws {
        try await assertAlert(trackedLink, "Open link?", trackedLink, ["Cancel", "Open full link", "Open clean link"])
        XCTAssertEqual(sanitizeUri(trackedLink).url?.sanitizedUri, URL(string: "https://user%40name@example.com/page"))
    }

    @MainActor
    func testOtherSchemeNotOpened() async throws {
        try await assertAlert(ftpLink, "Invalid link", "Unsupported URI scheme: ftp\n\(ftpLink)", ["Ok"])
    }

    @MainActor
    func testChannelWebPageShownInLinkAlert() async throws {
        try recorded("links/channel-web-page")
        let r: ChatResponse0 = try recordedResult("/_get chat #1 count=0")
        guard case let .apiChat(_, chat, _) = r, case let .group(groupInfo, _) = chat.chatInfo else { return XCTFail("no channel in /_get chat #1") }
        _ = accessibilityEnabled
        let scene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let keyWindow = scene.windows.first { $0.isKeyWindow }
        let window = UIWindow(windowScene: scene)
        window.rootViewController = UIHostingController(rootView: GroupChatInfoView(chat: Chat(chat), groupInfo: .constant(groupInfo), scrollToItemId: .constant(nil), composeState: .constant(ComposeState()), onSearch: {}, localAlias: "")
            .environmentObject(ChatModel.shared)
            .environmentObject(ChatTagsModel.shared)
            .environmentObject(AppTheme.shared))
        window.makeKeyAndVisible()
        defer {
            window.isHidden = true
            keyWindow?.makeKey()
        }
        var link: NSObject?
        try? await waitFor {
            link = findAccessibilityElement(window) { $0.accessibilityLabel == webPage }
            return link != nil
        }
        XCTAssertTrue(try XCTUnwrap(link, "no \(webPage)").accessibilityActivate())
        try await assertTexts(["Open link?", webPage, "Cancel", "Open"])
    }

    @MainActor
    private func assertAlert(_ uri: String, _ title: String, _ message: String, _ actions: [String], file: StaticString = #filePath, line: UInt = #line) async throws {
        try recorded("links/received-links")
        openBrowserAlert(uri: uri)
        try? await waitFor { self.presented() != nil }
        let alert = try XCTUnwrap(presented() as? UIAlertController, file: file, line: line)
        XCTAssertEqual(alert.title, title, file: file, line: line)
        XCTAssertEqual(alert.message, message, file: file, line: line)
        XCTAssertEqual(alert.actions.compactMap(\.title), actions, file: file, line: line)
    }
}

private let shortLink = "https://example.com/page?q=1"
private let longPathLink = "https://example.com/" + String(repeating: "b", count: 200)
private let longHost = Array(repeating: String(repeating: "a", count: 60), count: 3).joined(separator: ".") + ".example.com"
private let longHostLink = "https://\(longHost)/" + String(repeating: "b", count: 200)
private let longUserInfo = String(repeating: "a", count: 180)
private let longUserInfoLink = "https://\(longUserInfo)@example.com?q=" + String(repeating: "b", count: 200)
private let trackedLink = "https://user%40name@example.com/page?ref=123"
private let ftpLink = "ftp://example.com/file"
private let webPage = "https://example.com/news"
