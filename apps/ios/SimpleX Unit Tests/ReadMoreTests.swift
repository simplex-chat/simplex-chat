import XCTest
import SwiftUI
import UIKit
@testable import SimpleX
@testable import SimpleXChat

final class ReadMoreTests: XCTestCase {
    func testLimitsByPriority() throws {
        let items = try recordedEvents("updates/group-read-more").compactMap(newItem)
        XCTAssertEqual(items.map { [foldLimits($0.meta).maxLines, foldLimits($0.meta).shownLines] }, [[24, 16], [24, 16], [8, 4], [8, 4], [24, 16]])
    }

    @MainActor
    func testFoldsByDrawnLinesInOneLayout() throws {
        guard #available(iOS 16, *) else { throw XCTSkip("the fold needs iOS 16") }
        func height(_ count: Int) -> CGFloat {
            UIHostingController(rootView: fold(count, folds: true)).sizeThatFits(in: CGSize(width: 300, height: CGFloat.infinity)).height
        }
        XCTAssertEqual(height(24), 24 * lineHeight, accuracy: lineHeight / 2)
        XCTAssertEqual(height(30), 17 * lineHeight, accuracy: lineHeight / 2)
    }

    func testFoldIsSkippedOnlyUnderTheLineBound() {
        let normal = FoldLimits(maxLines: 24, shownLines: 16)
        let silent = FoldLimits(maxLines: 8, shownLines: 4)
        let a = { (count: Int) in String(repeating: "a", count: count) }
        XCTAssertEqual(UIFont.preferredFont(forTextStyle: .body).pointSize, 17)
        XCTAssertEqual(
            [
                mayFold(a(47), nil, normal), mayFold(a(48), nil, normal),
                mayFold(String(repeating: "ж", count: 11), nil, normal), mayFold(String(repeating: "ж", count: 12), nil, normal),
                mayFold(String(repeating: "a\n", count: 6), nil, normal), mayFold(String(repeating: "a\n", count: 7), nil, normal),
                mayFold(a(7), nil, silent), mayFold(a(8), nil, silent),
                mayFold("a", [FormattedText(text: "a", format: .bold(singleStar: false))], normal)
            ],
            [false, true, false, true, false, true, false, true, true]
        )
    }

    func testAsciiGlyphsAreAtMostTheGateWidth() {
        let font = UIFont.preferredFont(forTextStyle: .body)
        let widest = (0x20...0x7E).map { NSAttributedString(string: String(UnicodeScalar(UInt8($0))), attributes: [.font: font]).size().width }.max() ?? 0
        XCTAssertLessThanOrEqual(widest, 1.2 * font.pointSize)
    }

    func testIOS15FoldsOnlyClearlyOverTheLimit() {
        let limits = FoldLimits(maxLines: 24, shownLines: 16)
        let paragraph = String(repeating: "word ", count: 600)
        let folds = [lines(1...26), lines(1...30), paragraph].map { foldsByEstimate($0, width: 300, limits) } + [foldsByEstimate(paragraph, width: 3000, limits)]
        XCTAssertEqual(folds, [false, true, true, false])
    }

    @MainActor
    func testLongTextIsReportedForTheMenu() async throws {
        func reported(_ count: Int, folds: Bool) async throws -> Bool {
            let state = LongTextState()
            let window = UIWindow(windowScene: try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first))
            window.rootViewController = UIHostingController(rootView: fold(count, folds: folds).onPreferenceChange(LongText.self) { state.long = $0 })
            window.isHidden = false
            defer { window.isHidden = true }
            try await Task.sleep(nanoseconds: 300_000_000)
            return state.long
        }
        let long = try await reported(30, folds: true)
        let extended = try await reported(30, folds: false)
        let short = try await reported(10, folds: true)
        XCTAssertEqual([long, extended, short], [true, true, false])
    }

    func testReadMoreIsATappableMessageModal() throws {
        let link = FormattedText(text: "Read more", format: .modal(modalName: Format.modalMessage, text: ""))
        let r = messageText("Read more", [link], sender: nil, mentions: nil, userMemberId: nil, showSecrets: nil, backgroundColor: .white)
        XCTAssertTrue(r.handleTaps)
        XCTAssertEqual(r.string.attribute(NSAttributedString.Key("chat.simplex.app.modal"), at: 0, effectiveRange: nil) as? Format, link.format)
    }

    func testFullMessageFollowsTheItem() throws {
        let events = try recordedEvents("updates/group-read-more")
        let live = try XCTUnwrap(newItem(events[4]))
        let updated = try XCTUnwrap(events.compactMap { event -> ChatItem? in
            if case let .chatItemUpdated(_, update) = event { update.chatItem } else { nil }
        }.first)
        var deleted = updated
        deleted.meta.itemDeleted = .deleted(deletedTs: nil)
        guard case let .text(item) = fullMessage([updated], live) else { return XCTFail("not text") }
        XCTAssertEqual(item.text, lines(1...30, "live"))
        guard case .markedDeleted = fullMessage([deleted], live) else { return XCTFail("not marked deleted") }
        guard case .text = fullMessage([deleted], deleted) else { return XCTFail("not text") }
        guard case .closed = fullMessage([], live) else { return XCTFail("not closed") }
    }

    @MainActor
    func testSheetTakesTheChatLayoutOfItsView() async throws {
        let state = SheetState()
        let window = UIWindow(windowScene: try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first))
        window.rootViewController = UIHostingController(rootView: SheetHost(state: state).environment(\.chatLayout, .terminal))
        window.isHidden = false
        defer { window.isHidden = true }
        try await Task.sleep(nanoseconds: 100_000_000)
        state.shown = true
        try await waitFor { state.seen != nil }
        XCTAssertEqual(state.seen, .terminal)
        state.shown = false
        try await waitFor { window.rootViewController?.presentedViewController == nil }
    }

    private func fold(_ count: Int, folds: Bool) -> some View {
        let text = lines(1...count)
        return ReadMoreFold(
            limits: FoldLimits(maxLines: 24, shownLines: 16),
            lineHeight: lineHeight,
            background: .white,
            folds: folds,
            plainText: text,
            maxTextWidth: 300
        ) {
            Text(text).font(.body)
        } readMoreLine: {
            Text("Read more").font(.body)
        }
    }

    private var lineHeight: CGFloat {
        let font = UIFont.preferredFont(forTextStyle: .body)
        return font.lineHeight + font.leading
    }

    private func newItem(_ event: ChatEvent) -> ChatItem? {
        if case let .newChatItems(_, items) = event { items.first?.chatItem } else { nil }
    }

    private func lines(_ range: ClosedRange<Int>, _ word: String = "line") -> String {
        range.map { "\(word) \($0)" }.joined(separator: "\n")
    }
}

private final class LongTextState {
    var long = false
}

private final class SheetState: ObservableObject {
    @Published var shown = false
    var seen: ChatLayout? = nil
}

private struct SheetHost: View {
    @ObservedObject var state: SheetState

    var body: some View {
        Color.clear.appSheet(isPresented: $state.shown) { LayoutProbe(state: state) }
    }
}

private struct LayoutProbe: View {
    @Environment(\.chatLayout) private var chatLayout
    let state: SheetState

    var body: some View {
        Color.clear.onAppear { state.seen = chatLayout }
    }
}
