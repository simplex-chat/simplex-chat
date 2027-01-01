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

    func testFoldCandidatesByLineBreaksAndCharacters() {
        let normal = FoldLimits(maxLines: 24, shownLines: 16)
        let silent = FoldLimits(maxLines: 8, shownLines: 4)
        let a = { (count: Int) in String(repeating: "a", count: count) }
        let breaks = { (count: Int) in String(repeating: "\n", count: count) }
        XCTAssertEqual(
            [
                foldCandidate(a(384), normal), foldCandidate(a(385), normal),
                foldCandidate(breaks(24), normal), foldCandidate(breaks(25), normal),
                foldCandidate(a(128), silent), foldCandidate(a(129), silent),
                foldCandidate(breaks(8), silent), foldCandidate(breaks(9), silent)
            ],
            [false, true, false, true, false, true, false, true]
        )
    }

    @MainActor
    func testOnlyLongItemsAreFoldCandidates() throws {
        let long = try XCTUnwrap(newItem(try recordedEvents("updates/group-read-more")[0]))
        let short = ChatItem.getSample(1_000_001, .groupRcv(groupMember: GroupMember.sampleData), .now, "short", .rcvRead)
        let im = ItemsModel(secondaryIMFilter: nil)
        im.reversedChatItems = [long, short]
        XCTAssertEqual(MergedItems.create(im, []).foldCandidates, [long.id])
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

    func testATapOnTheLastLetterOfReadMoreIsOnIt() {
        let link = FormattedText(text: "Read more", format: .modal(modalName: Format.modalMessage, text: ""))
        let r = messageText("Read more", [link], sender: nil, mentions: nil, userMemberId: nil, showSecrets: nil, backgroundColor: .white)
        let line = CTLineCreateWithAttributedString(r.string as CFAttributedString)
        let left = CTLineGetOffsetForStringIndex(line, 8, nil)
        let right = CTLineGetOffsetForStringIndex(line, 9, nil)
        let at = CGPoint(x: left + (right - left) * 0.8, y: 0)
        XCTAssertEqual(characterIndex(in: line, at: at), 8, "a tap at \(at.x), the last letter from \(left) to \(right)")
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
