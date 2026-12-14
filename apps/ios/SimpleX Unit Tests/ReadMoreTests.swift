import XCTest
import SwiftUI
import UIKit
@testable import SimpleX
@testable import SimpleXChat

private let phone = FoldLimits(maxLines: 24, shownLines: 16, lineChars: 32)
private let longLink = "https://example.com/" + String(repeating: "a", count: 60)

final class ReadMoreTests: XCTestCase {
    func testFoldsOver24LinesTo16() throws {
        XCTAssertNil(try fold(lines(1...24)))
        XCTAssertEqual(drawn(try XCTUnwrap(try fold(lines(1...25)))), lines(1...16))
    }

    func testCutsLongLineAfterLastWord() throws {
        let words = (1...130).map { "word\($0)" }.joined(separator: " ")
        XCTAssertEqual(drawn(try XCTUnwrap(try fold(words))), (1...74).map { "word\($0)" }.joined(separator: " ") + "…")
    }

    func testFoldsListByEntries() throws {
        let f = try XCTUnwrap(try fold("# Steps\n" + (1...30).map { "- step \($0)" }.joined(separator: "\n")))
        guard case let .list(items)? = f.markdownBlocks?.last else { return XCTFail("no list") }
        XCTAssertEqual(f.markdownBlocks?.count, 2)
        XCTAssertEqual(items.count, 15)
        XCTAssertTrue(drawn(f).hasSuffix("step 15"))
    }

    func testFoldsCodeBlockByLines() throws {
        let f = try XCTUnwrap(try fold("```\n" + codeLines(100...129) + "\n```"))
        XCTAssertEqual(drawn(f), "\n" + codeLines(100...114))
    }

    func testFoldsTableByRows() throws {
        let f = try XCTUnwrap(try fold("| n | value |\n|---|---|\n" + (1...30).map { "| \($0) | v\($0) |" }.joined(separator: "\n")))
        guard case let .table(_, header, rows)? = f.markdownBlocks?.first else { return XCTFail("no table") }
        XCTAssertEqual(header.count, 2)
        XCTAssertEqual(rows.count, 14)
    }

    func testCountsSimplexLinkAsDescription() throws {
        let links = try recordedMarkdown().keys.first { $0.hasPrefix("https://simplex.chat/invitation") }
        XCTAssertNil(try fold(try XCTUnwrap(links)))
    }

    func testCutsBeforeLinkInsideLine() throws {
        let text = lines(1...15) + "\nsee " + longLink + "\n" + lines(1...10)
        XCTAssertEqual(drawn(try XCTUnwrap(try fold(text))), lines(1...15) + "\nsee…")
    }

    func testCutsAfterLineBeforeLinkAtCut() throws {
        let text = lines(1...15) + "\n" + longLink + " end\n" + lines(1...10)
        XCTAssertEqual(drawn(try XCTUnwrap(try fold(text))), lines(1...15))
    }

    func testKeepsFirstLinkWhole() throws {
        let link = "https://example.com/" + String(repeating: "a", count: 800)
        XCTAssertEqual(drawn(try XCTUnwrap(try fold(link + " end"))), link + "…")
    }

    func testSegmentTextIsDrawnText() throws {
        for (text, parsed) in try recordedMarkdown() {
            for ft in parsed.formattedText ?? FormattedText.plain(text) {
                let r = messageText("", [ft], sender: nil, mentions: nil, userMemberId: nil, messageSigned: true, showSecrets: nil, backgroundColor: .white, range: 0..<1)
                XCTAssertEqual(segmentDisplayText(ft, mentions: nil, messageSigned: true), r.string.string)
            }
        }
    }

    func testLimitsByPriority() throws {
        let items = try recordedEvents("updates/group-read-more").compactMap { event -> ChatItem? in
            if case let .newChatItems(_, items) = event { items.first?.chatItem } else { nil }
        }
        XCTAssertEqual(items.map { [foldLimits($0.meta).maxLines, foldLimits($0.meta).shownLines] }, [[24, 16], [24, 16], [8, 4], [8, 4], [24, 16]])
    }

    func testReadMoreIsATappableMessageModal() throws {
        let drawn = withReadMore(try XCTUnwrap(try fold(lines(1...25))), "Read more")
        let r = messageText("", drawn.formattedText, sender: nil, mentions: nil, userMemberId: nil, showSecrets: nil, backgroundColor: .white)
        let at = (r.string.string as NSString).range(of: "Read more").location
        XCTAssertTrue(r.handleTaps)
        XCTAssertEqual(r.string.attribute(NSAttributedString.Key("chat.simplex.app.modal"), at: at, effectiveRange: nil) as? Format, .modal(modalName: Format.modalMessage, text: ""))
    }

    func testLiveTypingDotsEndTheLastShownLine() throws {
        let live = try XCTUnwrap(try recordedEvents("updates/group-read-more").compactMap { event -> ChatItem? in
            if case let .chatItemUpdated(_, update) = event { update.chatItem } else { nil }
        }.first)
        XCTAssertTrue(live.meta.isLive)
        let text = withReadMore(try XCTUnwrap(itemFold(live)), "Read more")
        let plain = MsgContentView(chat: Chat.sampleData, text: itemText(live), formattedText: text.formattedText, textStyle: .body, meta: live.meta, textColor: .black)
        XCTAssertTrue(plain.msgText().string.string.contains("live 16   \nRead more"))
        func blockTexts(_ source: String) throws -> [String] {
            let folded = withReadMore(try XCTUnwrap(try fold(source)), "Read more")
            let blocks = try XCTUnwrap(folded.markdownBlocks)
            let view = MsgContentView(chat: Chat.sampleData, text: source, formattedText: folded.formattedText, markdownBlocks: blocks, textStyle: .body, meta: live.meta, blockLayout: true, textColor: .black)
            let ranges = blockTextRanges(blocks)
            return ranges.indices.map { i in
                view.blockText(folded.formattedText, blocks, i, ranges[i].range.from..<ranges[i].range.to, UIFont.preferredFont(forTextStyle: .body), 0, i == ranges.count - 1).string.string
            }
        }
        XCTAssertEqual(Array(try blockTexts("# Steps\n" + (1...30).map { "- step \($0)" }.joined(separator: "\n")).suffix(2)), ["step 15   ", "Read more"])
        XCTAssertEqual(try blockTexts("```\n" + codeLines(100...129) + "\n```").last, "Read more   ")
    }

    func testRecordedItemsFoldByPriority() throws {
        let folds = try recordedEvents("updates/group-read-more").compactMap(newItem).map { itemFold($0).map(drawn) }
        XCTAssertEqual(folds, [lines(1...16, "line"), lines(1...16, "important"), lines(1...4, "agent"), nil, nil])
    }

    func testLiveMessageFoldsAfterItsUpdate() throws {
        let events = try recordedEvents("updates/group-read-more")
        let updated = try XCTUnwrap(events.compactMap { event -> ChatItem? in
            if case let .chatItemUpdated(_, update) = event { update.chatItem } else { nil }
        }.first)
        XCTAssertNil(itemFold(try XCTUnwrap(newItem(events[4]))))
        XCTAssertEqual(itemFold(updated).map(drawn), lines(1...16, "live"))
    }

    func testChatCardFoldsWithoutItsLink() throws {
        let (text, parsed) = try XCTUnwrap(try recordedMarkdown().first { $0.key.hasPrefix("line 1\n") && $0.key.contains("invitation") })
        let fts = try XCTUnwrap(parsed.formattedText)
        let link = MsgChatLink.invitation(invLink: try XCTUnwrap(fts.last).text, profile: Profile.sampleData)
        var card = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, text, .rcvRead), content: .rcvMsgContent(msgContent: .chat(text: text, chatLink: link, ownerSig: nil)), formattedText: fts)
        XCTAssertNil(itemFold(card))
        card.content = .rcvMsgContent(msgContent: .text(text))
        XCTAssertNotNil(itemFold(card))
    }

    func testItemInfoFoldsEachVersion() throws {
        let commands = try XCTUnwrap((try fixtureJSON("read-more-info") as? [String: [String: Any]])?["commands"])
        let decoded: APIResult<ChatResponse0> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(try XCTUnwrap(commands.values.first))))
        let recorded: (ChatItem, ChatItemInfo)? = if case let .result(.chatItemInfo(_, aci, info)) = decoded { (aci.chatItem, info) } else { nil }
        let (ci, info) = try XCTUnwrap(recorded, "not item info: \(decoded.responseType)")
        let folds = info.itemVersions.map { v in
            foldedText(ShownText(formattedText: v.formattedText ?? FormattedText.plain(v.msgContent.text), markdownBlocks: v.markdownBlocks), foldLimits(ci.meta)) {
                segmentDisplayText($0, mentions: ci.mentions, messageSigned: nil)
            }
        }
        XCTAssertEqual(folds.map { $0.map(drawn) }, [lines(1...16, "second"), lines(1...16, "first")])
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

    private func newItem(_ event: ChatEvent) -> ChatItem? {
        if case let .newChatItems(_, items) = event { items.first?.chatItem } else { nil }
    }

    private func fold(_ text: String) throws -> ShownText? {
        let parsed = try XCTUnwrap(try recordedMarkdown()[text], "not recorded: \(text.prefix(40))")
        return foldedText(ShownText(formattedText: parsed.formattedText ?? FormattedText.plain(text), markdownBlocks: parsed.markdownBlocks), phone) {
            segmentDisplayText($0, mentions: nil, messageSigned: true)
        }
    }

    private func drawn(_ text: ShownText) -> String {
        text.formattedText.map { segmentDisplayText($0, mentions: nil, messageSigned: true) }.joined()
    }

    private func lines(_ range: ClosedRange<Int>, _ word: String = "line") -> String {
        range.map { "\(word) \($0)" }.joined(separator: "\n")
    }

    private func codeLines(_ range: ClosedRange<Int>) -> String {
        range.map { "\($0)" + String(repeating: "x", count: 97) }.joined(separator: "\n")
    }

    private func recordedMarkdown() throws -> [String: ParsedMarkdown] {
        let markdown = try XCTUnwrap(try XCTUnwrap(try fixtureJSON("read-more") as? [String: Any])["markdown"] as? [String: Any])
        return try markdown.mapValues { parsed in
            try jsonDecoder.decode(ParsedMarkdown.self, from: JSONSerialization.data(withJSONObject: singleFieldJSON(parsed)))
        }
    }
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
