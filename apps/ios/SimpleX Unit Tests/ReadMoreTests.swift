import XCTest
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

    private func fold(_ text: String) throws -> ShownText? {
        let parsed = try XCTUnwrap(try recordedMarkdown()[text], "not recorded: \(text.prefix(40))")
        return foldedText(ShownText(formattedText: parsed.formattedText ?? FormattedText.plain(text), markdownBlocks: parsed.markdownBlocks), phone) {
            segmentDisplayText($0, mentions: nil, messageSigned: true)
        }
    }

    private func drawn(_ text: ShownText) -> String {
        text.formattedText.map { segmentDisplayText($0, mentions: nil, messageSigned: true) }.joined()
    }

    private func lines(_ range: ClosedRange<Int>) -> String {
        range.map { "line \($0)" }.joined(separator: "\n")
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
