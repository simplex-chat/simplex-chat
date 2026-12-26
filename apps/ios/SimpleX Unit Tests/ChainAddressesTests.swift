import XCTest
import SwiftUI
import UIKit
@testable import SimpleX
@testable import SimpleXChat

private let btc = "bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
private let xmr = "8A3ZWAXrrQddvnT1fPrtbK86ZAoM4nai3Gjg1LEow3JWcryJtovMnHYZnxTJpCLmAbfWbnPMeTzPmMBjAhyd4xoM89hYq1c"
private let eth = "0xD7047Fe3Eecb2f2FF78d839dD927Be27Bc12c86a"
private let invoice = "lnbc2500u1pvjluezsp5zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygspp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu9qrsgquk0rl77nj30yxdy8j9vdx85fkpmdla2087ne0xh8nhedh8w27kyke0lp53ut353s06fv3qfegext0eh0ymjpf39tuven09sam30g4vgpfna3rh"
private let labeledToken = "[Dinner](ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=\(eth)&uint256=10000000)"
private let labeledUnlistedChain = "[Donate](ethereum:\(eth)@99999)"
private let unknownToken = "ethereum:0x1111111111111111111111111111111111111111@137/transfer?address=\(eth)&uint256=10000000"

final class ChainAddressesTests: RecordedAPITestCase {
    func testLinkTextOfEachCurrency() throws {
        let shown = try recordedMarkdown().mapValues { draw($0).string.string }
        let expected: [String: String] = [
            "<bitcoin:\(btc)?amount=0.001&label=SimpleX>": "₿\u{00A0}0.001",
            "Cheaper on Arbitrum: ethereum:\(eth)@42161?value=1e16": "Cheaper on Arbitrum: ETH\u{00A0}0.01 (Arbitrum One)",
            "Donations: \(btc). Cheers": "Donations: ₿\u{00A0}bc1q2g…\u{2060}5d4u. Cheers",
            "For the coffee: \(invoice) thanks!": "For the coffee: ϟ\u{00A0}0.0025 thanks!",
            "If you want to support the project: [Donate](monero:\(xmr)). Cheers": "If you want to support the project: Donate XMR\u{00A0}8A3ZWA…\u{2060}Yq1c. Cheers",
            "On Ethereum: \(eth)": "On Ethereum: ETH\u{00A0}0xD704…\u{2060}c86a",
            "Or this exact amount: monero:\(xmr)?tx_amount=0.25&recipient_name=SimpleX": "Or this exact amount: XMR\u{00A0}0.25",
            "Other networks: t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg, ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv, D99pV4n9TrPxBPCkQGx4w4SMSa6QjRBxPf, qq6c8vfvxqrk6rhdysgvkhqc24sggkfsx5nqvdlqcg, solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu":
                "Other networks: ZEC\u{00A0}t1fwjQ…\u{2060}S5Jg, LTC\u{00A0}ltc1q2…\u{2060}wfdv, DOGE\u{00A0}D99pV4…\u{2060}BxPf, BCH\u{00A0}qq6c8v…\u{2060}lqcg, SOL\u{00A0}7JCf5m…\u{2060}ARnu",
            "Suggested donation: bitcoin:\(btc)?amount=0.001&label=SimpleX Thank you!": "Suggested donation: ₿\u{00A0}0.001 Thank you!",
            "[Donate](monero:\(xmr))": "Donate XMR\u{00A0}8A3ZWA…\u{2060}Yq1c",
            labeledToken: "Dinner USDT\u{00A0}10 (Polygon)",
            labeledUnlistedChain: "Donate 0xD704…\u{2060}c86a (chain 99999)",
            "[\(btc)](bitcoin:\(btc))": "₿\u{00A0}bc1q2g…\u{2060}5d4u",
            btc: "₿\u{00A0}bc1q2g…\u{2060}5d4u",
            "bitcoin:\(btc)?amount=0.001&label=SimpleX&message=Thank%20you": "₿\u{00A0}0.001",
            unknownToken: "⚠\u{FE0E}\u{00A0}0xD704…\u{2060}c86a (Polygon) (unknown token)",
            "ethereum:\(eth)@100?value=1e16": "0.01 (chain 100)",
            "ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=\(eth)&uint256=10000000": "USDT\u{00A0}10 (Polygon)",
            "ethereum:0xd7047fe3eecb2f2ff78d839dd927be27bc12c86a": "ETH\u{00A0}0xD704…\u{2060}c86a",
            "ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@1/transfer?address=\(eth)&uint256=5000000": "USDT\u{00A0}5",
            "ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@99999/transfer?address=\(eth)&uint256=10000000": "⚠\u{FE0E}\u{00A0}0xD704…\u{2060}c86a (chain 99999) (unknown token)",
            "flux:t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg?amount=5&message=Thanks": "FLUX\u{00A0}5",
            "lightning:LNURL1DP68GURN8GHJ7UM9WFMXJCM99E3K7MF0V9CXJ0M385EKVCENXC6R2C35XVUKXEFCV5MKVV34X5EKZD3EV56NYD3HXQURZEPEXEJXXEPNXSCRVWFNV9NXZCN9XQ6XYEFHVGCXXCMYXYMNSERXFQ5FNS": "ϟ\u{00A0}lnurl1…\u{2060}5fns",
            "lightning:lno1pgx9getnwss8vetrw3hhyuckyypwa3eyt44h6txtxquqh7lz5djge4afgfjn7k4rgrkuag0jsd5xvxg": "ϟ\u{00A0}lno1pg…\u{2060}xvxg",
            invoice: "ϟ\u{00A0}0.0025",
            "solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu?amount=0.5": "SOL\u{00A0}0.5",
            "solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu?amount=10&spl-token=EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v": "USDC\u{00A0}10 (Solana)",
            "za19w5tpzrsd8x250l6h8qdxv70kg4an9ywljf4cqs5qk2hkw5ej5jw0zc0htg7qxws8vgm6xs3pj3": "FLUX\u{00A0}za19w5…\u{2060}3pj3",
            "zel:t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg?amount=5": "FLUX\u{00A0}5"
        ]
        XCTAssertEqual(shown, expected)
    }

    func testUnknownCurrencyIsOrange() throws {
        let markdown = try recordedMarkdown()
        let bitcoin = draw(try XCTUnwrap(markdown["Donations: \(btc). Cheers"])).string
        let unlistedChain = draw(try XCTUnwrap(markdown["ethereum:\(eth)@100?value=1e16"])).string
        let token = draw(try XCTUnwrap(markdown[unknownToken])).string
        XCTAssertEqual(linkColors(bitcoin), [uiLinkColor])
        XCTAssertEqual(linkColors(unlistedChain), [uiLinkColor])
        XCTAssertEqual(linkColors(token), [.systemOrange])
        let sign = (bitcoin.string as NSString).range(of: "₿").location
        XCTAssertNil(bitcoin.attribute(.underlineStyle, at: sign, effectiveRange: nil))
        XCTAssertNotNil(bitcoin.attribute(.underlineStyle, at: sign + 2, effectiveRange: nil))
    }

    func testSignAfterLabelIsUnderlinedAndChainNameIsItalic() throws {
        let markdown = try recordedMarkdown()
        let labeled = draw(try XCTUnwrap(markdown[labeledToken]), messageSigned: false).string
        let chain = draw(try XCTUnwrap(markdown[labeledToken])).string
        XCTAssertNotNil(labeled.attribute(.underlineStyle, at: (labeled.string as NSString).range(of: "⚠\u{FE0E}").location, effectiveRange: nil))
        let chainFont = try XCTUnwrap(chain.attribute(.font, at: (chain.string as NSString).range(of: "(Polygon)").location, effectiveRange: nil) as? UIFont)
        XCTAssertTrue(chainFont.fontDescriptor.symbolicTraits.contains(.traitItalic))
        let warningChainFont = try XCTUnwrap(labeled.attribute(.font, at: (labeled.string as NSString).range(of: "(Polygon)").location, effectiveRange: nil) as? UIFont)
        XCTAssertTrue(warningChainFont.fontDescriptor.symbolicTraits.contains(.traitItalic))
        let bitcoin = draw(try XCTUnwrap(markdown["Donations: \(btc). Cheers"]), messageSigned: false).string
        XCTAssertNil(bitcoin.attribute(.underlineStyle, at: (bitcoin.string as NSString).range(of: "₿").location, effectiveRange: nil))
    }

    func testNotSignedKeepsLabelAndUnknownReason() throws {
        let markdown = try recordedMarkdown()
        let drawn = try [labeledToken, unknownToken, "ethereum:\(eth)@100?value=1e16"].map { draw(try XCTUnwrap(markdown[$0]), messageSigned: false).string.string }
        XCTAssertEqual(drawn, [
            "Dinner ⚠\u{FE0E}\u{00A0}USDT\u{00A0}10 (Polygon) (not signed)",
            "⚠\u{FE0E}\u{00A0}0xD704…\u{2060}c86a (Polygon) (unknown token, not signed)",
            "⚠\u{FE0E}\u{00A0}0.01 (chain 100) (not signed)"
        ])
    }

    func testAddressInProfileDescriptionIsText() throws {
        try recorded("chain-addresses/links")
        let r = try XCTUnwrap(markdownProfileDescription(shortDescr: nil, description: "Donations: \(btc). Cheers", backgroundColor: .white))
        XCTAssertEqual(r.string.string, "Donations: \(btc). Cheers")
        XCTAssertEqual(linkColors(r.string), [])
        XCTAssertFalse(r.handleTaps)
    }

    @MainActor
    func testGroupAddressWithoutVerifiedSignatureIsNotSigned() async throws {
        try recorded("chain-addresses/group")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        let drawn = chat.chatItems.map { draw($0.formattedText, messageSigned: $0.messageSigned).string }
        XCTAssertEqual(drawn.map(\.string), ["donate ₿\u{00A0}bc1q2g…\u{2060}5d4u", "thanks, or ⚠\u{FE0E}\u{00A0}LTC\u{00A0}ltc1q2…\u{2060}wfdv (not signed)"])
        XCTAssertEqual(drawn.map(linkColors), [[uiLinkColor], [.systemOrange]])
        XCTAssertEqual(drawn.flatMap(taps).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u", "⚠\u{FE0E}\u{00A0}LTC\u{00A0}ltc1q2…\u{2060}wfdv (not signed)"])
    }

    @MainActor
    func testAlertShowsLinkTextAndAddress() async throws {
        try recorded("chain-addresses/links")
        let (chat, _) = try await apiGetChat(chatId: "@2", scope: nil, pagination: .last(count: 1))
        let item = try XCTUnwrap(chat.chatItems.first)
        let r = draw(item.formattedText, messageSigned: item.messageSigned)
        XCTAssertTrue(r.handleTaps)
        XCTAssertEqual(taps(r.string).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u", "Donate XMR\u{00A0}8A3ZWA…\u{2060}Yq1c", "ϟ\u{00A0}0.0025 to lnbc25…\u{2060}a3rh"])
        let markdown = try recordedMarkdown()
        let messages = try [
            "<bitcoin:\(btc)?amount=0.001&label=SimpleX>",
            "ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=\(eth)&uint256=10000000",
            "ethereum:\(eth)@100?value=1e16",
            "lightning:LNURL1DP68GURN8GHJ7UM9WFMXJCM99E3K7MF0V9CXJ0M385EKVCENXC6R2C35XVUKXEFCV5MKVV34X5EKZD3EV56NYD3HXQURZEPEXEJXXEPNXSCRVWFNV9NXZCN9XQ6XYEFHVGCXXCMYXYMNSERXFQ5FNS"
        ].flatMap { key in taps(draw(try XCTUnwrap(markdown[key])).string).map(alertMessage) }
        XCTAssertEqual(messages, [
            "₿\u{00A0}0.001 to bc1q2g…\u{2060}5d4u",
            "USDT\u{00A0}10 (Polygon) to 0xD704…\u{2060}c86a",
            "0.01 (chain 100) to 0xD704…\u{2060}c86a",
            "ϟ\u{00A0}lnurl1…\u{2060}5fns"
        ])
    }

    @MainActor
    func testAlertOfOwnItemIsLinkText() async throws {
        try recorded("chain-addresses/sent")
        let (chat, _) = try await apiGetChat(chatId: "@2", scope: nil, pagination: .last(count: 1))
        let item = try XCTUnwrap(chat.chatItems.first)
        let r = draw(item.formattedText, messageSigned: item.messageSigned)
        XCTAssertEqual(taps(r.string).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u", "Donate XMR\u{00A0}8A3ZWA…\u{2060}Yq1c", "ϟ\u{00A0}0.0025 to lnbc25…\u{2060}a3rh"])
    }

    @MainActor
    func testAlertOfOwnGroupItemIsLinkText() async throws {
        try recorded("chain-addresses/group-sent")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        let drawn = chat.chatItems.map { draw($0.formattedText, messageSigned: $0.messageSigned).string }
        XCTAssertEqual(drawn.flatMap(taps).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u", "LTC\u{00A0}ltc1q2…\u{2060}wfdv"])
    }

    @MainActor
    func testAlertOfNoteIsLinkText() async throws {
        try recorded("chain-addresses/note")
        let (chat, _) = try await apiGetChat(chatId: "*1", scope: nil, pagination: .last(count: 1))
        let note = try XCTUnwrap(chat.chatItems.first)
        var received = note
        received.chatDir = .localRcv
        let drawn = [note, received].map { draw($0.formattedText, messageSigned: $0.messageSigned).string }
        XCTAssertEqual(drawn.flatMap(taps).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u", "₿\u{00A0}bc1q2g…\u{2060}5d4u"])
    }

    @MainActor
    func testAlertOfChannelPostIsLinkText() async throws {
        try recorded("chain-addresses/channel")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 1))
        let post = try XCTUnwrap(chat.chatItems.first)
        XCTAssertEqual(taps(draw(post.formattedText, messageSigned: post.messageSigned).string).map(alertMessage), ["₿\u{00A0}bc1q2g…\u{2060}5d4u"])
    }

    @MainActor
    func testOpenWithoutWalletOffersCopyAndQRCode() async throws {
        try recorded("chain-addresses/links")
        let (chat, _) = try await apiGetChat(chatId: "@2", scope: nil, pagination: .last(count: 1))
        let item = try XCTUnwrap(chat.chatItems.first)
        let tap = try XCTUnwrap(taps(draw(item.formattedText, messageSigned: item.messageSigned).string).first)
        getTopViewController()?.present(openWalletAlert(tap), animated: false)
        try await assertTexts(["Open in wallet?", "₿\u{00A0}bc1q2g…\u{2060}5d4u", "Cancel", "Open"])
        try await press("Open")
        try await assertTexts(["No wallet app", "Scan the QR code with a wallet on another device.", "Cancel", "Copy"])
        XCTAssertTrue(try viewTree(XCTUnwrap(presented()).view).contains { String(describing: type(of: $0)).contains("QRCode") })
        defer { UIPasteboard.general.items = [] }
        UIPasteboard.general.string = ""
        try await press("Copy")
        try await waitFor { UIPasteboard.general.string == "bitcoin:\(btc)" }
    }

    @MainActor
    func testAddressSigningNoticeForGroupMessageWithAddress() async throws {
        try recorded("chain-addresses/group-sent")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        let item = try XCTUnwrap(chat.chatItems.first)
        let composed = [
            ComposeState(message: item.text, parsedMessage: item.formattedText ?? []),
            ComposeState(message: "thanks", parsedMessage: FormattedText.plain("thanks")),
            ComposeState(editingItem: item),
            ComposeState(forwardingItems: [item], fromChatInfo: chat.chatInfo)
        ]
        XCTAssertEqual(composed.map { $0.signedForChainAddress(chat) }, [true, false, false, true])
    }

    @MainActor
    func testAddressSigningNoticeForLiveUpdateUntilItemIsSigned() async throws {
        try recorded("chain-addresses/group-sent")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        let item = try XCTUnwrap(chat.chatItems.first)
        var unsigned = item
        unsigned.meta.msgVerified = nil
        let typed = ComposeState(message: item.text, parsedMessage: item.formattedText ?? [])
        let live = [unsigned, item].map { typed.copy(liveMessage: LiveMessage(chatItem: $0, typedMsg: item.text, sentMsg: "")) }
        XCTAssertEqual(live.map { $0.signedForChainAddress(chat) }, [true, false])
    }

    @MainActor
    func testNoAddressSigningNoticeWhereGroupSignsAll() async throws {
        try recorded("chain-addresses/group-sent")
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        let item = try XCTUnwrap(chat.chatItems.first)
        guard case var .group(groupInfo, scope) = chat.chatInfo else { return XCTFail("not a group") }
        groupInfo.fullGroupPreferences.signMessages = GroupPreference(enable: .on)
        let signingAll = Chat(chatInfo: .group(groupInfo: groupInfo, groupChatScope: scope))
        XCTAssertFalse(ComposeState(message: item.text, parsedMessage: item.formattedText ?? []).signedForChainAddress(signingAll))
    }

    @MainActor
    func testDontShowAgainSendsAndTurnsNoticeOff() async throws {
        defer { showAddressSigningNoticeDefault.set(true) }
        var sent = 0
        getTopViewController()?.present(addressSigningNotice(send: { sent += 1 }, cancel: {}), animated: false)
        try await assertTexts(["Chain address", "Signed in groups and channels to protect message integrity.", "Sign & send", "Don't show again", "Cancel"])
        try await press("Don't show again")
        XCTAssertEqual(sent, 1)
        XCTAssertFalse(showAddressSigningNoticeDefault.get())
    }

    private func viewTree(_ view: UIView) -> [UIView] {
        [view] + view.subviews.flatMap(viewTree)
    }

    private func recordedMarkdown() throws -> [String: [FormattedText]?] {
        let markdown = try XCTUnwrap(try fixtureJSON("chain-addresses/links") as? [String: Any])["markdown"] as? [String: Any]
        return try XCTUnwrap(markdown).mapValues { parsed in
            try jsonDecoder.decode(ParsedMarkdown.self, from: JSONSerialization.data(withJSONObject: singleFieldJSON(parsed))).formattedText
        }
    }

    private func draw(_ formattedText: [FormattedText]?, messageSigned: Bool = true) -> MsgTextResult {
        messageText("", formattedText, sender: nil, mentions: nil, userMemberId: nil, messageSigned: messageSigned, showSecrets: nil, backgroundColor: .white)
    }

    private func linkColors(_ s: NSAttributedString) -> [UIColor] {
        var colors: [UIColor] = []
        s.enumerateAttribute(.foregroundColor, in: NSRange(location: 0, length: s.length)) { color, _, _ in
            if let color = color as? UIColor, color != UIColor.label { colors.append(color) }
        }
        return colors
    }

    private func taps(_ s: NSAttributedString) -> [ChainAddressTap] {
        var taps: [ChainAddressTap] = []
        var linkEnd = -1
        s.enumerateAttribute(chainAddressAttrKey, in: NSRange(location: 0, length: s.length)) { tap, range, _ in
            if let tap = tap as? ChainAddressTap {
                if range.location != linkEnd { taps.append(tap) }
                linkEnd = range.location + range.length
            }
        }
        return taps
    }

    private func alertMessage(_ tap: ChainAddressTap) -> String {
        openWalletAlert(tap).message ?? ""
    }
}
