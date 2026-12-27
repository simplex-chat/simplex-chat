import XCTest
import SwiftUI
import UIKit
import AVFoundation
import CallKit
import ImageIO
import Metal
import PushKit
import UniformTypeIdentifiers
import WebRTC
import LZString
@testable import SimpleX
@testable import SimpleXChat

final class SnapshotTests: XCTestCase {
    private var fixedQRCode: UIImage?

    override func setUp() async throws {
        fixedQRCode = await generateImage(previewQRLink, tintColor: UIColor(red: 0.023, green: 0.176, blue: 0.337, alpha: 1), errorLevel: "M")
    }

    @MainActor
    func testPreviews() throws {
        NSTimeZone.default = try XCTUnwrap(TimeZone(identifier: "UTC"))
        let env = ProcessInfo.processInfo.environment
        let dir = URL(fileURLWithPath: env["SNAPSHOT_DIR"] ?? NSTemporaryDirectory() + "snapshots", isDirectory: true)
        let size = env["SNAPSHOT_SIZE"] ?? "large"
        let shard = Int(env["SNAPSHOT_SHARD"] ?? "") ?? 0
        let shards = Int(env["SNAPSHOT_SHARDS"] ?? "") ?? 1
        try FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        ChatModel.shared.currentUser = User.sampleData
        let core = RecordedCore()
        defer { core.restore() }
        try core.replay("previews", recordedKey: previewRequestKey)
        let pictures = ImageIOPictures()
        defer { pictures.restore() }
        let restoreOnboarded = setOnboarded()
        defer { restoreOnboarded() }
        try loadStartedChat()
        BadgeModel.shared.set(userId: User.sampleData.userId, badgeState: nil)
        let commands = CoreCommands()
        let sendCmd = sendSimpleXCmdStr
        sendSimpleXCmdStr = { cmd, ctrl, retryNum in commands.track(cmd) { sendCmd(cmd, ctrl, retryNum) } }
        var index: [[String: Any]] = []
        for dark in [false, true] {
            let theme = snapshotTheme(dark)
            CurrentColors = theme
            let scenes = previewScenes().filter { $0.allSizes || size == "large" }
            for (i, scene) in scenes.enumerated() where i % shards == shard {
                try autoreleasepool {
                    let themeName = dark ? "dark" : "light"
                    let file = "\(scene.name)-\(themeName)-\(size).png"
                    let image = try renderScene(scene, theme.toAppTheme(), dark: dark, fixedQRCode: fixedQRCode, commands: commands, in: windowScene)
                    try XCTUnwrap(image.pngData()).write(to: dir.appendingPathComponent(file))
                    index.append([
                        "scene": scene.name,
                        "theme": themeName,
                        "size": size,
                        "file": file,
                        "width": Int((image.size.width * image.scale).rounded()),
                        "height": Int((image.size.height * image.scale).rounded()),
                        "scale": image.scale,
                        "contentSizeCategory": UIApplication.shared.preferredContentSizeCategory.rawValue
                    ])
                }
            }
            print("snapshot pass \(dark ? "dark" : "light"): windows \(windowScene.windows.count)")
        }
        let data = try JSONSerialization.data(withJSONObject: index, options: [.prettyPrinted, .sortedKeys])
        try data.write(to: dir.appendingPathComponent("index-\(size)-\(shard).json"))
        XCTAssertEqual(core.requests().filter { !$0.hasPrefix("/_network info ") }, [], "requests without recorded responses")
    }

    @MainActor
    func testFirstLayout() throws {
        NSTimeZone.default = try XCTUnwrap(TimeZone(identifier: "UTC"))
        let env = ProcessInfo.processInfo.environment
        let size = env["SNAPSHOT_SIZE"] ?? "large"
        let dir = layoutCheckDir(env)
        try FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        ChatModel.shared.currentUser = User.sampleData
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        let fixtures = SnapshotFixtures()
        var index: [[String: Any]] = []
        for terminal in [true, false] {
            let chats = [("direct", fixtures.overviewDirect(terminal: terminal)), ("group", fixtures.overviewGroup(terminal: terminal)), ("channel", fixtures.overviewChannel(terminal: terminal))]
            for (name, rows) in chats {
                let scene = "\(name)-\(terminal ? "terminal" : "classic")-\(size)"
                let scrollView = EndlessScrollView<MergedItem>(frame: .zero)
                let host = UIHostingController(rootView: ScrollRepresentable(scrollView: scrollView) { (i: Int, item: MergedItem) in
                    rows.row(i, item)
                        .environmentObject(ChatModel.shared)
                        .environmentObject(appTheme)
                })
                let window = UIWindow(windowScene: windowScene)
                window.overrideUserInterfaceStyle = .light
                window.rootViewController = host
                window.frame = windowScene.screen.bounds
                window.isHidden = false
                settle()
                scrollView.updateItems(rows.mergedItems.items)
                settle()
                let first = scrollView.listState.visibleItems.map { $0.view.frame.height }
                try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("\(scene)-first.png"))
                scrollView.updateItems(rows.mergedItems.items, true)
                settle()
                let reloaded = scrollView.listState.visibleItems.map { $0.view.frame.height }
                try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("\(scene)-reloaded.png"))
                window.isHidden = true
                window.rootViewController = nil
                index.append(["scene": scene, "first": first, "reloaded": reloaded])
                print("first layout \(scene): first \(first), reloaded \(reloaded)")
                XCTAssertEqual(first.count, reloaded.count, scene)
                for (a, b) in zip(first, reloaded) {
                    XCTAssertEqual(a, b, accuracy: 0.5, scene)
                }
            }
        }
        let data = try JSONSerialization.data(withJSONObject: index, options: [.prettyPrinted, .sortedKeys])
        try data.write(to: dir.appendingPathComponent("first-layout-\(size).json"))
    }

    @MainActor
    func testLayoutSwitch() throws {
        let env = ProcessInfo.processInfo.environment
        guard (env["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let dir = layoutCheckDir(env)
        try FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        ChatModel.shared.currentUser = User.sampleData
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        let sceneDelegate = SceneDelegate()
        let appearance = {
            UIHostingController(rootView: AppearanceSettings()
                .environmentObject(ChatModel.shared)
                .environmentObject(sceneDelegate)
                .environmentObject(appTheme))
        }
        chatLayoutDefault.set(.classic)
        let window = UIWindow(windowScene: windowScene)
        window.overrideUserInterfaceStyle = .light
        window.rootViewController = appearance()
        window.frame = windowScene.screen.bounds
        window.isHidden = false
        settle()
        try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("appearance-1-classic.png"))
        chatLayoutDefault.set(.terminal)
        settle()
        try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("appearance-2-terminal-switched.png"))
        window.rootViewController = appearance()
        settle()
        try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("appearance-3-terminal-reopened.png"))
        chatLayoutDefault.set(.classic)
        settle()
        try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("appearance-4-classic-switched.png"))
        window.isHidden = true
        window.rootViewController = nil
    }

    @MainActor
    func testAppearanceProfileImages() throws {
        let env = ProcessInfo.processInfo.environment
        guard (env["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let dir = layoutCheckDir(env)
        try FileManager.default.createDirectory(at: dir, withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        ChatModel.shared.currentUser = User.sampleData
        for dark in [false, true] {
            let theme = snapshotTheme(dark)
            CurrentColors = theme
            let window = UIWindow(windowScene: windowScene)
            window.overrideUserInterfaceStyle = dark ? .dark : .light
            window.rootViewController = UIHostingController(rootView: AppearanceSettings()
                .environmentObject(ChatModel.shared)
                .environmentObject(SceneDelegate())
                .environmentObject(theme.toAppTheme()))
            window.frame = CGRect(x: 0, y: 0, width: windowScene.screen.bounds.width, height: 1600)
            window.isHidden = false
            settle()
            try XCTUnwrap(windowImage(window).pngData()).write(to: dir.appendingPathComponent("appearance-profile-images-\(dark ? "dark" : "light").png"))
            window.isHidden = true
            window.rootViewController = nil
        }
    }

    @MainActor
    func testTerminalSpacing() {
        let items = SnapshotFixtures().spacingItems()
        let p = terminalParagraphGap
        let rows = zip(items.dropFirst(), items).map { item, older in
            let sender = terminalItemShowsSender(item, older)
            let largeGap = !item.chatDir.sameDirection(older.chatDir) || item.meta.itemTs.timeIntervalSince(older.meta.itemTs) > 60
            return (sender: sender, gap: terminalRowGap(item, older, separated: false, largeGap: largeGap, hasSenderRow: sender), card: terminalItemStartsWithCard(item, revealed: true))
        }
        XCTAssertEqual(items.map { $0.isOneLine(layout: .terminal) }, [false, true, true, true, true, true, true, false, true, true, false, true, false, false])
        XCTAssertEqual(rows.map { $0.sender }, [true, true, false, false, true, false, true, false, true, true, true, false, true])
        XCTAssertEqual(rows.map { $0.gap }, [p, p, 0, 0, p, 0, p, p, p, p, p, p, p])
        XCTAssertEqual(rows.map { $0.card }, [false, false, false, false, false, false, false, false, false, true, true, true, false])
        XCTAssertEqual(items.suffix(2).map(terminalTextTopGap), [p, 0])
        let live = items.map { item in
            var live = item
            live.meta.itemLive = true
            return live
        }
        XCTAssertEqual(live.map(terminalTextTopGap), items.map(terminalTextTopGap))
        XCTAssertEqual(live.map(terminalCardTopGap), items.map(terminalCardTopGap))
        XCTAssertEqual(live.map { terminalItemStartsWithCard($0, revealed: true) }, items.map { terminalItemStartsWithCard($0, revealed: true) })
        XCTAssertEqual(live.map { $0.isOneLine(layout: .terminal) }, items.map { $0.isOneLine(layout: .terminal) })
        let edges = SnapshotFixtures().spacingEdgeItems()
        XCTAssertEqual(edges.map { terminalItemStartsWithCard($0, revealed: true) }, [true, false, true, true])
        XCTAssertEqual(edges.suffix(3).map(terminalTextTopGap), [0, 0, 0])
    }

    func testTerminalStatusWithoutTime() {
        let statuses: [CIStatus] = [
            .sndNew,
            .sndSent(sndProgress: .complete),
            .sndSent(sndProgress: .partial),
            .sndRcvd(msgRcptStatus: .ok, sndProgress: .complete),
            .sndRcvd(msgRcptStatus: .ok, sndProgress: .partial),
            .sndRcvd(msgRcptStatus: .badMsgHash, sndProgress: .complete),
            .sndErrorAuth,
            .rcvNew,
            .rcvRead
        ]
        XCTAssertEqual(statuses.map { terminalShowsStatus($0, showTimestamp: false) }, [false, false, true, false, true, true, true, false, false])
        XCTAssertEqual(statuses.map { terminalShowsStatus($0, showTimestamp: true) }, Array(repeating: true, count: statuses.count))
    }

    func testTerminalMediaAndAvatarSizes() {
        XCTAssertEqual(terminalMediaWidth(402), 378)
        XCTAssertEqual(terminalMediaWidth(1000), 500)
        XCTAssertEqual(terminalColumn(30), 38)
        XCTAssertEqual(terminalColumn(0), 0)
        XCTAssertEqual(terminalMediaWidth(402 - terminalColumn(30)), 340)
        XCTAssertEqual(terminalPillStart(terminalColumn(30)), 0)
        XCTAssertEqual(terminalPillStart(terminalColumn(0)), 12)
        XCTAssertEqual(scaledMemberImageSize(.large, terminalMemberImageBaseSize), 30)
    }

    func testVoiceMessageTimeFormatting() {
        XCTAssertEqual(voiceMessageTime(90), "01:30")
        XCTAssertEqual(voiceMessageTime(3600), "01:00:00")
        XCTAssertEqual(voiceMessageTime(TimeInterval(Int.max)), "00:00")
        XCTAssertEqual(voiceMessageTime(.nan), "00:00")
        XCTAssertEqual(voiceMessageTime_(nil), "00:00")
        XCTAssertEqual(voiceMessageTime_(TimeInterval(Int.max)), "00:00")
    }

    func testIceCandidateIndexValidation() async {
        let responses = CallResponses()
        let client = WebRTCClient({ await responses.add($0) }, .constant(nil))
        client.activeCall = client.initializeCall(nil, .audio, nil, nil)
        defer { client.endCall() }
        let valid = WCallCommand.ice(iceCandidates: iceCandidates(sdpMLineIndex: 0))
        let aboveRange = WCallCommand.ice(iceCandidates: iceCandidates(sdpMLineIndex: Int64(Int32.max) + 1))
        let belowRange = WCallCommand.ice(iceCandidates: iceCandidates(sdpMLineIndex: Int64(Int32.min) - 1))
        await client.sendCallCommand(command: valid)
        await client.sendCallCommand(command: aboveRange)
        await client.sendCallCommand(command: belowRange)
        let validResponse = await responses.response(to: valid)
        let aboveRangeResponse = await responses.response(to: aboveRange)
        let belowRangeResponse = await responses.response(to: belowRange)
        XCTAssertEqual(validResponse?.respType, "ok")
        XCTAssertEqual(aboveRangeResponse?.respType, "error")
        XCTAssertEqual(belowRangeResponse?.respType, "error")
    }

    @MainActor
    func testOfferIceCandidateIndexValidation() async throws {
        let peers = CallPeers()
        defer { peers.close() }
        peers.peer.addTransceiver(of: .audio)
        let (offer, _) = await peers.peer.offer()
        let sdp = try XCTUnwrap(offer?.sdp)
        let offerWithIndex = { (sdpMLineIndex: Int64) in
            WCallCommand.offer(
                offer: compressToBase64(input: encodeJSON(CustomRTCSessionDescription(type: .offer, sdp: sdp))),
                iceCandidates: iceCandidates(sdpMLineIndex: sdpMLineIndex),
                media: .audio
            )
        }
        let outOfRangeResponse = await peers.receive(offerWithIndex(Int64(Int32.max) + 1))
        XCTAssertNil(outOfRangeResponse)
        XCTAssertNil(peers.client.activeCall)
        let validResponse = await peers.receive(offerWithIndex(0))
        XCTAssertEqual(validResponse?.respType, "answer")
    }

    @MainActor
    func testAnswerIceCandidateIndexValidation() async throws {
        let peers = CallPeers()
        defer { peers.close() }
        try await peers.start()
        let answer = try await peers.peerAnswer()
        let outOfRangeResponse = await peers.receive(.answer(answer: answer, iceCandidates: iceCandidates(sdpMLineIndex: Int64(Int32.max) + 1)))
        XCTAssertNil(outOfRangeResponse)
        XCTAssertNil(peers.client.activeCall?.connection.remoteDescription)
        let validResponse = await peers.receive(.answer(answer: answer, iceCandidates: iceCandidates(sdpMLineIndex: 0)))
        XCTAssertEqual(validResponse, .ok)
    }

    func testIceCandidateIndexConversion() throws {
        let local = WebRTC.RTCIceCandidate(sdp: "candidate:1 1 udp 1 192.0.2.1 9 typ host", sdpMLineIndex: 3, sdpMid: "3")
        let sent = encodeJSON([local.toCandidate(nil, nil)])
        let received: [SimpleX.RTCIceCandidate] = try XCTUnwrap(decodeJSON(sent))
        let withoutIndex: [SimpleX.RTCIceCandidate] = try XCTUnwrap(decodeJSON(#"[{"candidate":"candidate:1 1 udp 1 192.0.2.1 9 typ host","sdpMid":"0"}]"#))
        XCTAssertEqual(received.map { $0.toWebRTCCandidate().sdpMLineIndex }, [3])
        XCTAssertEqual(withoutIndex.map { $0.toWebRTCCandidate().sdpMLineIndex }, [0])
    }

    @MainActor
    func testAnswerFromCurrentVersion() async throws {
        let peers = CallPeers()
        defer { peers.close() }
        try await peers.start()
        peers.peer.transceivers.forEach { $0.setDirection(.sendRecv, error: nil) }
        let answer = try await peers.peerAnswer()
        let response = await peers.receive(.answer(answer: answer, iceCandidates: noIceCandidates))
        XCTAssertEqual(response, .ok)
        XCTAssertEqual(peers.client.activeCall?.connection.transceivers.count, 4)
        XCTAssertEqual(peers.client.activeCall?.peerHasOldVersion, false)
        XCTAssertTrue(peers.call.localMediaSources.camera)
    }

    @MainActor
    func testAnswerFromOldVersion() async throws {
        let peers = CallPeers()
        defer { peers.close() }
        try await peers.start()
        peers.peer.transceivers.first?.setDirection(.sendRecv, error: nil)
        let answer = try await peers.peerAnswer()
        let response = await peers.receive(.answer(answer: answer, iceCandidates: noIceCandidates))
        XCTAssertEqual(response, .ok)
        XCTAssertEqual(peers.client.activeCall?.connection.transceivers.count, 4)
        XCTAssertEqual(peers.client.activeCall?.peerHasOldVersion, true)
        XCTAssertFalse(peers.call.localMediaSources.camera)
    }

    @MainActor
    func testAnswerWithRejectedMediaSections() async throws {
        let peers = CallPeers()
        defer { peers.close() }
        try await peers.start()
        peers.peer.transceivers.dropFirst().forEach { $0.stopInternal() }
        let answer = try await peers.peerAnswer()
        let response = await peers.receive(.answer(answer: answer, iceCandidates: noIceCandidates))
        XCTAssertEqual(response, .ok)
        XCTAssertEqual(peers.client.activeCall?.connection.transceivers.count, 1)
        XCTAssertEqual(peers.client.activeCall?.peerHasOldVersion, true)
        XCTAssertFalse(peers.call.localMediaSources.camera)
    }

    @MainActor
    func testVoIPPushForAnswerBeforeChatStartsSuspendsChat() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let provider = try callKitProvider()
        let callKit = CallKitFailingEndCallActions(provider)
        defer { callKit.restore() }
        let callUUID = UUID()
        let handled = await receiveCallPush(callUUID: callUUID, callTs: Date.now)
        setAppState(.activating)
        let answer = RecordingAnswerCallAction(call: callUUID)
        CallController.shared.provider(provider, perform: answer)
        let answerFailed = await waitUntil(40) { answer.failed }
        let suspended = await waitUntil(20) { appStateGroupDefault.get().inactive }
        provider.reportCall(with: callUUID, endedAt: nil, reason: .remoteEnded)
        await activateChatAfterCallPush()
        XCTAssertTrue(handled)
        XCTAssertTrue(answerFailed)
        XCTAssertTrue(suspended)
    }

    @MainActor
    func testVoIPPushForAnswerWithoutInvitationSuspendsChat() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let provider = try callKitProvider()
        let callKit = CallKitFailingEndCallActions(provider)
        defer { callKit.restore() }
        let callUUID = UUID()
        let handled = await receiveCallPush(callUUID: callUUID, callTs: Date.now)
        let answer = RecordingAnswerCallAction(call: callUUID)
        CallController.shared.provider(provider, perform: answer)
        let answerFailed = await waitUntil(40) { answer.failed }
        let suspended = await waitUntil(20) { appStateGroupDefault.get().inactive }
        provider.reportCall(with: callUUID, endedAt: nil, reason: .remoteEnded)
        await activateChatAfterCallPush()
        XCTAssertTrue(handled)
        XCTAssertTrue(answerFailed)
        XCTAssertTrue(suspended)
    }

    @MainActor
    func testVoIPPushForDeclinedCallSuspendsChat() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let callUUID = UUID()
        let handled = await receiveCallPush(callUUID: callUUID, callTs: Date.now)
        CallController.shared.endCall(callUUID: callUUID.uuidString.lowercased())
        let suspended = await waitUntil(20) { appStateGroupDefault.get().inactive }
        try callKitProvider().reportCall(with: callUUID, endedAt: nil, reason: .remoteEnded)
        await activateChatAfterCallPush()
        XCTAssertTrue(handled)
        XCTAssertTrue(suspended)
    }

    @MainActor
    func testVoIPPushForExpiredCallKeepsChatSuspended() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let callKit = try CallKitFailingEndCallActions(callKitProvider())
        defer { callKit.restore() }
        suspendChat()
        let suspended = await waitUntil(20) { AppChatState.shared.value == .suspended }
        let handled = await receiveCallPush(callTs: Date.now.addingTimeInterval(-600))
        let activated = await waitUntil(5) { !appStateGroupDefault.get().inactive }
        await activateChatAfterCallPush()
        XCTAssertTrue(suspended)
        XCTAssertTrue(handled)
        XCTAssertFalse(activated)
    }

    @MainActor
    func testVoIPPushForRefusedCallSuspendsChat() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let provider = try callKitProvider()
        let callKit = CallKitFailingEndCallActions(provider)
        defer { callKit.restore() }
        let callUUID = UUID()
        try await provider.reportNewIncomingCall(with: callUUID, update: CXCallUpdate())
        let handled = await receiveCallPush(callUUID: callUUID, callTs: Date.now)
        let suspended = await waitUntil(20) { appStateGroupDefault.get().inactive }
        provider.reportCall(with: callUUID, endedAt: nil, reason: .remoteEnded)
        await activateChatAfterCallPush()
        XCTAssertTrue(handled)
        XCTAssertTrue(suspended)
    }

    @MainActor
    func testVoIPPushKeepsChatActiveWhenAppOpens() async throws {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let provider = try callKitProvider()
        let callKit = CallKitFailingEndCallActions(provider)
        defer { callKit.restore() }
        let callUUID = UUID()
        try await provider.reportNewIncomingCall(with: callUUID, update: CXCallUpdate())
        let handled = await receiveCallPush(callUUID: callUUID, callTs: Date.now)
        try await Task.sleep(nanoseconds: 1_000_000_000)
        CallController.shared.shouldSuspendChat = false
        let suspended = await waitUntil(5) { appStateGroupDefault.get().inactive }
        provider.reportCall(with: callUUID, endedAt: nil, reason: .remoteEnded)
        await activateChatAfterCallPush()
        XCTAssertTrue(handled)
        XCTAssertFalse(suspended)
    }

    @MainActor
    func testReceiveLoopEndsWhenCancelled() async {
        let chatActive = await waitUntilChatActive()
        guard chatActive else { return XCTFail("chat is not active") }
        let loop = Task { await ChatReceiver.shared.receiveMsgLoop() }
        loop.cancel()
        let loopEnded = expectation(description: "the cancelled receive loop ended")
        Task {
            await loop.value
            loopEnded.fulfill()
        }
        await fulfillment(of: [loopEnded], timeout: 20)
    }

    func testSanitizeMessageKeepsMarkdown() {
        let sanitize = { (uri: String) -> String? in uri.contains("?utm_source=a") ? uri.replacingOccurrences(of: "?utm_source=a", with: "") : nil }
        let r1 = sanitizeMessage(
            "**Note:** see https://x.com/?utm_source=a and `code`",
            [
                FormattedText(text: "Note:", format: .bold(singleStar: false)),
                FormattedText(text: " see "),
                FormattedText(text: "https://x.com/?utm_source=a", format: .uri),
                FormattedText(text: " and "),
                FormattedText(text: "code", format: .snippet)
            ],
            sanitize: sanitize
        )
        XCTAssertEqual(r1.message, "**Note:** see https://x.com/ and `code`")
        XCTAssertEqual(r1.sanitizedPos, "**Note:** see https://x.com/".count)
        XCTAssertEqual(r1.parsedMsg[2].text, "https://x.com/")
        let r2 = sanitizeMessage(
            "**[t](https://x.com/?utm_source=a)** and [**u**](https://y.com/?utm_source=a)",
            [
                FormattedText(text: "**[t](https://x.com/?utm_source=a)**", format: .hyperLink(showText: "t", linkUri: "https://x.com/?utm_source=a")),
                FormattedText(text: " and "),
                FormattedText(text: "[**u**](https://y.com/?utm_source=a)", format: .hyperLink(showText: "u", linkUri: "https://y.com/?utm_source=a"))
            ],
            sanitize: sanitize
        )
        XCTAssertEqual(r2.message, "**[t](https://x.com/)** and [**u**](https://y.com/)")
        let r3 = sanitizeMessage(
            "`https://x.com/?utm_source=a` https://x.com/?utm_source=a",
            [
                FormattedText(text: "https://x.com/?utm_source=a", format: .snippet),
                FormattedText(text: " "),
                FormattedText(text: "https://x.com/?utm_source=a", format: .uri)
            ],
            sanitize: sanitize
        )
        XCTAssertEqual(r3.message, "`https://x.com/?utm_source=a` https://x.com/")
        let r4 = sanitizeMessage("**a** b", [FormattedText(text: "a", format: .bold(singleStar: false)), FormattedText(text: " b")], sanitize: sanitize)
        XCTAssertEqual(r4.message, "**a** b")
        XCTAssertNil(r4.sanitizedPos)
    }
}

final class VoicePlaybackTests: XCTestCase {
    @MainActor
    func testVoicePlaybackKeepsPlayButtonAndTimeInPlace() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        for terminal in [false, true] {
            for dir in [CIDirection.directRcv, .directSnd] {
                let states: [(VoiceMessagePlaybackState, PlaybackSpeed)] = [(.noPlayback, .x1), (.playing, .x1), (.playing, .x1_4)]
                let edges = try states.map { state, speed in
                    try voiceEdges(renderView(voicePlayback(111, dir, state, speed, terminal: terminal), appTheme, in: windowScene), endAligned: dir.sent && !terminal)
                }
                XCTAssertEqual(edges[1], edges[0], "terminal \(terminal), sent \(dir.sent), 1×")
                XCTAssertEqual(edges[2], edges[0], "terminal \(terminal), sent \(dir.sent), 1.4×")
            }
        }
    }

    @MainActor
    func testVoiceSpeedSitsOnTheTimeLine() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        for terminal in [false, true] {
            for dir in [CIDirection.directRcv, .directSnd] {
                let image = renderView(voicePlayback(111, dir, .playing, .x1_4, terminal: terminal), appTheme, in: windowScene)
                let bottoms = try speedAndTimeBottoms(image, endAligned: dir.sent && !terminal)
                XCTAssertEqual(bottoms.speed, bottoms.time, accuracy: 1, "terminal \(terminal), sent \(dir.sent)")
            }
        }
    }

    @MainActor
    func testFlatVoiceRowKeepsTheStatusInPlaceOfTheTime() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        for dir in [CIDirection.directRcv, .directSnd] {
            let states: [(VoiceMessagePlaybackState, PlaybackSpeed)] = [(.noPlayback, .x1), (.playing, .x1), (.playing, .x1_4)]
            let rows = try states.map { state, speed in
                try flatVoiceRow(renderView(voicePlayback(111, dir, state, speed, terminal: true), appTheme, in: windowScene))
            }
            let stoppedMetaStart = try XCTUnwrap(rows[0].text.first)
            XCTAssertEqual(try XCTUnwrap(rows[1].sliderEnd), try XCTUnwrap(rows[2].sliderEnd), accuracy: 1, "sent \(dir.sent): the slider keeps its end")
            for row in rows.dropFirst() {
                if dir.sent {
                    XCTAssertEqual(try XCTUnwrap(row.text.first), stoppedMetaStart, accuracy: 1, "sent: the status keeps its place")
                    XCTAssert(row.text.count < 20, "sent: the time is replaced, \(row.text.count) columns of text")
                } else {
                    XCTAssertEqual(try XCTUnwrap(row.speed.first), stoppedMetaStart, accuracy: 1, "received: the speed starts where the time started")
                    XCTAssertEqual(row.text, [], "received: the speed alone")
                }
            }
        }
    }

    @MainActor
    func testFlatVoiceRowWithTheTimeHiddenKeepsTheStatusInPlace() throws {
        let size = ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large"
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        let states: [(VoiceMessagePlaybackState, PlaybackSpeed)] = [(.noPlayback, .x1), (.playing, .x1), (.playing, .x1_4)]
        let rows = try states.map { state, speed in
            try statusAndSpeed(renderView(voicePlayback(111, .directSnd, state, speed, terminal: true, status: .sndErrorAuth).environment(\.showTimestamp, false), appTheme, in: windowScene))
        }
        print("time hidden, \(size): status left, right, top, bottom: stopped \(rows[0].status), 1× \(rows[1].status), 1.4× \(rows[2].status)")
        XCTAssertEqual(rows[0].speed, [], "no speed while stopped")
        for (row, speed) in zip(rows.dropFirst(), ["1×", "1.4×"]) {
            for (edge, stopped) in zip(row.status, rows[0].status) {
                XCTAssertEqual(edge, stopped, accuracy: 1, "\(size), \(speed): the status keeps its bounds")
            }
            XCTAssertFalse(row.speed.isEmpty, "\(speed): the speed before the status")
        }
        XCTAssertEqual(try XCTUnwrap(rows[1].speed.last), try XCTUnwrap(rows[2].speed.last), accuracy: 1, "the speed ends at the same place at 1× and 1.4×")
    }

    @MainActor
    func testFlatVoiceRowKeepsItsHeightWhenPlaybackStarts() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        func voice(_ state: VoiceMessagePlaybackState, terminal: Bool, showTimestamp: Bool = true) -> some View {
            voicePlayback(111, .directRcv, state, .x1, terminal: terminal).environment(\.showTimestamp, showTimestamp).environmentObject(ChatModel.shared).environmentObject(appTheme)
        }
        func height(_ state: VoiceMessagePlaybackState, _ width: CGFloat, terminal: Bool = true, showTimestamp: Bool = true) -> CGFloat {
            UIHostingController(rootView: voice(state, terminal: terminal, showTimestamp: showTimestamp)).sizeThatFits(in: CGSize(width: width, height: .greatestFiniteMagnitude)).height
        }
        for width: CGFloat in [200, 240, 280, 320, 360, 402] {
            XCTAssertEqual(height(.noPlayback, width), height(.playing, width), accuracy: 0.5, "width \(width)")
        }
        for width in stride(from: CGFloat(160), through: 402, by: 20) {
            XCTAssertEqual(height(.noPlayback, width, showTimestamp: false), height(.playing, width, showTimestamp: false), accuracy: 0.5, "width \(width), time hidden")
        }
        XCTAssertEqual(height(.noPlayback, 402, showTimestamp: false), height(.noPlayback, 2000, showTimestamp: false), accuracy: 0.5, "402, time hidden: the stopped row as on master")
        XCTAssertEqual(height(.noPlayback, 402), height(.noPlayback, 2000), accuracy: 0.5, "402: the stopped row as on master, the slider fits beside")
        XCTAssertGreaterThan(height(.noPlayback, 200), height(.noPlayback, 2000) + 1, "200: the stopped row keeps the slider's line")
        let ideal = UIHostingController(rootView: voice(.noPlayback, terminal: false).fixedSize()).sizeThatFits(in: CGSize(width: CGFloat.greatestFiniteMagnitude, height: .greatestFiniteMagnitude))
        XCTAssertEqual(height(.noPlayback, ideal.width, terminal: false), ideal.height, accuracy: 0.5, "bubble hugging the stopped message: its ideal height")
    }

    @MainActor
    func testFramedVoiceSpeedSitsBesideTheTime() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        let quote = "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor"
        let gaps = try [CIDirection.directRcv, .directSnd].map { dir -> Int in
            let metas = try [VoiceMessagePlaybackState.noPlayback, .playing].map { state in
                try framedVoiceMeta(renderView(FramedVoice(id: 125, dir: dir, state: state, quote: quote), appTheme, height: 240, in: windowScene))
            }
            XCTAssertEqual(metas[1].bubbleEnd - metas[1].start, metas[0].bubbleEnd - metas[0].start, accuracy: 1, "sent \(dir.sent): the time keeps its place from the bubble's end")
            XCTAssertEqual(metas[1].bottom, metas[0].bottom, "sent \(dir.sent): the time keeps its line")
            XCTAssertNil(metas[0].speed, "sent \(dir.sent): no speed while stopped")
            let speed = try XCTUnwrap(metas[1].speed, "sent \(dir.sent): the speed while playing")
            XCTAssertEqual(speed.bottom, metas[1].bottom, accuracy: 1, "sent \(dir.sent): the speed on the time's line")
            XCTAssertLessThan(speed.end, metas[1].start, "sent \(dir.sent): the speed before the time")
            return metas[1].start - speed.end
        }
        XCTAssertEqual(gaps[0], gaps[1], accuracy: 2, "the same visible gap before the meta: received \(gaps[0]) px, sent \(gaps[1]) px")
    }

    @MainActor
    func testFramedFlatVoiceRowShowsTheSpeedInTheTimesPlace() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        for dir in [CIDirection.directRcv, .directSnd] {
            let lines = try [VoiceMessagePlaybackState.noPlayback, .playing].map { state in
                try framedVoiceLine(renderView(FramedVoice(id: 127, dir: dir, state: state, quote: framedFlatQuote, terminal: true), appTheme, height: 240, in: windowScene))
            }
            let rows = try lines.map { try flatVoiceRow($0.line) }
            XCTAssertEqual(lines[1].top, lines[0].top, "sent \(dir.sent): the voice line keeps its place")
            XCTAssertEqual(lines[1].quoteEnd, lines[0].quoteEnd, accuracy: 10, "sent \(dir.sent): the quote keeps its width, within a letter")
            XCTAssertEqual(try voiceEdges(lines[1].line, endAligned: false), try voiceEdges(lines[0].line, endAligned: false), "sent \(dir.sent): the play button and the time keep their places")
            let stoppedMetaStart = try XCTUnwrap(rows[0].text.first)
            if dir.sent {
                XCTAssertEqual(try XCTUnwrap(rows[1].text.first), stoppedMetaStart, accuracy: 1, "sent: the status keeps its place")
                XCTAssert(rows[1].text.count < 20, "sent: the time is replaced, \(rows[1].text.count) columns of text")
            } else {
                XCTAssertEqual(try XCTUnwrap(rows[1].speed.first), stoppedMetaStart, accuracy: 1, "received: the speed starts where the time started")
                XCTAssertEqual(rows[1].text, [], "received: the speed alone")
            }
            let bottoms = try speedAndTimeBottoms(lines[1].line, endAligned: false)
            XCTAssertEqual(bottoms.speed, bottoms.time, accuracy: 1, "sent \(dir.sent): the speed on the time's line")
        }
    }

    @MainActor
    func testFramedFlatVoiceRowWithTheTimeHiddenKeepsTheStatusInPlace() throws {
        let size = ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large"
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        let lines = try [VoiceMessagePlaybackState.noPlayback, .playing].map { state in
            try framedVoiceLine(renderView(FramedVoice(id: 128, dir: .directSnd, state: state, quote: framedFlatQuote, terminal: true, status: .sndErrorAuth).environment(\.showTimestamp, false), appTheme, height: 240, in: windowScene))
        }
        let rows = try lines.map { try statusAndSpeed($0.line) }
        XCTAssertEqual(rows[0].speed, [], "\(size): no speed while stopped")
        XCTAssertFalse(rows[1].speed.isEmpty, "\(size): the speed before the status")
        for (edge, stopped) in zip(rows[1].status, rows[0].status) {
            XCTAssertEqual(edge, stopped, accuracy: 1, "\(size): the status keeps its bounds")
        }
        let bottoms = try speedAndTimeBottoms(lines[1].line, endAligned: false)
        XCTAssertEqual(bottoms.speed, bottoms.time, accuracy: 1, "\(size): the speed on the voice time's line")
        XCTAssertEqual(lines[1].top, lines[0].top, "\(size): the voice line keeps its place")
        XCTAssertEqual(lines[1].quoteEnd, lines[0].quoteEnd, accuracy: 10, "\(size): the quote keeps its width, within a letter")
        XCTAssertEqual(try voiceEdges(lines[1].line, endAligned: false), try voiceEdges(lines[0].line, endAligned: false), "\(size): the play button and the time keep their places")
    }

    @MainActor
    func testFlatSpeedDrawsWhollyFromTheTimeBox() throws {
        guard (ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large" else { return }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let theme = snapshotTheme(false)
        CurrentColors = theme
        let appTheme = theme.toAppTheme()
        func primaryColumns(_ view: some View) throws -> [Int] {
            let pixels = try VoicePixels(renderView(HStack(spacing: 0) { view; Spacer() }.padding(.leading, 100), appTheme, in: windowScene))
            return (0..<pixels.width).filter { x in (0..<pixels.height).contains { pixels.primary(x, $0) } }
        }
        let label = try primaryColumns(Text(PlaybackSpeed.x0_85.text).font(.caption).foregroundColor(appTheme.colors.primary))
        let time = try primaryColumns(Text(verbatim: "9:05").font(.caption).foregroundColor(appTheme.colors.primary))
        let speed = try primaryColumns(PlaybackSpeedButton(speed: .constant(.x0_85), alignment: .leading, reserve: Text(verbatim: "9:05")))
        XCTAssertGreaterThan(try XCTUnwrap(label.last), try XCTUnwrap(time.last), "the label is wider than the time")
        XCTAssertEqual(speed.first, label.first, "the speed starts at the box start")
        XCTAssertEqual(speed.last, label.last, "the speed is drawn at full width past the box")
    }
}

private actor CallResponses {
    private var messages: [WVAPIMessage] = []

    func add(_ message: WVAPIMessage) {
        messages.append(message)
    }

    func response(to command: WCallCommand) -> WCallResponse? {
        messages.last { $0.command == command }?.resp
    }
}

private let noIceCandidates = compressToBase64(input: "[]")

private func iceCandidates(sdpMLineIndex: Int64) -> String {
    compressToBase64(input: #"[{"candidate":"candidate:1 1 udp 1 192.0.2.1 9 typ host","sdpMid":"0","sdpMLineIndex":\#(sdpMLineIndex)}]"#)
}

@MainActor
private final class CallPeers {
    let responses: CallResponses
    let client: WebRTCClient
    let peer: RTCPeerConnection
    let call: Call

    init() {
        let responses = CallResponses()
        let client = WebRTCClient({ await responses.add($0) }, .constant(nil))
        self.responses = responses
        self.client = client
        peer = client.createPeerConnection(client.defaultIceServers, nil)
        call = Call(direction: .incoming, contact: Contact.sampleData, callUUID: nil, callState: .invitationAccepted, initialCallType: .video)
        call.localMediaSources.camera = true
        ChatModel.shared.activeCall = call
    }

    func start() async throws {
        let response = await receive(.start(media: .audio))
        client.activeCall?.connection.delegate = nil
        let offer: CustomRTCSessionDescription? = if case let .offer(compressed, _, _) = response { decodeJSON(decompressFromBase64(input: compressed)) } else { nil }
        let sdp = try XCTUnwrap(offer?.sdp)
        try await peer.setRemoteDescription(RTCSessionDescription(type: .offer, sdp: sdp))
    }

    func peerAnswer() async throws -> String {
        let (answer, _) = await peer.answer()
        let sdp = try XCTUnwrap(answer?.sdp)
        return compressToBase64(input: encodeJSON(CustomRTCSessionDescription(type: .answer, sdp: sdp)))
    }

    func receive(_ command: WCallCommand) async -> WCallResponse? {
        await client.sendCallCommand(command: command)
        return await responses.response(to: command)
    }

    func close() {
        ChatModel.shared.activeCall = nil
        client.endCall()
        peer.close()
    }
}

private final class CallPushPayload: PKPushPayload {
    private let payload: [AnyHashable: Any]

    init(callUUID: UUID, callTs: Date) {
        payload = [
            "contactId": "@1",
            "displayName": "alice",
            "callUUID": callUUID.uuidString.lowercased(),
            "callTs": callTs.timeIntervalSince1970,
            "media": CallMediaType.audio.rawValue
        ]
        super.init()
    }

    override var dictionaryPayload: [AnyHashable: Any] { payload }
}

private final class CallKitFailingEndCallActions: NSObject, CXProviderDelegate {
    private let provider: CXProvider

    init(_ provider: CXProvider) {
        self.provider = provider
        super.init()
        provider.setDelegate(self, queue: nil)
    }

    func restore() {
        provider.setDelegate(CallController.shared, queue: nil)
    }

    func providerDidReset(_ provider: CXProvider) {}

    func provider(_ provider: CXProvider, perform action: CXEndCallAction) {
        action.fail()
    }
}

private final class RecordingAnswerCallAction: CXAnswerCallAction {
    private(set) var failed = false

    override func fail() {
        super.fail()
        DispatchQueue.main.async { self.failed = true }
    }
}

private func callKitProvider() throws -> CXProvider {
    try XCTUnwrap(Mirror(reflecting: CallController.shared).descendant("provider") as? CXProvider)
}

@MainActor
private func waitUntilChatActive() async -> Bool {
    await waitUntil(30) { ChatModel.shared.chatRunning == true && AppChatState.shared.value == .active }
}

@MainActor
private func receiveCallPush(callUUID: UUID = UUID(), callTs: Date) async -> Bool {
    var handled = false
    CallController.shared.pushRegistry(PKPushRegistry(queue: nil), didReceiveIncomingPushWith: CallPushPayload(callUUID: callUUID, callTs: callTs), for: .voIP) {
        handled = true
    }
    return await waitUntil(40) { handled }
}

@MainActor
private func activateChatAfterCallPush() async {
    CallController.shared.shouldSuspendChat = false
    _ = await waitUntil(20) { AppChatState.shared.value != .suspending }
    startChatForCall()
}

@MainActor
private func waitUntil(_ seconds: TimeInterval, _ condition: () -> Bool) async -> Bool {
    let deadline = Date.now.addingTimeInterval(seconds)
    while !condition() {
        if Date.now > deadline { return false }
        try? await Task.sleep(nanoseconds: 100_000_000)
    }
    return true
}

private func runLoopUntil(_ seconds: TimeInterval, _ condition: () -> Bool) -> Bool {
    let deadline = Date.now.addingTimeInterval(seconds)
    while !condition() {
        if Date.now > deadline { return false }
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.02))
    }
    return true
}

private func layoutCheckDir(_ env: [String: String]) -> URL {
    URL(fileURLWithPath: env["SNAPSHOT_DIR"] ?? NSTemporaryDirectory() + "snapshots", isDirectory: true)
        .deletingLastPathComponent()
        .appendingPathComponent("layout-checks", isDirectory: true)
}

private func windowImage(_ window: UIWindow) -> UIImage {
    let format = UIGraphicsImageRendererFormat.default()
    format.scale = 1
    format.preferredRange = .standard
    format.opaque = true
    return UIGraphicsImageRenderer(bounds: window.bounds, format: format).image { _ in
        _ = window.drawHierarchy(in: window.bounds, afterScreenUpdates: true)
    }
}

@MainActor
private func renderView(_ view: some View, _ theme: AppTheme, height: CGFloat = 120, in windowScene: UIWindowScene) -> UIImage {
    let width = windowScene.screen.bounds.width
    let window = UIWindow(windowScene: windowScene)
    window.overrideUserInterfaceStyle = .light
    window.rootViewController = UIHostingController(rootView: view.environmentObject(ChatModel.shared).environmentObject(theme).frame(width: width))
    window.frame = CGRect(x: 0, y: 0, width: width, height: height)
    window.isHidden = false
    settle()
    settlePictures()
    removeAnimations(window.layer)
    let image = windowImage(window)
    window.isHidden = true
    window.rootViewController = nil
    return image
}

private func voiceEdges(_ image: UIImage, endAligned: Bool) throws -> [Int] {
    let pixels = try VoicePixels(image)
    let drawn = (0..<pixels.width).filter { x in (0..<pixels.height).contains { pixels.drawn(x, $0) } }
    let circleStart = try XCTUnwrap(endAligned ? drawn.last.map { $0 - 55 } : drawn.first)
    let circleRows = (0..<pixels.height).filter { pixels.drawn(circleStart + 3, $0) }
    let text = (0..<pixels.width).filter { x in circleRows.contains { pixels.text(x, $0) } }
    if endAligned {
        var timeStart = try XCTUnwrap(text.last { $0 < circleStart })
        while let next = text.last(where: { $0 < timeStart && timeStart - $0 <= 4 }) {
            timeStart = next
        }
        return [circleStart, timeStart]
    }
    return [circleStart, try XCTUnwrap(text.first { $0 > circleStart + 55 })]
}

private func speedAndTimeBottoms(_ image: UIImage, endAligned: Bool) throws -> (speed: Int, time: Int) {
    let pixels = try VoicePixels(image)
    let drawn = (0..<pixels.width).filter { x in (0..<pixels.height).contains { pixels.drawn(x, $0) } }
    let circleX = try XCTUnwrap(endAligned ? drawn.last.map { $0 - 55 } : drawn.first)
    let circleY = try XCTUnwrap((0..<pixels.height).first { pixels.drawn(circleX + 28, $0) })
    let circle = CGRect(x: circleX, y: circleY, width: 56, height: 56)
    func bottom(_ ink: (Int, Int) -> Bool) throws -> Int {
        try XCTUnwrap((0..<pixels.height).last { y in
            (0..<pixels.width).contains { x in ink(x, y) && !circle.contains(CGPoint(x: x, y: y)) }
        })
    }
    return (try bottom(pixels.primary), try bottom(pixels.text))
}

private func flatVoiceRow(_ image: UIImage) throws -> (text: [Int], speed: [Int], sliderEnd: Int?) {
    let pixels = try VoicePixels(image)
    let meta = 250..<pixels.width
    let text = meta.filter { x in (0..<pixels.height).contains { pixels.text(x, $0) } }
    let speed = meta.filter { x in (0..<pixels.height).contains { pixels.primary(x, $0) } }
    let circleX = try XCTUnwrap((0..<pixels.width).first { x in (0..<pixels.height).contains { pixels.drawn(x, $0) } })
    let centerY = try XCTUnwrap((0..<pixels.height).first { pixels.drawn(circleX + 28, $0) }) + 28
    let metaStart = (text + speed).min() ?? pixels.width
    return (text, speed, (circleX + 56..<metaStart - 2).last { pixels.drawn($0, centerY) })
}

private func statusAndSpeed(_ image: UIImage) throws -> (status: [Int], speed: [Int]) {
    let pixels = try VoicePixels(image)
    let columns = (0..<pixels.width).filter { x in (0..<pixels.height).contains { pixels.red(x, $0) } }
    let rows = (0..<pixels.height).filter { y in (0..<pixels.width).contains { pixels.red($0, y) } }
    let start = try XCTUnwrap(columns.first, "the status")
    let speed = (250..<start).filter { x in (0..<pixels.height).contains { pixels.primary(x, $0) } }
    return ([start, try XCTUnwrap(columns.last), try XCTUnwrap(rows.first), try XCTUnwrap(rows.last)], speed)
}

private func framedVoiceMeta(_ image: UIImage) throws -> (start: Int, bubbleEnd: Int, bottom: Int, speed: (end: Int, bottom: Int)?) {
    let pixels = try VoicePixels(image)
    let bottom = try XCTUnwrap((0..<pixels.height).last { y in (0..<pixels.width).contains { pixels.text($0, y) } })
    let line = bottom - 16...bottom
    let start = try XCTUnwrap((0..<pixels.width).first { x in line.contains { pixels.text(x, $0) } })
    let bubbleEnd = try XCTUnwrap((0..<pixels.width).last { x in line.contains { pixels.drawn(x, $0) } })
    let speed = (max(0, start - 60)..<start).filter { x in line.contains { pixels.primary(x, $0) } }
    let speedBottom = line.last { y in speed.contains { pixels.primary($0, y) } }
    return (start, bubbleEnd, bottom, speed.last.flatMap { end in speedBottom.map { (end, $0) } })
}

private let framedFlatQuote = String(repeating: "Loremipsumdolorsitamet", count: 6)

private func framedVoiceLine(_ image: UIImage) throws -> (top: Int, quoteEnd: Int, line: UIImage) {
    let pixels = try VoicePixels(image)
    let circleX = try XCTUnwrap((0..<pixels.width).first { x in (0..<pixels.height).contains { pixels.drawn(x, $0) } }) + 10
    let bottom = try XCTUnwrap((0..<pixels.height).last { pixels.drawn(circleX, $0) })
    let top = try XCTUnwrap((0..<bottom).last { !pixels.drawn(circleX, $0) }) + 1
    let quoteEnd = try XCTUnwrap((0..<pixels.width).last { x in (0..<top).contains { pixels.text(x, $0) } })
    let line = try XCTUnwrap(image.cgImage?.cropping(to: CGRect(x: 0, y: top, width: pixels.width, height: bottom + 1 - top)))
    return (top, quoteEnd, UIImage(cgImage: line))
}

private struct VoicePixels {
    let width: Int
    let height: Int
    private let rgba: [UInt8]

    init(_ image: UIImage) throws {
        let cgImage = try XCTUnwrap(image.cgImage)
        width = cgImage.width
        height = cgImage.height
        var rgba = [UInt8](repeating: 0, count: width * height * 4)
        rgba.withUnsafeMutableBytes { buffer in
            let context = CGContext(data: buffer.baseAddress, width: cgImage.width, height: cgImage.height, bitsPerComponent: 8, bytesPerRow: cgImage.width * 4, space: CGColorSpaceCreateDeviceRGB(), bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue)
            context?.draw(cgImage, in: CGRect(x: 0, y: 0, width: cgImage.width, height: cgImage.height))
        }
        self.rgba = rgba
    }

    func drawn(_ x: Int, _ y: Int) -> Bool {
        channels(x, y).contains { $0 < 247 }
    }

    func text(_ x: Int, _ y: Int) -> Bool {
        let c = channels(x, y)
        return c.allSatisfy { $0 < 200 } && c.max()! - c.min()! < 40
    }

    func primary(_ x: Int, _ y: Int) -> Bool {
        let c = channels(x, y)
        return c[2] - c[0] > 60 && c[2] > 150
    }

    func red(_ x: Int, _ y: Int) -> Bool {
        let c = channels(x, y)
        return c[0] - c[2] > 60 && c[0] > 150
    }

    private func channels(_ x: Int, _ y: Int) -> [Int] {
        let i = (y * width + x) * 4
        return [Int(rgba[i]), Int(rgba[i + 1]), Int(rgba[i + 2])]
    }
}

private struct SnapshotScene {
    var name: String
    var height: CGFloat? = nil
    var allSizes: Bool
    var device: Bool
    var alert: Bool
    var loads: [String]
    var view: AnyView

    init<P: PreviewProvider>(_ preview: P.Type, allSizes: Bool = false, device: Bool = false, alert: Bool = false, fitting: Bool = false, loads: [String] = []) {
        name = String(describing: preview).replacingOccurrences(of: "_Previews", with: "")
        self.allSizes = allSizes
        self.device = device
        self.alert = alert
        self.loads = loads
        view = fitting ? AnyView(preview.previews.fixedSize(horizontal: false, vertical: true)) : AnyView(preview.previews)
    }
}

private func previewScenes() -> [SnapshotScene] {
    [
        SnapshotScene(ActiveCallOverlay_Previews.self),
        SnapshotScene(AddChannelView_Previews.self, device: true, loads: ["/_servers 1"]),
        SnapshotScene(AddContactLearnMore_Previews.self),
        SnapshotScene(AddGroupMembersView_Previews.self),
        SnapshotScene(AddGroupView_Previews.self, device: true),
        SnapshotScene(AddressSigningNotice_Previews.self, alert: true),
        SnapshotScene(AdvancedNetworkSettings_Previews.self, device: true),
        SnapshotScene(ArchivedContactDeletedAlert_Previews.self, alert: true),
        SnapshotScene(BadgesCheckOrderView_Previews.self),
        SnapshotScene(BadgesHowItWorksView_Previews.self),
        SnapshotScene(BadgesHowLongView_Previews.self),
        SnapshotScene(BadgesRedeemCodeView_Previews.self, device: true),
        SnapshotScene(BadgesSupportSimplexView_Previews.self, device: true),
        SnapshotScene(BanMemberDialog_Moderator_Previews.self),
        SnapshotScene(BanMemberDialog_Owner_Previews.self),
        SnapshotScene(BanSubscriberDialog_Moderator_Previews.self),
        SnapshotScene(BanSubscriberDialog_Owner_Previews.self),
        SnapshotScene(CallSettings_Previews.self, device: true),
        SnapshotScene(ChannelMembersView_Previews.self),
        SnapshotScene(ChannelRelaysView_Previews.self),
        SnapshotScene(ChatHelp_Previews.self),
        SnapshotScene(ChatInfoImage_Previews.self),
        SnapshotScene(ChatInfoToolbar_Previews.self),
        SnapshotScene(ChatInfoView_DeleteAndBan_Previews.self),
        SnapshotScene(ChatInfoView_Previews.self, device: true),
        SnapshotScene(ChatItemForwardingView_Previews.self),
        SnapshotScene(ChatItemInfoView_HighPriority_Previews.self),
        SnapshotScene(ChatItemInfoView_Previews.self),
        SnapshotScene(ChatItemInfoView_ReadMore_Previews.self, device: true),
        SnapshotScene(ChatItemView_NonMsgContentDeleted_Previews.self, allSizes: true),
        SnapshotScene(ChatItemView_Previews.self, allSizes: true),
        SnapshotScene(ChatListMoreDialog_BusinessChat_Previews.self, alert: true),
        SnapshotScene(ChatListMoreDialog_Contact_Previews.self, alert: true),
        SnapshotScene(ChatListMoreDialog_Group_Previews.self, alert: true),
        SnapshotScene(ChatListNavLink_Previews.self),
        SnapshotScene(ChatListView_Previews.self),
        SnapshotScene(ChatPreviewView_Previews.self),
        SnapshotScene(ChatPreviewView_Priority_Previews.self),
        SnapshotScene(ChatView_Previews.self, device: true),
        SnapshotScene(ChatViewFloatingButtons_Previews.self),
        SnapshotScene(CIChatFeatureView_Previews.self, allSizes: true),
        SnapshotScene(CIEventView_Previews.self, allSizes: true),
        SnapshotScene(CIFeaturePreferenceView_Previews.self, allSizes: true),
        SnapshotScene(CIFileView_Previews.self, allSizes: true),
        SnapshotScene(CIGroupInvitationView_Previews.self, allSizes: true),
        SnapshotScene(CIInvalidJSONView_Previews.self, allSizes: true),
        SnapshotScene(CIMemberCreatedContactView_Previews.self, allSizes: true),
        SnapshotScene(CIMetaView_Previews.self, allSizes: true),
        SnapshotScene(CIVoiceView_Previews.self, allSizes: true),
        SnapshotScene(ClassicAvatars_Previews.self, allSizes: true),
        SnapshotScene(ClassicChainAddresses_Previews.self, allSizes: true),
        SnapshotScene(ClassicDeleted_Previews.self),
        SnapshotScene(ClassicOverviewChannel_Previews.self),
        SnapshotScene(ClassicOverviewDirect_Previews.self),
        SnapshotScene(ClassicOverviewGroup_Previews.self),
        SnapshotScene(ClassicParagraphs_Previews.self, allSizes: true),
        SnapshotScene(ClassicPriority_Previews.self, allSizes: true),
        SnapshotScene(ClassicReadMore_Previews.self),
        SnapshotScene(ClassicReadMoreExtended_Previews.self),
        SnapshotScene(ComposeVoiceView_Previews.self),
        SnapshotScene(ConnectDesktopView_Previews.self, device: true),
        SnapshotScene(ContactArchivedAlert_Previews.self, alert: true),
        SnapshotScene(ContactConnectionInfo_Previews.self),
        SnapshotScene(ContactConnectionView_Previews.self),
        SnapshotScene(ContactPreferencesView_Previews.self, device: true),
        SnapshotScene(ContactRequestView_Previews.self),
        SnapshotScene(ContextContactRequestActionsView_Previews.self),
        SnapshotScene(ContextItemView_Previews.self),
        SnapshotScene(ContextMemberContactActionsView_Previews.self),
        SnapshotScene(ContextPendingMemberActionsView_Previews.self),
        SnapshotScene(ContextProfilePickerView_Previews.self),
        SnapshotScene(CreateProfile_Previews.self, device: true),
        SnapshotScene(CreateSimpleXAddress_Previews.self),
        SnapshotScene(CustomTimePicker_Previews.self),
        SnapshotScene(DatabaseBackupSection_Previews.self),
        SnapshotScene(DatabaseEncryptionView_Previews.self, device: true),
        SnapshotScene(DatabaseErrorView_Previews.self),
        SnapshotScene(DatabaseView_Previews.self, device: true),
        SnapshotScene(DeleteAndBanContactDialog_Previews.self),
        SnapshotScene(DeleteAndBanContactForeverDialog_Previews.self),
        SnapshotScene(DeleteAndBanCustomerDialog_Previews.self),
        SnapshotScene(DeleteAndBanCustomerForeverDialog_Previews.self),
        SnapshotScene(DeleteAndBanUnavailableAlert_Previews.self, alert: true),
        SnapshotScene(DeleteBusinessChatAlert_Previews.self, alert: true),
        SnapshotScene(DeleteChannelAlert_Previews.self, alert: true),
        SnapshotScene(DeleteContactActionSheet_Previews.self),
        SnapshotScene(DeleteContactAlert_Previews.self, alert: true),
        SnapshotScene(DeleteContactKeepDialog_Previews.self),
        SnapshotScene(DeletedItemView_Previews.self, allSizes: true),
        SnapshotScene(DeleteGroupKeepDialog_Previews.self),
        SnapshotScene(DetermineWidth_Previews.self),
        SnapshotScene(DeveloperView_Previews.self),
        SnapshotScene(EmojiItemView_Previews.self, allSizes: true),
        SnapshotScene(FramedCIVoiceView_Previews.self, allSizes: true),
        SnapshotScene(FramedItemView_Deleted_Previews.self, allSizes: true),
        SnapshotScene(FramedItemView_Edited_Previews.self, allSizes: true),
        SnapshotScene(FramedItemView_Previews.self, allSizes: true),
        SnapshotScene(FramedVoiceSpeed_Previews.self),
        SnapshotScene(FullMessageView_Previews.self, device: true),
        SnapshotScene(FullMessageView_Report_Previews.self, device: true),
        SnapshotScene(GetStakeBanner_Previews.self),
        SnapshotScene(GroupChatInfoView_DeleteAndBan_Previews.self),
        SnapshotScene(GroupChatInfoView_Members_Previews.self),
        SnapshotScene(GroupChatInfoView_Previews.self, device: true),
        SnapshotScene(GroupLinkView_Previews.self),
        SnapshotScene(GroupMemberInfoView_Previews.self, device: true),
        SnapshotScene(GroupPreferencesView_Previews.self, device: true),
        SnapshotScene(GroupProfileView_Previews.self, device: true),
        SnapshotScene(GroupWelcomeView_Previews.self),
        SnapshotScene(HideMessagesAlert_Previews.self, alert: true),
        SnapshotScene(IncognitoHelp_Previews.self),
        SnapshotScene(IncomingCallView_Previews.self),
        SnapshotScene(IntegrityErrorItemView_Previews.self, allSizes: true),
        SnapshotScene(LargeLinkPreview_Previews.self, allSizes: true),
        SnapshotScene(LiftBanAlert_Previews.self, alert: true),
        SnapshotScene(LiftBanSubscriberAlert_Previews.self, alert: true),
        SnapshotScene(LinkNoticeContactAlert_Previews.self, alert: true),
        SnapshotScene(LinkNoticeGroupAlert_Previews.self, alert: true),
        SnapshotScene(LocalAuthView_Previews.self),
        SnapshotScene(MarkdownFileView_Previews.self, device: true),
        SnapshotScene(MarkdownHelp_Previews.self),
        SnapshotScene(MarkedDeletedItemView_Previews.self, allSizes: true),
        SnapshotScene(MemberAdmissionView_Previews.self),
        SnapshotScene(MemberSupportChatToolbar_Previews.self),
        SnapshotScene(MemberSupportView_Previews.self),
        SnapshotScene(MigrateToDevice_Previews.self, device: true),
        SnapshotScene(MigrateToGroupView_Previews.self),
        SnapshotScene(MsgContentView_Previews.self, allSizes: true),
        SnapshotScene(NativeTextEditor_Previews.self),
        SnapshotScene(NetworkServersView_Previews.self, loads: ["/_servers 1", "/_validate_servers 1 USER_SERVERS"]),
        SnapshotScene(NewChatMenuButton_Previews.self),
        SnapshotScene(NewFeaturesView_NamesOpen_Previews.self),
        SnapshotScene(NewFeaturesView_Previews.self),
        SnapshotScene(NewServerView_Previews.self),
        SnapshotScene(NoWalletAlert_Previews.self, alert: true),
        SnapshotScene(NotificationsModeView_Previews.self, device: true),
        SnapshotScene(NotificationsView_Previews.self),
        SnapshotScene(OnboardingConditionsView_Previews.self),
        SnapshotScene(OnboardingStepsView_Previews.self),
        SnapshotScene(OneHandUICard_Previews.self),
        SnapshotScene(OpenInWalletAlert_Previews.self, alert: true),
        SnapshotScene(OperatorView_Previews.self),
        SnapshotScene(PasscodeEntry_Previews.self),
        SnapshotScene(PasscodeViewView_Previews.self),
        SnapshotScene(PeerTypePlaceholders_Previews.self),
        SnapshotScene(PreferencesView_Previews.self),
        SnapshotScene(PrivacySettings_Previews.self),
        SnapshotScene(ProfileImage_Previews.self),
        SnapshotScene(ProfilePrivacyView_Previews.self, device: true),
        SnapshotScene(ProtocolServerView_Previews.self),
        SnapshotScene(QRCode_Previews.self),
        SnapshotScene(RemoveBannedMemberDialog_Previews.self),
        SnapshotScene(RemoveBannedSubscriberDialog_Previews.self),
        SnapshotScene(RemoveForeverAlert_Previews.self, alert: true),
        SnapshotScene(RemoveSubscriberForeverAlert_Previews.self, alert: true),
        SnapshotScene(RTCServers_Previews.self),
        SnapshotScene(ScanCodeView_Previews.self),
        SnapshotScene(ScanProtocolServer_Previews.self),
        SnapshotScene(SecondaryChatView_Previews.self),
        SnapshotScene(SendMessageView_Previews.self),
        SnapshotScene(SetAppPasscodeView_Previews.self),
        SnapshotScene(SetDeliveryReceiptsView_Previews.self),
        SnapshotScene(SettingsView_Previews.self, device: true),
        SnapshotScene(ShowMessagesAlert_Previews.self, alert: true),
        SnapshotScene(SimpleXInfo_Previews.self, device: true),
        SnapshotScene(SmallLinkPreview_Previews.self),
        SnapshotScene(SupportSimpleXBanner_Previews.self),
        SnapshotScene(TagListView_Previews.self),
        SnapshotScene(TagsView_Previews.self),
        SnapshotScene(TerminalAvatars_Previews.self, allSizes: true),
        SnapshotScene(TerminalChainAddresses_Previews.self, allSizes: true),
        SnapshotScene(TerminalDeleted_Previews.self),
        SnapshotScene(TerminalDeletedRoundness_Previews.self),
        SnapshotScene(TerminalLive_Previews.self, allSizes: true),
        SnapshotScene(TerminalMedia_Previews.self),
        SnapshotScene(TerminalNames_Previews.self, allSizes: true),
        SnapshotScene(TerminalOverviewChannel_Previews.self),
        SnapshotScene(TerminalOverviewDirect_Previews.self),
        SnapshotScene(TerminalOverviewGroup_Previews.self),
        SnapshotScene(TerminalPriority_Previews.self, allSizes: true),
        SnapshotScene(TerminalQuoteThumbnail_Previews.self, allSizes: true),
        SnapshotScene(TerminalReadMore_Previews.self),
        SnapshotScene(TerminalRightToLeft_Previews.self),
        SnapshotScene(TerminalRuleOnly_Previews.self, allSizes: true),
        SnapshotScene(TerminalSession_Previews.self),
        SnapshotScene(TerminalSpacing_Previews.self, allSizes: true),
        SnapshotScene(UserAddressLearnMore_Previews.self),
        SnapshotScene(UserAddressView_Previews.self),
        SnapshotScene(UserPicker_Previews.self, fitting: true),
        SnapshotScene(UserPickerUnread_Previews.self, fitting: true),
        SnapshotScene(VerifyCodeView_Previews.self, device: true),
        SnapshotScene(VersionView_Previews.self),
        SnapshotScene(VoicePlayback_Previews.self, allSizes: true),
        SnapshotScene(WhySimpleX_Previews.self),
        SnapshotScene(YourServersView_Previews.self)
    ]
}

private func snapshotTheme(_ dark: Bool) -> ThemeManager.ActiveTheme {
    let base: DefaultTheme = dark ? .DARK : .LIGHT
    return ThemeManager.ActiveTheme(
        name: base.themeName,
        base: base,
        colors: (dark ? DarkColorPalette : LightColorPalette).clone(),
        appColors: (dark ? DarkColorPaletteApp : LightColorPaletteApp).clone(),
        wallpaper: AppWallpaper(background: nil, tint: nil, type: .empty)
    )
}

private let previewQRLink = "https://smp6.simplex.im/a#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw"

@MainActor
private func renderScene(_ scene: SnapshotScene, _ theme: AppTheme, dark: Bool, fixedQRCode: UIImage?, commands: CoreCommands, in windowScene: UIWindowScene) throws -> UIImage {
    let screen = windowScene.screen
    let width = screen.bounds.width
    let root = VStack(spacing: 0) { scene.view }
        .environmentObject(ChatModel.shared)
        .environmentObject(theme)
        .environment(\.fixedQRCode, fixedQRCode)
        .frame(width: width, height: scene.height)
    let host = UIHostingController(rootView: AnyView(root))
    if #available(iOS 16.4, *) {
        host.safeAreaRegions = scene.device ? .container : []
    }
    let window = UIWindow(windowScene: windowScene)
    window.overrideUserInterfaceStyle = dark ? .dark : .light
    window.rootViewController = host
    window.frame = CGRect(x: 0, y: 0, width: width, height: scene.height ?? screen.bounds.height)
    let loadsFrom = commands.finishedCount()
    window.isHidden = false
    settle()
    awaitLoads(commands, scene, since: loadsFrom)
    awaitCoreCommands(commands, scene: scene.name)
    if scene.height == nil && !scene.device {
        for _ in 0..<2 {
            let fit = host.sizeThatFits(in: CGSize(width: width, height: .greatestFiniteMagnitude))
            let fill = host.sizeThatFits(in: screen.bounds.size)
            window.frame = CGRect(x: 0, y: 0, width: width, height: ceil(max(fit.height, fill.height)))
            settle()
        }
    }
    settlePictures()
    window.endEditing(true)
    if scene.alert {
        host.presentedViewController?.view.superview?.subviews.forEach { $0.isHidden = false }
        awaitAlertImage(host.presentedViewController, scene: scene.name)
    }
    removeAnimations(window.layer)
    let format = UIGraphicsImageRendererFormat.default()
    format.scale = 1
    format.preferredRange = .standard
    format.opaque = true
    var drawn = false
    let image = UIGraphicsImageRenderer(bounds: window.bounds, format: format).image { _ in
        drawn = window.drawHierarchy(in: window.bounds, afterScreenUpdates: true)
        if scene.device {
            drawStatusBar(dark: dark)
        }
    }
    if !drawn {
        print("snapshot render \(scene.name)-\(dark ? "dark" : "light"): drawHierarchy failed, windows \(windowScene.windows.count)")
    }
    window.isHidden = true
    window.rootViewController = nil
    return image
}

private func drawStatusBar(dark: Bool) {
    let color: UIColor = dark ? .white : .black
    let time = NSAttributedString(string: "9:41", attributes: [.font: UIFont.systemFont(ofSize: 17, weight: .semibold), .foregroundColor: color])
    let timeSize = time.size()
    time.draw(at: CGPoint(x: 74 - timeSize.width / 2, y: 32.5 - timeSize.height / 2))
    let icons = [
        ("cellularbars", CGRect(x: 288.5, y: 26.5, width: 19, height: 12)),
        ("wifi", CGRect(x: 315, y: 26.5, width: 17, height: 12)),
        ("battery.100", CGRect(x: 339.5, y: 26, width: 27, height: 13))
    ]
    for (symbol, box) in icons {
        let icon = UIImage(systemName: symbol)!.withTintColor(color, renderingMode: .alwaysOriginal)
        icon.draw(in: AVMakeRect(aspectRatio: icon.size, insideRect: box))
    }
}

private func removeAnimations(_ layer: CALayer) {
    layer.removeAllAnimations()
    layer.sublayers?.forEach(removeAnimations)
}

@MainActor
private func awaitAlertImage(_ alert: UIViewController?, scene: String) {
    guard let profileImage = alert.flatMap({ Mirror(reflecting: $0).descendant("profileImage") as? UIView }) else { return }
    let format = UIGraphicsImageRendererFormat.default()
    format.scale = 1
    let renderer = UIGraphicsImageRenderer(bounds: profileImage.bounds, format: format)
    let blank = renderer.image { _ in }.pngData()
    let drawn = { renderer.image { profileImage.layer.render(in: $0.cgContext) }.pngData() != blank }
    if !runLoopUntil(10, drawn) {
        XCTFail("\(scene): the alert image was not drawn within 10 s")
    }
}

private func settle() {
    RunLoop.main.run(until: Date().addingTimeInterval(0.6))
}

private func settlePictures() {
    let deadline = Date().addingTimeInterval(5)
    while pictureDecodesPending && Date() < deadline {
        RunLoop.main.run(until: Date().addingTimeInterval(0.02))
    }
    RunLoop.main.run(until: Date().addingTimeInterval(0.05))
}

@MainActor
private func awaitCoreCommands(_ commands: CoreCommands, scene: String) {
    let start = Date()
    while true {
        let (pending, changed) = commands.state()
        let now = Date()
        if pending.isEmpty && now.timeIntervalSince(max(start, changed)) >= 0.3 { return }
        if now.timeIntervalSince(start) >= 10 {
            XCTFail("\(scene): the core was not idle for 0.3 s within 10 s, pending: \(pending)")
            return
        }
        RunLoop.main.run(until: now.addingTimeInterval(0.1))
    }
}

@MainActor
private func awaitLoads(_ commands: CoreCommands, _ scene: SnapshotScene, since start: Int) {
    if !runLoopUntil(10, { Set(commands.finished(since: start)).isSuperset(of: scene.loads) }) {
        XCTFail("\(scene.name): the loads \(scene.loads) did not finish within 10 s, finished: \(commands.finished(since: start))")
    }
}

private func previewRequestKey(_ cmd: String) -> String {
    if cmd.hasPrefix("/set device name ") {
        "/set device name DEVICE_NAME"
    } else if cmd.hasPrefix("/_validate_servers 1 ") {
        "/_validate_servers 1 USER_SERVERS"
    } else {
        cmd
    }
}

@MainActor
private func loadStartedChat() throws {
    let m = ChatModel.shared
    m.conditions = try getServerOperatorsSync()
    m.users = try listUsers()
    try getUserChatData()
    (m.savedToken, m.tokenStatus, m.notificationMode, m.notificationServer) = apiGetNtfToken()
    m.chatRunning = true
    m.networkInfo = UserNetworkInfo(networkType: .ethernet, online: true)
    Task { await BadgeStore.shared.presentUnfinished() }
    let deadline = Date.now.addingTimeInterval(10)
    while BadgeStore.shared.checkingPurchases && Date.now < deadline {
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.1))
    }
}

private func setOnboarded() -> () -> Void {
    let defaults = UserDefaults.standard
    let saved = defaults.persistentDomain(forName: Bundle.main.bundleIdentifier!) ?? [:]
    let keys = [DEFAULT_PRIVACY_SHOW_FILE_ENCRYPTION, DEFAULT_PRIVACY_CONTACT_DELETION]
    defaults.set(false, forKey: DEFAULT_PRIVACY_SHOW_FILE_ENCRYPTION)
    privacyContactDeletionDefault.set(.notify)
    let storedKey = kcDatabasePassword.get() != nil
    if !storedKey, let key = randomDatabasePassword() {
        _ = kcDatabasePassword.set(key)
    }
    return {
        for key in keys {
            if let value = saved[key] {
                defaults.set(value, forKey: key)
            } else {
                defaults.removeObject(forKey: key)
            }
        }
        if !storedKey {
            _ = kcDatabasePassword.remove()
        }
    }
}

private final class CoreCommands: @unchecked Sendable {
    private let lock = NSLock()
    private var pending: [Int: String] = [:]
    private var count = 0
    private var changed = Date.distantPast
    private var finishedKeys: [String] = []

    func track(_ cmd: String, _ send: () -> Data?) -> Data? {
        let id = started(String(cmd.prefix { $0 != " " }))
        defer { finished(id, previewRequestKey(cmd)) }
        return send()
    }

    func state() -> (pending: [String], changed: Date) {
        lock.lock()
        defer { lock.unlock() }
        return (Array(pending.values), changed)
    }

    func finishedCount() -> Int {
        lock.lock()
        defer { lock.unlock() }
        return finishedKeys.count
    }

    func finished(since start: Int) -> [String] {
        lock.lock()
        defer { lock.unlock() }
        return Array(finishedKeys[start...])
    }

    private func started(_ name: String) -> Int {
        lock.lock()
        defer { lock.unlock() }
        count += 1
        pending[count] = name
        changed = Date()
        return count
    }

    private func finished(_ id: Int, _ key: String) {
        lock.lock()
        defer { lock.unlock() }
        pending[id] = nil
        finishedKeys.append(key)
        changed = Date()
    }
}

private final class ImageIOPictures {
    private let open = chatImageOpen
    private let nextFrame = chatImageNextFrame
    private let close = chatImageClose

    init() {
        chatImageOpen = { source, key, _, _, maxWidth, maxHeight, info in
            guard let info else { return nil }
            guard let source, key == nil, let picture = ImageIOPicture(String(cString: source), maxWidth: Int(maxWidth), maxHeight: Int(maxHeight)) else {
                info.pointee.status = 2
                return nil
            }
            info.pointee = picture.info
            return maxWidth > 0 && maxHeight > 0 ? Unmanaged.passRetained(picture).toOpaque() : nil
        }
        chatImageNextFrame = { handle, pixels, rowBytes, height, bgra in
            Unmanaged<ImageIOPicture>.fromOpaque(handle).takeUnretainedValue().write(pixels, rowBytes: Int(rowBytes), height: Int(height), bgra: bgra != 0)
        }
        chatImageClose = { Unmanaged<ImageIOPicture>.fromOpaque($0).release() }
    }

    func restore() {
        chatImageOpen = open
        chatImageNextFrame = nextFrame
        chatImageClose = close
    }
}

private final class ImageIOPicture {
    let info: chat_image_info
    private let image: CGImage?
    private var written = false

    init?(_ source: String, maxWidth: Int, maxHeight: Int) {
        let data = source.hasPrefix("data:") ? source.split(separator: ",", maxSplits: 1).last.flatMap { Data(base64Encoded: String($0)) } : FileManager.default.contents(atPath: source)
        guard let data,
              let imageSource = CGImageSourceCreateWithData(data as CFData, nil),
              let properties = CGImageSourceCopyPropertiesAtIndex(imageSource, 0, nil) as? [CFString: Any],
              let width = properties[kCGImagePropertyPixelWidth] as? Int,
              let height = properties[kCGImagePropertyPixelHeight] as? Int
        else { return nil }
        let orientation = properties[kCGImagePropertyOrientation] as? Int ?? 1
        let (w, h) = orientation >= 5 ? (height, width) : (width, height)
        let scale = min(1, Double(maxWidth) / Double(w), Double(maxHeight) / Double(h))
        if maxWidth > 0 && maxHeight > 0 {
            let thumbnail: [CFString: Any] = [
                kCGImageSourceCreateThumbnailFromImageAlways: true,
                kCGImageSourceCreateThumbnailWithTransform: true,
                kCGImageSourceThumbnailMaxPixelSize: max(1, Int((Double(max(w, h)) * scale).rounded()))
            ]
            guard let decoded = scale >= 1 && orientation == 1
                ? CGImageSourceCreateImageAtIndex(imageSource, 0, nil)
                : CGImageSourceCreateThumbnailAtIndex(imageSource, 0, thumbnail as CFDictionary)
            else { return nil }
            image = decoded
        } else {
            image = nil
        }
        let alpha = image.map { ![CGImageAlphaInfo.none, .noneSkipFirst, .noneSkipLast].contains($0.alphaInfo) } ?? (properties[kCGImagePropertyHasAlpha] as? Bool ?? false)
        info = chat_image_info(
            status: 0,
            width: Int32(image?.width ?? w),
            height: Int32(image?.height ?? h),
            frame_count: Int32(CGImageSourceGetCount(imageSource)),
            loop_count: 1,
            has_alpha: alpha ? 1 : 0,
            colour_profile: 0
        )
    }

    func write(_ pixels: UnsafeMutablePointer<UInt8>, rowBytes: Int, height: Int, bgra: Bool) -> Int32 {
        let bitmapInfo = bgra ? CGBitmapInfo.byteOrder32Little.rawValue | CGImageAlphaInfo.premultipliedFirst.rawValue : CGImageAlphaInfo.premultipliedLast.rawValue
        guard let image, !written, height >= image.height,
              let context = CGContext(data: pixels, width: image.width, height: image.height, bitsPerComponent: 8, bytesPerRow: rowBytes, space: CGColorSpace(name: CGColorSpace.sRGB)!, bitmapInfo: bitmapInfo)
        else { return -1 }
        written = true
        let rect = CGRect(x: 0, y: 0, width: image.width, height: image.height)
        context.clear(rect)
        context.draw(image, in: rect)
        return 0
    }
}

struct TerminalNames_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().names()
    }
}

struct TerminalQuoteThumbnail_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().quoteThumbnail()
    }
}

struct TerminalMedia_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().media()
    }
}

struct TerminalDeleted_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().deleted(terminal: true)
    }
}

struct TerminalDeletedRoundness_Previews: PreviewProvider {
    static var previews: some View {
        let defaults = UserDefaults(suiteName: "snapshots.roundness")!
        defaults.register(defaults: appDefaults)
        defaults.set(0.3, forKey: DEFAULT_CHAT_ITEM_ROUNDNESS)
        return SnapshotFixtures().deleted(terminal: true).defaultAppStorage(defaults)
    }
}

struct ClassicDeleted_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().deleted(terminal: false)
    }
}

struct TerminalRightToLeft_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().rightToLeft()
    }
}

struct TerminalRuleOnly_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().ruleOnly()
    }
}

struct TerminalSession_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().session()
    }
}

struct TerminalSpacing_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().spacing()
    }
}

struct TerminalAvatars_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().avatars(terminal: true)
    }
}

struct ClassicAvatars_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().avatars(terminal: false)
    }
}

struct TerminalOverviewDirect_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewDirect(terminal: true)
    }
}

struct ClassicOverviewDirect_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewDirect(terminal: false)
    }
}

struct TerminalOverviewGroup_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewGroup(terminal: true)
    }
}

struct ClassicOverviewGroup_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewGroup(terminal: false)
    }
}

struct TerminalOverviewChannel_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewChannel(terminal: true)
    }
}

struct ClassicOverviewChannel_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().overviewChannel(terminal: false)
    }
}

struct ClassicParagraphs_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().paragraphs()
    }
}

struct ClassicPriority_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().priority(terminal: false)
    }
}

struct TerminalPriority_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().priority(terminal: true)
    }
}

struct ClassicReadMore_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().readMore(terminal: false)
    }
}

struct TerminalReadMore_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().readMore(terminal: true)
    }
}

struct ClassicReadMoreExtended_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().readMoreExtended()
    }
}

struct ChatItemInfoView_ReadMore_Previews: PreviewProvider {
    static var previews: some View {
        let text = { (word: String) in (1...9).map { "\(word) \($0)" }.joined(separator: "\n") }
        let versions = [("second", Int64(4)), ("first", Int64(3))].map { word, id in
            ChatItemVersion(chatItemVersionId: id, msgContent: .text(text(word)), formattedText: nil, markdownBlocks: nil, itemVersionTs: previewDate, createdAt: previewDate)
        }
        let ci = ChatItem.getSample(1, .directRcv, previewDate, text("second"), .rcvRead, itemEdited: true, priority: -1)
        let info = ChatItemInfo(itemVersions: versions, memberDeliveryStatuses: nil, forwardedFromChatItem: nil, fileXftpServers: nil)
        return ChatItemInfoView(ci: ci, userMemberId: nil, chatItemInfo: .constant(info), extendedVersions: [3])
    }
}

struct FullMessageView_Previews: PreviewProvider {
    static var previews: some View {
        let text = (1...20).map { "line \($0)" }.joined(separator: "\n") + "\nsecret: #hidden#"
        let ci = ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, previewDate, text, .rcvRead),
            content: .rcvMsgContent(msgContent: .text(text)),
            formattedText: [
                FormattedText(text: (1...20).map { "line \($0)" }.joined(separator: "\n") + "\nsecret: "),
                FormattedText(text: "hidden", format: .secret)
            ]
        )
        let im = ItemsModel(secondaryIMFilter: nil)
        im.reversedChatItems = [ci]
        return FullMessageView(chat: Chat.sampleData, im: im, chatItem: ci, close: {})
    }
}

struct FullMessageView_Report_Previews: PreviewProvider {
    static var previews: some View {
        let text = (1...20).map { "report \($0)" }.joined(separator: "\n")
        let ci = ChatItem(
            chatDir: .groupRcv(groupMember: GroupMember.sampleData),
            meta: CIMeta.getSample(1, previewDate, text, .rcvRead),
            content: .rcvMsgContent(msgContent: .report(text: text, reason: .spam))
        )
        let im = ItemsModel(secondaryIMFilter: nil)
        im.reversedChatItems = [ci]
        return FullMessageView(chat: Chat.sampleData, im: im, chatItem: ci, close: {})
    }
}

struct TerminalLive_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().live()
    }
}

struct ClassicChainAddresses_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().chainAddresses(terminal: false)
    }
}

struct TerminalChainAddresses_Previews: PreviewProvider {
    static var previews: some View {
        SnapshotFixtures().chainAddresses(terminal: true)
    }
}

struct VoicePlayback_Previews: PreviewProvider {
    static var previews: some View {
        VStack(spacing: 8) {
            voicePlayback(101, .directRcv, .noPlayback, .x1)
            voicePlayback(102, .directRcv, .playing, .x1)
            voicePlayback(103, .directRcv, .playing, .x1_4)
            voicePlayback(104, .directRcv, .paused, .x0_7)
            voicePlayback(105, .directSnd, .noPlayback, .x1)
            voicePlayback(106, .directSnd, .playing, .x1_4)
            FramedVoicePlayback(chatItem: voiceItem(107, .directRcv))
            voicePlayback(108, .directRcv, .playing, .x1_4, smallViewSize: 36)
            voicePlayback(109, .directRcv, .noPlayback, .x1, terminal: true)
            voicePlayback(110, .directRcv, .playing, .x1, terminal: true)
            voicePlayback(111, .directRcv, .playing, .x1_4, terminal: true)
            voicePlayback(112, .directSnd, .noPlayback, .x1, terminal: true)
            voicePlayback(113, .directSnd, .playing, .x1, terminal: true)
            voicePlayback(114, .directSnd, .playing, .x1_4, terminal: true)
            voicePlayback(115, .directSnd, .playing, .x1_4, terminal: true, status: .sndSent(sndProgress: .partial)).environment(\.showTimestamp, false)
            FramedVoice(id: 116, dir: .directRcv, state: .playing, terminal: true)
        }
    }
}

private func voiceItem(_ id: Int64, _ dir: CIDirection, quotedItem: CIQuote? = nil, status: CIStatus? = nil) -> ChatItem {
    ChatItem(
        chatDir: dir,
        meta: CIMeta.getSample(id, previewDate, "", status ?? (dir.sent ? .sndSent(sndProgress: .complete) : .rcvRead)),
        content: dir.sent ? .sndMsgContent(msgContent: .voice(text: "", duration: 21)) : .rcvMsgContent(msgContent: .voice(text: "", duration: 21)),
        quotedItem: quotedItem,
        file: CIFile.getSample(fileId: id, fileName: "voice.m4a", fileSize: 20_480, filePath: nil, fileStatus: dir.sent ? .sndComplete : .rcvComplete)
    )
}

private func voicePlayback(_ id: Int64, _ dir: CIDirection, _ state: VoiceMessagePlaybackState, _ speed: PlaybackSpeed, terminal: Bool = false, smallViewSize: CGFloat? = nil, status: CIStatus? = nil) -> some View {
    let ci = voiceItem(id, dir, status: status)
    return CIVoiceView(
        chat: Chat.sampleData,
        chatItem: ci,
        recordingFile: ci.file,
        duration: 21,
        audioPlayer: state == .noPlayback ? nil : AudioPlayer(onTimer: { _ in }, onFinishPlayback: {}),
        playbackState: state,
        playbackTime: state == .noPlayback ? nil : 8,
        playbackSpeed: speed,
        allowMenu: .constant(true),
        smallViewSize: smallViewSize
    )
    .environment(\.chatLayout, terminal ? .terminal : .classic)
    .frame(maxWidth: .infinity, alignment: dir.sent && !terminal ? .trailing : .leading)
    .padding(.horizontal, terminal ? 0 : 16)
}

private struct FramedVoicePlayback: View {
    @EnvironmentObject var theme: AppTheme
    var chatItem: ChatItem

    var body: some View {
        FramedCIVoiceView(
            chat: Chat.sampleData,
            chatItem: chatItem,
            recordingFile: chatItem.file,
            duration: 21,
            audioPlayer: AudioPlayer(onTimer: { _ in }, onFinishPlayback: {}),
            playbackState: .constant(.playing),
            playbackTime: .constant(8),
            playbackSpeed: .constant(.x1_4),
            allowMenu: .constant(true)
        )
        .background(chatItemFrameColor(chatItem, theme))
        .modifier(ChatItemClipped(chatItem, tailVisible: false))
        .frame(maxWidth: .infinity, alignment: .leading)
        .padding(.horizontal, 16)
    }
}

struct FramedVoiceSpeed_Previews: PreviewProvider {
    static var previews: some View {
        VStack(spacing: 8) {
            FramedVoice(id: 121, dir: .directRcv, state: .noPlayback)
            FramedVoice(id: 122, dir: .directRcv, state: .playing)
            FramedVoice(id: 123, dir: .directSnd, state: .noPlayback)
            FramedVoice(id: 124, dir: .directSnd, state: .playing)
        }
    }
}

private struct FramedVoice: View {
    var id: Int64
    var dir: CIDirection
    var state: VoiceMessagePlaybackState
    var quote = "Hi"
    var terminal = false
    var status: CIStatus? = nil

    var body: some View {
        let ci = voiceItem(id, dir, quotedItem: CIQuote.getSample(1, previewDate, quote, chatDir: dir.sent ? .directRcv : .directSnd), status: status)
        let _ = setVoiceItemState(ci, state)
        let item = ChatItemView(chat: Chat.sampleData, im: ItemsModel.shared, chatItem: ci, scrollToItem: { _ in }, scrollToItemId: Binding.constant(nil), allowMenu: .constant(true))
        if terminal {
            item
                .environment(\.chatLayout, .terminal)
                .frame(maxWidth: .infinity, alignment: .leading)
        } else {
            item
                .modifier(ChatItemClipped(ci, tailVisible: false))
                .frame(maxWidth: 300, alignment: dir.sent ? .trailing : .leading)
                .frame(maxWidth: .infinity, alignment: dir.sent ? .trailing : .leading)
                .padding(.horizontal, 16)
        }
    }
}

private func setVoiceItemState(_ ci: ChatItem, _ state: VoiceMessagePlaybackState) {
    VoiceItemState.chatView[VoiceItemState.id(Chat.sampleData, ci)] = state == .noPlayback ? nil : VoiceItemState(audioPlayer: AudioPlayer(onTimer: { _ in }, onFinishPlayback: {}), playbackState: state, playbackTime: 8, playbackSpeed: .x1_4)
}

private let previewWalletUri = "bitcoin:bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u?amount=0.0012"

private let previewInvoice = "lnbc2500u1pvjluezsp5zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygspp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu9qrsgquk0rl77nj30yxdy8j9vdx85fkpmdla2087ne0xh8nhedh8w27kyke0lp53ut353s06fv3qfegext0eh0ymjpf39tuven09sam30g4vgpfna3rh"

struct OpenInWalletAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview {
            openWalletAlert(ChainAddressTap(linkText: ChainAddress.symbol(symbol: "ϟ").linkText("Dinner", shortAddress: "lnbc25…\u{2060}a3rh", amount: "0.0025", messageSigned: true), walletUri: "lightning:" + previewInvoice))
        })
    }
}

struct NoWalletAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview {
            noWalletAlert(previewWalletUri)
        })
    }
}

struct AddressSigningNotice_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview {
            addressSigningNotice(send: {}, cancel: {})
        })
    }
}

struct LinkNoticeGroupAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview {
            linkNoticeAlert(.group, expiresAt: previewDate.addingTimeInterval(24 * 60 * 60), cleanup: nil)
        })
    }
}

struct LinkNoticeContactAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview {
            linkNoticeAlert(.contact, expiresAt: nil, cleanup: nil)
        })
    }
}

struct RemoveForeverAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview(typedText: foreverConfirmationWord) {
            removeForeverAlert(previewGroup(.owner), previewBannableMember(), withMessages: false, dismiss: nil)
        })
    }
}

struct RemoveSubscriberForeverAlert_Previews: PreviewProvider {
    static var previews: some View {
        Color.clear.background(AlertControllerPreview(typedText: foreverConfirmationWord) {
            removeForeverAlert(previewGroup(.owner, channel: true), previewBannableMember(), withMessages: false, dismiss: nil)
        })
    }
}

private struct AlertControllerPreview: UIViewControllerRepresentable {
    var typedText: String? = nil
    var alert: () -> UIViewController

    func makeUIViewController(context: Context) -> AlertPresenter {
        AlertPresenter(alert(), typedText: typedText)
    }

    func updateUIViewController(_ presenter: AlertPresenter, context: Context) {}
}

private final class AlertPresenter: UIViewController {
    private let alert: UIViewController

    init(_ alert: UIViewController, typedText: String?) {
        self.alert = alert
        super.init(nibName: nil, bundle: nil)
        if let typedText, let field = (alert as? UIAlertController)?.textFields?.first {
            field.text = typedText
            field.sendActions(for: .editingChanged)
        }
    }

    required init?(coder: NSCoder) { fatalError("init(coder:) has not been implemented") }

    override func viewDidAppear(_ animated: Bool) {
        super.viewDidAppear(animated)
        if alert.presentingViewController == nil {
            present(alert, animated: false)
        }
    }
}

struct UserPickerUnread_Previews: PreviewProvider {
    static var previews: some View {
        let m = ChatModel()
        keepingCurrentColors { m.currentUser = User.sampleData }
        m.chatRunning = true
        m.users = [
            UserInfo.sampleData,
            UserInfo(user: otherUser(2, "bob", image: nil), unreadCount: 3),
            UserInfo(user: otherUser(3, "carol", image: imageBase64(UIColor(red: 0.55, green: 0.35, blue: 0.75, alpha: 1), CGSize(width: 64, height: 64))), unreadCount: 12)
        ]
        return UserPicker(userPickerShown: .constant(true), activeSheet: .constant(nil))
            .environmentObject(m)
    }

    private static func otherUser(_ id: Int64, _ name: String, image: String?) -> User {
        var u = User.sampleData
        u.userId = id
        u.activeUser = false
        u.activeOrder = id
        u.profile = LocalProfile(profileId: id, displayName: name, fullName: "", image: image, localAlias: "")
        return u
    }
}

private func keepingCurrentColors(_ change: () -> Void) {
    let colors = CurrentColors
    change()
    CurrentColors = colors
}

private struct ChatRows: View {
    @EnvironmentObject var theme: AppTheme
    let chat: Chat
    let im: ItemsModel
    let mergedItems: MergedItems
    let terminal: Bool
    var selected: Set<Int64>? = nil
    var extended: Set<Int64>? = nil

    private var width: CGFloat {
        UIScreen.main.bounds.width
    }

    var body: some View {
        let wallpaperImage = theme.wallpaper.type.image
        let wallpaperType = theme.wallpaper.type
        let backgroundColor = theme.wallpaper.background ?? wallpaperType.defaultBackgroundColor(theme.base, theme.colors.background)
        let tintColor = theme.wallpaper.tint ?? wallpaperType.defaultTintColor(theme.base)
        let items = mergedItems.items
        VStack(spacing: 0) {
            ForEach(Array(items.indices.reversed()), id: \.self) { index in
                row(index, items[index]).fixedSize(horizontal: false, vertical: true)
            }
        }
        .padding(.vertical, 8)
        .frame(width: width)
        .background {
            if terminal {
                backgroundColor
            } else if let wallpaperImage {
                Color.clear.modifier(ChatViewBackground(image: wallpaperImage, imageType: wallpaperType, background: backgroundColor, tint: tintColor))
            } else {
                theme.colors.background
            }
        }
    }

    func row(_ index: Int, _ mergedItem: MergedItem) -> some View {
        let ci = switch mergedItem {
        case let .single(item, _, _): item.item
        case let .grouped(items, _, _, _, _, _, _, _): items.boxedValue.last!.item
        }
        return ChatView.ChatItemWithMenu(
            im: im,
            chat: .constant(ObservedObject(wrappedValue: chat)),
            index: index,
            isLastItem: index == mergedItems.items.count - 1,
            chatItem: ci,
            scrollToItem: { _ in },
            scrollToItemId: .constant(nil),
            merged: mergedItem,
            olderRow: mergedItems.olderShownRow(of: mergedItem),
            listWidth: width,
            maxWidth: rowMaxWidth(ci, mergedItem, chat.chatInfo, width),
            composeState: .constant(ComposeState()),
            selectedMember: .constant(nil),
            showChatInfoSheet: .constant(false),
            revealedItems: .constant([]),
            isFoldCandidate: foldCandidate(itemText(ci), foldLimits(ci.meta)),
            readMore: extended == nil || extended?.contains(ci.id) == true ? nil : {},
            selectedChatItems: .constant(selected),
            forwardedChatItems: .constant([]),
            searchText: .constant(""),
            contentFilter: .constant(nil),
            closeKeyboardAndRun: { $0() }
        )
        .environment(\.chatLayout, terminal ? .terminal : .classic)
    }
}

private func rowMaxWidth(_ ci: ChatItem, _ merged: MergedItem, _ cInfo: ChatInfo, _ width: CGFloat) -> CGFloat {
    let voiceNoFrame = ci.content.msgContent?.isVoice == true && ci.content.text.count == 0 && ci.quotedItem == nil && ci.meta.itemForwarded == nil
    let channelReceived = !ci.chatDir.sent && cInfo.isChannel
    let channelReceivedNoAvatar = channelReceived && !showsAvatar(merged.newest().item, merged.oldest().nextItem)
    let avatarColumn = scaledMemberImageSize(DynamicTypeSize(UIApplication.shared.preferredContentSizeCategory) ?? .large) + 8
    return cInfo.chatType == .group
    ? channelReceivedNoAvatar
    ? width - 26
    : voiceNoFrame || channelReceived
    ? (width - 28) - avatarColumn
    : (width - 28) * 0.84 - avatarColumn
    : voiceNoFrame
    ? (width - 32)
    : (width - 32) * 0.84
}

private func showsAvatar(_ current: ChatItem, _ older: ChatItem?) -> Bool {
    let oldIsGroupRcv = switch older?.chatDir {
    case .groupRcv: true
    case .channelRcv: true
    default: false
    }
    let sameMember = switch (older?.chatDir, current.chatDir) {
    case let (.groupRcv(oldMember), .groupRcv(member)): oldMember.memberId == member.memberId
    case (.channelRcv, .channelRcv): true
    default: false
    }
    return switch current.chatDir {
    case .groupRcv, .channelRcv: older == nil || !oldIsGroupRcv || !sameMember
    default: false
    }
}

private func imageBase64(_ color: UIColor, _ size: CGSize) -> String {
    let format = UIGraphicsImageRendererFormat.default()
    format.scale = 1
    let image = UIGraphicsImageRenderer(size: size, format: format).image { ctx in
        color.setFill()
        ctx.fill(CGRect(origin: .zero, size: size))
        UIColor.white.withAlphaComponent(0.4).setFill()
        ctx.cgContext.fillEllipse(in: CGRect(x: size.width * 0.55, y: size.height * 0.15, width: size.height * 0.4, height: size.height * 0.4))
    }
    return "data:image/jpg;base64," + (image.jpegData(compressionQuality: 0.8)?.base64EncodedString() ?? "")
}

private final class SnapshotFixtures {
    private var nextId: Int64 = 1
    let photo = imageBase64(UIColor(red: 0.2, green: 0.4, blue: 0.8, alpha: 1), CGSize(width: 120, height: 80))
    let landscape = imageBase64(UIColor(red: 0.25, green: 0.55, blue: 0.35, alpha: 1), CGSize(width: 320, height: 200))
    let alice: GroupMember
    let bob: GroupMember
    let carol: GroupMember
    let team: GroupInfo
    let news: GroupInfo
    let contact: Contact
    private let markdown: [String: ParsedMarkdown] = [
        "https://simplex.chat": ParsedMarkdown(formattedText: [
            FormattedText(text: "https://simplex.chat", format: .uri)
        ]),
        "---": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "---", format: .markup(token: .ruleMark))
            ],
            markdownBlocks: [
                .rule(mark: SegmentRange(from: 0, to: 1))
            ]
        ),
        "Hi! Did you see the **new release**?": ParsedMarkdown(formattedText: [
            FormattedText(text: "Hi! Did you see the "),
            FormattedText(text: "new release", format: .bold(singleStar: false)),
            FormattedText(text: "?")
        ]),
        "Yes, *great* changes 🎉": ParsedMarkdown(formattedText: [
            FormattedText(text: "Yes, "),
            FormattedText(text: "great", format: .bold(singleStar: true)),
            FormattedText(text: " changes 🎉")
        ]),
        "# Release notes\n- terminal layout\n- `code` blocks\n\n> quoted line": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "# ", format: .markup(token: .headingMark(level: 1))),
                FormattedText(text: "Release notes"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "terminal layout"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "code", format: .snippet),
                FormattedText(text: " blocks"),
                FormattedText(text: "\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 2))),
                FormattedText(text: "> ", format: .markup(token: .quoteMark)),
                FormattedText(text: "quoted line")
            ],
            markdownBlocks: [
                .heading(level: 1, content: SegmentRange(from: 1, to: 2)),
                .list(items: [
                    ListEntry(number: nil, content: SegmentRange(from: 4, to: 5), items: []),
                    ListEntry(number: nil, content: SegmentRange(from: 7, to: 9), items: [])
                ]),
                .quote(content: SegmentRange(from: 11, to: 12))
            ]
        ),
        "### Gaps\n\none empty line above\n\n\ntwo empty lines above\n\n### After one empty line\n- list entry\n\n- after one empty line\n\n": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "### ", format: .markup(token: .headingMark(level: 3))),
                FormattedText(text: "Gaps"),
                FormattedText(text: "\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 2))),
                FormattedText(text: "one empty line above"),
                FormattedText(text: "\n\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 3))),
                FormattedText(text: "two empty lines above"),
                FormattedText(text: "\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 2))),
                FormattedText(text: "### ", format: .markup(token: .headingMark(level: 3))),
                FormattedText(text: "After one empty line"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "list entry"),
                FormattedText(text: "\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 2))),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "after one empty line"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak))
            ],
            markdownBlocks: [
                .heading(level: 3, content: SegmentRange(from: 1, to: 2)),
                .paragraph(content: SegmentRange(from: 3, to: 4)),
                .paragraph(content: SegmentRange(from: 5, to: 6)),
                .heading(level: 3, content: SegmentRange(from: 8, to: 9)),
                .list(items: [
                    ListEntry(number: nil, content: SegmentRange(from: 11, to: 12), items: []),
                    ListEntry(number: nil, content: SegmentRange(from: 14, to: 15), items: [])
                ])
            ]
        ),
        "first part\n\nafter one empty line\n\n\nafter two empty lines": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "first part"),
                FormattedText(text: "\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 2))),
                FormattedText(text: "after one empty line"),
                FormattedText(text: "\n\n\n", format: .markup(token: .paragraphBreak(lineBreaks: 3))),
                FormattedText(text: "after two empty lines")
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 0, to: 1)),
                .paragraph(content: SegmentRange(from: 2, to: 3)),
                .paragraph(content: SegmentRange(from: 4, to: 5))
            ]
        ),
        "\nlinks to a scam site": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "\n", format: .markup(token: .paragraphBreak(lineBreaks: 1))),
                FormattedText(text: "links to a scam site")
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 1, to: 2))
            ]
        ),
        "\nafter an empty line": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "\n", format: .markup(token: .paragraphBreak(lineBreaks: 1))),
                FormattedText(text: "after an empty line")
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 1, to: 2))
            ]
        ),
        "  \nafter a line of spaces": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "  \n", format: .markup(token: .paragraphBreak(lineBreaks: 1))),
                FormattedText(text: "after a line of spaces")
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 1, to: 2))
            ]
        ),
        "Plan for today:\n1. review\n2. **release**": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "Plan for today:"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "1. ", format: .markup(token: .listMark(number: "1."))),
                FormattedText(text: "review"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "2. ", format: .markup(token: .listMark(number: "2."))),
                FormattedText(text: "release", format: .bold(singleStar: false))
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 0, to: 1)),
                .list(items: [
                    ListEntry(number: "1.", content: SegmentRange(from: 3, to: 4), items: []),
                    ListEntry(number: "2.", content: SegmentRange(from: 6, to: 7), items: [])
                ])
            ]
        ),
        "**Version 7.1** is out": ParsedMarkdown(formattedText: [
            FormattedText(text: "Version 7.1", format: .bold(singleStar: false)),
            FormattedText(text: " is out")
        ]),
        "## What's new\n- terminal layout\n- faster sync": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "## ", format: .markup(token: .headingMark(level: 2))),
                FormattedText(text: "What's new"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "terminal layout"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "- ", format: .markup(token: .listMark(number: nil))),
                FormattedText(text: "faster sync")
            ],
            markdownBlocks: [
                .heading(level: 2, content: SegmentRange(from: 1, to: 2)),
                .list(items: [
                    ListEntry(number: nil, content: SegmentRange(from: 4, to: 5), items: []),
                    ListEntry(number: nil, content: SegmentRange(from: 7, to: 8), items: [])
                ])
            ]
        ),
        "543 of 544 pass. One test fails:\n```\nFAIL hub.test.ts (1 of 544)\n```\nShall I fix it?": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "543 of 544 pass. One test fails:"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "```", format: .markup(token: .fenceMark(language: nil))),
                FormattedText(text: "\n", format: .markup(token: .hardBreak)),
                FormattedText(text: "FAIL hub.test.ts (1 of 544)"),
                FormattedText(text: "\n", format: .markup(token: .hardBreak)),
                FormattedText(text: "```", format: .markup(token: .fenceMark(language: nil))),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "Shall I fix it?")
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 0, to: 1)),
                .codeBlock(language: nil, content: SegmentRange(from: 4, to: 5)),
                .paragraph(content: SegmentRange(from: 8, to: 9))
            ]
        ),
        "run this one first:\n```\nnpm run publish\n```": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "run this one first:"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "```", format: .markup(token: .fenceMark(language: nil))),
                FormattedText(text: "\n", format: .markup(token: .hardBreak)),
                FormattedText(text: "npm run publish"),
                FormattedText(text: "\n", format: .markup(token: .hardBreak)),
                FormattedText(text: "```", format: .markup(token: .fenceMark(language: nil)))
            ],
            markdownBlocks: [
                .paragraph(content: SegmentRange(from: 0, to: 1)),
                .codeBlock(language: nil, content: SegmentRange(from: 4, to: 5))
            ]
        ),
        "# מה חדש\nגרסה חדשה של האפליקציה\n## תכונות\n| שינוי |\n|---|": ParsedMarkdown(
            formattedText: [
                FormattedText(text: "# ", format: .markup(token: .headingMark(level: 1))),
                FormattedText(text: "מה חדש"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "גרסה חדשה של האפליקציה"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "## ", format: .markup(token: .headingMark(level: 2))),
                FormattedText(text: "תכונות"),
                FormattedText(text: "\n", format: .markup(token: .lineBreak)),
                FormattedText(text: "| ", format: .markup(token: .rowMark)),
                FormattedText(text: "שינוי"),
                FormattedText(text: " |", format: .markup(token: .cellMark)),
                FormattedText(text: "\n", format: .markup(token: .hardBreak)),
                FormattedText(text: "|---|", format: .markup(token: .delimiterRow(columns: [.none])))
            ],
            markdownBlocks: [
                .heading(level: 1, content: SegmentRange(from: 1, to: 2)),
                .paragraph(content: SegmentRange(from: 3, to: 4)),
                .heading(level: 2, content: SegmentRange(from: 6, to: 7)),
                .table(columns: [.none], header: [SegmentRange(from: 9, to: 10)], rows: [])
            ]
        )
    ]

    init() {
        alice = Self.member(2, "alice", .admin, image: imageBase64(UIColor(red: 0.85, green: 0.45, blue: 0.3, alpha: 1), CGSize(width: 64, height: 64)))
        bob = Self.member(3, "bob", .member)
        carol = Self.member(4, "carol", .member, image: imageBase64(UIColor(red: 0.55, green: 0.35, blue: 0.75, alpha: 1), CGSize(width: 64, height: 64)))
        team = Self.group(1, "team", channel: false)
        news = Self.group(2, "SimpleX news", channel: true)
        var c = Contact.sampleData
        c.profile = LocalProfile(profileId: 2, displayName: "bob", fullName: "", localAlias: "")
        c.localDisplayName = "bob"
        contact = c
    }

    private static func member(_ id: Int64, _ name: String, _ role: GroupMemberRole, image: String? = nil) -> GroupMember {
        var m = GroupMember.sampleData
        m.groupMemberId = id
        m.memberId = "member-\(id)"
        m.memberRole = role
        m.localDisplayName = name
        m.memberProfile = LocalProfile(profileId: id, displayName: name, fullName: "", image: image, localAlias: "")
        return m
    }

    private static func group(_ id: Int64, _ name: String, channel: Bool) -> GroupInfo {
        var g = GroupInfo.sampleData
        g.groupId = id
        g.localDisplayName = name
        g.groupProfile = GroupProfile(displayName: name, fullName: "")
        if channel {
            g.useRelays = true
            g.groupProfile.publicGroup = PublicGroupProfile(groupType: .channel, groupLink: "", publicGroupId: "channel-\(id)")
        }
        g.membership = member(99, "me", .member)
        return g
    }

    private func id() -> Int64 {
        nextId += 1
        return nextId
    }

    private func ts(_ minutes: Double) -> Date {
        previewDate.addingTimeInterval(minutes * 60)
    }

    private func msg(_ dir: CIDirection, _ text: String, _ minutes: Double, quote: CIQuote? = nil, reactions: [CIReactionCount] = [], content: MsgContent? = nil, file: CIFile? = nil, status: CIStatus? = nil, live: Bool = false, priority: Int? = nil) -> ChatItem {
        let parsed = markdown[text]
        let mc = content ?? .text(text)
        return ChatItem(
            chatDir: dir,
            meta: CIMeta.getSample(id(), ts(minutes), text, status ?? (dir.sent ? .sndSent(sndProgress: .complete) : .rcvRead), itemLive: live, priority: priority),
            content: dir.sent ? .sndMsgContent(msgContent: mc) : .rcvMsgContent(msgContent: mc),
            formattedText: parsed?.formattedText,
            markdownBlocks: parsed?.markdownBlocks,
            quotedItem: quote,
            reactions: reactions,
            file: file
        )
    }

    private func event(_ dir: CIDirection, _ content: CIContent, _ minutes: Double) -> ChatItem {
        ChatItem(chatDir: dir, meta: CIMeta.getSample(id(), ts(minutes), content.text, .rcvRead), content: content)
    }

    private func quote(_ dir: CIDirection?, _ text: String, image: String? = nil) -> CIQuote {
        let parsed = markdown[text]
        return CIQuote(
            chatDir: dir,
            itemId: 1,
            sentAt: ts(-300),
            content: image.map { .image(text: text, image: $0) } ?? .text(text),
            formattedText: parsed?.formattedText,
            markdownBlocks: parsed?.markdownBlocks
        )
    }

    private func reaction(_ emoji: MREmojiChar, _ count: Int, mine: Bool = false) -> CIReactionCount {
        CIReactionCount(reaction: .emoji(emoji: emoji), userReacted: mine, totalReacted: count)
    }

    private func imageFile(_ name: String) -> CIFile {
        CIFile.getSample(fileId: id(), fileName: name, fileSize: 184_320, filePath: nil, fileStatus: .rcvInvitation)
    }

    private func chatRows(_ chatInfo: ChatInfo, _ items: [ChatItem], terminal: Bool, selected: Set<Int64>? = nil, extended: Set<Int64>? = nil) -> ChatRows {
        let im = ItemsModel(secondaryIMFilter: nil)
        im.reversedChatItems = items.reversed()
        let merged = MergedItems.create(im, [])
        return ChatRows(chat: Chat(chatInfo: chatInfo), im: im, mergedItems: merged, terminal: terminal, selected: selected, extended: extended)
    }

    private var direct: ChatInfo { .direct(contact: contact) }
    private var teamChat: ChatInfo { .group(groupInfo: team, groupChatScope: nil) }
    private var newsChat: ChatInfo { .group(groupInfo: news, groupChatScope: nil) }

    func names() -> some View {
        chatRows(teamChat, [
            msg(.groupRcv(groupMember: alice), "Hi everyone, the build is green.", -30),
            msg(.groupRcv(groupMember: alice), "Release notes are in the channel.", -29),
            msg(.groupRcv(groupMember: bob), "Great, thanks!", -20, quote: quote(.groupRcv(groupMember: alice), "Hi everyone, the build is green.")),
            msg(.groupSnd, "I will check the release notes today.", -10)
        ], terminal: true)
    }

    func quoteThumbnail() -> some View {
        chatRows(direct, [
            msg(.directRcv, "nice", -10, quote: quote(.directSnd, "photo", image: photo)),
            msg(.directRcv, "a longer reply that wraps over two lines in the terminal row below the quote with the image", -9, quote: quote(.directSnd, "a long caption of the quoted image that wraps over more than one line of the quote", image: photo)),
            msg(.directRcv, "ok", -8, quote: quote(.directRcv, "", image: photo)),
            msg(.directRcv, "a reply wider than the quote above it, so that the quote is narrower than the item", -7, quote: quote(.directSnd, "photo", image: photo)),
            msg(.directRcv, "a reply a bit wider than its quote", -6, quote: quote(.directSnd, "photo", image: photo))
        ], terminal: true)
    }

    func media() -> some View {
        let link = MsgContent.link(text: "https://simplex.chat", preview: LinkPreview(uri: "https://simplex.chat", title: "SimpleX Chat: private and secure messenger without any user IDs", image: landscape))
        return VStack(spacing: 0) {
            chatRows(direct, [
                msg(.directRcv, "https://simplex.chat", -20, content: link)
            ], terminal: true)
            chatRows(newsChat, [
                msg(.channelRcv, "Links and videos", -12),
                msg(.channelRcv, "https://simplex.chat", -11, content: link),
                msg(.channelRcv, "", -10, content: .video(text: "", image: landscape, duration: 42), file: CIFile.getSample(fileId: id(), fileName: "video.mp4", fileSize: 1_048_576, filePath: nil, fileStatus: .rcvInvitation))
            ], terminal: true)
            chatRows(newsChat, [
                msg(.channelRcv, "Selected post", -5, content: .image(text: "Selected post", image: landscape), file: imageFile("post.jpg"))
            ], terminal: true, selected: [])
        }
    }

    func deleted(terminal: Bool) -> some View {
        chatRows(teamChat, [
            msg(.groupRcv(groupMember: alice), "Welcome, carol!", -20),
            msg(.groupRcv(groupMember: bob), "Hi all", -18),
            ChatItem(chatDir: .groupRcv(groupMember: bob), meta: CIMeta.getSample(id(), ts(-18 + 20.0 / 60), "this item is deleted", .rcvRead), content: .rcvDeleted(deleteMode: .cidmBroadcast)),
            msg(.groupRcv(groupMember: carol), "Hello", -16),
            ChatItem(chatDir: .groupRcv(groupMember: carol), meta: CIMeta.getSample(id(), ts(-16 + 20.0 / 60), "Thanks!", .rcvRead, itemDeleted: .moderated(deletedTs: ts(-15), byGroupMember: alice)), content: .rcvMsgContent(msgContent: .text("Thanks!"))),
            msg(.groupRcv(groupMember: carol), "Glad to be here", -14),
            ChatItem(chatDir: .groupRcv(groupMember: bob), meta: CIMeta.getSample(id(), ts(-14 + 20.0 / 60), "1 skipped message", .rcvRead), content: .rcvIntegrityError(msgError: .msgSkipped(fromMsgId: 2, toMsgId: 2))),
            msg(.groupRcv(groupMember: carol), "Let's start", -14 + 40.0 / 60),
            ChatItem(chatDir: .groupRcv(groupMember: carol), meta: CIMeta.getSample(id(), ts(-13), "1 skipped message", .rcvRead), content: .rcvIntegrityError(msgError: .msgSkipped(fromMsgId: 1, toMsgId: 1))),
            msg(.groupSnd, "ok", -12)
        ], terminal: terminal)
    }

    func priority(terminal: Bool) -> some View {
        chatRows(direct, [
            msg(.directRcv, "Tests passed: 211", -10, status: .rcvNew, priority: 1),
            msg(.directRcv, "Build is green", -9, priority: 1),
            msg(.directRcv, "Starting the release", -8, status: .rcvNew),
            msg(.directSnd, "Deployed to staging", -7, priority: 1),
            msg(.directRcv, "Tests failed: 2", -6, status: .rcvNew, priority: 1),
            msg(.directRcv, "Fixing them now", -6 + 20.0 / 60, status: .rcvNew)
        ], terminal: terminal)
    }

    func live() -> some View {
        chatRows(teamChat, [
            msg(.groupRcv(groupMember: alice), "Checking the build", -10, live: true),
            msg(.groupRcv(groupMember: bob), "Running the tests", -8, live: true),
            msg(.groupRcv(groupMember: bob), "Tests started", -8 + 20.0 / 60),
            msg(.groupRcv(groupMember: alice), "The build is green", -6)
        ], terminal: true)
    }

    func readMore(terminal: Bool) -> some View {
        chatRows(teamChat, [
            msg(.groupRcv(groupMember: alice), (1...30).map { "line \($0)" }.joined(separator: "\n"), -10),
            msg(.groupSnd, (1...130).map { "word\($0)" }.joined(separator: " "), -9),
            msg(.groupRcv(groupMember: bob), (1...12).map { "agent \($0)" }.joined(separator: "\n"), -8, priority: -1)
        ], terminal: terminal, extended: [])
    }

    func readMoreExtended() -> some View {
        let item = msg(.groupRcv(groupMember: alice), (1...30).map { "line \($0)" }.joined(separator: "\n"), -10)
        return chatRows(teamChat, [item], terminal: false, extended: [item.id])
    }

    func rightToLeft() -> some View {
        chatRows(direct, [
            msg(.directRcv, "# מה חדש\nגרסה חדשה של האפליקציה\n## תכונות\n| שינוי |\n|---|", -10)
        ], terminal: true)
    }

    func ruleOnly() -> some View {
        chatRows(direct, [
            msg(.directRcv, "---", -10),
            msg(.directRcv, "---", -9, quote: quote(.directSnd, "a quoted message that is much wider than the rule")),
            msg(.directRcv, "---", -8, content: .report(text: "---", reason: .spam))
        ], terminal: true)
    }

    func avatars(terminal: Bool) -> some View {
        chatRows(teamChat, [
            msg(.groupRcv(groupMember: alice), "Morning! Who is joining the call?", -40),
            msg(.groupRcv(groupMember: bob), "I am", -38),
            msg(.groupRcv(groupMember: bob), "Starting in 5 minutes", -37),
            msg(.groupRcv(groupMember: carol), "Count me in, a bit late", -35),
            msg(.groupSnd, "Great", -30)
        ], terminal: terminal)
    }

    func spacingItems() -> [ChatItem] {
        [
            event(.groupRcv(groupMember: carol), .rcvGroupEvent(rcvGroupEvent: .memberConnected), -130),
            msg(.groupRcv(groupMember: alice), "Welcome, carol!", -120),
            msg(.groupRcv(groupMember: carol), "Thanks! Glad to be here", -118),
            msg(.groupRcv(groupMember: carol), "ok", -118 + 20.0 / 60, reactions: [reaction(.heart, 2)]),
            msg(.groupRcv(groupMember: carol), "one question", -118 + 40.0 / 60),
            msg(.groupRcv(groupMember: bob), "I pushed the release build, please check it on your phones", -105),
            msg(.groupRcv(groupMember: bob), "done", -104.5),
            msg(.groupRcv(groupMember: alice), "first part\n\nafter one empty line\n\n\nafter two empty lines", -90),
            msg(.groupRcv(groupMember: alice), "and one more thing", -89.5),
            msg(.groupRcv(groupMember: alice), "after a pause of eight minutes", -81.5),
            msg(.groupRcv(groupMember: bob), "", -80, reactions: [reaction(.heart, 2)], content: .image(text: "", image: landscape), file: imageFile("view.jpg")),
            msg(.groupSnd, "👍", -79),
            msg(.groupSnd, "nice view", -78.5, quote: quote(.groupRcv(groupMember: bob), "", image: landscape)),
            msg(.groupRcv(groupMember: carol), "run this one first:\n```\nnpm run publish\n```", -70, reactions: [reaction(.thumbsup, 1)])
        ]
    }

    func spacing() -> some View {
        chatRows(teamChat, spacingItems(), terminal: true)
    }

    func session() -> some View {
        var claude = Self.member(5, "Claude", .owner)
        claude.memberProfile.peerType = .agent
        var project = Self.group(3, "1 · my-project", channel: false)
        project.membership = Self.member(99, "alice", .owner)
        let prompt = "Are the tests passing?"
        return chatRows(.group(groupInfo: project, groupChatScope: nil), [
            msg(.groupRcv(groupMember: claude), "alice is an owner and can send prompts to Claude and the group's commands, and approve tool use.", -6),
            msg(.groupSnd, prompt, -5),
            msg(.groupRcv(groupMember: claude), "Checking the test suite.", -5 + 10.0 / 60),
            msg(.groupRcv(groupMember: claude), "I want to use Bash: Run unit tests\nnpm test\n/approve 1 or /reject 1", -5 + 20.0 / 60),
            msg(.groupSnd, "/approve 1", -5 + 40.0 / 60),
            msg(.groupRcv(groupMember: claude), "543 of 544 pass. One test fails:\n```\nFAIL hub.test.ts (1 of 544)\n```\nShall I fix it?", -4, quote: quote(.groupSnd, prompt)),
            msg(.groupSnd, "Yes, fix it.", -3),
            msg(.groupSnd, "Then run the tests again.", -3 + 5.0 / 60),
            msg(.groupSnd, "And commit.", -3 + 10.0 / 60),
            msg(.groupRcv(groupMember: claude), "Fixing hub.ts.", -2),
            msg(.groupRcv(groupMember: claude), "Running the tests.", -2 + 5.0 / 60),
            msg(.groupRcv(groupMember: claude), "Done: the answer now quotes its own prompt.\n544 of 544 pass.\nCommitted as 1f3c2a9.", -2 + 10.0 / 60),
            msg(.groupRcv(groupMember: claude), "Coverage after the fix", -2 + 30.0 / 60, content: .image(text: "Coverage after the fix", image: landscape), file: imageFile("coverage.jpg"))
        ], terminal: true)
    }

    func paragraphs() -> some View {
        let text = "first part\n\nafter one empty line\n\n\nafter two empty lines"
        var oneText = msg(.directRcv, text, -9)
        oneText.formattedText = nil
        oneText.markdownBlocks = nil
        return chatRows(direct, [msg(.directRcv, text, -10), oneText], terminal: false)
    }

    func chainAddresses(terminal: Bool) -> some View {
        let btc = "bc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66505d4u"
        let xmr = "8A3ZWAXrrQddvnT1fPrtbK86ZAoM4nai3Gjg1LEow3JWcryJtovMnHYZnxTJpCLmAbfWbnPMeTzPmMBjAhyd4xoM89hYq1c"
        let eth = "0xD7047Fe3Eecb2f2FF78d839dD927Be27Bc12c86a"
        let texts = [
            "Donations: \(btc). Cheers",
            "Suggested donation: bitcoin:\(btc)?amount=0.001&label=SimpleX Thank you!",
            "For the coffee: lnbc2500u1pvjluezsp5zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygspp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu9qrsgquk0rl77nj30yxdy8j9vdx85fkpmdla2087ne0xh8nhedh8w27kyke0lp53ut353s06fv3qfegext0eh0ymjpf39tuven09sam30g4vgpfna3rh thanks!",
            "If you want to support the project: [Donate](monero:\(xmr)). Cheers",
            "Or this exact amount: monero:\(xmr)?tx_amount=0.25&recipient_name=SimpleX",
            "Cheaper on Arbitrum: ethereum:\(eth)@42161?value=1e16",
            "Stablecoins: ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=\(eth)&uint256=10000000",
            "Other networks: t1fwjQW5gpFhDqXNhxqDWyF9j9WeKvVS5Jg, ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv, D99pV4n9TrPxBPCkQGx4w4SMSa6QjRBxPf, qq6c8vfvxqrk6rhdysgvkhqc24sggkfsx5nqvdlqcg, solana:7JCf5m3TiHmYKZVr6jCu1KeZVtb9Y1jRMQDU69p5ARnu",
            "On Ethereum: \(eth)",
            "Other chain: ethereum:\(eth)@100?value=1e16",
            "Unknown tokens: ethereum:0x1111111111111111111111111111111111111111@137/transfer?address=\(eth)&uint256=10000000, ethereum:0xdAC17F958D2ee523a2206206994597C13D831ec7@99999/transfer?address=\(eth)&uint256=10000000",
            "[Dinner](ethereum:0xc2132D05D31c914a87C6611C10748AEb04B58e8F@137/transfer?address=\(eth)&uint256=10000000)"
        ]
        func parsed(_ item: ChatItem) -> ChatItem {
            var item = item
            item.formattedText = parseSimpleXMarkdown(item.text)
            return item
        }
        var signed = msg(.groupRcv(groupMember: alice), "donate \(btc)", -2)
        signed.meta.msgVerified = .signed(sigStatus: .verified)
        return VStack(spacing: 0) {
            chatRows(direct, texts.enumerated().map { i, text in parsed(msg(.directRcv, text, Double(i - texts.count - 2))) }, terminal: terminal)
            chatRows(teamChat, [parsed(signed), parsed(msg(.groupRcv(groupMember: alice), "thanks, or ltc1q2gy6f02nn6vvcxs0pnu29tpnpyz0qf66snwfdv", -1))], terminal: terminal)
        }
    }

    func spacingEdgeItems() -> [ChatItem] {
        let reported = quote(.groupRcv(groupMember: alice), "Welcome, carol!")
        return [
            msg(.groupRcv(groupMember: bob), "👍", -10, content: .unknown(type: "sticker", text: "👍")),
            msg(.groupSnd, "\nlinks to a scam site", -9, quote: reported, content: .report(text: "\nlinks to a scam site", reason: .spam)),
            msg(.groupSnd, "\nafter an empty line", -8, quote: reported),
            msg(.groupSnd, "  \nafter a line of spaces", -7, quote: reported)
        ]
    }

    func overviewDirect(terminal: Bool) -> ChatRows {
        chatRows(direct, [
            event(.directRcv, .rcvChatFeature(feature: .voice, enabled: FeatureEnabled(forUser: true, forContact: true), param: nil), -120),
            msg(.directRcv, "Hi! Did you see the **new release**?", -60),
            msg(.directSnd, "Yes, *great* changes 🎉", -58, reactions: [reaction(.thumbsup, 1)]),
            msg(.directRcv, "# Release notes\n- terminal layout\n- `code` blocks\n\n> quoted line", -50),
            msg(.directRcv, "### Gaps\n\none empty line above\n\n\ntwo empty lines above\n\n### After one empty line\n- list entry\n\n- after one empty line\n\n", -48),
            msg(.directSnd, "Thanks for the summary", -45, quote: quote(.directRcv, "Release notes")),
            msg(.directRcv, "", -40, content: .image(text: "", image: landscape), file: imageFile("photo.jpg")),
            msg(.directRcv, "", -35, content: .file(""), file: CIFile.getSample(fileId: id(), fileName: "report.pdf", fileSize: 245_760, filePath: nil, fileStatus: .rcvInvitation)),
            msg(.directSnd, "", -30, content: .voice(text: "", duration: 12), file: CIFile.getSample(fileId: id(), fileName: "voice.m4a", fileSize: 20_480, filePath: nil, fileStatus: .sndComplete))
        ], terminal: terminal)
    }

    func overviewGroup(terminal: Bool) -> ChatRows {
        chatRows(teamChat, [
            event(.groupRcv(groupMember: carol), .rcvGroupEvent(rcvGroupEvent: .memberConnected), -130),
            msg(.groupRcv(groupMember: alice), "Welcome, carol!", -120, reactions: [reaction(.heart, 2, mine: true)]),
            msg(.groupRcv(groupMember: carol), "Thanks! Glad to be here", -118),
            msg(.groupRcv(groupMember: bob), "", -100, content: .image(text: "", image: landscape), file: imageFile("view.jpg")),
            msg(.groupSnd, "nice view", -95, quote: quote(.groupRcv(groupMember: bob), "", image: landscape)),
            msg(.groupRcv(groupMember: alice), "Plan for today:\n1. review\n2. **release**", -90),
            msg(.groupRcv(groupMember: bob), "", -80, content: .voice(text: "", duration: 21), file: CIFile.getSample(fileId: id(), fileName: "voice.m4a", fileSize: 30_720, filePath: nil, fileStatus: .rcvInvitation)),
            msg(.groupRcv(groupMember: carol), "", -70, content: .file(""), file: CIFile.getSample(fileId: id(), fileName: "notes.txt", fileSize: 2_048, filePath: nil, fileStatus: .rcvInvitation))
        ], terminal: terminal)
    }

    func overviewChannel(terminal: Bool) -> ChatRows {
        chatRows(newsChat, [
            event(.channelRcv, .rcvGroupEvent(rcvGroupEvent: .groupUpdated(groupProfile: news.groupProfile)), -210),
            msg(.channelRcv, "**Version 7.1** is out", -200, reactions: [reaction(.thumbsup, 12), reaction(.heart, 5, mine: true)]),
            msg(.channelRcv, "## What's new\n- terminal layout\n- faster sync", -190),
            msg(.channelRcv, "Screenshot of the new layout", -180, content: .image(text: "Screenshot of the new layout", image: landscape), file: imageFile("screenshot.jpg"))
        ], terminal: terminal)
    }
}

final class PictureSandboxTests: XCTestCase {
    override func setUpWithError() throws {
        try XCTSkipUnless((ProcessInfo.processInfo.environment["SNAPSHOT_SIZE"] ?? "large") == "large")
    }

    func testStillAndDataUri() throws {
        let jpeg = try file("still.jpg", XCTUnwrap(picture(CGSize(width: 64, height: 32), .red).jpegData(compressionQuality: 0.9)))
        var info = chat_image_info()
        let image = try XCTUnwrap(open(jpeg.path, origin: 1, &info))
        XCTAssertEqual([info.status, info.width, info.height, info.frame_count, info.has_alpha], [0, 64, 32, 1, 0])
        var pixels = [UInt8](repeating: 0, count: 64 * 32 * 4)
        XCTAssertEqual(chat_image_next_frame(image, &pixels, 64 * 4, 32, 1), 0)
        XCTAssertEqual(pixels[3], 255)
        XCTAssertEqual(chat_image_next_frame(image, &pixels, 64 * 4, 32, 1), -1)
        chat_image_close(image)
        let png = try XCTUnwrap(picture(CGSize(width: 16, height: 8), .blue).pngData())
        var uriInfo = chat_image_info()
        let uriImage = try XCTUnwrap(open("data:image/png;base64," + png.base64EncodedString(), origin: 0, &uriInfo))
        XCTAssertEqual([uriInfo.status, uriInfo.width, uriInfo.height], [0, 16, 8])
        chat_image_close(uriImage)
    }

    func testAnimation() throws {
        let gif = try file("animated.gif", animatedGif())
        var info = chat_image_info()
        let image = try XCTUnwrap(open(gif.path, origin: 0, &info))
        XCTAssertEqual([info.status, info.width, info.height, info.frame_count], [4, 32, 32, 3])
        var pixels = [UInt8](repeating: 0, count: 32 * 32 * 4)
        XCTAssertEqual((1...4).map { _ in chat_image_next_frame(image, &pixels, 32 * 4, 32, 1) }, [500, 500, 500, 500])
        XCTAssertEqual(chat_image_next_frame(image, &pixels, 32 * 4, 31, 1), -1)
        chat_image_close(image)
    }

    func testRefusedAndFailed() throws {
        let broken = try file("broken.jpg", Data([0xFF, 0xD8, 0xFF, 0xD9]))
        var info = chat_image_info()
        XCTAssertNil(open(broken.path, origin: 1, &info))
        XCTAssertEqual(info.status, 2)
        XCTAssertNil(open(FileManager.default.temporaryDirectory.appendingPathComponent("missing.jpg").path, origin: 1, &info))
        XCTAssertEqual(info.status, 5)
    }

    func testPreviewOver64KiBRefusedAndThemePictureImported() throws {
        let jpeg = try XCTUnwrap(picture(CGSize(width: 64, height: 32), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)).jpegData(compressionQuality: 0.9))
        func uri(_ size: Int) -> String {
            "data:image/jpg;base64," + (jpeg + Data(count: size - jpeg.count)).base64EncodedString()
        }
        defer { clearRefusedPictures() }
        XCTAssertEqual(decodedPreview(uri(65536))?.size, CGSize(width: 64, height: 32))
        XCTAssertNil(decodedPreview(uri(65537)))
        XCTAssertEqual(mediaSize(nil, preview: uri(65537), in: PictureScope()), CGSize(width: 16, height: 9))
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let imported = try XCTUnwrap(ThemeWallpaper(image: uri(65537)).importFromString().imageFile)
        defer { removeWallpaperFile(fileName: imported) }
        XCTAssertEqual(try loadPickedImage(XCTUnwrap(getWallpaperFilePath(imported)).path)?.size, CGSize(width: 64, height: 32))
    }

    @MainActor
    func testMarkdownFileShowsItsPictureAndALinePastItsLimitAsText() async throws {
        let jpeg = try XCTUnwrap(picture(CGSize(width: 64, height: 32), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)).jpegData(compressionQuality: 0.9))
        let shown = try await shownMarkdownHTML("![a](data:image/jpg;base64,\(jpeg.base64EncodedString()))")
        XCTAssertTrue(try XCTUnwrap(shown).contains("<img src=\"data:image/jpeg;base64,"))
        let padded = "data:image/jpg;base64," + (jpeg + Data(count: 65536 - jpeg.count)).base64EncodedString()
        let overLine = try await shownMarkdownHTML("![a](\(padded))")
        XCTAssertNil(overLine)
    }

    func testPrepare() throws {
        let jpeg = try file("photo.jpg", XCTUnwrap(picture(CGSize(width: 640, height: 480), .green).jpegData(compressionQuality: 0.9)))
        let sent = prepared(jpeg.path, #"{"picked":true,"square":false,"picture":{"maxSize":261120,"format":"auto"},"previewMaxSize":14000}"#)
        XCTAssertTrue(sent.contains(#""prepared""#) && sent.contains(#""picture""#) && sent.contains("data:image/jpg;base64,"), sent)
        let preview = prepared(jpeg.path, #"{"picked":false,"square":true,"previewMaxSize":12500}"#)
        XCTAssertTrue(preview.contains(#""prepared""#) && !preview.contains(#""picture""#), preview)
        XCTAssertTrue(prepared(jpeg.path, #"{"picked":true,"square":false,"previewMaxSize":14000,"shareMemoryMB":17}"#).contains("tooLarge"))
        XCTAssertTrue(prepared(jpeg.path, #"{"picked":true}"#).contains("refused"))
    }

    func testConcurrentCalls() throws {
        let jpeg = try file("concurrent.jpg", XCTUnwrap(picture(CGSize(width: 1280, height: 720), .orange).jpegData(compressionQuality: 0.9)))
        let gif = try file("concurrent.gif", animatedGif())
        let results = UnsafeMutableBufferPointer<Int32>.allocate(capacity: 32)
        defer { results.deallocate() }
        DispatchQueue.concurrentPerform(iterations: 32) { i in
            var info = chat_image_info()
            guard let image = open(i % 2 == 0 ? jpeg.path : gif.path, origin: 0, &info, box: 320) else {
                results[i] = -2
                return
            }
            var pixels = [UInt8](repeating: 0, count: Int(info.width * info.height * 4))
            results[i] = chat_image_next_frame(image, &pixels, info.width * 4, info.height, 0)
            chat_image_close(image)
        }
        XCTAssertEqual(Array(results), (0..<32).map { $0 % 2 == 0 ? 0 : 500 })
    }

    func testDisplayFunnels() throws {
        let png = try XCTUnwrap(picture(CGSize(width: 24, height: 12), .blue).pngData())
        let uri = "data:image/png;base64," + png.base64EncodedString()
        let image = try XCTUnwrap(decodedPreview(uri))
        XCTAssertEqual(image.size, CGSize(width: 24, height: 12))
        XCTAssertEqual(decodedPreview(png.base64EncodedString())?.size, CGSize(width: 24, height: 12))
        let broken = "data:image/jpg;base64," + Data([0xFF, 0xD8, 0xFF, 0xD9]).base64EncodedString()
        XCTAssertNil(decodedPreview(broken))
        XCTAssertNil(decodedPreview(broken))
        clearRefusedPictures()
        let gifName = "funnel-\(UUID().uuidString).gif"
        try FileManager.default.createDirectory(at: getAppFilePath(gifName).deletingLastPathComponent(), withIntermediateDirectories: true)
        try animatedGif().write(to: getAppFilePath(gifName))
        defer { removeFile(gifName) }
        let gif = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: 9001, fileName: gifName, filePath: gifName)))
        XCTAssertEqual([gif.frameCount, Int(gif.image.size.width)], [3, 32])
        XCTAssertTrue(gif.animated)
        let jpegName = "funnel-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 40, height: 30), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(jpegName))
        defer { removeFile(jpegName) }
        let still = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: 9002, fileName: jpegName, filePath: jpegName)))
        XCTAssertEqual([still.frameCount, Int(still.image.size.width), Int(still.image.size.height)], [1, 40, 30])
        XCTAssertFalse(still.animated)
        XCTAssertNil(decodedPicture(CIFile.getSample(fileId: 9003, fileName: "missing.jpg", filePath: "missing-\(UUID().uuidString).jpg")))
    }

    func testFrameRowsAlignedTo64Bytes() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        format.opaque = true
        format.preferredRange = .standard
        let png = try XCTUnwrap(UIGraphicsImageRenderer(size: CGSize(width: 40, height: 30), format: format).image { ctx in
            UIColor.red.setFill()
            ctx.fill(CGRect(x: 0, y: 0, width: 40, height: 30))
            UIColor.blue.setFill()
            ctx.fill(CGRect(x: 39, y: 0, width: 1, height: 30))
        }.pngData())
        let name = "rows-\(UUID().uuidString).png"
        try png.write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let frame = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: 9004, fileName: name, filePath: name))?.image.cgImage)
        XCTAssertEqual(frame.bytesPerRow, 192)
        var pixel = [UInt8](repeating: 0, count: 4)
        pixel.withUnsafeMutableBytes { buffer in
            CGContext(data: buffer.baseAddress, width: 1, height: 1, bitsPerComponent: 8, bytesPerRow: 4, space: CGColorSpaceCreateDeviceRGB(), bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue)?
                .draw(frame, in: CGRect(x: -39, y: 0, width: 40, height: 30))
        }
        XCTAssertTrue(pixel[0] < 16 && pixel[1] < 16 && pixel[2] > 239, "\(pixel)")
    }

    @MainActor
    func testChatPictureAtItsBoxAndWholeAtItsOwnSize() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "box-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1744, height: 1308), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let portraitName = "box-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1308, height: 1744), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(portraitName))
        defer { removeFile(portraitName) }
        let file = CIFile.getSample(fileId: 9200, fileName: name, filePath: name)
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: file)
        let portraitItem = ChatItem.getSample(1, .directRcv, .now, "", file: CIFile.getSample(fileId: 9204, fileName: portraitName, filePath: portraitName))
        let landscapePreview = try previewUri(picture(CGSize(width: 40, height: 30), .green))
        let portraitPreview = try previewUri(picture(CGSize(width: 30, height: 40), .green))
        let landscape = CIImageView(chatItem: item, preview: landscapePreview, maxWidth: 310, showFullScreenImage: .constant(false))
        let portrait = CIImageView(chatItem: portraitItem, preview: portraitPreview, maxWidth: 310, showFullScreenImage: .constant(false))
        let small = CIImageView(chatItem: item, preview: landscapePreview, maxWidth: 44, smallView: true, showFullScreenImage: .constant(false))
        XCTAssertEqual(try openedBoxes(landscape, of: name), [[930, textureSide]])
        XCTAssertEqual(try openedBoxes(portrait, of: portraitName), [[698, textureSide]])
        XCTAssertEqual(try openedBoxes(small, of: name), [[176, 132]])
        let chat = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 930, height: CGFloat.infinity)))
        XCTAssertEqual(chat.image.size, CGSize(width: 930, height: 698))
        let full = try XCTUnwrap(decodedPicture(file))
        XCTAssertEqual(full.image.size, CGSize(width: 1744, height: 1308))
    }

    func testFullSizeRequestOpensAPanoramaAtItsOwnSize() async throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "panorama-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 8000, height: 2000), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let request = try XCTUnwrap(pictureRequest(CIFile.getSample(fileId: 9201, fileName: name, filePath: name)))
        let full = await loadPicture(request, in: PictureScope())
        XCTAssertEqual(full?.image.size, CGSize(width: 8000, height: 2000))
    }

    func testPreviewInTheBoxItIsShownInAndCachedPerBox() async throws {
        let preview = try previewUri(picture(CGSize(width: 404, height: 303), .brown))
        let square = previewCoverBox(36, preview, scale: 3, in: PictureScope())
        XCTAssertEqual(square, CGSize(width: 144, height: 108))
        let shown = try XCTUnwrap(previewRequest(preview, box: square))
        let whole = try XCTUnwrap(previewRequest(preview))
        XCTAssertNotEqual(shown, whole)
        let small = await loadPicture(shown, in: PictureScope())
        XCTAssertEqual(small?.image.size, CGSize(width: 144, height: 108))
        XCTAssertNil(cachedPicture(whole))
        let full = await loadPicture(whole, in: PictureScope())
        XCTAssertEqual(full?.image.size, CGSize(width: 404, height: 303))
    }

    @MainActor
    func testPictureTallerThanItsBoxSideIsDecodedAtItsBubblesWidth() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "tall-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1000, height: 10000), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9207, fileName: name, filePath: name)
        let preview = try previewUri(picture(CGSize(width: 10, height: 100), .green))
        let bubble = CIImageView(chatItem: ChatItem.getSample(1, .directRcv, .now, "", file: file), preview: preview, maxWidth: 310, showFullScreenImage: .constant(false))
        XCTAssertEqual(try openedBoxes(bubble, of: name), [[698, textureSide]])
        let frame = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 697.5, height: CGFloat.infinity)))
        XCTAssertEqual(frame.image.size.width, 698, accuracy: 1)
    }

    @MainActor
    func testShownPictureIsWithinTheDevicesMaxTextureSideAndSavedAtItsOwnSize() throws {
        print("Metal Apple3 family: \(textureSide == 16384)")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "taller-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 600, height: 12000), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9209, fileName: name, filePath: name)
        let preview = try previewUri(picture(CGSize(width: 5, height: 100), .green))
        let bubble = CIImageView(chatItem: ChatItem.getSample(1, .directRcv, .now, "", file: file), preview: preview, maxWidth: 310, showFullScreenImage: .constant(false))
        let shown = textureSide < 12000 ? CGSize(width: 410, height: 8192) : CGSize(width: 600, height: 12000)
        XCTAssertEqual(try openedBoxes(bubble, of: name), [[698, textureSide]])
        XCTAssertEqual(decodedPicture(file, box: CGSize(width: 697.5, height: CGFloat.infinity))?.image.size, shown)
        XCTAssertEqual(decodedPicture(file, box: CGSize(width: CGFloat.infinity, height: CGFloat.infinity))?.image.size, shown)
        XCTAssertEqual(decodedPicture(file)?.image.size, CGSize(width: 600, height: 12000))
    }

    @MainActor
    func testChatListSquareOfAPanoramaWithin4320PerSide() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "wide-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 8000, height: 80), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9203, fileName: name, filePath: name)
        let preview = try previewUri(picture(CGSize(width: 1000, height: 10), .green))
        let square = CIImageView(chatItem: ChatItem.getSample(1, .directRcv, .now, "", file: file), preview: preview, maxWidth: 44, smallView: true, showFullScreenImage: .constant(false))
        XCTAssertEqual(try openedBoxes(square, of: name), [[4320, 132]])
        let path = getAppFilePath(name).path
        var boxes: [[Int32]] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path { boxes.append([width, height]) }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        XCTAssertEqual(decodedPicture(file, box: CGSize(width: 13200, height: 132))?.image.size, CGSize(width: 4320, height: 43))
        XCTAssertEqual(decodedPicture(file)?.image.size, CGSize(width: 8000, height: 80))
        XCTAssertEqual(boxes, [[65535, 65535]])
    }

    @MainActor
    func testChatRowOpensItsPictureOnceForTheBubble() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "row-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1744, height: 1308), .green).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let item = ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, "", .rcvRead),
            content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .green)))),
            file: CIFile.getSample(fileId: 9400, fileName: name, filePath: name)
        )
        var boxes: [Int32] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, !String(cString: source).hasPrefix("data:"), width != 0 { boxes.append(width) }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let im = ItemsModel(secondaryIMFilter: nil)
        im.reversedChatItems = [item]
        let rows = ChatRows(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: im, mergedItems: MergedItems.create(im, []), terminal: false)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: rows.environmentObject(ChatModel.shared).environmentObject(snapshotTheme(false).toAppTheme()))
        window.frame = windowScene.screen.bounds
        window.isHidden = false
        settle()
        window.isHidden = true
        window.rootViewController = nil
        XCTAssertEqual(boxes.count, 1)
        XCTAssertLessThan(boxes.first ?? 4320, 4320)
    }

    @MainActor
    func testSaveWritesTheDecodedPictureToPhotos() async throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let jpeg = try XCTUnwrap(picture(CGSize(width: 5000, height: 1000), .green).jpegData(compressionQuality: 0.9))
        let name = "saved-\(UUID().uuidString).jpg"
        let file = CryptoFile(filePath: name, cryptoArgs: try writeCryptoFile(path: getAppFilePath(name).path, data: jpeg))
        defer { removeFile(name) }
        var received = CIFile.getSample(fileId: 9202, fileName: name, filePath: name)
        received.fileSource = file
        let add = addToPhotos
        defer { addToPhotos = add }
        var added: [CGSize] = []
        addToPhotos = { added.append($0.size) }
        await savePicture(received, file, in: PictureScope())
        XCTAssertEqual(added, [CGSize(width: 5000, height: 1000)])
    }

    @MainActor
    func testSaveSharesTheFileOfAnAnimationOrOfAPictureNotDecoded() async throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let add = addToPhotos
        defer { addToPhotos = add }
        var added = 0
        addToPhotos = { _ in added += 1 }
        for (i, data) in [try animatedGif(), Data([0xFF, 0xD8, 0xFF, 0xD9])].enumerated() {
            let name = "save-\(UUID().uuidString)"
            try data.write(to: getAppFilePath(name))
            defer { removeFile(name) }
            let source = CryptoFile(filePath: name, cryptoArgs: nil)
            var file = CIFile.getSample(fileId: Int64(9210 + i), fileName: name, filePath: name)
            file.fileSource = source
            _ = await waitUntil(5) { getTopViewController().map { !$0.isBeingPresented && !$0.isBeingDismissed && !($0 is UIActivityViewController) } ?? false }
            await savePicture(file, source, in: PictureScope())
            _ = await waitUntil(5) { (getTopViewController() as? UIActivityViewController).map { !$0.isBeingPresented } ?? false }
            let sheet = try XCTUnwrap(getTopViewController() as? UIActivityViewController)
            await withCheckedContinuation { cont in sheet.dismiss(animated: false) { cont.resume() } }
        }
        XCTAssertEqual(added, 0)
    }

    func testPreviewSizeWithoutKeepingItsFrame() throws {
        let size = CGSize(width: Int.random(in: 40...400), height: 42)
        let preview = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        var opens = 0
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opens += 1
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        XCTAssertEqual(mediaSize(nil, preview: preview, in: PictureScope()), size)
        XCTAssertEqual(mediaSize(nil, preview: preview, in: PictureScope()), size)
        XCTAssertEqual(opens, 1)
        XCTAssertEqual(decodedPreview(preview)?.size, size)
        XCTAssertEqual(opens, 2)
    }

    func testRefusedPreviewSizeReadAgainInAnotherScopeOrAfterTheForegroundAndAFailedOneAtOnce() throws {
        let size = CGSize(width: Int.random(in: 40...400), height: 43)
        let refused = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let failed = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        var statuses: [String: Int32] = [refused: 2, failed: 5]
        var opens: [String: Int] = [:]
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            let uri = source.map { String(cString: $0) } ?? ""
            opens[uri, default: 0] += 1
            if let status = statuses[uri] {
                info?.pointee.status = status
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let chat = PictureScope()
        let unknown = CGSize(width: 16, height: 9)
        XCTAssertEqual(mediaSize(nil, preview: refused, in: chat), unknown)
        XCTAssertEqual(mediaSize(nil, preview: refused, in: chat), unknown)
        XCTAssertEqual(opens[refused], 1)
        XCTAssertEqual(mediaSize(nil, preview: refused, in: PictureScope()), unknown)
        XCTAssertEqual(opens[refused], 2)
        XCTAssertEqual(mediaSize(nil, preview: failed, in: chat), unknown)
        XCTAssertEqual(mediaSize(nil, preview: failed, in: chat), unknown)
        XCTAssertEqual(opens[failed], 2)
        statuses = [:]
        clearRefusedPictures()
        XCTAssertEqual(mediaSize(nil, preview: refused, in: chat), size)
        XCTAssertEqual(opens[refused], 3)
    }

    @MainActor
    func testPreviewWhoseSizeIsNotReadIsLaidOutAt16To9UntilItIsDecoded() throws {
        func preview() throws -> String {
            try previewUri(picture(CGSize(width: 400, height: 300), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        }
        let decoded = try preview()
        let failed = try preview()
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            let uri = source.map { String(cString: $0) }
            if uri == failed || (uri == decoded && width == 0 && height == 0) {
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer {
            chatImageOpen = open
            clearRefusedPictures()
        }
        func bubble(_ uri: String) throws -> (firstHeight: CGFloat, settledHeight: CGFloat) {
            let rendered = try renderedOffTheMainThread(CIImageView(chatItem: ChatItem.getSample(1, .directRcv, .now, ""), preview: uri, maxWidth: 320, showFullScreenImage: .constant(false)))
            return (rendered.firstHeight, rendered.settledHeight)
        }
        let shown = try bubble(decoded)
        XCTAssertEqual(shown.settledHeight - shown.firstHeight, 240 - 180, accuracy: 1)
        let refused = try bubble(failed)
        XCTAssertEqual(refused.firstHeight, shown.firstHeight, accuracy: 1)
        XCTAssertEqual(refused.settledHeight, shown.firstHeight - 180, accuracy: 1)
    }

    @MainActor
    func testBubbleLaidOutFromMediaWithoutReadingThePreviewAndFromThePreviewWithoutMedia() throws {
        let items = try XCTUnwrap(try fixtureJSON("media/receive") as? [Any]).map { json -> ChatItem in
            let decoded: APIResult<ChatEvent> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(json)))
            let item: ChatItem? = switch decoded {
            case let .result(.newChatItems(_, chatItems)): chatItems.first?.chatItem
            case let .result(.rcvFileComplete(_, chatItem)): chatItem.chatItem
            default: nil
            }
            return try XCTUnwrap(item, "not an item: \(decoded.responseType)")
        }
        XCTAssertEqual(items.map { $0.media }, [CIMedia(width: 40, height: 30, sizeFrom: .preview), CIMedia(width: 40, height: 30, sizeFrom: .preview), CIMedia(width: 40, height: 30, sizeFrom: .preview), CIMedia(width: 720, height: 1280, sizeFrom: .file)])
        let (video, link, completed) = (items[1], items[2], items[3])
        var sizeReads = 0
        var decodes = false
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, picked, width, height, info in
            let preview = source.map { String(cString: $0).hasPrefix("data:") } ?? false
            if preview && width == 0 && height == 0 { sizeReads += 1 }
            if preview && (width != 0 || height != 0) && !decodes {
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, picked, width, height, info)
        }
        defer {
            chatImageOpen = open
            clearRefusedPictures()
        }
        func bubble(_ item: ChatItem) throws -> (firstHeight: CGFloat, settledHeight: CGFloat) {
            let rendered = try renderedOffTheMainThread(ChatItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: item, scrollToItem: { _ in }, maxWidth: 300))
            return (rendered.firstHeight, rendered.settledHeight)
        }
        let fromMedia = try bubble(completed)
        _ = try bubble(video)
        _ = try bubble(link)
        XCTAssertEqual(sizeReads, 0)
        var withoutMedia = completed
        withoutMedia.media = nil
        let fromPreview = try bubble(withoutMedia)
        XCTAssertEqual(sizeReads, 1)
        XCTAssertEqual(fromMedia.firstHeight - fromPreview.firstHeight, 400 - 225, accuracy: 1)
        decodes = true
        clearRefusedPictures()
        let decoded = try bubble(completed)
        XCTAssertEqual(decoded.firstHeight, fromMedia.firstHeight, accuracy: 1)
        XCTAssertEqual(decoded.settledHeight, decoded.firstHeight, accuracy: 1)
    }

    @MainActor
    func testChatListSquareOfAnItemWithASavedSizeReadsNoPreviewSize() throws {
        func preview() throws -> String {
            try previewUri(picture(CGSize(width: 40, height: 30), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        }
        let (image, video, link, older) = (try preview(), try preview(), try preview(), try preview())
        var sizeReads: [String] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, width == 0 && height == 0 { sizeReads.append(String(cString: source)) }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        func square(_ content: MsgContent, _ media: CIMedia?) throws {
            let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: content), media: media)
            _ = try renderedOffTheMainThread(ChatPreviewView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData), chatItems: [item]), progressByTimeout: .constant(false)))
        }
        try square(.image(text: "", image: image), CIMedia(width: 400, height: 300, sizeFrom: .file))
        try square(.video(text: "", image: video, duration: 10), CIMedia(width: 40, height: 30, sizeFrom: .preview))
        try square(.link(text: "", preview: LinkPreview(uri: "https://simplex.chat", title: "SimpleX", image: link)), CIMedia(width: 40, height: 30, sizeFrom: .preview))
        XCTAssertEqual(sizeReads, [])
        try square(.image(text: "", image: older), nil)
        XCTAssertEqual(sizeReads, [older])
    }

    func testMediaSizeFromTheFilesSavedSizeElseTheFilesFirstBytesElseThePreviewsSavedSizeElseThePreviewElse16To9() throws {
        let preview = try previewUri(picture(CGSize(width: 40, height: 31), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let savedFile = CIMedia(width: 50, height: 40, sizeFrom: .file)
        let savedPreview = CIMedia(width: 41, height: 29, sizeFrom: .preview)
        let loaded = CGSize(width: 30, height: 60)
        let scope = PictureScope()
        XCTAssertEqual(mediaSize(savedFile, loaded: loaded, preview: preview, in: scope), savedFile.size)
        XCTAssertEqual(mediaSize(savedPreview, loaded: loaded, preview: preview, in: scope), loaded)
        XCTAssertEqual(mediaSize(nil, loaded: loaded, preview: preview, in: scope), loaded)
        XCTAssertEqual(mediaSize(savedPreview, preview: preview, in: scope), savedPreview.size)
        XCTAssertEqual(mediaSize(nil, preview: preview, in: scope), CGSize(width: 40, height: 31))
        XCTAssertEqual(mediaSize(nil, preview: "data:image/jpg;base64," + Data(UUID().uuidString.utf8).base64EncodedString(), in: scope), CGSize(width: 16, height: 9))
        XCTAssertNil(mediaSize(nil, preview: nil, in: scope))
    }

    func testLoadedPictureSizeReadOnceFromTheFilesFirstBytesWhenItsSavedSizeIsNotTheFiles() async throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "media-\(UUID().uuidString).png"
        let refusedName = "media-\(UUID().uuidString).png"
        for fileName in [name, refusedName] {
            try XCTUnwrap(picture(CGSize(width: 30, height: 60), .green).pngData()).write(to: getAppFilePath(fileName))
        }
        defer {
            removeFile(name)
            removeFile(refusedName)
        }
        let path = getAppFilePath(name).path
        let refusedPath = getAppFilePath(refusedName).path
        let lock = NSLock()
        var reads: [String] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            let opened = source.map { String(cString: $0) } ?? ""
            if width == 0 && height == 0 {
                lock.lock()
                reads.append(opened)
                lock.unlock()
            }
            if opened == refusedPath {
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        func readCount(_ readPath: String) -> Int {
            lock.lock()
            defer { lock.unlock() }
            return reads.filter { $0 == readPath }.count
        }
        let file = CIFile.getSample(fileId: 9205, fileName: name, filePath: name)
        let refused = CIFile.getSample(fileId: 9206, fileName: refusedName, filePath: refusedName)
        let chat = PictureScope()
        let withSavedSize = await loadedPictureSize(CIMedia(width: 30, height: 60, sizeFrom: .file), file, in: chat)
        let notReceived = await loadedPictureSize(nil, CIFile.getSample(fileId: 9205, fileName: name, filePath: name, fileStatus: .rcvAccepted), in: chat)
        XCTAssertNil(withSavedSize)
        XCTAssertNil(notReceived)
        XCTAssertEqual(readCount(path), 0)
        let read = await loadedPictureSize(CIMedia(width: 41, height: 29, sizeFrom: .preview), file, in: chat)
        let readAgain = await loadedPictureSize(nil, file, in: PictureScope())
        XCTAssertEqual(read, CGSize(width: 30, height: 60))
        XCTAssertEqual(readAgain, read)
        XCTAssertEqual(readCount(path), 1)
        let refusedRead = await loadedPictureSize(nil, refused, in: chat)
        let refusedAgain = await loadedPictureSize(nil, refused, in: chat)
        XCTAssertNil(refusedRead)
        XCTAssertNil(refusedAgain)
        XCTAssertEqual(readCount(refusedPath), 1)
        let otherScope = await loadedPictureSize(nil, refused, in: PictureScope())
        XCTAssertNil(otherScope)
        XCTAssertEqual(readCount(refusedPath), 2)
        let missingName = "media-\(UUID().uuidString).png"
        let missing = await loadedPictureSize(nil, CIFile.getSample(fileId: 9207, fileName: missingName, filePath: missingName), in: chat)
        XCTAssertNil(missing)
        XCTAssertEqual(readCount(getAppFilePath(missingName).path), 0)
    }

    @MainActor
    func testBubbleTakesTheShapeInItsFilesFirstBytesOnceTheyAreReadUnlessItsFilesSizeIsSaved() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "shape-\(UUID().uuidString).png"
        let refusedName = "shape-\(UUID().uuidString).png"
        for fileName in [name, refusedName] {
            try XCTUnwrap(picture(CGSize(width: 30, height: 60), .blue).pngData()).write(to: getAppFilePath(fileName))
        }
        defer {
            removeFile(name)
            removeFile(refusedName)
        }
        let path = getAppFilePath(name).path
        let refusedPath = getAppFilePath(refusedName).path
        let preview = try previewUri(picture(CGSize(width: 40, height: 30), .green))
        let lock = NSLock()
        var reads: [String] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            let opened = source.map { String(cString: $0) } ?? ""
            if opened == path || opened == refusedPath {
                if width == 0 && height == 0 {
                    lock.lock()
                    reads.append(opened)
                    lock.unlock()
                }
                if width != 0 || height != 0 || opened == refusedPath {
                    info?.pointee.status = 2
                    return nil
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer {
            chatImageOpen = open
            clearRefusedPictures()
        }
        func bubble(_ media: CIMedia?, _ fileName: String) throws -> (firstHeight: CGFloat, settledHeight: CGFloat) {
            let item = ChatItem(
                chatDir: .directRcv,
                meta: CIMeta.getSample(1, .now, "", .rcvRead),
                content: .rcvMsgContent(msgContent: .image(text: "", image: preview)),
                file: CIFile.getSample(fileId: 9601, fileName: fileName, filePath: fileName),
                media: media
            )
            let rendered = try renderedOffTheMainThread(ChatItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: item, scrollToItem: { _ in }, maxWidth: 300))
            return (rendered.firstHeight, rendered.settledHeight)
        }
        let fromFile = try bubble(nil, name)
        XCTAssertEqual(fromFile.settledHeight - fromFile.firstHeight, 450 - 225, accuracy: 1)
        let fromSavedPreview = try bubble(CIMedia(width: 41, height: 29, sizeFrom: .preview), refusedName)
        XCTAssertEqual(fromSavedPreview.settledHeight, fromSavedPreview.firstHeight, accuracy: 1)
        XCTAssertEqual(fromFile.firstHeight - fromSavedPreview.firstHeight, 225 - 300 * 29 / 41, accuracy: 1)
        let fromSavedFile = try bubble(CIMedia(width: 50, height: 40, sizeFrom: .file), name)
        XCTAssertEqual(fromSavedFile.settledHeight, fromSavedFile.firstHeight, accuracy: 1)
        XCTAssertEqual(fromSavedFile.firstHeight - fromFile.firstHeight, 240 - 225, accuracy: 1)
        lock.lock()
        defer { lock.unlock() }
        XCTAssertEqual(reads, [path, refusedPath])
    }

    @MainActor
    func testChatListSquareOfAPictureReplacingTheLastOneTakesTheShapeOfItsPreviewThenOfItsFilesFirstBytes() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let firstName = "last-\(UUID().uuidString).png"
        let secondName = "last-\(UUID().uuidString).png"
        try XCTUnwrap(picture(CGSize(width: 300, height: 600), .green).pngData()).write(to: getAppFilePath(firstName))
        try XCTUnwrap(picture(CGSize(width: 300, height: 400), .blue).pngData()).write(to: getAppFilePath(secondName))
        defer {
            removeFile(firstName)
            removeFile(secondName)
        }
        let firstPath = getAppFilePath(firstName).path
        let secondPath = getAppFilePath(secondName).path
        func item(_ id: Int64, _ name: String) throws -> ChatItem {
            ChatItem(
                chatDir: .directRcv,
                meta: CIMeta.getSample(id, .now, "", .rcvRead),
                content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1))))),
                file: CIFile.getSample(fileId: 9601 + id, fileName: name, filePath: name)
            )
        }
        let release = DispatchSemaphore(value: 0)
        let lock = NSLock()
        var boxes: [String: [[Int32]]] = [:]
        func opened(_ path: String) -> [[Int32]] {
            lock.lock()
            defer { lock.unlock() }
            return boxes[path] ?? []
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source {
                let path = String(cString: source)
                if width != 0 || height != 0 {
                    lock.lock()
                    boxes[path, default: []].append([width, height])
                    lock.unlock()
                } else if path == secondPath {
                    release.wait()
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let chat = Chat(chatInfo: .direct(contact: Contact.sampleData), chatItems: [try item(1, firstName)])
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: ChatPreviewView(chat: chat, progressByTimeout: .constant(false)).environment(\.displayScale, 3).environment(\.dynamicTypeSize, .large).environmentObject(ChatModel.shared).environmentObject(snapshotTheme(false).toAppTheme()))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened(firstPath).contains([114, 228]) && !pictureDecodesPending }, "\(opened(firstPath))")
        chat.chatItems = [try item(2, secondName)]
        XCTAssertTrue(runLoopUntil(5) { !opened(secondPath).isEmpty }, "\(opened(secondPath))")
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        XCTAssertEqual(opened(secondPath), [[152, 114]])
        release.signal()
        XCTAssertTrue(runLoopUntil(5) { opened(secondPath) == [[152, 114], [114, 152]] }, "\(opened(secondPath))")
    }

    func testPreviewHeaderReadsSucceedAndPrintTheirFootprint() throws {
        let jpeg = try XCTUnwrap(stride(from: 320, through: 40, by: -8).lazy.compactMap { side in
            self.noise(CGSize(width: side, height: side * 3 / 4)).jpegData(compressionQuality: 0.8).flatMap { $0.count <= 11_000 ? $0 : nil }
        }.first)
        XCTAssertGreaterThan(jpeg.count, 9_000)
        let preview = "data:image/jpg;base64," + jpeg.base64EncodedString()
        let statuses = UnsafeMutableBufferPointer<Int32>.allocate(capacity: 26)
        defer { statuses.deallocate() }
        func read(_ i: Int) {
            var info = chat_image_info()
            statuses[i] = open(preview, origin: 2, &info, box: 0) == nil ? info.status : -1
        }
        func footprint() -> Int64 {
            var info = task_vm_info_data_t()
            var count = mach_msg_type_number_t(MemoryLayout<task_vm_info_data_t>.size / MemoryLayout<integer_t>.size)
            let status = withUnsafeMutablePointer(to: &info) {
                $0.withMemoryRebound(to: integer_t.self, capacity: Int(count)) {
                    task_info(mach_task_self_, task_flavor_t(TASK_VM_INFO), $0, &count)
                }
            }
            return status == KERN_SUCCESS ? Int64(info.phys_footprint) : -1
        }
        final class Peak {
            let lock = NSLock()
            var sampling = true
            var bytes: Int64 = 0
        }
        func measured(_ reads: () -> Void) -> (peak: Int64, after: Int64) {
            let peak = Peak()
            let stopped = DispatchSemaphore(value: 0)
            let sampler = Thread {
                var sampling = true
                while sampling {
                    let current = footprint()
                    peak.lock.lock()
                    peak.bytes = max(peak.bytes, current)
                    sampling = peak.sampling
                    peak.lock.unlock()
                }
                stopped.signal()
            }
            sampler.qualityOfService = .userInteractive
            sampler.start()
            reads()
            peak.lock.lock()
            peak.sampling = false
            peak.lock.unlock()
            stopped.wait()
            return (peak.bytes, footprint())
        }
        let before = footprint()
        let first = measured { read(0) }
        let oneAtATime = measured { (1...20).forEach(read) }
        let fiveAtOnce = measured { DispatchQueue.concurrentPerform(iterations: 5) { read(21 + $0) } }
        XCTAssertEqual(Array(statuses), Array(repeating: 0, count: 26))
        func kib(_ bytes: Int64) -> Int64 { (bytes - before) / 1024 }
        print("preview header reads of a \(jpeg.count)-byte JPEG, footprint in KiB above \(before / 1024) KiB: first read peak \(kib(first.peak)), after \(kib(first.after)); 20 reads one at a time peak \(kib(oneAtATime.peak)), after \(kib(oneAtATime.after)); 5 at once peak \(kib(fiveAtOnce.peak)), after \(kib(fiveAtOnce.after))")
    }

    @MainActor
    func testBubbleShowsItsCachedPreviewThenItsPicture() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "bubble-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 400, height: 300), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let k = Int.random(in: 101...200)
        let preview = try previewUri(picture(CGSize(width: 4 * k, height: 3 * k), .green))
        XCTAssertNotNil(decodedPreview(preview))
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: CIFile.getSample(fileId: 9500, fileName: name, filePath: name))
        let rendered = try renderedOffTheMainThread(CIImageView(chatItem: item, preview: preview, maxWidth: 300, showFullScreenImage: .constant(false))) {
            pixels($0, of: (255, 0, 0)) > 10_000
        }
        XCTAssertEqual(rendered.decodesOnMainThread, [])
        XCTAssertGreaterThan(pixels(rendered.first, of: (0, 255, 0)), 10_000)
        XCTAssertEqual(pixels(rendered.first, of: (255, 0, 0)), 0)
        XCTAssertGreaterThan(pixels(rendered.settled, of: (255, 0, 0)), 10_000)
    }

    @MainActor
    func testDisplayFunnelsDecodeOffTheMainThread() throws {
        func uri(_ color: UIColor) throws -> String {
            try previewUri(picture(CGSize(width: 60 + Int.random(in: 0...40), height: 60), color))
        }
        let (avatar, link, compose, quote) = try (uri(.magenta), uri(.cyan), uri(.yellow), uri(.blue))
        let quoted = ChatItem.getSample(2, .directRcv, .now, "reply", quotedItem: CIQuote.getSample(1, .now, "", chatDir: .directSnd, image: quote))
        let colors: [(UInt8, UInt8, UInt8)] = [(255, 0, 255), (0, 255, 255), (255, 255, 0), (0, 0, 255)]
        let rendered = try renderedOffTheMainThread(VStack(spacing: 0) {
            ProfileImage(imageStr: avatar, size: 100)
            CILinkView(linkPreview: LinkPreview(uri: "https://simplex.chat", title: "SimpleX", image: link), maxWidth: 300)
            ComposeImageView(images: [compose], cancelImage: {}, cancelEnabled: false)
            FramedItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: quoted, scrollToItem: { _ in }, scrollToItemId: .constant(nil), maxWidth: 300, allowMenu: .constant(false))
        }) { image in
            colors.allSatisfy { pixels(image, of: $0) > 500 }
        }
        XCTAssertEqual(rendered.decodesOnMainThread, [])
        XCTAssertEqual(colors.map { pixels(rendered.first, of: $0) > 0 }, [false, false, false, false])
        XCTAssertEqual(colors.map { pixels(rendered.settled, of: $0) > 500 }, [true, true, true, true])
        let video = ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(3, .now, "", .rcvRead),
            content: .rcvMsgContent(msgContent: .video(text: "", image: try uri(.green), duration: 5)),
            file: CIFile.getSample(fileId: 9502, fileName: "video.mp4", filePath: nil, fileStatus: .rcvInvitation)
        )
        let videoRow = try renderedOffTheMainThread(ChatItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: video, scrollToItem: { _ in }, maxWidth: 300)) {
            pixels($0, of: (0, 255, 0)) > 10_000
        }
        XCTAssertEqual(videoRow.decodesOnMainThread, [])
        XCTAssertEqual(videoRow.firstHeight, videoRow.settledHeight)
        XCTAssertEqual(pixels(videoRow.first, of: (0, 255, 0)), 0)
        XCTAssertGreaterThan(pixels(videoRow.settled, of: (0, 255, 0)), 10_000)
    }

    @MainActor
    func testFailedPreviewLeftOutOfQuoteAndCompose() throws {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        func quoted(_ image: String?) -> some View {
            let item = ChatItem.getSample(2, .directRcv, previewDate, "reply", quotedItem: CIQuote.getSample(1, previewDate, "quoted", chatDir: .directSnd, image: image))
            return FramedItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: item, scrollToItem: { _ in }, scrollToItemId: .constant(nil), maxWidth: 300, allowMenu: .constant(false))
        }
        let failedQuote = try renderedOffTheMainThread(quoted(broken))
        let textQuote = try renderedOffTheMainThread(quoted(nil))
        XCTAssertEqual(failedQuote.settledHeight, textQuote.settledHeight)
        XCTAssertEqual(failedQuote.settled.pngData(), textQuote.settled.pngData())
        let yellow = try previewUri(picture(CGSize(width: 60, height: 60), .yellow))
        func composed(_ images: [String]) throws -> UIImage {
            try renderedOffTheMainThread(ComposeImageView(images: images, cancelImage: {}, cancelEnabled: false)) {
                pixels($0, of: (255, 255, 0)) > 500
            }.settled
        }
        XCTAssertEqual(try composed([broken, yellow]).pngData(), try composed([yellow]).pngData())
    }

    @MainActor
    func testFailedPreviewLeftOutOfLinkPreviewAndBubble() throws {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        let frameHeight = 300 * heightRatio(CGSize(width: 16, height: 9))
        let link = try renderedOffTheMainThread(CILinkView(linkPreview: LinkPreview(uri: "https://simplex.chat", title: "SimpleX", image: broken), maxWidth: 300))
        XCTAssertLessThanOrEqual(link.settledHeight, link.firstHeight - frameHeight + 1)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: broken)), file: nil)
        let bubble = try renderedOffTheMainThread(CIImageView(chatItem: item, preview: broken, maxWidth: 300, showFullScreenImage: .constant(false)))
        XCTAssertLessThanOrEqual(bubble.settledHeight, bubble.firstHeight - frameHeight + 1)
    }

    @MainActor
    func testFullScreenDecodesOffTheMainThread() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "full-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1600, height: 1200), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9501, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .red)))), file: file)
        let bubble = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 300, height: 300)))
        var boxes: [Int32] = []
        let lock = NSLock()
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, !String(cString: source).hasPrefix("data:") {
                lock.lock()
                boxes.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let rendered = try renderedOffTheMainThread(FullScreenMediaView(chatItem: item, image: bubble, showView: .constant(true)))
        XCTAssertEqual(rendered.decodesOnMainThread, [])
        let scale = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first).screen.scale
        lock.lock()
        defer { lock.unlock() }
        XCTAssertEqual(boxes, [0, Int32((390 * scale).rounded(.up))])
    }

    @MainActor
    func testFullScreenDecodesTheWholePictureOnceZoomedPastTheScreensResolution() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "zoom-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3000, height: 2000), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9502, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 20), .red)))), file: file)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, !String(cString: source).hasPrefix("data:"), width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: nil, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] && !pictureDecodesPending })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        let scroll = try XCTUnwrap(scrollView(window))
        scroll.setZoomScale(4, animated: false)
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth, textureSide] })
    }

    @MainActor
    func testFullScreenRetriesAFailedWholeDecodeOnlyAfterZoomingBelowTheFrame() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "zoom-failed-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3000, height: 2000), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9520, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 20), .red)))), file: file)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        let path = getAppFilePath(name).path
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path, width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
                if width == textureSide {
                    info?.pointee.status = 5
                    return nil
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: nil, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] && !pictureDecodesPending })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        let scroll = try XCTUnwrap(scrollView(window))
        for zoom in [4, 4.5, 5] as [CGFloat] {
            scroll.setZoomScale(zoom, animated: false)
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        }
        XCTAssertEqual(opened(), [screenWidth, textureSide])
        scroll.setZoomScale(1, animated: false)
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        scroll.setZoomScale(4, animated: false)
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth, textureSide, textureSide] }, "\(opened())")
    }

    @MainActor
    func testFullScreenZoomedBeforeItsScreenSizeFrameDecodesTheWholePictureOnceTheFrameShows() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "zoom-early-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3000, height: 2000), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9504, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 20), .red)))), file: file)
        let row = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 300, height: 300)))
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, !String(cString: source).hasPrefix("data:"), width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
                if width == screenWidth { release.wait() }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: row, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] })
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        let scroll = try XCTUnwrap(scrollView(window))
        scroll.setZoomScale(4, animated: false)
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        XCTAssertEqual(opened(), [screenWidth])
        release.signal()
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth, textureSide] })
    }

    @MainActor
    func testFullScreenOfAPlayedAnimationDecodesNoScreenSizeFrame() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "full-gif-\(UUID().uuidString).gif"
        try animatedGif().write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9506, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 30), .red)))), file: file)
        let row = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 300, height: 300)))
        XCTAssertTrue(row.animated)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, !String(cString: source).hasPrefix("data:"), width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: row, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(1.5))
        XCTAssertFalse(opened().contains(screenWidth), "\(opened())")
    }

    @MainActor
    func testFullScreenKeepsTheRefusalOfItsAnimationInItsOwnScope() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "full-refused-gif-\(UUID().uuidString).gif"
        try animatedGif().write(to: getAppFilePath(name))
        defer { removeFile(name) }
        defer { clearRefusedPictures() }
        let file = CIFile.getSample(fileId: 9539, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 30), .red)))), file: file)
        let row = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 300, height: 300)))
        XCTAssertTrue(row.animated)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let path = getAppFilePath(name).path
        var opens = 0
        let lock = NSLock()
        func opened() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            guard let source, String(cString: source) == path, width != 0 else { return open(source, key, nonce, origin, width, height, info) }
            lock.lock()
            opens += 1
            lock.unlock()
            info?.pointee.status = 2
            return nil
        }
        defer { chatImageOpen = open }
        let scope = PictureScope()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: row, showView: .constant(true)).environment(\.pictureScope, scope).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(10) { opened() == 1 })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertNil(openAnimation(row.source, in: scope))
        XCTAssertEqual(opened(), 1)
        XCTAssertNil(openAnimation(row.source, in: appPictureScope))
        XCTAssertEqual(opened(), 2)
    }

    @MainActor
    func testFullScreenShowingAnAnimatedPreviewDecodesItsStillPicture() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "still-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3000, height: 2000), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let preview = "data:image/gif;base64," + (try animatedGif()).base64EncodedString()
        let file = CIFile.getSample(fileId: 9507, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: preview)), file: file)
        let shown = try XCTUnwrap(awaitedPicture(previewRequest(preview)))
        XCTAssertTrue(shown.animated)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        var boxes: [Int32] = []
        var previewOpens = 0
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        func previewOpened() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return previewOpens
        }
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, width != 0 {
                let uri = String(cString: source)
                lock.lock()
                if uri == preview {
                    previewOpens += 1
                } else if !uri.hasPrefix("data:") {
                    boxes.append(width)
                }
                lock.unlock()
                if width == screenWidth { release.wait() }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: shown, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] }, "\(opened())")
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertEqual(previewOpened(), 0)
        release.signal()
        settlePictures()
        XCTAssertEqual(previewOpened(), 0)
    }

    @MainActor
    func testFullScreenDecodesForANewScreenItsFrameDoesNotCover() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "rotated-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3000, height: 1000), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9529, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 30, height: 10), .red)))), file: file)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let scale = windowScene.screen.scale
        let portrait = Int32((390 * scale).rounded(.up))
        let landscape = Int32((700 * scale).rounded(.up))
        let path = getAppFilePath(name).path
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path, width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: nil, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [portrait] && !pictureDecodesPending }, "\(opened())")
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        window.frame = CGRect(x: 0, y: 0, width: 700, height: 390)
        XCTAssertTrue(runLoopUntil(5) { opened() == [portrait, landscape] && !pictureDecodesPending }, "\(opened())")
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        window.frame = CGRect(x: 0, y: 0, width: 380, height: 700)
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        XCTAssertEqual(opened(), [portrait, landscape])
    }

    @MainActor
    func testFullScreenOfAFileTheSandboxRefusesMovesOnOrCloses() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "refused-\(UUID().uuidString).jpg"
        try (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        defer { clearRefusedPictures() }
        let goodName = "after-refused-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1600, height: 1200), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(goodName))
        defer { removeFile(goodName) }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let scale = windowScene.screen.scale
        let screenWidth = Int32((390 * scale).rounded(.up))
        let goodPath = getAppFilePath(goodName).path
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let refused = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .green)))), file: CIFile.getSample(fileId: 9528, fileName: name, filePath: name))
        let newer = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(3, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .blue)))), file: CIFile.getSample(fileId: 9530, fileName: goodName, filePath: goodName))
        var widths: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return widths
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == goodPath, width != 0 {
                lock.lock()
                widths.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let items = ItemsModel.shared.reversedChatItems
        defer { ItemsModel.shared.reversedChatItems = items }
        for remaining in [[], [newer]] {
            ItemsModel.shared.reversedChatItems = remaining + [refused, shown]
            var target: (ChatItem, LoadedPicture?, URL?)?
            let swiped = expectation(description: "swiped")
            Task {
                target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: CGSize(width: 390 * scale, height: 700 * scale))
                swiped.fulfill()
            }
            wait(for: [swiped], timeout: 5)
            let (item, image, _) = try XCTUnwrap(target)
            XCTAssertEqual(item.id, refused.id)
            var visible = true
            let window = UIWindow(windowScene: windowScene)
            window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: image, showView: Binding(get: { visible }, set: { visible = $0 })).environmentObject(ChatModel.shared))
            window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
            window.isHidden = false
            defer {
                window.isHidden = true
                window.rootViewController = nil
            }
            if remaining.isEmpty {
                XCTAssertTrue(runLoopUntil(5) { !visible })
            } else {
                XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] }, "\(opened())")
                settlePictures()
                XCTAssertTrue(visible)
            }
        }
    }

    @MainActor
    func testFullScreenMovesOnFromARefusedFileToAnUnzoomedItem() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "refused-zoomed-\(UUID().uuidString).jpg"
        try (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        defer { clearRefusedPictures() }
        let goodName = "after-zoomed-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1600, height: 1200), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(goodName))
        defer { removeFile(goodName) }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        let refusedPath = getAppFilePath(name).path
        let goodPath = getAppFilePath(goodName).path
        let uri = try previewUri(picture(CGSize(width: 40, height: 30), .green))
        let preview = try XCTUnwrap(awaitedPicture(previewRequest(uri)))
        let refused = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: uri)), file: CIFile.getSample(fileId: 9534, fileName: name, filePath: name))
        let newer = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(3, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .blue)))), file: CIFile.getSample(fileId: 9535, fileName: goodName, filePath: goodName))
        let items = ItemsModel.shared.reversedChatItems
        ItemsModel.shared.reversedChatItems = [newer, refused]
        defer { ItemsModel.shared.reversedChatItems = items }
        let release = DispatchSemaphore(value: 0)
        var holding = false
        var widths: [Int32] = []
        let lock = NSLock()
        func state() -> (holding: Bool, widths: [Int32]) {
            lock.lock()
            defer { lock.unlock() }
            return (holding, widths)
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, width != 0 {
                let path = String(cString: source)
                if path == refusedPath {
                    lock.lock()
                    holding = true
                    lock.unlock()
                    release.wait()
                } else if path == goodPath {
                    lock.lock()
                    widths.append(width)
                    lock.unlock()
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        var visible = true
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: refused, image: preview, showView: Binding(get: { visible }, set: { visible = $0 })).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { state().holding })
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        try XCTUnwrap(scrollView(window)).setZoomScale(4, animated: false)
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        release.signal()
        XCTAssertTrue(runLoopUntil(5) { state().widths == [screenWidth] && !pictureDecodesPending }, "\(state().widths)")
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        XCTAssertEqual(state().widths, [screenWidth])
        XCTAssertEqual(scrollView(window)?.zoomScale, 1)
        XCTAssertTrue(visible)
    }

    @MainActor
    func testFullScreenKeepsAnItemWhoseQueuedDecodeARotationCancels() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let names = (0..<3).map { "queued-\($0)-\(UUID().uuidString).jpg" }
        for (i, size) in [CGSize(width: 1600, height: 1200), CGSize(width: 1600, height: 1200), CGSize(width: 3000, height: 1000)].enumerated() {
            try XCTUnwrap(picture(size, .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(names[i]))
        }
        defer { names.forEach(removeFile) }
        let files = names.enumerated().map { CIFile.getSample(fileId: Int64(9531 + $0.offset), fileName: $0.element, filePath: $0.element) }
        let uri = try previewUri(picture(CGSize(width: 30, height: 10), .green))
        let preview = try XCTUnwrap(awaitedPicture(previewRequest(uri)))
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: uri)), file: files[2])
        let items = ItemsModel.shared.reversedChatItems
        ItemsModel.shared.reversedChatItems = [item]
        defer { ItemsModel.shared.reversedChatItems = items }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let rotatedWidth = Int32((380 * windowScene.screen.scale).rounded(.up))
        let held = names[0...1].map { getAppFilePath($0).path }
        let shownPath = getAppFilePath(names[2]).path
        let hold = DispatchSemaphore(value: 0)
        var holding = 0
        var widths: [Int32] = []
        let lock = NSLock()
        func state() -> (holding: Int, widths: [Int32]) {
            lock.lock()
            defer { lock.unlock() }
            return (holding, widths)
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, width != 0 {
                let path = String(cString: source)
                if held.contains(path) {
                    lock.lock()
                    holding += 1
                    lock.unlock()
                    hold.wait()
                } else if path == shownPath {
                    lock.lock()
                    widths.append(width)
                    lock.unlock()
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer {
            hold.signal()
            hold.signal()
        }
        for file in files[0...1] {
            let request = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 300, height: 300)))
            Task.detached { _ = await loadPicture(request, in: appPictureScope) }
        }
        XCTAssertTrue(runLoopUntil(5) { state().holding == 2 })
        var visible = true
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: preview, showView: Binding(get: { visible }, set: { visible = $0 })).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertEqual(state().widths, [])
        window.frame = CGRect(x: 0, y: 0, width: 380, height: 700)
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        hold.signal()
        hold.signal()
        XCTAssertTrue(runLoopUntil(5) { state().widths == [rotatedWidth] && !pictureDecodesPending }, "\(state().widths)")
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertTrue(visible)
    }

    @MainActor
    func testGallerySwipeToAPreviewDecodesTheFile() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let scale = windowScene.screen.scale
        let screenWidth = Int32((390 * scale).rounded(.up))
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let still = try XCTUnwrap(picture(CGSize(width: 40, height: 30), .red).jpegData(compressionQuality: 0.9))
        let wide = try XCTUnwrap(picture(CGSize(width: 3200, height: 800), .red).jpegData(compressionQuality: 0.9))
        let wideSize = CGSize(width: 1600, height: 400)
        let cases: [(Data, String, CGSize, Bool)] = [
            (still, try previewUri(picture(CGSize(width: 40, height: 30), .green)), CGSize(width: 40, height: 30), false),
            (try animatedGif(), try previewUri(picture(CGSize(width: 32, height: 32), .green)), CGSize(width: 32, height: 32), true),
            (wide, "data:image/png;base64," + (try grayPng(width: 1600, height: 400)).base64EncodedString(), wideSize, false),
            (wide, "data:image/gif;base64," + (try animatedGif(size: wideSize)).base64EncodedString(), wideSize, false)
        ]
        for (i, (data, uri, size, animatedFile)) in cases.enumerated() {
            let name = "swiped-\(UUID().uuidString)"
            try data.write(to: getAppFilePath(name))
            defer { removeFile(name) }
            let file = CIFile.getSample(fileId: Int64(9510 + i), fileName: name, filePath: name)
            let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: uri)), file: file)
            let items = ItemsModel.shared.reversedChatItems
            ItemsModel.shared.reversedChatItems = [next, shown]
            defer { ItemsModel.shared.reversedChatItems = items }
            var target: (ChatItem, LoadedPicture?, URL?)?
            let swiped = expectation(description: "swiped")
            Task {
                target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: CGSize(width: 390 * scale, height: 700 * scale))
                swiped.fulfill()
            }
            wait(for: [swiped], timeout: 5)
            let (item, image, _) = try XCTUnwrap(target)
            let preview = try XCTUnwrap(image)
            XCTAssertEqual(preview.image.size, size)
            guard case .dataUri = preview.source else {
                XCTFail("not the preview: \(preview.source)")
                continue
            }
            let path = getAppFilePath(name).path
            var boxes: [[Int32]] = []
            let lock = NSLock()
            func opened() -> [[Int32]] {
                lock.lock()
                defer { lock.unlock() }
                return boxes
            }
            let open = chatImageOpen
            chatImageOpen = { source, key, nonce, origin, width, height, info in
                if let source, String(cString: source) == path, width != 0 {
                    lock.lock()
                    boxes.append([width, height])
                    lock.unlock()
                }
                return open(source, key, nonce, origin, width, height, info)
            }
            defer { chatImageOpen = open }
            let window = UIWindow(windowScene: windowScene)
            window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: preview, showView: .constant(true)).environmentObject(ChatModel.shared))
            window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
            window.isHidden = false
            defer {
                window.isHidden = true
                window.rootViewController = nil
            }
            XCTAssertTrue(runLoopUntil(5) { opened().first?.first == screenWidth }, "\(opened())")
            settlePictures()
            let box = try XCTUnwrap(opened().first)
            let frame = pictureRequest(file, box: CGSize(width: CGFloat(box[0]), height: CGFloat(box[1]))).flatMap(cachedPicture)
            XCTAssertEqual(frame?.animated, animatedFile)
        }
    }

    @MainActor
    func testFullScreenZoomedOverAPreviewDecodesTheWholePictureOnlyAfterTheFilesFrame() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "zoom-preview-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 3200, height: 800), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let uri = "data:image/png;base64," + (try grayPng(width: 1600, height: 400)).base64EncodedString()
        let file = CIFile.getSample(fileId: 9525, fileName: name, filePath: name)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: uri)), file: file)
        let preview = try XCTUnwrap(awaitedPicture(previewRequest(uri)))
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        let path = getAppFilePath(name).path
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path, width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
                if width == screenWidth { release.wait() }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: preview, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] }, "\(opened())")
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        try XCTUnwrap(scrollView(window)).setZoomScale(4, animated: false)
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertEqual(opened(), [screenWidth])
        release.signal()
        XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth, textureSide] }, "\(opened())")
    }

    @MainActor
    func testFullScreenFrameDecodedForTheWholeBoxIsNotDecodedAgain() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let data = try XCTUnwrap(picture(CGSize(width: Int(textureSide) + 800, height: 300), .red).jpegData(compressionQuality: 0.9))
        let decodedName = "panorama-a-\(UUID().uuidString).jpg"
        let shownName = "panorama-b-\(UUID().uuidString).jpg"
        try data.write(to: getAppFilePath(decodedName))
        try data.write(to: getAppFilePath(shownName))
        defer {
            removeFile(decodedName)
            removeFile(shownName)
        }
        let decoded = CIFile.getSample(fileId: 9526, fileName: decodedName, filePath: decodedName)
        let whole = try XCTUnwrap(decodedPicture(decoded, box: CGSize(width: CGFloat.infinity, height: CGFloat.infinity)))
        XCTAssertEqual(whole.image.size.width, CGFloat(textureSide))
        let file = CIFile.getSample(fileId: 9527, fileName: shownName, filePath: shownName)
        let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 90, height: 3), .red)))), file: file)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let path = getAppFilePath(shownName).path
        var boxes: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return boxes
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path, width != 0 {
                lock.lock()
                boxes.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: whole, showView: .constant(true)).environmentObject(ChatModel.shared))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        try XCTUnwrap(scrollView(window)).setZoomScale(20, animated: false)
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        XCTAssertEqual(opened(), [])
    }

    @MainActor
    func testFullScreenOfAPictureWholeInItsBubbleDecodesItNoMore() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        func scrollView(_ view: UIView) -> UIScrollView? {
            view as? UIScrollView ?? view.subviews.lazy.compactMap(scrollView).first
        }
        let cases: [(Int64, CGSize, Bool)] = [(9508, CGSize(width: 800, height: 600), false), (9521, CGSize(width: 800, height: 600), true), (9522, CGSize(width: 600, height: 3000), false), (9523, CGSize(width: 600, height: 3000), true)]
        for (fileId, size, withMedia) in cases {
            let name = "whole-\(UUID().uuidString).jpg"
            try XCTUnwrap(picture(size, .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
            defer { removeFile(name) }
            let file = CIFile.getSample(fileId: fileId, fileName: name, filePath: name)
            let row = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 930, height: CGFloat.infinity)))
            XCTAssertEqual(row.image.size, size)
            let path = getAppFilePath(name).path
            let media = withMedia ? CIMedia(width: Int(size.width), height: Int(size.height), sizeFrom: .file) : nil
            let item = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(1, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .red)))), file: file, media: media)
            var boxes: [[Int32]] = []
            let lock = NSLock()
            func opened() -> [[Int32]] {
                lock.lock()
                defer { lock.unlock() }
                return boxes
            }
            let open = chatImageOpen
            chatImageOpen = { source, key, nonce, origin, width, height, info in
                if let source, String(cString: source) == path {
                    lock.lock()
                    boxes.append([width, height])
                    lock.unlock()
                }
                return open(source, key, nonce, origin, width, height, info)
            }
            defer { chatImageOpen = open }
            let window = UIWindow(windowScene: windowScene)
            window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: row, showView: .constant(true)).environmentObject(ChatModel.shared))
            window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
            window.isHidden = false
            defer {
                window.isHidden = true
                window.rootViewController = nil
            }
            RunLoop.main.run(until: Date.now.addingTimeInterval(1))
            try XCTUnwrap(scrollView(window)).setZoomScale(4, animated: false)
            RunLoop.main.run(until: Date.now.addingTimeInterval(1))
            XCTAssertEqual(opened(), media == nil ? [[0, 0]] : [], "\(size)")
        }
    }

    @MainActor
    func testGallerySwipeShowsTheCachedWholePictureBeforeItsScreenSizeFrame() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "swipe-whole-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1600, height: 1200), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let screen = CGSize(width: 390, height: 700)
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let file = CIFile.getSample(fileId: 9505, fileName: name, filePath: name)
        let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: try previewUri(picture(CGSize(width: 40, height: 30), .green)))), file: file)
        XCTAssertLessThan(try XCTUnwrap(decodedPicture(file, box: screen)).image.size.width, 1600)
        XCTAssertEqual(decodedPicture(file, box: CGSize(width: CGFloat.infinity, height: CGFloat.infinity))?.image.size, CGSize(width: 1600, height: 1200))
        let items = ItemsModel.shared.reversedChatItems
        ItemsModel.shared.reversedChatItems = [next, shown]
        defer { ItemsModel.shared.reversedChatItems = items }
        var target: (ChatItem, LoadedPicture?, URL?)?
        let swiped = expectation(description: "swiped")
        Task {
            target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: screen)
            swiped.fulfill()
        }
        wait(for: [swiped], timeout: 5)
        let (item, image, _) = try XCTUnwrap(target)
        XCTAssertEqual(item.id, next.id)
        XCTAssertEqual(image?.image.size, CGSize(width: 1600, height: 1200))
    }

    @MainActor
    func testGallerySwipeShowsTheBubbleFrameOrAWiderPreviewAndDecodesNoScreenFrameOfAPictureWholeInIt() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let scale = windowScene.screen.scale
        let screenWidth = Int32((390 * scale).rounded(.up))
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let bubbleBox = CGSize(width: 300 * scale, height: CGFloat.infinity)
        let screenBox = CGSize(width: 390 * scale, height: 700 * scale)
        let cases: [(Int64, CGSize, [CGSize], Bool, [Int32])] = [
            (9537, CGSize(width: 400, height: 300), [bubbleBox, CGSize(width: 100, height: 100)], false, []),
            (9538, CGSize(width: 3000, height: 2000), [bubbleBox, CGSize(width: 100, height: 100)], false, [screenWidth]),
            (9541, CGSize(width: 400, height: 300), [CGSize(width: 20, height: 20)], true, [screenWidth]),
            (9542, CGSize(width: 1000, height: 4000), [bubbleBox, screenBox], false, [])
        ]
        for (fileId, size, cachedBoxes, previewShown, decoded) in cases {
            let name = "swipe-bubble-\(UUID().uuidString).jpg"
            try XCTUnwrap(picture(size, .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
            defer { removeFile(name) }
            let file = CIFile.getSample(fileId: fileId, fileName: name, filePath: name)
            let frames = try cachedBoxes.map { try XCTUnwrap(decodedPicture(file, box: $0)) }
            let preview = try previewUri(picture(CGSize(width: 40, height: 30), .green))
            let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: preview)), file: file, media: CIMedia(width: Int(size.width), height: Int(size.height), sizeFrom: .file))
            let items = ItemsModel.shared.reversedChatItems
            ItemsModel.shared.reversedChatItems = [next, shown]
            defer { ItemsModel.shared.reversedChatItems = items }
            let path = getAppFilePath(name).path
            var boxes: [Int32] = []
            let lock = NSLock()
            func opened() -> [Int32] {
                lock.lock()
                defer { lock.unlock() }
                return boxes
            }
            let open = chatImageOpen
            chatImageOpen = { source, key, nonce, origin, width, height, info in
                if let source, String(cString: source) == path, width != 0 {
                    lock.lock()
                    boxes.append(width)
                    lock.unlock()
                }
                return open(source, key, nonce, origin, width, height, info)
            }
            defer { chatImageOpen = open }
            var target: (ChatItem, LoadedPicture?, URL?)?
            let swiped = expectation(description: "swiped")
            Task {
                target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: screenBox)
                swiped.fulfill()
            }
            wait(for: [swiped], timeout: 5)
            let (item, image, _) = try XCTUnwrap(target)
            XCTAssertEqual(item.id, next.id)
            XCTAssertTrue(image?.image === (previewShown ? previewRequest(preview).flatMap(cachedPicture) : frames.first)?.image, "\(size)")
            let window = UIWindow(windowScene: windowScene)
            window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: image, showView: .constant(true)).environmentObject(ChatModel.shared))
            window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
            window.isHidden = false
            defer {
                window.isHidden = true
                window.rootViewController = nil
            }
            RunLoop.main.run(until: Date.now.addingTimeInterval(1))
            settlePictures()
            XCTAssertEqual(opened(), decoded, "\(size)")
        }
    }

    @MainActor
    func testGallerySwipeKeepsTheCachedFrameWhenAWiderPreviewDoesNotDecode() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "swipe-frame-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 400, height: 300), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9543, fileName: name, filePath: name)
        let frame = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 20, height: 20)))
        let preview = try previewUri(picture(CGSize(width: Int.random(in: 40...400), height: 44), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: preview)), file: file)
        let items = ItemsModel.shared.reversedChatItems
        ItemsModel.shared.reversedChatItems = [next, shown]
        defer { ItemsModel.shared.reversedChatItems = items }
        let path = getAppFilePath(name).path
        var sources: [String] = []
        let lock = NSLock()
        func record(_ source: String) {
            lock.lock()
            sources.append(source)
            lock.unlock()
        }
        func opened() -> [String] {
            lock.lock()
            defer { lock.unlock() }
            return sources
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            guard let source, width != 0 else { return open(source, key, nonce, origin, width, height, info) }
            switch String(cString: source) {
            case preview:
                record("preview")
                info?.pointee.status = 2
                return nil
            case path:
                record("file")
            default: ()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        var target: (ChatItem, LoadedPicture?, URL?)?
        let swiped = expectation(description: "swiped")
        Task {
            target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: PictureScope(), box: CGSize(width: 390, height: 700))
            swiped.fulfill()
        }
        wait(for: [swiped], timeout: 5)
        let (item, image, _) = try XCTUnwrap(target)
        XCTAssertEqual(item.id, next.id)
        XCTAssertTrue(image?.image === frame.image)
        XCTAssertEqual(opened(), ["preview", "preview"])
    }

    @MainActor
    func testGallerySwipeKeepsAnItemWhoseFileDoesNotDecodeWithItsCachedFrameInPlaceOfAWiderPreview() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        defer { clearRefusedPictures() }
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let screenWidth = Int32((390 * windowScene.screen.scale).rounded(.up))
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        for (fileId, status) in [(9544, 2), (9545, 5)] as [(Int64, Int32)] {
            let name = "swipe-failed-\(UUID().uuidString).jpg"
            try XCTUnwrap(picture(CGSize(width: 400, height: 300), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
            defer { removeFile(name) }
            let file = CIFile.getSample(fileId: fileId, fileName: name, filePath: name)
            XCTAssertNotNil(decodedPicture(file, box: CGSize(width: 20, height: 20)))
            let previewWidth = Int.random(in: 40...400)
            let preview = try previewUri(picture(CGSize(width: previewWidth, height: 44), .green))
            let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: preview)), file: file)
            let items = ItemsModel.shared.reversedChatItems
            ItemsModel.shared.reversedChatItems = [next, shown]
            defer { ItemsModel.shared.reversedChatItems = items }
            let path = getAppFilePath(name).path
            var widths: [Int32] = []
            let lock = NSLock()
            func opened() -> [Int32] {
                lock.lock()
                defer { lock.unlock() }
                return widths
            }
            let open = chatImageOpen
            chatImageOpen = { source, key, nonce, origin, width, height, info in
                guard let source, String(cString: source) == path, width != 0 else { return open(source, key, nonce, origin, width, height, info) }
                lock.lock()
                widths.append(width)
                lock.unlock()
                info?.pointee.status = status
                return nil
            }
            defer { chatImageOpen = open }
            var target: (ChatItem, LoadedPicture?, URL?)?
            let swiped = expectation(description: "swiped")
            Task {
                target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: CGSize(width: 390, height: 700))
                swiped.fulfill()
            }
            wait(for: [swiped], timeout: 5)
            let (item, image, _) = try XCTUnwrap(target)
            XCTAssertEqual(item.id, next.id)
            XCTAssertEqual(image?.image.size, CGSize(width: previewWidth, height: 44))
            var visible = true
            let window = UIWindow(windowScene: windowScene)
            window.rootViewController = UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: image, showView: Binding(get: { visible }, set: { visible = $0 })).environmentObject(ChatModel.shared))
            window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
            window.isHidden = false
            defer {
                window.isHidden = true
                window.rootViewController = nil
            }
            XCTAssertTrue(runLoopUntil(5) { opened() == [screenWidth] && !pictureDecodesPending }, "\(opened())")
            RunLoop.main.run(until: Date.now.addingTimeInterval(1))
            XCTAssertTrue(visible, "status \(status)")
            XCTAssertGreaterThan(pixels(windowImage(window), of: (255, 0, 0)), 50_000, "status \(status)")
        }
    }

    @MainActor
    func testGallerySwipeShowsThePreviewThenThePicture() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "swipe-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1600, height: 1200), .red).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let k = Int.random(in: 21...100)
        let preview = try previewUri(picture(CGSize(width: 4 * k, height: 3 * k), .green))
        let shown = ChatItem.getSample(1, .directRcv, .now, "")
        let next = ChatItem(chatDir: .directRcv, meta: CIMeta.getSample(2, .now, "", .rcvRead), content: .rcvMsgContent(msgContent: .image(text: "", image: preview)), file: CIFile.getSample(fileId: 9503, fileName: name, filePath: name))
        XCTAssertNil(previewRequest(preview).flatMap(cachedPicture))
        XCTAssertNil(pictureRequest(next.file, box: CGSize(width: CGFloat.infinity, height: CGFloat.infinity)).flatMap(cachedPicture))
        let items = ItemsModel.shared.reversedChatItems
        ItemsModel.shared.reversedChatItems = [next, shown]
        defer { ItemsModel.shared.reversedChatItems = items }
        var opensOnMainThread = 0
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if Thread.isMainThread && (width != 0 || height != 0) { opensOnMainThread += 1 }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        var target: (ChatItem, LoadedPicture?, URL?)?
        let swiped = expectation(description: "swiped")
        Task {
            target = await FullScreenMediaView.swipeTarget(ChatModel.shared, from: shown.id, previous: false, in: appPictureScope, box: CGSize(width: 390 * UIScreen.main.scale, height: 700 * UIScreen.main.scale))
            swiped.fulfill()
        }
        wait(for: [swiped], timeout: 5)
        XCTAssertEqual(opensOnMainThread, 0)
        let (item, image, _) = try XCTUnwrap(target)
        XCTAssertEqual(item.id, next.id)
        let rendered = try renderedOffTheMainThread(FullScreenMediaView(chatItem: item, image: image, showView: .constant(true))) {
            pixels($0, of: (255, 0, 0)) > 100_000
        }
        XCTAssertEqual(rendered.decodesOnMainThread, [])
        XCTAssertGreaterThan(pixels(rendered.first, of: (0, 255, 0)), 100_000)
        XCTAssertEqual(pixels(rendered.first, of: (255, 0, 0)), 0)
        XCTAssertGreaterThan(pixels(rendered.settled, of: (255, 0, 0)), 100_000)
    }

    @MainActor
    private func renderedOffTheMainThread(_ view: some View, until shown: (UIImage) -> Bool = { _ in true }) throws -> (first: UIImage, settled: UIImage, firstHeight: CGFloat, settledHeight: CGFloat, decodesOnMainThread: [String]) {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let lock = NSLock()
        var decodesOnMainThread: [String] = []
        func record(_ call: String) {
            lock.lock()
            decodesOnMainThread.append(call)
            lock.unlock()
        }
        let firstCaptured = DispatchGroup()
        firstCaptured.enter()
        var captured = false
        defer {
            if !captured { firstCaptured.leave() }
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if width != 0 || height != 0 {
                if Thread.isMainThread {
                    record("open \(width)x\(height)")
                } else {
                    firstCaptured.wait()
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        let next = chatImageNextFrame
        chatImageNextFrame = { image, pixels, rowBytes, height, bgra in
            if Thread.isMainThread { record("next frame") }
            return next(image, pixels, rowBytes, height, bgra)
        }
        defer {
            chatImageOpen = open
            chatImageNextFrame = next
        }
        let window = UIWindow(windowScene: windowScene)
        let host = UIHostingController(rootView: view.environmentObject(ChatModel.shared).environmentObject(snapshotTheme(false).toAppTheme()))
        func height() -> CGFloat {
            host.sizeThatFits(in: CGSize(width: 390, height: CGFloat.greatestFiniteMagnitude)).height
        }
        window.overrideUserInterfaceStyle = .light
        window.rootViewController = host
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        window.layoutIfNeeded()
        let first = windowImage(window)
        let firstHeight = height()
        captured = true
        firstCaptured.leave()
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        let deadline = Date.now.addingTimeInterval(5)
        while pictureDecodesPending && Date.now < deadline {
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.02))
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.2))
        var settled = windowImage(window)
        _ = runLoopUntil(10) {
            settled = windowImage(window)
            return shown(settled)
        }
        lock.lock()
        defer { lock.unlock() }
        return (first, settled, firstHeight, height(), decodesOnMainThread)
    }

    private func pixels(_ image: UIImage, of color: (UInt8, UInt8, UInt8)) -> Int {
        guard let cgImage = image.cgImage else { return 0 }
        var rgba = [UInt8](repeating: 0, count: cgImage.width * cgImage.height * 4)
        rgba.withUnsafeMutableBytes { buffer in
            CGContext(data: buffer.baseAddress, width: cgImage.width, height: cgImage.height, bitsPerComponent: 8, bytesPerRow: cgImage.width * 4, space: CGColorSpaceCreateDeviceRGB(), bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue)?
                .draw(cgImage, in: CGRect(x: 0, y: 0, width: cgImage.width, height: cgImage.height))
        }
        func near(_ value: UInt8, _ target: UInt8) -> Bool {
            abs(Int(value) - Int(target)) < 24
        }
        return stride(from: 0, to: rgba.count, by: 4).filter { i in
            near(rgba[i], color.0) && near(rgba[i + 1], color.1) && near(rgba[i + 2], color.2)
        }.count
    }

    private func previewUri(_ image: UIImage) throws -> String {
        "data:image/png;base64," + (try XCTUnwrap(image.pngData())).base64EncodedString()
    }

    @MainActor
    private func openedBoxes(_ view: CIImageView, of name: String) throws -> [[Int32]] {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let path = getAppFilePath(name).path
        var boxes: [[Int32]] = []
        let lock = NSLock()
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path, width != 0 || height != 0 {
                lock.lock()
                boxes.append([width, height])
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: view.environment(\.displayScale, 3).environmentObject(ChatModel.shared).environmentObject(snapshotTheme(false).toAppTheme()))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        settle()
        settlePictures()
        lock.lock()
        defer { lock.unlock() }
        return boxes
    }

    @MainActor
    private func shownMarkdownHTML(_ markdown: String) async throws -> String? {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "notes-\(UUID().uuidString).md"
        try Data(markdown.utf8).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        _ = await waitUntil(5) { getTopViewController().map { !$0.isBeingPresented && !$0.isBeingDismissed } ?? false }
        let before = getTopViewController()
        showMarkdownFile(CIFile.getSample(fileName: name, fileSize: Int64(markdown.utf8.count), filePath: name))
        _ = await waitUntil(30) { getTopViewController().map { $0 !== before && !$0.isBeingPresented } ?? false }
        let sheet = try XCTUnwrap(getTopViewController())
        XCTAssertFalse(sheet === before)
        let root = (sheet as? HostedRootView)?.hostedRootView
        let lines = root.flatMap { reflectedValue($0, "lines") }
        let html = root.flatMap { reflectedValue($0, "html") } as? String
        await withCheckedContinuation { cont in sheet.dismiss(animated: false) { cont.resume() } }
        XCTAssertNotNil(lines, "the sheet is not MarkdownFileView")
        return html
    }

    func testRefusedPictureIsNotOpenedAgainUntilTheForeground() {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var opens = 0
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opens += 1
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        XCTAssertNil(decodedPreview(broken))
        XCTAssertNil(decodedPreview(broken))
        XCTAssertEqual(opens, 2)
        NotificationCenter.default.post(name: UIApplication.willEnterForegroundNotification, object: nil)
        XCTAssertNil(decodedPreview(broken))
        XCTAssertNil(decodedPreview(broken))
        XCTAssertEqual(opens, 4)
    }

    func testPreviewRefusedOnceIsDecodedOnceMore() throws {
        let size = CGSize(width: Int.random(in: 40...400), height: 44)
        let preview = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        var opened: [Date] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opened.append(Date.now)
            if opened.count == 1 {
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        XCTAssertEqual(decodedPreview(preview)?.size, size)
        XCTAssertEqual(opened.count, 2)
        XCTAssertGreaterThanOrEqual(try XCTUnwrap(opened.last).timeIntervalSince(try XCTUnwrap(opened.first)), 0.3)
    }

    func testPreviewRefusedAtItsFrameIsDecodedOnceMoreAfterThePause() throws {
        let size = CGSize(width: Int.random(in: 40...400), height: 44)
        let preview = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        var opened: [Date] = []
        var frames = 0
        let open = chatImageOpen
        let next = chatImageNextFrame
        defer {
            chatImageOpen = open
            chatImageNextFrame = next
        }
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opened.append(Date.now)
            return open(source, key, nonce, origin, width, height, info)
        }
        chatImageNextFrame = { image, pixels, rowBytes, height, bgra in
            frames += 1
            return frames == 1 ? -1 : next(image, pixels, rowBytes, height, bgra)
        }
        XCTAssertEqual(decodedPreview(preview)?.size, size)
        XCTAssertEqual(opened.count, 2)
        XCTAssertGreaterThanOrEqual(try XCTUnwrap(opened.last).timeIntervalSince(try XCTUnwrap(opened.first)), 0.3)
    }

    func testPreviewOverItsLimitIsNotDecodedAgain() {
        let preview = "data:image/jpg;base64," + (Data(count: 65537 - 36) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var opens = 0
        let open = chatImageOpen
        chatImageOpen = { _, _, _, _, _, _, info in
            opens += 1
            info?.pointee.status = 2
            return nil
        }
        defer { chatImageOpen = open }
        let start = Date.now
        XCTAssertNil(decodedPreview(preview))
        XCTAssertLessThan(Date.now.timeIntervalSince(start), 0.3)
        XCTAssertEqual(opens, 1)
    }

    func testPreviewInAFormatTheCoreDoesNotDecodeIsOpenedOnceAndItsSizeIsReadOnlyOnce() {
        let icon = "data:image/x-icon;base64," + (Data([0, 0, 1, 0, 1, 0]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var boxes: [[Int32]] = []
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == icon { boxes.append([width, height]) }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        let start = Date.now
        XCTAssertNil(decodedPreview(icon))
        XCTAssertLessThan(Date.now.timeIntervalSince(start), 0.3)
        XCTAssertNil(decodedPreview(icon))
        XCTAssertEqual(boxes, [[4320, 4320]])
        let chat = PictureScope()
        let unknown = CGSize(width: 16, height: 9)
        XCTAssertEqual(mediaSize(nil, preview: icon, in: chat), unknown)
        XCTAssertEqual(mediaSize(nil, preview: icon, in: PictureScope()), unknown)
        clearRefusedPictures()
        XCTAssertEqual(mediaSize(nil, preview: icon, in: chat), unknown)
        XCTAssertEqual(boxes, [[4320, 4320], [0, 0]])
    }

    func testPreviewRequestedAgainAfterItsRetryPauseEndedWithItsRequestIsDecodedAgain() async throws {
        let size = CGSize(width: Int.random(in: 40...400), height: 44)
        let preview = try previewUri(picture(size, UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let request = try XCTUnwrap(previewRequest(preview))
        let scope = PictureScope()
        let lock = NSLock()
        var opens = 0
        var firstCancelled = false
        let opened = {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        let cancelled = {
            lock.lock()
            defer { lock.unlock() }
            return firstCancelled
        }
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            guard let source, String(cString: source) == preview else { return open(source, key, nonce, origin, width, height, info) }
            lock.lock()
            opens += 1
            let first = opens == 1
            lock.unlock()
            if first {
                let deadline = Date.now.addingTimeInterval(5)
                while !Task.isCancelled && Date.now < deadline {
                    Thread.sleep(forTimeInterval: 0.001)
                }
                lock.lock()
                firstCancelled = Task.isCancelled
                lock.unlock()
                _ = release.wait(timeout: .now() + 5)
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let load = Task { await loadPicture(request, in: scope) }
        let held = await waitUntil(5) { opened() == 1 }
        XCTAssertTrue(held)
        load.cancel()
        let cancelledWhileHeld = await waitUntil(5) { cancelled() }
        XCTAssertTrue(cancelledWhileHeld)
        let requested = await loadPicture(request, in: scope)
        XCTAssertEqual(requested?.image.size, size)
        XCTAssertEqual(opened(), 2)
        release.signal()
        let ended = await load.value
        XCTAssertNil(ended)
        XCTAssertEqual(opened(), 2)
        imageCache.removeAllObjects()
        let decoded = await loadPicture(request, in: scope)
        XCTAssertEqual(decoded?.image.size, size)
        XCTAssertEqual(opened(), 3)
    }

    func testRefusalAcrossTheClearingIsNotKept() {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var opens = 0
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opens += 1
            if opens == 1 { clearRefusedPictures() }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        XCTAssertNil(decodedPreview(broken))
        XCTAssertNil(decodedPreview(broken))
        XCTAssertNil(decodedPreview(broken))
        XCTAssertEqual(opens, 4)
    }

    func testRefusedPictureKeptPerChat() async throws {
        let (request, opens, restore) = try refusedPreview()
        defer { restore() }
        let chats = PictureScopes()
        let chat = chats.scope(for: "@1")
        for _ in 0..<2 {
            let picture = await loadPicture(request, in: chat)
            XCTAssertNil(picture)
        }
        XCTAssertTrue(chats.scope(for: "@1") === chat)
        XCTAssertEqual(opens(), 2)
        let picture = await loadPicture(request, in: chats.scope(for: "#2"))
        XCTAssertNil(picture)
        XCTAssertEqual(opens(), 4)
        let reopened = chats.scope(for: "@1")
        XCTAssertFalse(reopened === chat)
        for _ in 0..<2 {
            let picture = await loadPicture(request, in: reopened)
            XCTAssertNil(picture)
        }
        XCTAssertEqual(opens(), 6)
        clearRefusedPictures()
        for _ in 0..<2 {
            let picture = await loadPicture(request, in: reopened)
            XCTAssertNil(picture)
        }
        XCTAssertEqual(opens(), 8)
    }

    func testChatListRefusalsForgottenOnProfileSwitch() async throws {
        let (request, opens, restore) = try refusedPreview()
        defer { restore() }
        let chatList = PictureScopes()
        let user: Int64 = 1
        let otherUser: Int64 = 2
        let first = chatList.scope(for: user)
        for _ in 0..<2 {
            let picture = await loadPicture(request, in: chatList.scope(for: user))
            XCTAssertNil(picture)
        }
        XCTAssertTrue(chatList.scope(for: user) === first)
        XCTAssertEqual(opens(), 2)
        let other = await loadPicture(request, in: chatList.scope(for: otherUser))
        XCTAssertNil(other)
        XCTAssertEqual(opens(), 4)
        XCTAssertFalse(chatList.scope(for: user) === first)
        let back = await loadPicture(request, in: chatList.scope(for: user))
        XCTAssertNil(back)
        XCTAssertEqual(opens(), 6)
    }

    @MainActor
    func testPictureViewRefusesWithinItsEnvironmentScope() throws {
        let (request, opens, restore) = try refusedPreview()
        defer { restore() }
        let (chat, otherChat) = (PictureScope(), PictureScope())
        func scoped(_ scope: PictureScope) -> some View {
            PictureView(request) { Image(uiImage: $0.image) } placeholder: { Color.clear.frame(width: 10, height: 10) }
                .environment(\.pictureScope, scope)
        }
        _ = try renderedOffTheMainThread(VStack { scoped(chat); scoped(otherChat); scoped(chat) })
        XCTAssertEqual(opens(), 4)
        _ = try renderedOffTheMainThread(VStack { scoped(chat); scoped(otherChat) })
        XCTAssertEqual(opens(), 4)
    }

    @MainActor
    func testEachPresentedScreenRefusesWithinItsOwnScope() throws {
        let (request, opens, restore) = try refusedPreview()
        defer { restore() }
        func screen() -> some View {
            PictureView(request) { Image(uiImage: $0.image) } placeholder: { Color.clear.frame(width: 10, height: 10) }
                .modifier(NewPictureScope())
        }
        _ = try renderedOffTheMainThread(VStack { screen(); screen() })
        XCTAssertEqual(opens(), 4)
        _ = try renderedOffTheMainThread(screen())
        XCTAssertEqual(opens(), 6)
    }

    @MainActor
    func testEachPresentedSharePickerRefusesWithinItsOwnScope() throws {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var contact = Contact.sampleData
        contact.contactId = 9540
        contact.profile.image = broken
        let chat = Chat(chatInfo: .direct(contact: contact), chatItems: [])
        ChatModel.shared.addChat(chat)
        defer { ChatModel.shared.removeChat(chat.id) }
        var opens = 0
        let lock = NSLock()
        func opened() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == broken, width != 0 {
                lock.lock()
                opens += 1
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        settle()
        settlePictures()
        let before = opened()
        _ = try renderedOffTheMainThread(shareAddressPicker())
        XCTAssertEqual(opened(), before + 2)
        _ = try renderedOffTheMainThread(shareAddressPicker())
        XCTAssertEqual(opened(), before + 4)
        _ = try renderedOffTheMainThread(shareChannelPicker(groupInfo: GroupInfo.sampleData))
        XCTAssertEqual(opened(), before + 6)
        _ = try renderedOffTheMainThread(shareChannelPicker(groupInfo: GroupInfo.sampleData))
        XCTAssertEqual(opened(), before + 8)
    }

    @MainActor
    func testEachPresentedOpenChatAlertRefusesWithinItsOwnScope() async throws {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        var opens = 0
        let lock = NSLock()
        func opened() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == broken, width != 0 {
                lock.lock()
                opens += 1
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        for presented in 1...2 {
            _ = await waitUntil(5) { getTopViewController().map { !$0.isBeingPresented && !$0.isBeingDismissed } ?? false }
            showOpenChatAlert(profileName: "alice", profileFullName: "", profileImage: ProfileImage(imageStr: broken, size: alertProfileImageSize), theme: snapshotTheme(false).toAppTheme())
            _ = await waitUntil(5) { (getTopViewController() as? OpenChatAlertViewController).map { !$0.isBeingPresented } ?? false }
            let alert = try XCTUnwrap(getTopViewController() as? OpenChatAlertViewController)
            _ = await waitUntil(5) { opened() == 2 * presented && !pictureDecodesPending }
            XCTAssertEqual(opened(), 2 * presented)
            await withCheckedContinuation { cont in alert.dismiss(animated: false) { cont.resume() } }
        }
    }

    @MainActor
    func testPictureViewKeepsItsContentWhenTheCacheDropsItsPicture() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let uri = try previewUri(picture(CGSize(width: 40, height: 30), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let request = try XCTUnwrap(previewRequest(uri))
        XCTAssertNotNil(decodedPreview(uri))
        var appearances = 0
        let renders = Renders()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: Rerendered(renders: renders) {
            PictureView(request) { Image(uiImage: $0.image).onAppear { appearances += 1 } } placeholder: { Color.clear.frame(width: 40, height: 30) }
        })
        window.frame = CGRect(x: 0, y: 0, width: 100, height: 100)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { appearances == 1 })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        imageCache.removeAllObjects()
        renders.count += 1
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        let deadline = Date.now.addingTimeInterval(5)
        while pictureDecodesPending && Date.now < deadline {
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.02))
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        XCTAssertEqual(appearances, 1)
    }

    @MainActor
    func testPictureViewKeepsItsRequestsPictureWhenAnEarlierRequestsDecodeEndsLater() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        func preview() throws -> String {
            try previewUri(picture(CGSize(width: 40, height: 30), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        }
        let late = try preview()
        let shown = try preview()
        let lateRequest = try XCTUnwrap(previewRequest(late))
        let shownRequest = try XCTUnwrap(previewRequest(shown))
        XCTAssertNotNil(decodedPreview(shown))
        let lock = NSLock()
        var started = false
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if !Thread.isMainThread && source.map({ String(cString: $0) }) == late {
                lock.lock()
                started = true
                lock.unlock()
                release.wait()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        var request = lateRequest
        var appearances = 0
        let renders = Renders()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: Rerendered(renders: renders) {
            PictureView(request) { Image(uiImage: $0.image).onAppear { appearances += 1 } } placeholder: { Color.clear.frame(width: 40, height: 30) }
        })
        window.frame = CGRect(x: 0, y: 0, width: 100, height: 100)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) {
            lock.lock()
            defer { lock.unlock() }
            return started
        })
        request = shownRequest
        renders.count += 1
        XCTAssertTrue(runLoopUntil(5) { appearances == 1 })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        release.signal()
        func settle() {
            let deadline = Date.now.addingTimeInterval(5)
            while pictureDecodesPending && Date.now < deadline {
                RunLoop.main.run(until: Date.now.addingTimeInterval(0.02))
            }
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        }
        settle()
        imageCache.removeAllObjects()
        renders.count += 1
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        settle()
        XCTAssertEqual(appearances, 1)
    }

    @MainActor
    func testPictureViewKeepsItsFrameWhileANewWidthDecodes() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "width-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1200, height: 900), .blue).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9208, fileName: name, filePath: name)
        let narrow = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 300, height: CGFloat.infinity)))
        let wide = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 600, height: CGFloat.infinity)))
        XCTAssertNotNil(decodedPicture(file, box: CGSize(width: 300, height: CGFloat.infinity)))
        let lock = NSLock()
        var started = false
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if !Thread.isMainThread && width == 600 {
                lock.lock()
                started = true
                lock.unlock()
                release.wait()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        var request = narrow
        var appearances = 0
        var placeholders = 0
        let renders = Renders()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: Rerendered(renders: renders) {
            PictureView(request) { Image(uiImage: $0.image).onAppear { appearances += 1 } } placeholder: { Color.clear.frame(width: 40, height: 30).onAppear { placeholders += 1 } }
        })
        window.frame = CGRect(x: 0, y: 0, width: 100, height: 100)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { appearances == 1 })
        request = wide
        renders.count += 1
        XCTAssertTrue(runLoopUntil(5) {
            lock.lock()
            defer { lock.unlock() }
            return started
        })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        XCTAssertEqual(placeholders, 0)
        release.signal()
        let deadline = Date.now.addingTimeInterval(5)
        while pictureDecodesPending && Date.now < deadline {
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.02))
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        XCTAssertEqual(placeholders, 0)
        XCTAssertEqual(appearances, 1)
        XCTAssertNotNil(cachedPicture(wide))
    }

    @MainActor
    func testPictureViewKeepsAFrameCoveringANarrowerBoxOrWhenANewWidthFails() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "narrower-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 1200, height: 900), .blue).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        defer { clearRefusedPictures() }
        let file = CIFile.getSample(fileId: 9509, fileName: name, filePath: name)
        let wide = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 600, height: CGFloat.infinity)))
        let narrow = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 300, height: CGFloat.infinity)))
        let wider = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 900, height: CGFloat.infinity)))
        let shown = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 600, height: CGFloat.infinity)))
        let path = getAppFilePath(name).path
        var widths: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return widths
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path {
                lock.lock()
                widths.append(width)
                lock.unlock()
                if width == 900 {
                    info?.pointee.status = 2
                    return nil
                }
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        var request = wide
        var images: [UIImage] = []
        var placeholders = 0
        let renders = Renders()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: Rerendered(renders: renders) {
            PictureView(request) { picture in Image(uiImage: picture.image).onAppear { images.append(picture.image) } } placeholder: { Color.clear.frame(width: 40, height: 30).onAppear { placeholders += 1 } }
        })
        window.frame = CGRect(x: 0, y: 0, width: 100, height: 100)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { images.count == 1 })
        request = narrow
        renders.count += 1
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertEqual(opened(), [])
        request = wider
        renders.count += 1
        XCTAssertTrue(runLoopUntil(5) { opened() == [900] })
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        XCTAssertEqual(opened(), [900])
        XCTAssertEqual(placeholders, 0)
        XCTAssertEqual(images.count, 1)
        XCTAssertTrue(images.first === shown.image)
    }

    @MainActor
    func testPictureViewKeepsAWholeFrameForAnyBox() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "whole-row-\(UUID().uuidString).jpg"
        try XCTUnwrap(picture(CGSize(width: 800, height: 600), .blue).jpegData(compressionQuality: 0.9)).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let file = CIFile.getSample(fileId: 9524, fileName: name, filePath: name)
        let shown = try XCTUnwrap(decodedPicture(file, box: CGSize(width: 1500, height: CGFloat.infinity)))
        XCTAssertEqual(shown.image.size, CGSize(width: 800, height: 600))
        let path = getAppFilePath(name).path
        var widths: [Int32] = []
        let lock = NSLock()
        func opened() -> [Int32] {
            lock.lock()
            defer { lock.unlock() }
            return widths
        }
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == path {
                lock.lock()
                widths.append(width)
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        var request = try XCTUnwrap(pictureRequest(file, box: CGSize(width: 1500, height: CGFloat.infinity)))
        var images: [UIImage] = []
        let renders = Renders()
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: Rerendered(renders: renders) {
            PictureView(request) { picture in Image(uiImage: picture.image).onAppear { images.append(picture.image) } } placeholder: { Color.clear.frame(width: 40, height: 30) }
        })
        window.frame = CGRect(x: 0, y: 0, width: 100, height: 100)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) { images.count == 1 })
        for width in [930, 2000] as [CGFloat] {
            request = try XCTUnwrap(pictureRequest(file, box: CGSize(width: width, height: CGFloat.infinity)))
            renders.count += 1
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.5))
        }
        XCTAssertEqual(opened(), [])
        XCTAssertEqual(images.count, 1)
        XCTAssertTrue(images.first === shown.image)
    }

    @MainActor
    func testVideoKeepsItsPlayerWhileItsPreviewDecodes() throws {
        XCTAssertNil(try playerMadeWhenThePreviewDecodes { video in
            ChatItemView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData)), im: ItemsModel(secondaryIMFilter: nil), chatItem: video, scrollToItem: { _ in }, maxWidth: 300)
        })
        XCTAssertNil(try playerMadeWhenThePreviewDecodes { video in
            ChatPreviewView(chat: Chat(chatInfo: .direct(contact: Contact.sampleData), chatItems: [video]), progressByTimeout: .constant(false))
        })
    }

    @MainActor
    private func playerMadeWhenThePreviewDecodes<V: View>(_ view: (ChatItem) -> V) throws -> AVPlayer? {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "video-\(UUID().uuidString).mp4"
        try Data(count: 16).write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let preview = try previewUri(picture(CGSize(width: 40, height: 30), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let video = ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, "", .rcvRead),
            content: .rcvMsgContent(msgContent: .video(text: "", image: preview, duration: 5)),
            file: CIFile.getSample(fileId: 9536, fileName: name, filePath: name)
        )
        let player = getAppFilePath(name).absoluteString + "false"
        let lock = NSLock()
        var started = false
        let release = DispatchSemaphore(value: 0)
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if !Thread.isMainThread && source.map({ String(cString: $0) }) == preview {
                lock.lock()
                started = true
                lock.unlock()
                release.wait()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        defer { chatImageOpen = open }
        defer { release.signal() }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: view(video).environmentObject(ChatModel.shared).environmentObject(snapshotTheme(false).toAppTheme()))
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 700)
        window.isHidden = false
        defer {
            window.isHidden = true
            window.rootViewController = nil
        }
        XCTAssertTrue(runLoopUntil(5) {
            lock.lock()
            defer { lock.unlock() }
            return started
        })
        XCTAssertNotNil(VideoPlayerView.players.removeValue(forKey: player))
        release.signal()
        settlePictures()
        RunLoop.main.run(until: Date.now.addingTimeInterval(0.3))
        return VideoPlayerView.players[player]
    }

    private func refusedPreview() throws -> (request: PictureRequest, opens: () -> Int, restore: () -> Void) {
        let broken = "data:image/jpg;base64," + (Data([0xFF, 0xD8, 0xFF, 0xD9]) + Data(UUID().uuidString.utf8)).base64EncodedString()
        let lock = NSLock()
        var opens = 0
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source) == broken {
                lock.lock()
                opens += 1
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        let count: () -> Int = {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        return (try XCTUnwrap(previewRequest(broken)), count, { chatImageOpen = open })
    }

    func testPictureWhoseFrameFailedOtherThanByThePictureIsOpenedAgain() throws {
        let failed = try previewUri(picture(CGSize(width: 3, height: 2), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        let refused = try previewUri(picture(CGSize(width: 2, height: 3), UIColor(hue: .random(in: 0...1), saturation: 1, brightness: 1, alpha: 1)))
        var opens = 0
        var result: Int32 = -2
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            opens += 1
            return open(source, key, nonce, origin, width, height, info)
        }
        let next = chatImageNextFrame
        chatImageNextFrame = { _, _, _, _, _ in result }
        defer {
            chatImageOpen = open
            chatImageNextFrame = next
            clearRefusedPictures()
        }
        XCTAssertNil(decodedPreview(failed))
        XCTAssertNil(decodedPreview(failed))
        XCTAssertEqual(opens, 2)
        result = -1
        XCTAssertNil(decodedPreview(refused))
        XCTAssertNil(decodedPreview(refused))
        XCTAssertEqual(opens, 4)
    }

    func testComposedPictures() throws {
        let jpeg = try file("compose.jpg", XCTUnwrap(picture(CGSize(width: 640, height: 480), .green).jpegData(compressionQuality: 0.9)))
        guard case let .prepared(sent?, preview) = preparePicture(jpeg, previewMaxSize: 14000) else { return XCTFail("not prepared") }
        XCTAssertTrue(preview.hasPrefix("data:image/jpg;base64,"))
        guard case let .preparedImage(data?, contentPreview)? = UploadContent.loadImageFileFromURL(url: jpeg) else { return XCTFail("no prepared content") }
        XCTAssertEqual(data, Data(base64Encoded: sent))
        XCTAssertEqual(contentPreview, preview)
        guard case let .prepared(nil, square) = preparePicture(jpeg, square: true, maxSize: nil, previewMaxSize: 12500) else { return XCTFail("no square preview") }
        XCTAssertEqual(decodedPreview(square).map { $0.size.width == $0.size.height }, true)
        XCTAssertEqual(UploadContent.loadImageFileFromURL(url: jpeg, maxSize: nil, square: true), .preparedImage(picture: nil, preview: square))
        let gif = try file("compose.gif", animatedGif())
        guard case .animation = preparePicture(gif, previewMaxSize: 14000) else { return XCTFail("not an animation") }
        guard case let .animatedImage(url, _)? = UploadContent.loadImageFileFromURL(url: gif) else { return XCTFail("no animated content") }
        XCTAssertEqual(try Data(contentsOf: url), try Data(contentsOf: gif))
        let broken = try file("compose-broken.jpg", Data([0xFF, 0xD8, 0xFF, 0xD9]))
        guard case .refused = preparePicture(broken, previewMaxSize: 14000) else { return XCTFail("not refused") }
        AlertManager.shared.presentAlert = false
        AlertManager.shared.alertView = nil
        XCTAssertNil(UploadContent.loadImageFileFromURL(url: broken))
        XCTAssertTrue(runLoopUntil(10) { AlertManager.shared.alertView != nil }, "presentAlert \(AlertManager.shared.presentAlert)")
        AlertManager.shared.presentAlert = false
        let ico = try file("compose.ico", Data([0, 0, 1, 0, 1, 0]) + Data(count: 16))
        guard case .unknownFormat = preparePicture(ico, previewMaxSize: 14000) else { return XCTFail("not an unknown format") }
        AlertManager.shared.alertView = nil
        XCTAssertNil(UploadContent.loadImageFileFromURL(url: ico))
        XCTAssertTrue(runLoopUntil(10) { AlertManager.shared.alertView != nil }, "presentAlert \(AlertManager.shared.presentAlert)")
        AlertManager.shared.presentAlert = false
    }

    @MainActor
    func testPastedTextBesideAPictureSkippedWithoutTheDecodingAlert() throws {
        let png = try XCTUnwrap(picture(CGSize(width: 64, height: 48), .orange).pngData())
        defer { UIPasteboard.general.items = [] }
        UIPasteboard.general.items = [[UTType.utf8PlainText.identifier: "pasted text"], [UTType.png.identifier: png]]
        let field = CustomUITextField(parent: nil, height: .constant(0))
        var added: [UploadContent] = []
        field.setOnTextChangedListener { _, images in added = images }
        let suggested = UIMenu(children: [SystemPasteCommand(title: "Paste", action: #selector(UIResponderStandardEditActions.paste(_:)))])
        let menu = field.textView(field, editMenuForTextIn: NSRange(), suggestedActions: [suggested])
        let paste = try XCTUnwrap((menu?.children.first as? UIMenu)?.children.first as? UIAction, "hasImages \(UIPasteboard.general.hasImages), suggested \(suggested.children.map(\.debugDescription)), menu \(menu?.children.map { ($0 as? UIMenu)?.children.map(\.debugDescription) ?? [$0.debugDescription] } ?? [])")
        let control = UIControl()
        control.addAction(paste, for: .primaryActionTriggered)
        AlertManager.shared.presentAlert = false
        control.sendActions(for: .primaryActionTriggered)
        XCTAssertTrue(runLoopUntil(10) { !added.isEmpty })
        guard case .preparedImage? = added.first, added.count == 1 else { return XCTFail("not attached: \(added)") }
        XCTAssertFalse(runLoopUntil(1) { AlertManager.shared.presentAlert })
    }

    @MainActor
    func testPastedOrDroppedPicturePreparedOffTheMainThread() throws {
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let jpeg = try XCTUnwrap(picture(CGSize(width: 640, height: 480), .green).jpegData(compressionQuality: 0.9))
        let field = CustomUITextField(parent: nil, height: .constant(0))
        var added: [Int] = []
        field.setOnTextChangedListener { _, images in added.append(images.count) }
        let attachment = NSTextAttachment()
        attachment.fileWrapper = FileWrapper(regularFileWithContents: jpeg)
        field.attributedText = NSAttributedString(attachment: attachment)
        let temporary = { Set(try FileManager.default.contentsOfDirectory(atPath: getTempFilesDirectory().path).filter { $0.hasPrefix("image_") }) }
        let before = try temporary()
        field.textViewDidChange(field)
        XCTAssertEqual(field.attributedText.length, 0)
        XCTAssertEqual(added, [0])
        let blocked = Date.now.addingTimeInterval(5)
        while try temporary() == before && Date.now < blocked {
            usleep(10_000)
        }
        let written = try temporary().subtracting(before)
        defer { written.forEach { removeFile(getTempFilesDirectory().appendingPathComponent($0)) } }
        XCTAssertEqual(written.count, 1)
        let deadline = Date.now.addingTimeInterval(5)
        while added.count < 2 && Date.now < deadline {
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.05))
        }
        XCTAssertEqual(added, [0, 1])
        XCTAssertEqual(try temporary(), before)
    }

    @MainActor
    func testPastedTextAttachmentBesideAPictureSkippedWithoutTheDecodingAlert() throws {
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let jpeg = try XCTUnwrap(picture(CGSize(width: 64, height: 48), .orange).jpegData(compressionQuality: 0.9))
        let field = CustomUITextField(parent: nil, height: .constant(0))
        var added: [Int] = []
        field.setOnTextChangedListener { _, images in added.append(images.count) }
        let pasted = NSMutableAttributedString(attributedString: fileAttachment("pasted.txt", Data("pasted text".utf8)))
        pasted.append(fileAttachment("picture.jpg", jpeg))
        let nameless = NSTextAttachment()
        nameless.fileWrapper = FileWrapper(regularFileWithContents: try heicData(picture(CGSize(width: 64, height: 48), .green)))
        pasted.append(NSAttributedString(attachment: nameless))
        field.attributedText = pasted
        AlertManager.shared.presentAlert = false
        field.textViewDidChange(field)
        XCTAssertEqual(field.attributedText.length, 0)
        XCTAssertTrue(runLoopUntil(10) { added.count == 2 })
        XCTAssertEqual(added, [0, 2])
        XCTAssertFalse(runLoopUntil(1) { AlertManager.shared.presentAlert })
    }

    func testPastedPictureKeepsOnlyTheFileItSends() throws {
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let temporary = { Set(try FileManager.default.contentsOfDirectory(atPath: getTempFilesDirectory().path).filter { $0.hasPrefix("image_") }) }
        let before = try temporary()
        let jpeg = try XCTUnwrap(picture(CGSize(width: 64, height: 48), .orange).jpegData(compressionQuality: 0.9))
        guard case .preparedImage? = UploadContent.loadImageData(jpeg) else { return XCTFail("not prepared") }
        XCTAssertEqual(try temporary(), before)
        guard case let .animatedImage(url, _)? = UploadContent.loadImageData(try animatedGif()) else { return XCTFail("not an animation") }
        defer { removeFile(url) }
        XCTAssertEqual(try temporary(), before.union([url.lastPathComponent]))
    }

    func testPickedAnimationBeyondOthersLimitsIsAFileAttachment() throws {
        let gif = twoFrameGif(loops: 0, side: 4400)
        guard case let .animationFile(url, preview)? = UploadContent.loadImageFileFromURL(url: try file("compose-beyond.gif", gif)) else { return XCTFail("not a file attachment") }
        defer { removeFile(url) }
        XCTAssertEqual(try Data(contentsOf: url), gif)
        XCTAssertEqual(decodedPreview(preview)?.size.width, decodedPreview(preview)?.size.height)
    }

    func testAnimationSavedForSendingKeepsItsTypeAndBytes() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let encrypted = privacyEncryptLocalFilesGroupDefault.get()
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypted) }
        let webp = Data("RIFF".utf8) + Data([4, 0, 0, 0]) + Data("WEBP".utf8)
        for (data, ext) in [(try animatedGif(), "gif"), (webp, "webp")] {
            for encrypt in [false, true] {
                privacyEncryptLocalFilesGroupDefault.set(encrypt)
                let saved = try XCTUnwrap(saveAnimImage(file("animation-\(UUID().uuidString).data", data)))
                defer { removeFile(saved.filePath) }
                XCTAssertTrue(saved.filePath.hasPrefix("IMG_") && saved.filePath.hasSuffix(".\(ext)"), saved.filePath)
                XCTAssertEqual(saved.cryptoArgs != nil, encrypt)
                let path = getAppFilePath(saved.filePath).path
                XCTAssertEqual(try saved.cryptoArgs.map { try readCryptoFile(path: path, cryptoArgs: $0) } ?? Data(contentsOf: URL(fileURLWithPath: path)), data)
            }
        }
    }

    func testPreparedPictureSavedUnderTheExtensionOfItsFormat() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let encrypted = privacyEncryptLocalFilesGroupDefault.get()
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypted) }
        privacyEncryptLocalFilesGroupDefault.set(false)
        let image = picture(CGSize(width: 64, height: 48), .green)
        let jpeg = try XCTUnwrap(image.jpegData(compressionQuality: 0.9))
        let png = try XCTUnwrap(image.pngData())
        for (data, ext) in [(jpeg, "jpg"), (png, "png")] {
            let saved = try XCTUnwrap(savePreparedImage(data))
            defer { removeFile(saved.filePath) }
            let wallpaper = try XCTUnwrap(saveWallpaperFile(data: data))
            defer { removeWallpaperFile(fileName: wallpaper) }
            XCTAssertEqual((saved.filePath as NSString).pathExtension, ext)
            XCTAssertEqual((wallpaper as NSString).pathExtension, ext)
        }
    }

    @MainActor
    func testPastedProfilePictureIsASquarePreview() async throws {
        let png = try XCTUnwrap(picture(CGSize(width: 640, height: 480), .purple).pngData())
        defer { UIPasteboard.general.items = [] }
        UIPasteboard.general.setData(png, forPasteboardType: UTType.png.identifier)
        let pasted = await pastedProfileImage()
        let preview = try XCTUnwrap(pasted)
        XCTAssertLessThanOrEqual(preview.count, 12500)
        let request = try XCTUnwrap(previewRequest(preview))
        let decoded = await loadPicture(request, in: appPictureScope)
        let image = try XCTUnwrap(decoded?.image)
        XCTAssertEqual(image.size.width, image.size.height)
        UIPasteboard.general.setData(Data([0xFF, 0xD8, 0xFF, 0xD9]), forPasteboardType: UTType.jpeg.identifier)
        AlertManager.shared.presentAlert = false
        AlertManager.shared.alertView = nil
        let broken = await pastedProfileImage()
        XCTAssertNil(broken)
        let alerted = await waitUntil(10) { AlertManager.shared.alertView != nil }
        XCTAssertTrue(alerted, "presentAlert \(AlertManager.shared.presentAlert)")
        AlertManager.shared.presentAlert = false
        UIPasteboard.general.setData(Data([0, 0, 1, 0, 1, 0]) + Data(count: 16), forPasteboardType: UTType.ico.identifier)
        AlertManager.shared.alertView = nil
        let unknownFormat = await pastedProfileImage()
        XCTAssertNil(unknownFormat)
        let unknownFormatAlerted = await waitUntil(10) { AlertManager.shared.alertView != nil }
        XCTAssertTrue(unknownFormatAlerted, "presentAlert \(AlertManager.shared.presentAlert)")
        AlertManager.shared.presentAlert = false
    }

    func testLinkPicturePreparedAsAPreviewFromItsData() throws {
        let jpeg = try XCTUnwrap(picture(CGSize(width: 1600, height: 900), .cyan).jpegData(compressionQuality: 0.9))
        let preview = try XCTUnwrap(linkPicturePreview(jpeg))
        XCTAssertLessThanOrEqual(preview.count, 14000)
        let size = try XCTUnwrap(decodedPreview(preview)?.size)
        XCTAssertEqual(size.width / size.height, 16 / 9, accuracy: 0.05)
        XCTAssertNil(linkPicturePreview(Data([0xFF, 0xD8, 0xFF, 0xD9])))
    }

    func testSendAsFileSharesTheOfferedPictureFile() {
        let model = ShareModel()
        let file = CryptoFile(filePath: "large.jpg", cryptoArgs: nil)
        model.tooLargePicture = file
        model.sendAsFile(file)
        XCTAssertNil(model.tooLargePicture)
        guard case let .data(sent)? = model.sharedContent else { return XCTFail("not sent as a file") }
        XCTAssertEqual(sent.filePath, "large.jpg")
        XCTAssertFalse(model.bottomBar.isLoading)
    }

    func testWallpaperOfPreparedBytesAndOfAnAnimationsFirstFrame() throws {
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let jpeg = try file("wallpaper.jpg", XCTUnwrap(picture(CGSize(width: 640, height: 480), .green).jpegData(compressionQuality: 0.9)))
        let prepared = try XCTUnwrap(UploadContent.loadImageFileFromURL(url: jpeg, maxSize: MAX_WALLPAPER_SIZE))
        guard case let .preparedImage(data?, _) = prepared else { return XCTFail("not prepared") }
        let saved = try XCTUnwrap(saveWallpaper(prepared))
        defer { removeWallpaperFile(fileName: saved) }
        XCTAssertEqual(try Data(contentsOf: XCTUnwrap(getWallpaperFilePath(saved))), data)
        let animation = try XCTUnwrap(UploadContent.loadImageFileFromURL(url: file("wallpaper.gif", animatedGif()), maxSize: MAX_WALLPAPER_SIZE))
        guard case let .animatedImage(copy, _) = animation else { return XCTFail("not an animation") }
        let frame = try XCTUnwrap(saveWallpaper(animation))
        defer { removeWallpaperFile(fileName: frame) }
        XCTAssertEqual(try loadPickedImage(XCTUnwrap(getWallpaperFilePath(frame)).path)?.size, CGSize(width: 32, height: 32))
        XCTAssertFalse(FileManager.default.fileExists(atPath: copy.path))
    }

    func testWallpaperOfAPickedHeicIsShown() throws {
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let heic = try file("wallpaper.heic", heicData(picture(CGSize(width: 64, height: 48), .green)))
        let picked = try XCTUnwrap(UploadContent.loadImageFileFromURL(url: heic, maxSize: MAX_WALLPAPER_SIZE))
        guard case .simpleImage = picked else { return XCTFail("not converted by the platform") }
        let saved = try XCTUnwrap(saveWallpaper(picked))
        defer { removeWallpaperFile(fileName: saved) }
        let stored = try Data(contentsOf: XCTUnwrap(getWallpaperFilePath(saved)))
        XCTAssertTrue(ImageFileType.jpeg.matches(stored) || ImageFileType.png.matches(stored))
        XCTAssertEqual(try loadPickedImage(XCTUnwrap(getWallpaperFilePath(saved)).path)?.size, CGSize(width: 64, height: 48))
    }

    func testWallpaperOfAnUnsupportedFormatIsNotShown() throws {
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let name = "unsupported-\(UUID().uuidString).heic"
        let path = try XCTUnwrap(getWallpaperFilePath(name))
        try heicData(picture(CGSize(width: 64, height: 48), .green)).write(to: path)
        defer { removeWallpaperFile(fileName: name) }
        XCTAssertNotNil(UIImage(contentsOfFile: path.path))
        guard case .unsupported = openPicture(.file(path.path, nil), origin: .own) else { return XCTFail("not unsupported") }
        XCTAssertNil(loadPickedImage(path.path))
    }

    func testImportedThemeKeepsTheWallpaperFileName() {
        let names = ["../files/received.jpg", "wallpaper.jpg", "a/b/c.png", "..", ".", "", "/", "../.."]
        XCTAssertEqual(names.map { ThemeWallpaper(imageFile: $0).importFromString().imageFile }, ["received.jpg", "wallpaper.jpg", "c.png", nil, nil, nil, nil, nil])
    }

    func testStoredWallpaperPathResolvesInsideTheWallpaperDirectory() throws {
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let name = "stored-\(UUID().uuidString).jpg"
        let inside = getWallpaperDirectory().appendingPathComponent(name)
        let outside = getWallpaperDirectory().deletingLastPathComponent().appendingPathComponent(name)
        try XCTUnwrap(picture(CGSize(width: 64, height: 48), .green).jpegData(compressionQuality: 0.9)).write(to: outside)
        defer { removeFile(outside) }
        XCTAssertEqual(getWallpaperFilePath("../\(name)"), inside)
        XCTAssertEqual(getWallpaperFilePath("a/b/\(name)"), inside)
        XCTAssertNil(try loadPickedImage(XCTUnwrap(getWallpaperFilePath("../\(name)")).path))
        XCTAssertEqual(["", ".", "..", "/", "a/..", "../.."].map(getWallpaperFilePath), [nil, nil, nil, nil, nil, nil])
    }

    @MainActor
    func testWallpaperLoadsOffTheMainThread() throws {
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let name = try XCTUnwrap(saveWallpaperFile(data: XCTUnwrap(picture(CGSize(width: 64, height: 48), .green).jpegData(compressionQuality: 0.9))))
        var loaded = false
        let imageLoaded = WallpaperType.imageLoaded
        WallpaperType.imageLoaded = { loaded = true }
        defer {
            WallpaperType.imageLoaded = imageLoaded
            removeWallpaperFile(fileName: name)
        }
        let wallpaper = WallpaperType.image(name, 1, .fill)
        XCTAssertNil(wallpaper.uiImage)
        let deadline = Date.now.addingTimeInterval(5)
        while !loaded && Date.now < deadline {
            RunLoop.main.run(until: Date.now.addingTimeInterval(0.05))
        }
        XCTAssertTrue(loaded)
        XCTAssertEqual(wallpaper.uiImage?.size, CGSize(width: 64, height: 48))
    }

    @MainActor
    func testSixthAnimationShowsItsFirstFrame() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let gif = try animatedGif()
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let names = (0..<6).map { "playing-\($0)-\(UUID().uuidString).gif" }
        defer { names.forEach(removeFile) }
        let views = try names.enumerated().map { (i, name) -> AnimatedImageView in
            try gif.write(to: getAppFilePath(name))
            let picture = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: Int64(9100 + i), fileName: name, filePath: name)))
            return AnimatedImageView(picture: picture, contentMode: .scaleAspectFit, scope: appPictureScope)
        }
        let window = UIWindow(windowScene: windowScene)
        window.frame = CGRect(x: 0, y: 0, width: 320, height: 64)
        window.isHidden = false
        defer {
            window.isHidden = true
            views.forEach { $0.removeFromSuperview() }
        }
        let firstFrames = views.map { shownImage($0) }
        for (i, view) in views.enumerated() {
            view.frame = CGRect(x: i * 50, y: 0, width: 48, height: 48)
            window.addSubview(view)
        }
        XCTAssertTrue(runLoopUntil(10) { zip(views.prefix(5), firstFrames).allSatisfy { shownImage($0) !== $1 } })
        XCTAssertTrue(shownImage(views[5]) === firstFrames[5])
        views[0].removeFromSuperview()
        XCTAssertTrue(runLoopUntil(10) { shownImage(views[5]) !== firstFrames[5] })
        window.addSubview(views[0])
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        XCTAssertTrue(shownImage(views[0]) === firstFrames[0])
    }

    @MainActor
    func testStoppedAnimationClosesItsPicture() throws {
        XCTAssertEqual(try closesWhileShownAndAfterRemoval(animatedGif(delays: [60, 0.5]), fileId: 9300, closedWhileShown: false), [0, 1])
    }

    @MainActor
    func testEndedAnimationClosesItsPicture() throws {
        XCTAssertEqual(try closesWhileShownAndAfterRemoval(twoFrameGif(loops: 1), fileId: 9301, closedWhileShown: true), [1, 1])
        XCTAssertEqual(try closesWhileShownAndAfterRemoval(twoFrameGif(loops: 0), fileId: 9302, failingFrame: 2, closedWhileShown: true), [1, 1])
    }

    @MainActor
    private func closesWhileShownAndAfterRemoval(_ gif: Data, fileId: Int64, failingFrame: Int? = nil, closedWhileShown: Bool) throws -> [Int] {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "closed-\(UUID().uuidString).gif"
        try gif.write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let picture = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: fileId, fileName: name, filePath: name)))
        let lock = NSLock()
        var closed = 0
        func closes() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return closed
        }
        let close = chatImageClose
        chatImageClose = { handle in
            lock.lock()
            closed += 1
            lock.unlock()
            close(handle)
        }
        defer { chatImageClose = close }
        var frames = 0
        let next = chatImageNextFrame
        chatImageNextFrame = { image, pixels, rowBytes, height, bgra in
            frames += 1
            return frames == failingFrame ? -1 : next(image, pixels, rowBytes, height, bgra)
        }
        defer { chatImageNextFrame = next }
        let view = AnimatedImageView(picture: picture, contentMode: .scaleAspectFit, scope: appPictureScope)
        let window = UIWindow(windowScene: windowScene)
        window.frame = CGRect(x: 0, y: 0, width: 64, height: 64)
        window.isHidden = false
        defer { window.isHidden = true }
        window.addSubview(view)
        if closedWhileShown {
            XCTAssertTrue(runLoopUntil(10) { closes() > 0 })
        }
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        let whileShown = closes()
        view.removeFromSuperview()
        XCTAssertTrue(runLoopUntil(10) { closes() > 0 })
        RunLoop.main.run(until: Date.now.addingTimeInterval(1))
        return [whileShown, closes()]
    }

    @MainActor
    func testRefusedAnimationIsNotOpenedAgain() throws {
        XCTAssertEqual(try animationOpens(status: 5, fileId: 9303), 2)
        XCTAssertEqual(try animationOpens(status: 2, fileId: 9304), 1)
    }

    @MainActor
    private func animationOpens(status: Int32, fileId: Int64) throws -> Int {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "refused-\(UUID().uuidString).gif"
        try animatedGif().write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let picture = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: fileId, fileName: name, filePath: name)))
        let lock = NSLock()
        var opens = 0
        func opened() -> Int {
            lock.lock()
            defer { lock.unlock() }
            return opens
        }
        let path = getAppFilePath(name).path
        let open = chatImageOpen
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            guard let source, String(cString: source) == path else { return open(source, key, nonce, origin, width, height, info) }
            lock.lock()
            opens += 1
            lock.unlock()
            info?.pointee.status = status
            return nil
        }
        defer { chatImageOpen = open }
        let view = AnimatedImageView(picture: picture, contentMode: .scaleAspectFit, scope: PictureScope())
        let window = UIWindow(windowScene: windowScene)
        window.frame = CGRect(x: 0, y: 0, width: 64, height: 64)
        window.isHidden = false
        defer { window.isHidden = true }
        window.addSubview(view)
        XCTAssertTrue(runLoopUntil(10) { opened() == 1 })
        view.removeFromSuperview()
        window.addSubview(view)
        _ = runLoopUntil(1) { opened() > 1 }
        view.removeFromSuperview()
        return opened()
    }

    @MainActor
    func testAnimationRestartsWhenTheAppReturnsToTheForeground() throws {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let name = "foreground-\(UUID().uuidString).gif"
        try animatedGif().write(to: getAppFilePath(name))
        defer { removeFile(name) }
        let picture = try XCTUnwrap(decodedPicture(CIFile.getSample(fileId: 9305, fileName: name, filePath: name)))
        let view = AnimatedImageView(picture: picture, contentMode: .scaleAspectFit, scope: appPictureScope)
        let window = UIWindow(windowScene: windowScene)
        window.frame = CGRect(x: 0, y: 0, width: 64, height: 64)
        window.isHidden = false
        defer {
            view.removeFromSuperview()
            window.isHidden = true
        }
        window.addSubview(view)
        let first = shownImage(view)
        XCTAssertTrue(runLoopUntil(10) { shownImage(view) !== first })
        NotificationCenter.default.post(name: UIApplication.didEnterBackgroundNotification, object: nil)
        let stopped = shownImage(view)
        RunLoop.main.run(until: Date.now.addingTimeInterval(1.5))
        XCTAssertTrue(shownImage(view) === stopped)
        NotificationCenter.default.post(name: UIApplication.willEnterForegroundNotification, object: nil)
        XCTAssertTrue(runLoopUntil(10) { shownImage(view) !== stopped })
    }

    @MainActor
    func testMarkdownPicturesCountAttempts() async throws {
        let large = "data:image/png;base64," + (try grayPng(width: 2000, height: 1000)).base64EncodedString()
        let small = "data:image/jpeg;base64," + (try XCTUnwrap(picture(CGSize(width: 8, height: 8), .orange).jpegData(compressionQuality: 0.5))).base64EncodedString()
        func markdown(_ uri: String, _ count: Int) -> String {
            String(repeating: "![p](\(uri))\n\n", count: count)
        }
        XCTAssertLessThan("![p](\(large))".count, 15_000)
        let lock = NSLock()
        var opens = 0
        var frames = 0
        func counts() -> [Int] {
            lock.lock()
            defer { lock.unlock() }
            return [opens, frames]
        }
        let open = chatImageOpen
        let next = chatImageNextFrame
        defer {
            chatImageOpen = open
            chatImageNextFrame = next
        }
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source).hasPrefix("data:image/png;base64,") {
                lock.lock()
                opens += 1
                lock.unlock()
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        chatImageNextFrame = { _, _, _, _, _ in
            lock.lock()
            frames += 1
            lock.unlock()
            return -1
        }
        _ = try await shownMarkdownHTML(markdown(large, 8))
        XCTAssertEqual(counts(), [12, 8])
        lock.lock()
        opens = 0
        lock.unlock()
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source).hasPrefix("data:image/jpeg;base64,") {
                lock.lock()
                opens += 1
                lock.unlock()
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        _ = try await shownMarkdownHTML(markdown(small, 150))
        XCTAssertEqual(counts().first, 200)
    }

    @MainActor
    func testMarkdownFileWaitsOnePauseForItsRefusedPictures() async throws {
        let uri = "data:image/jpeg;base64," + (try XCTUnwrap(picture(CGSize(width: 8, height: 8), .orange).jpegData(compressionQuality: 0.5))).base64EncodedString()
        let markdown = String(repeating: "![p](\(uri))\n\n", count: 5)
        let lock = NSLock()
        var opens: [UInt64] = []
        let open = chatImageOpen
        defer { chatImageOpen = open }
        chatImageOpen = { source, key, nonce, origin, width, height, info in
            if let source, String(cString: source).hasPrefix("data:image/jpeg;base64,") {
                lock.lock()
                opens.append(DispatchTime.now().uptimeNanoseconds)
                lock.unlock()
                info?.pointee.status = 2
                return nil
            }
            return open(source, key, nonce, origin, width, height, info)
        }
        _ = try await shownMarkdownHTML(markdown)
        lock.lock()
        let times = opens
        lock.unlock()
        XCTAssertEqual(times.count, 10)
        let elapsed = Double((times.last ?? 0) - (times.first ?? 0)) / 1_000_000_000
        XCTAssertGreaterThanOrEqual(elapsed, 0.3)
        XCTAssertLessThan(elapsed, 0.6)
    }

    func testReplacedSignalHandler() throws {
        let jpeg = try file("handler.jpg", XCTUnwrap(picture(CGSize(width: 8, height: 8), .red).jpegData(compressionQuality: 0.9)))
        XCTAssertEqual(statusWithIgnored(nil, jpeg), 0)
        XCTAssertEqual(statusWithIgnored(SIGSEGV, jpeg), 5)
        XCTAssertEqual(statusWithIgnored(SIGUSR1, jpeg), 5)
        XCTAssertEqual(statusWithIgnored(nil, jpeg), 0)
    }

    func testSharedPictureOverMemoryLeft() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let jpeg = try file("shared.jpg", XCTUnwrap(picture(CGSize(width: 1280, height: 960), .orange).jpegData(compressionQuality: 0.9)))
        var offered: CryptoFile?
        let refused = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: jpeg)), User.sampleData.profile, shareMemoryMB: 17) { offered = $0 }
        guard case let .failure(alert) = refused else { return XCTFail("not refused") }
        XCTAssertEqual(alert.title, "Picture is too large")
        let file = try XCTUnwrap(offered)
        XCTAssertTrue(FileManager.default.fileExists(atPath: getAppFilePath(file.filePath).path))
        XCTAssertTrue(file.filePath.hasPrefix("IMG_"), file.filePath)
        removeFile(file.filePath)
        let shared = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: jpeg)), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("refused") }
        guard case let .success(.image(preview, sent)) = shared else { return XCTFail("not prepared") }
        XCTAssertTrue(preview.hasPrefix("data:image/jpg;base64,"))
        removeFile(sent.filePath)
    }

    func testSharedImageArchiveOfferedUnderTheExtensionOfItsPicture() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let image = try XCTUnwrap(UIImage(data: XCTUnwrap(picture(CGSize(width: 1280, height: 960), .orange).pngData())))
        var offered: CryptoFile?
        let shared = await getSharedContent(NSItemProvider(item: image, typeIdentifier: UTType.image.identifier), User.sampleData.profile, shareMemoryMB: 17) { offered = $0 }
        guard case let .failure(alert) = shared else { return XCTFail("not refused: \(sharedOutcome(shared))") }
        XCTAssertEqual(alert.title, "Picture is too large")
        let file = try XCTUnwrap(offered)
        let bytes = try getFileData(getAppFilePath(file.filePath), file.cryptoArgs)
        removeFile(file.filePath)
        XCTAssertEqual(pictureFormat(bytes), "PNG")
        XCTAssertTrue(file.filePath.hasPrefix("IMG_"), file.filePath)
        XCTAssertEqual((file.filePath as NSString).pathExtension, "png")
    }

    func testSharedScreenshotWithoutAFile() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let png = try XCTUnwrap(picture(CGSize(width: 640, height: 480), .orange).pngData())
        let provider = NSItemProvider()
        provider.registerDataRepresentation(forTypeIdentifier: UTType.png.identifier, visibility: .all) { completion in
            completion(png, nil)
            return nil
        }
        let shared = await getSharedContent(provider, User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("refused") }
        guard case let .success(.image(preview, sent)) = shared else { return XCTFail("not prepared") }
        XCTAssertTrue(preview.hasPrefix("data:image/jpg;base64,"))
        removeFile(sent.filePath)
    }

    func testSharedScreenshotObject() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let provider = NSItemProvider(object: picture(CGSize(width: 640, height: 480), .orange))
        let shared = await getSharedContent(provider, User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("refused") }
        guard case let .success(.image(preview, sent)) = shared else { return XCTFail("not prepared: \(provider.registeredTypeIdentifiers)") }
        XCTAssertTrue(preview.hasPrefix("data:image/jpg;base64,"))
        removeFile(sent.filePath)
    }

    func testSharedImageArchiveSentAsItsPictureFile() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let rendered = picture(CGSize(width: 640, height: 480), .orange)
        let inputs: [(String, Data)] = [
            ("png", try XCTUnwrap(rendered.pngData())),
            ("jpg", try XCTUnwrap(rendered.jpegData(compressionQuality: 0.9))),
            ("heic", try heicData(rendered))
        ]
        for (ext, data) in inputs {
            let image = try XCTUnwrap(UIImage(data: data))
            let archive = try await archivedImage(image)
            let held = try XCTUnwrap(archivedPictureData(archive))
            print("archive of a UIImage from \(ext) data of \(data.count) bytes: \(archive.count) bytes, UIImageData \(pictureFormat(held)) of \(held.count) bytes, equal to the input: \(held == data)")
            let asArchive = await getSharedContent(NSItemProvider(item: image, typeIdentifier: UTType.image.identifier), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
            let asFile = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: file("archived.\(ext)", data))), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
            XCTAssertEqual(sharedOutcome(asArchive), sharedOutcome(asFile), ext)
            guard case let .success(.image(_, sent)) = asArchive else { return XCTFail("not prepared from \(ext): \(sharedOutcome(asArchive))") }
            var sentFile = CIFile.getSample(fileId: 9700, fileName: sent.filePath, filePath: sent.filePath)
            sentFile.fileSource = sent
            let sentRequest = try XCTUnwrap(pictureRequest(sentFile))
            let decoded = await loadPicture(sentRequest, in: appPictureScope)
            let frame = try XCTUnwrap(decoded?.image.cgImage)
            let input = try XCTUnwrap(image.cgImage)
            XCTAssertEqual(frame.width, input.width, ext)
            XCTAssertEqual(frame.height, input.height, ext)
            let difference = largestDifference(rgba(frame), rgba(input))
            print("archive of a UIImage from \(ext) data: the sent picture differs from the input by at most \(difference) of 255")
            XCTAssertLessThanOrEqual(difference, 8, ext)
            for shared in [asArchive, asFile] {
                if case let .success(content) = shared, let sent = content.cryptoFile { removeFile(sent.filePath) }
            }
        }
    }

    func testSharedImageArchiveWithoutItsPictureRefused() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let archive = try await archivedImage(picture(CGSize(width: 640, height: 480), .orange))
        var plist = try XCTUnwrap(PropertyListSerialization.propertyList(from: archive, format: nil) as? [String: Any])
        var objects = try XCTUnwrap(plist["$objects"] as? [Any])
        let i = try XCTUnwrap(objects.firstIndex { ($0 as? [String: Any])?["UIImageData"] != nil })
        var image = try XCTUnwrap(objects[i] as? [String: Any])
        let reference = try XCTUnwrap(image["UIImageData"])
        image["UIImageData"] = nil
        objects[i] = image
        plist["$objects"] = objects
        let withoutData = try PropertyListSerialization.data(fromPropertyList: plist, format: .binary, options: 0)
        image["UIImageData"] = reference
        objects[i] = image
        plist["$objects"] = objects
        let xml = String(decoding: try PropertyListSerialization.data(fromPropertyList: plist, format: .xml, options: 0), as: UTF8.self)
        let key = try XCTUnwrap(xml.range(of: "<key>UIImageData</key>"))
        let start = try XCTUnwrap(xml.range(of: "<integer>", range: key.upperBound..<xml.endIndex))
        let end = try XCTUnwrap(xml.range(of: "</integer>", range: start.upperBound..<xml.endIndex))
        let edited = xml.replacingCharacters(in: start.upperBound..<end.lowerBound, with: "\(objects.count)")
        let outOfRangePlist = try XCTUnwrap(PropertyListSerialization.propertyList(from: Data(edited.utf8), format: nil) as? [String: Any])
        let outOfRangeImage = try XCTUnwrap((outOfRangePlist["$objects"] as? [Any])?[i] as? [String: Any])
        XCTAssertTrue(String(describing: try XCTUnwrap(outOfRangeImage["UIImageData"])).hasPrefix("<CFKeyedArchiverUID "))
        let outOfRange = try PropertyListSerialization.data(fromPropertyList: outOfRangePlist, format: .binary, options: 0)
        let c = try XCTUnwrap(objects.firstIndex { ($0 as? [String: Any])?["$classname"] as? String == "UIImage" })
        objects[c] = ["$classname": "UIColor", "$classes": ["UIColor", "NSObject"]] as [String: Any]
        plist["$objects"] = objects
        let otherClass = try PropertyListSerialization.data(fromPropertyList: plist, format: .binary, options: 0)
        for crafted in [withoutData, outOfRange, otherClass] {
            XCTAssertNil(archivedPictureData(crafted))
            let provider = NSItemProvider()
            provider.registerDataRepresentation(forTypeIdentifier: UTType.image.identifier, visibility: .all) { completion in
                completion(crafted, nil)
                return nil
            }
            let shared = await getSharedContent(provider, User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
            guard case let .failure(alert) = shared else { return XCTFail("not refused: \(sharedOutcome(shared))") }
            XCTAssertEqual(alert.title, "This picture format can't be added")
        }
    }

    private func archivedImage(_ image: UIImage) async throws -> Data {
        let provider = NSItemProvider(item: image, typeIdentifier: UTType.image.identifier)
        let data: Data? = await withCheckedContinuation { cont in
            let _ = provider.loadDataRepresentation(forTypeIdentifier: UTType.image.identifier) { data, _ in cont.resume(returning: data) }
        }
        return try XCTUnwrap(data)
    }

    private func heicData(_ image: UIImage) throws -> Data {
        let data = NSMutableData()
        let destination = try XCTUnwrap(CGImageDestinationCreateWithData(data, UTType.heic.identifier as CFString, 1, nil))
        CGImageDestinationAddImage(destination, try XCTUnwrap(image.cgImage), nil)
        XCTAssertTrue(CGImageDestinationFinalize(destination))
        return data as Data
    }

    private func pictureFormat(_ data: Data) -> String {
        let bytes = [UInt8](data.prefix(12))
        if bytes.starts(with: [0x89, 0x50, 0x4E, 0x47]) { return "PNG" }
        if bytes.starts(with: [0xFF, 0xD8, 0xFF]) { return "JPEG" }
        if bytes.count == 12 && bytes[4..<8].elementsEqual("ftyp".utf8) { return "ISO media " + String(decoding: bytes[8..<12], as: UTF8.self) }
        return "unknown, first bytes " + bytes.map { String(format: "%02x", $0) }.joined(separator: " ")
    }

    private func sharedOutcome(_ shared: Result<SharedContent, ErrorAlert>) -> String {
        switch shared {
        case .success(.image): "picture"
        case .success: "other content"
        case let .failure(alert): "refused: \(alert.title)"
        }
    }

    private func rgba(_ image: CGImage) -> [UInt8] {
        var rgba = [UInt8](repeating: 0, count: image.width * image.height * 4)
        rgba.withUnsafeMutableBytes { buffer in
            CGContext(data: buffer.baseAddress, width: image.width, height: image.height, bitsPerComponent: 8, bytesPerRow: image.width * 4, space: CGColorSpaceCreateDeviceRGB(), bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue)?
                .draw(image, in: CGRect(x: 0, y: 0, width: image.width, height: image.height))
        }
        return rgba
    }

    private func largestDifference(_ a: [UInt8], _ b: [UInt8]) -> Int {
        guard a.count == b.count else { return 255 }
        var largest = 0
        for i in a.indices {
            largest = max(largest, abs(Int(a[i]) - Int(b[i])))
        }
        return largest
    }

    func testSharedPictureInAnUnknownFormatShowsTheFormatAlert() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        let ico = try file("shared.ico", Data([0, 0, 1, 0, 1, 0]) + Data(count: 16))
        let shared = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: ico)), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
        guard case let .failure(alert) = shared else { return XCTFail("not refused: \(sharedOutcome(shared))") }
        XCTAssertEqual(alert.title, "This picture format can't be added")
        XCTAssertEqual(alert.message, "Save the picture as a file and attach it.")
    }

    func testSharedPictureOverTheFileSizeLimit() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        let large = FileManager.default.temporaryDirectory.appendingPathComponent("large-\(UUID().uuidString).gif")
        XCTAssertTrue(FileManager.default.createFile(atPath: large.path, contents: nil))
        defer { try? FileManager.default.removeItem(at: large) }
        let handle = try FileHandle(forWritingTo: large)
        try handle.truncate(atOffset: UInt64(MAX_FILE_SIZE_XFTP) + 1)
        try handle.close()
        let prepare = chatPrepareImage
        defer { chatPrepareImage = prepare }
        for result in [nil, #"{"animationBeyondOthers":{"preview":"data:image/jpg;base64,"}}"#] {
            if let result { chatPrepareImage = { _, _, _ in strdup(result) } }
            let shared = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: large)), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
            guard case let .failure(alert) = shared else { return XCTFail("not refused") }
            XCTAssertEqual(alert.title, "Large file!")
        }
    }

    func testSharedAnimationSentAsAPictureWithItsBytes() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let gif = try animatedGif()
        let shared = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: file("shared.gif", gif))), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
        guard case let .success(.image(_, sent)) = shared else { return XCTFail("not a picture: \(sharedOutcome(shared))") }
        defer { removeFile(sent.filePath) }
        XCTAssertTrue(sent.filePath.hasPrefix("IMG_") && sent.filePath.hasSuffix(".gif"), sent.filePath)
        XCTAssertEqual(try getFileData(getAppFilePath(sent.filePath), sent.cryptoArgs), gif)
    }

    func testSharedAnimationBeyondOthersLimitsSentAsItsFile() async throws {
        try XCTSkipUnless(hasChatCtrl(), "chat controller not initialized")
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        let gif = twoFrameGif(loops: 0, side: 4400)
        let name = "shared-beyond-\(UUID().uuidString).gif"
        let shared = await getSharedContent(try XCTUnwrap(NSItemProvider(contentsOf: file(name, gif))), User.sampleData.profile, shareMemoryMB: 512) { _ in XCTFail("offered") }
        guard case let .success(.data(sent)) = shared else { return XCTFail("not a file: \(sharedOutcome(shared))") }
        defer { removeFile(sent.filePath) }
        XCTAssertTrue(sent.filePath.hasPrefix("IMG_") && sent.filePath.hasSuffix(".gif"), sent.filePath)
        XCTAssertEqual(try getFileData(getAppFilePath(sent.filePath), sent.cryptoArgs), gif)
    }

    func testShareExtensionStartsChatReadingPictureSizes() {
        let send = sendSimpleXCmdStr
        defer { sendSimpleXCmdStr = send }
        var sent: [String] = []
        sendSimpleXCmdStr = { cmd, _, _ in
            sent.append(cmd)
            return nil
        }
        XCTAssertThrowsError(try apiStartChat())
        XCTAssertEqual(sent, ["/_start main=off snd_files=on media_sizes=on"])
    }

    func testFrameTiming() {
        XCTAssertEqual([0, 10, 11, 20, 500].map(frameDuration), [100, 100, 20, 20, 500])
        XCTAssertEqual([0, 2, 70].map { frameWait(70, $0) }, [70, 70, 70])
        XCTAssertEqual([85, 500, 1000].map { frameWait(20, $0) }, [85, 500, 1000])
        XCTAssertEqual([30_000, 8 * 60 * 60 * 1000].map { frameWait(20, $0) }, [1000, 1000])
        XCTAssertEqual(frameWait(5000, 30_000), 5000)
    }

    func testSlowFramesStopTheAnimation() {
        func stops(_ debt: Int) -> Bool { animationStops(debt: debt, costMs: 0, lastFrame: false, loopsLeft: 0) }
        let oneSlow = slowFrameDebt(0, tooSlow: true)
        XCTAssertFalse(stops(oneSlow))
        XCTAssertTrue(stops(slowFrameDebt(oneSlow, tooSlow: true)))
        XCTAssertEqual((0..<4).reduce(oneSlow) { debt, _ in slowFrameDebt(debt, tooSlow: false) }, 0)
        var debt = 0
        var frames = 0
        while !stops(debt) && frames < 100 {
            debt = slowFrameDebt(debt, tooSlow: frames % 2 == 0)
            frames += 1
        }
        XCTAssertEqual(frames, 5)
        let cheap = (0..<1000).reduce(0) { debt, _ in slowFrameDebt(debt, tooSlow: false) }
        XCTAssertEqual(cheap, 0)
        XCTAssertTrue(stops(slowFrameDebt(slowFrameDebt(cheap, tooSlow: true), tooSlow: true)))
    }

    func testAnimationStopsAfterAStallAndAfterItsLastLoop() {
        XCTAssertFalse(animationStops(debt: 0, costMs: 1000, lastFrame: false, loopsLeft: 0))
        XCTAssertTrue(animationStops(debt: 0, costMs: 1001, lastFrame: false, loopsLeft: 0))
        XCTAssertTrue(animationStops(debt: 0, costMs: 0, lastFrame: true, loopsLeft: 1))
        XCTAssertFalse(animationStops(debt: 0, costMs: 0, lastFrame: false, loopsLeft: 1))
        XCTAssertFalse(animationStops(debt: 0, costMs: 0, lastFrame: true, loopsLeft: 2))
        XCTAssertFalse(animationStops(debt: 0, costMs: 0, lastFrame: true, loopsLeft: 0))
    }

    private func statusWithIgnored(_ signal: Int32?, _ jpeg: URL) -> Int32 {
        var ignore = sigaction()
        ignore.__sigaction_u.__sa_handler = SIG_IGN
        var saved = sigaction()
        if let signal { XCTAssertEqual(sigaction(signal, &ignore, &saved), 0) }
        var info = chat_image_info()
        let image = open(jpeg.path, origin: 1, &info)
        if let signal { XCTAssertEqual(sigaction(signal, &saved, nil), 0) }
        if let image { chat_image_close(image) }
        return info.status
    }

    private func shownImage(_ view: AnimatedImageView) -> UIImage? {
        (view.subviews.first as? UIImageView)?.image
    }

    private func open(_ source: String, origin: Int32, _ info: inout chat_image_info, box: Int32 = 4320) -> UnsafeMutableRawPointer? {
        var cSource = source.cString(using: .utf8)!
        return chat_image_open(&cSource, nil, nil, origin, box, box, &info)
    }

    private func prepared(_ path: String, _ options: String) -> String {
        var cPath = path.cString(using: .utf8)!
        var cOptions = options.cString(using: .utf8)!
        return fromCString(chat_prepare_image(&cPath, -1, &cOptions))
    }

    private func picture(_ size: CGSize, _ color: UIColor) -> UIImage {
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        format.opaque = true
        format.preferredRange = .standard
        return UIGraphicsImageRenderer(size: size, format: format).image { ctx in
            color.setFill()
            ctx.fill(CGRect(origin: .zero, size: size))
        }
    }

    private func grayPng(width: Int, height: Int) throws -> Data {
        let context = try XCTUnwrap(CGContext(data: nil, width: width, height: height, bitsPerComponent: 8, bytesPerRow: 0, space: CGColorSpaceCreateDeviceGray(), bitmapInfo: CGImageAlphaInfo.none.rawValue))
        context.setFillColor(gray: 0.5, alpha: 1)
        context.fill(CGRect(x: 0, y: 0, width: width, height: height))
        let data = NSMutableData()
        let destination = try XCTUnwrap(CGImageDestinationCreateWithData(data, "public.png" as CFString, 1, nil))
        CGImageDestinationAddImage(destination, try XCTUnwrap(context.makeImage()), nil)
        XCTAssertTrue(CGImageDestinationFinalize(destination))
        return data as Data
    }

    private func noise(_ size: CGSize) -> UIImage {
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        format.opaque = true
        format.preferredRange = .standard
        return UIGraphicsImageRenderer(size: size, format: format).image { ctx in
            for y in stride(from: 0, to: size.height, by: 4) {
                for x in stride(from: 0, to: size.width, by: 4) {
                    UIColor(red: .random(in: 0...1), green: .random(in: 0...1), blue: .random(in: 0...1), alpha: 1).setFill()
                    ctx.fill(CGRect(x: x, y: y, width: 4, height: 4))
                }
            }
        }
    }

    private func animatedGif(delays: [Double] = [0.5, 0.5, 0.5], size: CGSize = CGSize(width: 32, height: 32)) throws -> Data {
        let data = NSMutableData()
        let destination = try XCTUnwrap(CGImageDestinationCreateWithData(data, "com.compuserve.gif" as CFString, delays.count, nil))
        CGImageDestinationSetProperties(destination, [kCGImagePropertyGIFDictionary as String: [kCGImagePropertyGIFLoopCount as String: 0]] as CFDictionary)
        for (color, delay) in zip([UIColor.red, .green, .blue], delays) {
            let frame = try XCTUnwrap(picture(size, color).cgImage)
            CGImageDestinationAddImage(destination, frame, [kCGImagePropertyGIFDictionary as String: [kCGImagePropertyGIFDelayTime as String: delay]] as CFDictionary)
        }
        XCTAssertTrue(CGImageDestinationFinalize(destination))
        return data as Data
    }

    private func twoFrameGif(loops: UInt8, side: UInt16 = 1) -> Data {
        let size = [UInt8(side & 0xFF), UInt8(side >> 8)]
        let header: [UInt8] = Array("GIF89a".utf8) + size + size + [0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0xFF, 0xFF, 0xFF]
        let netscape: [UInt8] = [0x21, 0xFF, 0x0B] + Array("NETSCAPE2.0".utf8) + [0x03, 0x01, loops, 0x00, 0x00]
        let frame: [UInt8] = [0x21, 0xF9, 0x04, 0x00, 0x05, 0x00, 0x00, 0x00, 0x2C, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x01, 0x00, 0x00, 0x02, 0x02, 0x44, 0x01, 0x00]
        return Data(header + netscape + frame + frame + [0x3B])
    }

    private func file(_ name: String, _ data: Data) throws -> URL {
        let url = FileManager.default.temporaryDirectory.appendingPathComponent(name)
        try data.write(to: url)
        return url
    }

    private func fileAttachment(_ name: String, _ data: Data) -> NSAttributedString {
        let wrapper = FileWrapper(regularFileWithContents: data)
        wrapper.preferredFilename = name
        let attachment = NSTextAttachment()
        attachment.fileWrapper = wrapper
        return NSAttributedString(attachment: attachment)
    }
}

private final class SystemPasteCommand: UICommand {
    override var debugDescription: String { "<UICommand; Action: paste:>" }
}

private final class Renders: ObservableObject {
    @Published var count = 0
}

private struct Rerendered<Content: View>: View {
    @ObservedObject var renders: Renders
    @ViewBuilder let content: () -> Content

    var body: some View {
        VStack {
            Text("\(renders.count)")
            content()
        }
    }
}

private func decodedPreview(_ base64Encoded: String?) -> UIImage? {
    awaitedPicture(previewRequest(base64Encoded))?.image
}

private func decodedPicture(_ file: CIFile?, box: CGSize? = nil) -> LoadedPicture? {
    awaitedPicture(pictureRequest(file, box: box))
}

private func awaitedPicture(_ request: PictureRequest?) -> LoadedPicture? {
    guard let request else { return nil }
    let result = DecodedPicture()
    let done = DispatchSemaphore(value: 0)
    Task.detached {
        result.picture = await loadPicture(request, in: appPictureScope)
        done.signal()
    }
    _ = done.wait(timeout: .now() + 30)
    return result.picture
}

private final class DecodedPicture: @unchecked Sendable {
    var picture: LoadedPicture?
}

private let textureSide: Int32 = MTLCreateSystemDefaultDevice()?.supportsFamily(.apple3) == true ? 16384 : 8192

@MainActor
private protocol HostedRootView {
    var hostedRootView: Any { get }
}

extension UIHostingController: HostedRootView {
    fileprivate var hostedRootView: Any { rootView }
}

private func reflectedValue(_ value: Any, _ label: String) -> Any? {
    let mirror = Mirror(reflecting: value)
    if mirror.displayStyle == .class { return nil }
    for child in mirror.children {
        if child.label == label { return child.value }
        if let found = reflectedValue(child.value, label) { return found }
    }
    return nil
}
