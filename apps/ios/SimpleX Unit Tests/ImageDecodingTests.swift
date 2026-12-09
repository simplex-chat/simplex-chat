import XCTest
import SwiftUI
@testable import SimpleX
@testable import SimpleXChat

final class ImageDecodingTests: XCTestCase {
    private let api = chatImageAPI
    private let resize = (chatResizeImage, chatResizeImageUri, chatResizeImageFile, chatResizeImageFileUri)
    private let prepare = chatImagePrepare
    private var images = FakeImages(recording: [:])
    private var windows: [UIWindow] = []
    private var scrollViews: [EndlessScrollView<PictureRow>] = []

    override func setUpWithError() throws {
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
        images = FakeImages(recording: try recordedFrames())
        chatImageAPI = images.api
    }

    @MainActor
    override func tearDown() async throws {
        scrollViews.forEach { $0.updateItems([]) }
        for window in windows {
            window.isHidden = true
            window.rootViewController = nil
        }
        if !windows.isEmpty {
            try await Task.sleep(nanoseconds: 300_000_000)
        }
        scrollViews = []
        windows = []
        chatImageAPI = api
        (chatResizeImage, chatResizeImageUri, chatResizeImageFile, chatResizeImageFileUri) = resize
        chatImagePrepare = prepare
        images.requests.forEach(DecodedImages.shared.remove)
        XCTAssertEqual(images.openSessions, 0, "sessions left open after \(images.requests.count) opens")
        XCTAssertEqual(images.unrecorded, [], "opened without a recording")
    }

    func testDataURIIsDecodedByTheCore() async throws {
        let uri = try jpegURI()
        let decoded = await DecodedImages.shared.decode(base64ImageRequest(uri))
        let image = try XCTUnwrap(decoded?.image)
        XCTAssertEqual(image.size, CGSize(width: 32, height: 64))
        XCTAssertEqual(images.requests, [base64ImageRequest(uri)])
        XCTAssertEqual(images.closed, 1)
        XCTAssertTrue(cachedImageFromBase64(uri) === image)
        _ = await DecodedImages.shared.decode(base64ImageRequest(uri))
        XCTAssertEqual(images.requests.count, 1)
    }

    func testFramesHaveTheCorePixels() throws {
        let request = ImageRequest(.dataURI(try jpegURI()), maxWidth: 16, maxHeight: 16)
        guard case let .still(image) = decodeImage(request) else { return XCTFail("still") }
        XCTAssertEqual(image.size, CGSize(width: 8, height: 16))
        XCTAssertEqual(try pixels(image), images.recorded(request)?.frames.first?.bgra)
    }

    func testRefusedDataURIsHaveNoImage() async throws {
        let truncated = try truncatedJpegURI()
        let avif = try avifURI()
        guard case .refused? = await DecodedImages.shared.decode(base64ImageRequest(truncated)) else { return XCTFail("truncated JPEG") }
        guard case .unsupported? = await DecodedImages.shared.decode(base64ImageRequest(avif)) else { return XCTFail("AVIF") }
        XCTAssertNil(cachedImageFromBase64(truncated))
        XCTAssertNil(cachedImageFromBase64(avif))
    }

    func testAnimationIsDecodedAsItsFirstFrame() throws {
        let animation = try gifRequest()
        guard case let .animated(image) = decodeImage(animation) else { return XCTFail("animation") }
        XCTAssertEqual(image.size, CGSize(width: 4, height: 2))
        XCTAssertEqual(try pixels(image), images.recorded(animation)?.frames.first?.bgra)
        XCTAssertEqual(images.closed, 1)
    }

    func testPicturesHaveTheColourSpaceOfTheirProfile() throws {
        let p3Still = request()
        let p3Animation = request()
        images.add(p3Still.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: 0)], colourProfile: 1))
        images.add(p3Animation.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: 50), FakeFrame(duration: 50)], colourProfile: 1))
        XCTAssertEqual(decodeImage(p3Still).image?.cgImage?.colorSpace?.name, CGColorSpace.displayP3)
        XCTAssertEqual(decodeImage(p3Animation).image?.cgImage?.colorSpace?.name, CGColorSpace.displayP3)
        XCTAssertEqual(decodeImage(try gifRequest()).image?.cgImage?.colorSpace?.name, CGColorSpace.sRGB)
    }

    func testFirstFrameErrorRefusesTheImage() {
        let failed = request()
        images.add(failed.source, .animation(10, 10, [-1]))
        guard case .refused = decodeImage(failed) else { return XCTFail("first frame error") }
        XCTAssertEqual(images.closed, 1)
    }

    func testChatFileRequest() {
        let cryptoArgs = CryptoFileArgs(fileKey: "key", fileNonce: "nonce")
        let file = CIFile(fileId: 1, fileName: "image.jpg", fileSize: 100, fileSource: CryptoFile(filePath: "image.jpg", cryptoArgs: cryptoArgs), fileStatus: .rcvComplete, fileProtocol: .xftp)
        XCTAssertEqual(
            loadedImageRequest(file, maxSize: CGSize(width: 300, height: 900), scale: 3),
            ImageRequest(.file(getAppFilePath("image.jpg"), cryptoArgs, fileId: 1), maxWidth: 900, maxHeight: 2700)
        )
        XCTAssertEqual(fullImageRequest(file), ImageRequest(.file(getAppFilePath("image.jpg"), cryptoArgs, fileId: 1), maxWidth: MAX_IMAGE_DIMENSION, maxHeight: MAX_IMAGE_DIMENSION))
        XCTAssertEqual(loadedImageRequest(file, maxSize: CGSize(width: CGFloat.infinity, height: 0), scale: 3)?.maxWidth, MAX_IMAGE_DIMENSION)
        XCTAssertEqual(loadedImageRequest(file, maxSize: CGSize(width: CGFloat.infinity, height: 0), scale: 3)?.maxHeight, 1)
        XCTAssertNil(loadedImageRequest(CIFile.getSample(fileStatus: .rcvInvitation), maxSize: CGSize(width: 1, height: 1), scale: 1))
    }

    func testChatFilesAtOnePathAreDecodedApart() {
        let deleted = CIFile.getSample(fileId: 1, fileName: "photo.jpg", filePath: "photo.jpg", fileStatus: .rcvComplete)
        let received = CIFile.getSample(fileId: 2, fileName: "photo.jpg", filePath: "photo.jpg", fileStatus: .rcvComplete)
        let box = CGSize(width: 100, height: 100)
        XCTAssertNotEqual(loadedImageRequest(deleted, maxSize: box, scale: 1), loadedImageRequest(received, maxSize: box, scale: 1))
        XCTAssertNotEqual(fullImageRequest(deleted), fullImageRequest(received))
    }

    func testReceivedPictureRequest() async throws {
        let commands = try XCTUnwrap(try fixtureJSON("files/received-image") as? [String: [String: Any]])["commands"] ?? [:]
        let sendCmd = sendSimpleXCmdStr
        defer { sendSimpleXCmdStr = sendCmd }
        sendSimpleXCmdStr = { cmd, _, _ in commands[cmd].flatMap { try? JSONSerialization.data(withJSONObject: singleFieldJSON($0)) } }
        let (chat, _) = try await apiGetChat(chatId: "@2", scope: nil, pagination: .last(count: 1))
        let file = try XCTUnwrap(chat.chatItems.last?.file)
        let source = try XCTUnwrap(file.fileSource)
        XCTAssertEqual(
            loadedImageRequest(file, maxSize: CGSize(width: 100, height: 300), scale: 2),
            ImageRequest(.file(getAppFilePath(source.filePath), source.cryptoArgs, fileId: file.fileId), maxWidth: 200, maxHeight: 600)
        )
    }

    func testConcurrentDecodesOpenOneSession() async throws {
        let shared = base64ImageRequest(try jpegURI())
        try images.slow(shared, 100)
        async let first = DecodedImages.shared.decode(shared)
        async let second = DecodedImages.shared.decode(shared)
        let (a, b) = await (first, second)
        XCTAssertNotNil(a?.image)
        XCTAssertTrue(a?.image === b?.image)
        XCTAssertTrue(DecodedImages.shared.cached(shared)?.image === a?.image)
        XCTAssertEqual(images.requests, [shared])
    }

    func testCancelledDecodeOpensNothing() async throws {
        let queued = try await slowDecodes()
        let cancelled = request()
        images.add(cancelled.source, .still(4, 4))
        let decode = Task { await DecodedImages.shared.decode(cancelled) }
        decode.cancel()
        let result = await decode.value
        XCTAssertNil(result)
        for decode in queued { _ = await decode.value }
        XCTAssertFalse(images.requests.contains(cancelled))
    }

    func testRefusalOfADecodeAcrossAReturnToTheForegroundIsDecodedAgain() async throws {
        let interrupted = request()
        images.add(interrupted.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: -1)], decodeMs: 300))
        let decode = Task { await DecodedImages.shared.decode(interrupted) }
        try await waitFor { self.images.requests.contains(interrupted) }
        images.add(interrupted.source, .still(4, 4))
        await MainActor.run { NotificationCenter.default.post(name: UIApplication.willEnterForegroundNotification, object: nil) }
        guard case .still? = await decode.value else { return XCTFail("decoded again after the return to the foreground") }
        XCTAssertEqual(images.requests, [interrupted, interrupted])
    }

    func testRefusalOfADecodeDuringWhichTheAppEnteredTheBackgroundIsDecodedAgain() async throws {
        let interrupted = request()
        images.add(interrupted.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: -1)], decodeMs: 300))
        let decode = Task { await DecodedImages.shared.decode(interrupted) }
        try await waitFor { self.images.requests.contains(interrupted) }
        images.add(interrupted.source, .still(4, 4))
        await MainActor.run { NotificationCenter.default.post(name: UIApplication.didEnterBackgroundNotification, object: nil) }
        guard case .still? = await decode.value else { return XCTFail("decoded again after the app entered the background") }
        XCTAssertEqual(images.requests, [interrupted, interrupted])
    }

    func testRefusalBeforeAReturnToTheForegroundIsDecodedAgainAfterIt() async {
        let refused = request()
        images.add(refused.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: -1)]))
        guard case .refused? = await DecodedImages.shared.decode(refused) else { return XCTFail("refused") }
        images.add(refused.source, .still(4, 4))
        await MainActor.run { NotificationCenter.default.post(name: UIApplication.willEnterForegroundNotification, object: nil) }
        guard case .still? = await DecodedImages.shared.decode(refused) else { return XCTFail("decoded again after the return to the foreground") }
        XCTAssertEqual(images.requests, [refused, refused])
    }

    func testRefusalOfADecodeInTheForegroundStaysRefused() async {
        let refused = request()
        images.add(refused.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: -1)], decodeMs: 300))
        guard case .refused? = await DecodedImages.shared.decode(refused) else { return XCTFail("refused") }
        guard case .refused? = await DecodedImages.shared.decode(refused) else { return XCTFail("refused from the cache") }
        XCTAssertEqual(images.requests, [refused])
    }

    @MainActor
    func testRemovedViewCancelsItsDecode() async throws {
        let queued = try await slowDecodes()
        let removed = request()
        images.add(removed.source, .still(4, 4))
        let window = try show(UIHostingController(rootView: DecodedImageView(removed) { _ in Color.clear }))
        window.layoutIfNeeded()
        try await Task.sleep(nanoseconds: 100_000_000)
        window.isHidden = true
        window.rootViewController = nil
        for decode in queued { _ = await decode.value }
        try await Task.sleep(nanoseconds: 100_000_000)
        XCTAssertFalse(images.requests.contains(removed))
    }

    @MainActor
    func testViewUpdatesDecodeOnce() async throws {
        let uri = try jpegURI()
        try images.slow(base64ImageRequest(uri), 50)
        let shown = ShownImages()
        let view = { Base64Image(uri) { image in shown.record(image) } }
        let host = UIHostingController(rootView: view())
        _ = try show(host)
        try await waitFor { shown.images.last??.size == CGSize(width: 32, height: 64) }
        for _ in 0 ..< 3 {
            host.rootView = view()
            host.view.setNeedsLayout()
            host.view.layoutIfNeeded()
        }
        XCTAssertNil(shown.images.first ?? nil)
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testShownPictureStaysAfterTheCacheDropsIt() async throws {
        let request = base64ImageRequest(try jpegURI())
        _ = await DecodedImages.shared.decode(request)
        let shown = ShownImages()
        let view = { DecodedImageView(request) { decoded in shown.record(decoded?.image) } }
        let host = UIHostingController(rootView: view())
        _ = try show(host)
        try await waitFor { shown.images.last??.size == CGSize(width: 32, height: 64) }
        DecodedImages.shared.remove(request)
        host.rootView = view()
        host.view.setNeedsLayout()
        host.view.layoutIfNeeded()
        XCTAssertEqual(shown.images.last??.size, CGSize(width: 32, height: 64))
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testChatRowIsMeasuredWithItsPicture() async throws {
        let uri = try jpegURI()
        try images.slow(base64ImageRequest(uri), 300)
        let scrollView = EndlessScrollView<PictureRow>(frame: .zero)
        let rows = RowBuilds()
        _ = try showRow(scrollView) {
            let _ = rows.record()
            Base64Image(uri) { image in
                if let image { Image(uiImage: image) }
            }
        }
        for _ in 0 ..< 100 where scrollView.listState.visibleItems.isEmpty {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        try await Task.sleep(nanoseconds: 100_000_000)
        let built = rows.count
        var rowHeight: CGFloat { scrollView.listState.visibleItems.first?.view.frame.height ?? 0 }
        for _ in 0 ..< 100 where rowHeight < 64 {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        XCTAssertGreaterThanOrEqual(rowHeight, 64)
        XCTAssertEqual(rows.count, built, "rebuilt after the decode")
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testMediaItemsHaveTheirSizeBeforeTheirPreviewsAreDecoded() async throws {
        let image = jpegHeaderURI(300, 400)
        let video = jpegHeaderURI(400, 300)
        let link = LinkPreview(uri: "https://simplex.chat", title: "SimpleX Chat", image: jpegHeaderURI(400, 200))
        let items: [(content: MsgContent, preview: String, width: Int32, height: Int32)] = [
            (.image(text: "", image: image), image, 300, 400),
            (.video(text: "", image: video, duration: 10), video, 400, 300),
            (.link(text: link.uri, preview: link), link.image, 400, 200)
        ]
        for (id, item) in items.enumerated() {
            images.add(.dataURI(item.preview), FakeImage(status: 0, width: item.width, height: item.height, frames: [FakeFrame(duration: 0)], loopCount: 1, decodeMs: 500))
            let chatItem = ChatItem(
                chatDir: .directRcv,
                meta: CIMeta.getSample(Int64(id + 1), .now, item.content.text, .rcvRead),
                content: .rcvMsgContent(msgContent: item.content),
                file: item.content.isImageOrVideo ? CIFile.getSample(fileId: Int64(id + 1), fileName: "media", filePath: nil, fileStatus: .rcvInvitation) : nil
            )
            let host = UIHostingController(rootView: ChatItemView(chat: Chat.sampleData, im: ItemsModel.shared, chatItem: chatItem, scrollToItem: { _ in }, maxWidth: 300)
                .environmentObject(ChatModel.shared)
                .environmentObject(AppTheme.shared)
                .environmentObject(Chat.sampleData))
            _ = try show(host)
            let fitting = CGSize(width: 360, height: CGFloat.greatestFiniteMagnitude)
            let undecoded = host.sizeThatFits(in: fitting)
            try await waitFor { DecodedImages.shared.cached(base64ImageRequest(item.preview)) != nil }
            try await Task.sleep(nanoseconds: 300_000_000)
            XCTAssertEqual(host.sizeThatFits(in: fitting), undecoded, "\(item.content.cmdString)")
            XCTAssertGreaterThan(undecoded.height, 150, "\(item.content.cmdString)")
        }
    }

    func testPreviewSizeIsReadFromTheHeaderOfAJpegOrPng() throws {
        let app0: [UInt8] = [0xFF, 0xE0, 0x00, 0x10, 0x4A, 0x46, 0x49, 0x46, 0x00, 0x01, 0x01, 0x00, 0x00, 0x01, 0x00, 0x01, 0x00, 0x00]
        let progressiveFrame: [UInt8] = [0xFF, 0xC2, 0x00, 0x0B, 0x08, 0x00, 0x48, 0x01, 0x40, 0x01, 0x01, 0x11, 0x00]
        let progressive = "data:image/jpeg;base64,\(Data([0xFF, 0xD8] + app0 + progressiveFrame + [0xFF, 0xD9]).base64EncodedString())"
        XCTAssertEqual(base64ImageSize(progressive), CGSize(width: 320, height: 72))
        XCTAssertEqual(base64ImageSize(jpegHeaderURI(300, 400)), CGSize(width: 300, height: 400))
        XCTAssertEqual(base64ImageSize(try XCTUnwrap(dataURIs("png").first)), CGSize(width: 16, height: 8))
        XCTAssertNil(base64ImageSize(try truncatedJpegURI()))
        XCTAssertNil(base64ImageSize(try XCTUnwrap(dataURIs("gif").first)))
        XCTAssertNil(base64ImageSize(jpegHeaderURI(300, 0)))
        XCTAssertNil(base64ImageSize(String(jpegHeaderURI(300, 400).dropFirst("data:".count))))
    }

    @MainActor
    func testChatRowsOutsideAWindowAreNotMeasured() async throws {
        let scrollView = EndlessScrollView<PictureRow>(frame: .zero)
        let window = try showRow(scrollView) { Color.clear.frame(height: 10) }
        try await waitFor { !scrollView.listState.visibleItems.isEmpty }
        var measured = 0
        scrollView.measureCell = { _ in measured += 1 }
        NotificationCenter.default.post(name: DecodedImages.decodedForView, object: nil)
        try await waitFor { measured > 0 }
        window.rootViewController = nil
        measured = 0
        NotificationCenter.default.post(name: DecodedImages.decodedForView, object: nil)
        try await Task.sleep(nanoseconds: 200_000_000)
        XCTAssertEqual(measured, 0)
    }

    @MainActor
    func testChatRowPictureIsRequestedAtTheScreenScale() async throws {
        let file = CIFile.getSample(fileName: "row.jpg", filePath: "row.jpg", fileStatus: .rcvComplete)
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: file)
        images.add(.file(getAppFilePath("row.jpg"), nil, fileId: file.fileId), .refused)
        let window = try showRow(EndlessScrollView<PictureRow>(frame: .zero)) {
            CIImageView(chatItem: item, maxWidth: 100, showFullScreenImage: .constant(false))
                .environmentObject(ChatModel.shared)
        }
        try await waitFor { !self.images.requests.isEmpty }
        let scale = Int(try XCTUnwrap(window.windowScene).screen.scale)
        XCTAssertEqual(Set(images.requests), [ImageRequest(.file(getAppFilePath("row.jpg"), nil, fileId: file.fileId), maxWidth: 100 * scale, maxHeight: 300 * scale)])
    }

    @MainActor
    func testAnimationPlaysInAChatRow() async throws {
        let animation = try gifRequest()
        let window = try showRow(EndlessScrollView<PictureRow>(frame: .zero)) {
            DecodedImageView(animation) { decoded in
                if case let .animated(first) = decoded {
                    AnimatedImageView(request: animation, first: first).frame(width: 40, height: 40)
                }
            }
        }
        for _ in 0 ..< 200 where images.frames < 10 || images.openSessions > 0 {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        XCTAssertEqual(images.requests.count, 2)
        XCTAssertEqual(images.frames, 10)
        XCTAssertEqual(images.openSessions, 0)
        try await Task.sleep(nanoseconds: 1_000_000_000)
        XCTAssertEqual(images.requests.count, 2, "opened again while shown")
        window.isHidden = true
        try await Task.sleep(nanoseconds: 1_000_000_000)
        try? await waitFor { self.images.openSessions == 0 }
        XCTAssertEqual(images.openSessions, 0, "sessions left open after \(images.requests.count) opens")
    }

    func testFrameDurations() {
        XCTAssertEqual(frameDuration(0), 100)
        XCTAssertEqual(frameDuration(10), 100)
        XCTAssertEqual(frameDuration(11), 20)
        XCTAssertEqual(frameDuration(20), 20)
        XCTAssertEqual(frameDuration(70), 70)
        XCTAssertEqual(frameWait(70, decodedMs: 30), 70)
        XCTAssertEqual(frameWait(5, decodedMs: 30), 100)
        XCTAssertEqual(frameWait(40, decodedMs: 300), 300)
    }

    func testSlowFrameDebt() {
        XCTAssertEqual([101, 101].reduce(0) { slowFrameDebt($0, decodedMs: $1) }, MAX_SLOW_FRAME_DEBT)
        XCTAssertEqual([101, 100, 101, 100, 101].reduce(0) { slowFrameDebt($0, decodedMs: $1) }, MAX_SLOW_FRAME_DEBT)
        XCTAssertEqual([100, 100, 101, 100, 100, 100].reduce(0) { slowFrameDebt($0, decodedMs: $1) }, 0)
        XCTAssertEqual([101, 100, 100, 101].reduce(0) { slowFrameDebt($0, decodedMs: $1) }, 2)
    }

    @MainActor
    func testAnimationPlaysItsLoops() async throws {
        let animation = try gifRequest()
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 9)
        let loop = try XCTUnwrap(images.recorded(animation)).frames.compactMap(\.bgra)
        XCTAssertEqual(try shown.images.map { try pixels(XCTUnwrap($0)) }, loop + loop + loop)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testAnimationWaitsWhileTheAppIsInactive() async throws {
        let animation = try gifRequest()
        let active = AppSheetState.shared.scenePhaseActive
        defer { AppSheetState.shared.scenePhaseActive = active }
        AppSheetState.shared.scenePhaseActive = false
        let shown = ShownImages()
        let playing = Task { await playAnimation(animation) { shown.record($0) } }
        try await Task.sleep(nanoseconds: 500_000_000)
        XCTAssertEqual(images.frames, 0)
        AppSheetState.shared.scenePhaseActive = true
        await playing.value
        XCTAssertEqual(shown.images.count, 9)
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testAnimationStopsOnFrameError() async throws {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [20, -1, 20]))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 1)
        try await waitFor { self.images.closed == 1 }
    }

    @MainActor
    func testAnimationPlaysItsFramesBeforeALaterFrameError() async {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [20, 20, -1], loopCount: 2))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 4)
        XCTAssertEqual(images.requests, [animation, animation])
        XCTAssertEqual(images.closed, 2)
    }

    @MainActor
    func testAnimationStopsWhenItsReopeningIsSlow() async throws {
        let animation = request()
        images.add(animation.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: 20), FakeFrame(duration: 20), FakeFrame(duration: -1)], openMs: 1100))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 2)
        XCTAssertEqual(images.requests, [animation, animation])
        try await waitFor { self.images.closed == 2 }
    }

    @MainActor
    func testAnimationStopsOnSlowFrames() async throws {
        let animation = try gifRequest()
        try images.slow(animation, 120)
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 2)
        try await waitFor { self.images.closed == 1 }
    }

    @MainActor
    func testFramesDecodedAcrossAReturnToTheForegroundAreNotSlow() async {
        let animation = request()
        images.add(animation.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: 50), FakeFrame(duration: 50)], loopCount: 1, decodeMs: 1100))
        let returns = Task {
            while !Task.isCancelled {
                NotificationCenter.default.post(name: UIApplication.willEnterForegroundNotification, object: nil)
                try? await Task.sleep(nanoseconds: 300_000_000)
            }
        }
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        returns.cancel()
        XCTAssertEqual(shown.images.count, 2)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testWaitForADecoderIsNotDecodeTime() async throws {
        let animation = try gifRequest()
        let shown = ShownImages()
        let playing = Task { await playAnimation(animation) { shown.record($0) } }
        for decoded in 1 ... 2 {
            try await waitFor { self.images.frames >= decoded }
            let decoders = DispatchSemaphore(value: 0)
            for _ in 0 ..< 2 {
                Task.detached { await onAnimationDecoder { decoders.wait() } }
            }
            try await Task.sleep(nanoseconds: 800_000_000)
            decoders.signal()
            decoders.signal()
        }
        await playing.value
        XCTAssertEqual(shown.images.count, 9)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testCancelledAnimationOpensNothing() async throws {
        let animation = try gifRequest()
        let decoders = DispatchSemaphore(value: 0)
        let started = DispatchSemaphore(value: 0)
        let blocking = (0 ..< 2).map { _ in Task.detached { await onAnimationDecoder { started.signal(); decoders.wait() } } }
        await withCheckedContinuation { cont in
            DispatchQueue.global().async {
                started.wait()
                started.wait()
                cont.resume()
            }
        }
        let playing = Task { await playAnimation(animation) { _ in } }
        try await Task.sleep(nanoseconds: 100_000_000)
        playing.cancel()
        decoders.signal()
        decoders.signal()
        await playing.value
        for decoder in blocking { _ = await decoder.value }
        XCTAssertEqual(images.requests, [])
    }

    @MainActor
    func testAtMostFiveAnimationsPlayAtOnce() async throws {
        let animations = (0 ..< 6).map { _ in playingAnimation() }
        let playing = animations.map { animation in Task { await playAnimation(animation) { _ in } } }
        try await waitFor { self.images.openSessions >= 5 }
        try await Task.sleep(nanoseconds: 500_000_000)
        XCTAssertEqual(images.openSessions, 5)
        XCTAssertEqual(images.requests.count, 5)
        let first = try XCTUnwrap(images.requests.first.flatMap { animations.firstIndex(of: $0) })
        playing[first].cancel()
        try await waitFor { self.images.requests.count == 6 }
        XCTAssertEqual(images.openSessions, 5)
        playing.forEach { $0.cancel() }
        for task in playing { await task.value }
    }

    @MainActor
    func testAnimationOpenedAgainAfterAFrameErrorKeepsPlaying() async throws {
        let reopened = request()
        images.add(reopened.source, .animation(4, 4, [20, 20, -1]))
        let waiting = playingAnimation()
        let playing = ([reopened] + (0 ..< 4).map { _ in playingAnimation() }).map { animation in Task { await playAnimation(animation) { _ in } } }
        try await waitFor { self.images.openSessions == 5 }
        let playingWaiting = Task { await playAnimation(waiting) { _ in } }
        try await waitFor { self.images.requests.filter { $0 == reopened }.count >= 3 }
        XCTAssertFalse(images.requests.contains(waiting))
        let tasks = playing + [playingWaiting]
        tasks.forEach { $0.cancel() }
        for task in tasks { await task.value }
    }

    @MainActor
    func testAnimationsCoveredByTheFullScreenViewCloseTheirSessions() async throws {
        let playing = (0 ..< 5).map { _ in playingAnimation(frameMs: 10_000) }.map { animation in Task { await playAnimation(animation) { _ in } } }
        try await waitFor { self.images.openSessions == 5 && self.images.frames == 5 }
        let filename = "full-screen-\(UUID().uuidString).gif"
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: CIFile.getSample(fileName: filename, filePath: filename, fileStatus: .rcvComplete))
        let fullScreen = try XCTUnwrap(fullImageRequest(item.file))
        images.add(fullScreen.source, .animation(4, 4, [20, 20]))
        defer { AppSheetState.shared.fullScreenMediaShown = false }
        let shownAt = Date.now
        _ = try show(UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: fullScreenImage(item, nil), showView: .constant(true)).environmentObject(ChatModel.shared)))
        try await waitFor { self.images.requests.filter { $0 == fullScreen }.count == 2 }
        XCTAssertLessThan(Date.now.timeIntervalSince(shownAt), 2, "the covered animations kept their slots for their frames")
        try await Task.sleep(nanoseconds: 300_000_000)
        XCTAssertEqual(images.openSessions, 1)
        playing.forEach { $0.cancel() }
        AppSheetState.shared.fullScreenMediaShown = false
        for task in playing { await task.value }
    }

    @MainActor
    func testStillImageIsNotPlayed() async throws {
        let still = ImageRequest(.file(fixtureURL("test.jpg"), nil, fileId: 1), maxWidth: 16, maxHeight: 16)
        let shown = ShownImages()
        await playAnimation(still) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 0)
        try await waitFor { self.images.closed == 1 }
    }

    @MainActor
    func testAnimationSessionIsClosedBeforeItsSlotIsFree() async {
        let still = ImageRequest(.file(fixtureURL("test.jpg"), nil, fileId: 1), maxWidth: 16, maxHeight: 16)
        for played in 1 ... 100 {
            await playAnimation(still) { _ in }
            XCTAssertEqual(images.closed, played)
        }
    }

    @MainActor
    func testPickedImageFile() throws {
        let url = fixtureURL("test.jpg")
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("image file") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size, CGSize(width: 1024, height: 576))
        XCTAssertEqual(try Data(contentsOf: copy), try Data(contentsOf: url))
        XCTAssertEqual(images.requests, [ImageRequest(.pickedFile(url), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)])
    }

    @MainActor
    func testPickedBmpAndTiffFilesAreDecodedByTheCore() throws {
        let urls = [fixtureURL("test.bmp"), fixtureURL("test.tiff")]
        let requests = urls.map { ImageRequest(.pickedFile($0), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION) }
        for (url, request) in zip(urls, requests) {
            guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("image file \(url.lastPathComponent)") }
            defer { removeTempFile(copy) }
            XCTAssertEqual(try pixels(image), images.recorded(request)?.frames.first?.bgra)
            XCTAssertEqual(try Data(contentsOf: copy), try Data(contentsOf: url))
        }
        XCTAssertEqual(images.requests, requests)
    }

    func testPickedAnimationKeepsItsBytes() throws {
        let url = fixtureURL("webp/animated.webp")
        guard case let .animatedImage(image, data)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("animated image") }
        XCTAssertEqual(image.size, CGSize(width: 160, height: 128))
        XCTAssertEqual(data, try Data(contentsOf: url))
    }

    func testPickedAnimationOutsideTheBoundsKeepsItsBytes() throws {
        let url = fixtureURL("webp/animated-4097x128.webp")
        guard case let .animatedImage(image, data)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("animated image") }
        XCTAssertEqual(image.size, CGSize(width: 1024, height: 32))
        XCTAssertEqual(data, try Data(contentsOf: url))
    }

    func testPickedAnimationBeyondTheLimitsOfPicturesFromOthersIsSentAsAFile() throws {
        let url = fixtureURL("gif/animated-4320x4321.gif")
        let request = ImageRequest(.pickedFile(url), maxWidth: 16, maxHeight: 16)
        guard case let .firstFrameBeyondReceivedLimits(first) = decodeImage(request) else { return XCTFail("first frame") }
        XCTAssertEqual(try pixels(first), images.recorded(request)?.frames.first?.bgra)
        guard case let .animationFile(image, data)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("animation sent as a file") }
        XCTAssertEqual(image.size, CGSize(width: 1024, height: 1024))
        XCTAssertEqual(data, try Data(contentsOf: url))
    }

    func testPickedAnimationsAreComposedAsPicturesOrAsFileAttachments() throws {
        let encrypt = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypt) }
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let beyond = try Data(contentsOf: fixtureURL("gif/animated-4320x4321.gif"))
        let within = try Data(contentsOf: fixtureURL("webp/animated.webp"))
        let (attachment, attachmentContent) = UploadContent.animationFile(image: UIImage(), data: beyond).composedContent(preview: "preview", text: "caption")
        let (picture, pictureContent) = UploadContent.animatedImage(image: UIImage(), data: within).composedContent(preview: "preview", text: "caption")
        defer { [attachment, picture].compactMap { $0 }.forEach { try? FileManager.default.removeItem(at: getAppFilePath($0.filePath)) } }
        XCTAssertEqual(attachmentContent, .file("caption"))
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(try XCTUnwrap(attachment).filePath)), beyond)
        XCTAssertEqual(pictureContent, .image(text: "caption", image: "preview"))
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(try XCTUnwrap(picture).filePath)), within)
    }

    func testSharedAnimationBeyondTheLimitsOfPicturesFromOthersIsSavedAsAFile() throws {
        let encrypt = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypt) }
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let url = fixtureURL("gif/animated-4320x4321.gif")
        guard case let .file(file)? = saveSharedImage(url, maxSize: 1024, previewMaxSize: 14000, memoryMB: 0) else { return XCTFail("file") }
        defer { try? FileManager.default.removeItem(at: getAppFilePath(file.filePath)) }
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(file.filePath)), try Data(contentsOf: url))
    }

    @MainActor
    func testAnimationOutsideTheBoundsIsShownAsItsFirstFrame() async throws {
        let filename = "first-frame-\(UUID().uuidString).webp"
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: fixtureURL("webp/animated-4097x128.webp"), to: getAppFilePath(filename))
        addTeardownBlock { try? FileManager.default.removeItem(at: getAppFilePath(filename)) }
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: CIFile.getSample(fileName: filename, filePath: filename, fileStatus: .rcvComplete))
        let request = try XCTUnwrap(fullImageRequest(item.file))
        guard case let .firstFrameOfAnimation(image)? = await DecodedImages.shared.decode(request) else { return XCTFail("first frame of an animation") }
        XCTAssertEqual(image.size, CGSize(width: 4097, height: 128))
        let window = try show(UIHostingController(rootView: FullScreenMediaView(chatItem: item, image: fullScreenImage(item, nil), showView: .constant(true)).environmentObject(ChatModel.shared)))
        try await waitFor { self.showsRowOfUnrecordedPixels(window) }
        try await Task.sleep(nanoseconds: 500_000_000)
        XCTAssertEqual(images.requests, [request], "opened again to play")
    }

    @MainActor
    func testPastedImagesAreAddedOnTheMainThread() async throws {
        let pasted = UIPasteboard.general.itemProviders
        defer { UIPasteboard.general.itemProviders = pasted }
        UIPasteboard.general.itemProviders = [
            try XCTUnwrap(NSItemProvider(contentsOf: fixtureURL("test.jpg"))),
            try XCTUnwrap(NSItemProvider(contentsOf: fixtureURL("webp/animated.webp"))),
            try XCTUnwrap(NSItemProvider(contentsOf: fixtureURL("test.tiff")))
        ]
        var added: [UploadContent] = []
        UploadContent.loadPastedImages { content in
            XCTAssertTrue(Thread.isMainThread)
            added.append(content)
        }
        for _ in 0 ..< 100 where added.count < 3 {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        for case let .imageFile(_, copy) in added { removeTempFile(copy) }
        XCTAssertEqual(added.map(\.uiImage.size.width).sorted(), [16, 160, 1024])
    }

    @MainActor
    func testPickedFileInAnotherFormatIsConverted() {
        let url = fixtureURL("avif/white_1x1.avif")
        images.add(.pickedFile(url), .unsupported)
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("converted image") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size, CGSize(width: 1, height: 1))
    }

    @MainActor
    func testLargePickedFileInAnotherFormatIsConvertedWithinTheMaximumSize() throws {
        let url = fixtureURL("avif/grey_4400x64.avif")
        images.add(.pickedFile(url), .unsupported)
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("converted image") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size.width, CGFloat(MAX_IMAGE_DIMENSION))
        for channel in try colour(image) { XCTAssertEqual(Double(channel), 128, accuracy: 3) }
    }

    @MainActor
    func testPickedCameraRawFileIsConvertedByThePlatformAtItsFullSize() throws {
        let url = fixtureURL("raw/blackmagic.dng")
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("converted image") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size, CGSize(width: 1920, height: 1080))
        XCTAssertEqual(try Data(contentsOf: copy), try Data(contentsOf: url))
        XCTAssertEqual(images.requests, [ImageRequest(.pickedFile(url), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)])
    }

    func testSharedPictureFileIsDownsampled() throws {
        let url = try pickedFile(try imageData(400, 300, "public.png"))
        XCTAssertEqual(downsampleImage(at: url, to: 100)?.size, CGSize(width: 100, height: 75))
    }

    @MainActor
    func testRefusedPickedFileIsNotAdded() async throws {
        XCTAssertNil(UploadContent.loadImageFileFromURL(url: fixtureURL("missing.jpg")))
        try await waitFor { (getTopViewController() as? UIAlertController)?.title == "Image cannot be used" }
        AlertManager.shared.presentAlert = false
        try await waitFor { !(getTopViewController() is UIAlertController) }
        AlertManager.shared.alertView = nil
    }

    func testMarkdownPicturesAreReencodedFromTheCore() throws {
        let opaque = pngDataURI()
        let transparent = pngDataURI()
        let refused = pngDataURI()
        let wide = pngDataURI()
        images.add(.dataURI(opaque), .still(3, 2))
        images.add(.dataURI(transparent), FakeImage(status: 0, width: 2, height: 3, frames: [FakeFrame(duration: 0)], loopCount: 1, hasAlpha: 1))
        images.add(.dataURI(refused), .refused)
        images.add(.dataURI(wide), .still(4321, 1))
        let html = htmlShowingTagsAsText("![a](\(opaque))\n\n![b](\(transparent))\n\n![c](\(refused))\n\n![d](\(wide))")
        let sources = imageSources(html)
        XCTAssertEqual(sources.map { $0.prefix { $0 != "," } }, ["data:image/jpeg;base64", "data:image/png;base64"])
        let pictures = try sources.map { try XCTUnwrap(Data(base64Encoded: String($0.drop { $0 != "," }.dropFirst()))) }
        XCTAssertEqual(pictures.map { UIImage(data: $0)?.size }, [CGSize(width: 3, height: 2), CGSize(width: 2, height: 3)])
        XCTAssertFalse(html.contains(opaque))
        XCTAssertEqual(images.requests.map(\.maxWidth), [4321, 4321, 4321, 4321])
    }

    func testMarkdownPicturesBeyondAHundredAreNotDecoded() {
        let pictures = (0 ..< 101).map { _ in pngDataURI() }
        for picture in pictures {
            images.add(.dataURI(picture), .still(1, 1))
        }
        XCTAssertEqual(imageSources(htmlShowingTagsAsText(pictures.map { "![p](\($0))" }.joined(separator: "\n\n"))).count, 100)
        XCTAssertEqual(images.requests.count, 100)
    }

    func testMarkdownPicturesWithinTheFileBudget() {
        let first = pngDataURI()
        let second = pngDataURI()
        let third = pngDataURI()
        images.add(.dataURI(first), .still(2160, 4000))
        images.add(.dataURI(second), .still(2160, 321))
        images.add(.dataURI(third), .still(1, 1))
        XCTAssertEqual(imageSources(htmlShowingTagsAsText("![a](\(first))\n\n![b](\(second))\n\n![c](\(third))")).count, 1)
        XCTAssertEqual(images.requests.map(\.source), [.dataURI(first), .dataURI(second)])
    }

    func testMarkdownPictureWithTheTwoBytesOfTheJpegSignatureIsShown() {
        let jpeg = "data:image/jpg;base64,\((Data([0xFF, 0xD8]) + Data(UUID().uuidString.utf8)).base64EncodedString())"
        images.add(.dataURI(jpeg), .still(3, 2))
        XCTAssertEqual(imageSources(htmlShowingTagsAsText("![a](\(jpeg))")).count, 1)
    }

    @MainActor
    func testWallpaperIsDecodedByTheCore() async throws {
        let filename = "wallpaper-test-\(UUID().uuidString).jpg"
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: fixtureURL("test.jpg"), to: getWallpaperFilePath(filename))
        let wallpaper = WallpaperType.image(filename, nil, nil)
        let request = ImageRequest(.pickedFile(getWallpaperFilePath(filename)), maxWidth: MAX_IMAGE_DIMENSION, maxHeight: MAX_IMAGE_DIMENSION)
        XCTAssertNil(wallpaper.uiImage)
        let loaded = await wallpaper.loadImage()
        let image = try XCTUnwrap(loaded)
        XCTAssertEqual(image.size, CGSize(width: 1280, height: 720))
        XCTAssertTrue(wallpaper.uiImage === image)
        XCTAssertEqual(images.requests, [request])
        removeWallpaperFile(fileName: filename)
        XCTAssertNil(wallpaper.uiImage)
        XCTAssertNil(DecodedImages.shared.cached(request))
    }

    func testLinkPreviewPictureIsDecodedAsAPictureFromOthers() throws {
        var resized: [Int32] = []
        chatResizeImageUri = { _, maxSize in
            resized.append(maxSize)
            return "data:image/jpg;base64,AA=="
        }
        let url = fixtureURL("test.jpg")
        XCTAssertEqual(linkPreviewImage(url), "data:image/jpg;base64,AA==")
        XCTAssertEqual(images.requests, [ImageRequest(.linkPreview(url), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)])
        XCTAssertEqual(resized, [14000])
    }

    func testThemeWallpaperIsImportedWithinTheLimitsOfPicturesFromOthersAndExportedThroughTheCore() throws {
        let png = try imageData(2, 2, "public.png")
        var resized: [(maxSize: Int32, png: Int32)] = []
        chatResizeImage = { _, maxSize, format in
            resized.append((maxSize, format))
            return png.base64EncodedString()
        }
        var exported: [(path: String, maxSize: Int32)] = []
        chatResizeImageFileUri = { path, maxSize in
            exported.append((path, maxSize))
            return "data:image/png;base64,AA=="
        }
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let wallpaper = "data:image/png;base64,\(try imageData(3, 3, "public.png").base64EncodedString())"
        let refused = "data:image/png;base64,\(try imageData(4, 4, "public.png").base64EncodedString())"
        images.add(.dataURI(wallpaper), .still(3, 3))
        images.add(.dataURI(refused), .refused)
        let theme = ThemeWallpaper(scale: 1, scaleType: .fill, image: wallpaper).importFromString()
        let filename = try XCTUnwrap(theme.imageFile)
        defer { removeWallpaperFile(fileName: filename) }
        XCTAssertNil(theme.image)
        XCTAssertEqual(try Data(contentsOf: getWallpaperFilePath(filename)), png)
        XCTAssertEqual(ThemeWallpaper(scale: 1, scaleType: .fill, image: refused).importFromString(), ThemeWallpaper())
        XCTAssertEqual(resized.map(\.maxSize), [5_000_000])
        XCTAssertEqual(resized.map(\.png), [0])
        XCTAssertEqual(theme.withFilledWallpaperBase64().image, "data:image/png;base64,AA==")
        XCTAssertEqual(exported.map(\.path), [getWallpaperFilePath(filename).path])
        XCTAssertEqual(exported.map(\.maxSize), [5_000_000])
        XCTAssertEqual(images.requests, [wallpaper, refused].map { ImageRequest(.dataURI($0), maxWidth: MAX_IMAGE_DIMENSION, maxHeight: MAX_IMAGE_DIMENSION) })
    }

    func testSharedPicturesAreSavedFromTheCoreDecode() throws {
        let encrypt = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypt) }
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let jpeg = try imageData(2, 2, "public.jpeg")
        chatResizeImage = { _, _, _ in jpeg.base64EncodedString() }
        var frames: [CGSize] = []
        chatResizeImageUri = { data, maxSize in
            frames.append(UIImage(data: data)?.size ?? .zero)
            return "data:image/png;base64,frame-\(maxSize)"
        }
        let prepared = try imageData(3, 3, "public.jpeg")
        var preparedFiles: [(path: String, share: Int32, maxSize: Int32, previewMaxSize: Int32, memoryMB: Int32)] = []
        chatImagePrepare = { path, share, maxSize, previewMaxSize, memoryMB in
            preparedFiles.append((path, share, maxSize, previewMaxSize, memoryMB))
            return path.hasSuffix("test.jpg")
                ? #"{"result":{"preparedImage":"\#(prepared.base64EncodedString())","preparedPreview":"data:image/jpg;base64,preview"}}"#
                : #"{"error":{"prepareError":"unsupported image format"}}"#
        }
        let avif = fixtureURL("avif/white_1x1.avif")
        images.add(.pickedFile(avif), .unsupported)
        func picture(_ url: URL) -> (preview: String, file: CryptoFile)? {
            if case let .picture(preview, file)? = saveSharedImage(url, maxSize: 1024, previewMaxSize: 14000, memoryMB: 60) { (preview, file) } else { nil }
        }
        let still = try XCTUnwrap(picture(fixtureURL("test.jpg")))
        let animation = try XCTUnwrap(picture(fixtureURL("webp/animated.webp")))
        let outsideTheBounds = try XCTUnwrap(picture(fixtureURL("webp/animated-4097x128.webp")))
        let converted = try XCTUnwrap(picture(avif))
        defer { [still.file, animation.file, outsideTheBounds.file, converted.file].forEach { try? FileManager.default.removeItem(at: getAppFilePath($0.filePath)) } }
        XCTAssertNil(saveSharedImage(fixtureURL("missing.jpg"), maxSize: 1024, previewMaxSize: 14000, memoryMB: 60))
        XCTAssertEqual(still.preview, "data:image/jpg;base64,preview")
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(still.file.filePath)), prepared)
        XCTAssertEqual((still.file.filePath as NSString).pathExtension, "jpg")
        XCTAssertEqual(preparedFiles.map(\.path), [fixtureURL("test.jpg"), avif, fixtureURL("missing.jpg")].map(\.path))
        XCTAssertEqual(preparedFiles.map(\.share), [1, 1, 1])
        XCTAssertEqual(preparedFiles.map(\.maxSize), Array(repeating: Int32(MAX_IMAGE_SIZE), count: 3))
        XCTAssertEqual(preparedFiles.map(\.previewMaxSize), [14000, 14000, 14000])
        XCTAssertEqual(preparedFiles.map(\.memoryMB), [60, 60, 60])
        XCTAssertFalse(images.requests.contains(ImageRequest(.pickedFile(fixtureURL("test.jpg")), maxWidth: 1024, maxHeight: 1024)), "opened before it was prepared")
        XCTAssertEqual(animation.preview, "data:image/png;base64,frame-14000")
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(animation.file.filePath)), try Data(contentsOf: fixtureURL("webp/animated.webp")))
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(outsideTheBounds.file.filePath)), try Data(contentsOf: fixtureURL("webp/animated-4097x128.webp")))
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(converted.file.filePath)), jpeg)
        XCTAssertEqual(frames, [CGSize(width: 160, height: 128), CGSize(width: 1024, height: 32), CGSize(width: 1, height: 1)])
    }

    func testSharedPictureRefusedWithinItsMemoryIsNotOpened() {
        var budgets: [Int32] = []
        chatImagePrepare = { _, _, _, _, memoryMB in
            budgets.append(memoryMB)
            return #"{"error":{"prepareError":"image is too large"}}"#
        }
        guard case .tooLarge? = saveSharedImage(fixtureURL("test.jpg"), maxSize: 1024, previewMaxSize: 14000, memoryMB: 4) else { return XCTFail("too large") }
        XCTAssertEqual(budgets, [4])
        XCTAssertEqual(images.requests, [])
    }

    @MainActor
    func testPickedImageFileIsPreparedByTheCoreInOneCall() async throws {
        let encrypt = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypt) }
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let png = try imageData(3, 3, "public.png")
        var preparedFiles: [(path: String, share: Int32, maxSize: Int32, previewMaxSize: Int32, memoryMB: Int32)] = []
        chatImagePrepare = { path, share, maxSize, previewMaxSize, memoryMB in
            preparedFiles.append((path, share, maxSize, previewMaxSize, memoryMB))
            return #"{"result":{"preparedImage":"\#(png.base64EncodedString())","preparedPreview":"data:image/png;base64,preview"}}"#
        }
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: fixtureURL("test.jpg")) else { return XCTFail("image file") }
        let result = await UploadContent.imageFile(image: image, url: copy).prepared()
        let (preview, content) = try XCTUnwrap(result)
        XCTAssertEqual(preview, "data:image/png;base64,preview")
        XCTAssertEqual(content, .preparedImage(image: image, data: png))
        XCTAssertFalse(FileManager.default.fileExists(atPath: copy.path))
        XCTAssertEqual(preparedFiles.map(\.path), [copy.path])
        XCTAssertEqual(preparedFiles.map(\.share), [0])
        XCTAssertEqual(preparedFiles.map(\.maxSize), [Int32(MAX_IMAGE_SIZE)])
        XCTAssertEqual(preparedFiles.map(\.previewMaxSize), [14000])
        XCTAssertEqual(preparedFiles.map(\.memoryMB), [0])
        let (file, msgContent) = content.composedContent(preview: preview, text: "caption")
        let saved = try XCTUnwrap(file)
        defer { try? FileManager.default.removeItem(at: getAppFilePath(saved.filePath)) }
        XCTAssertEqual(msgContent, .image(text: "caption", image: preview))
        XCTAssertEqual(try Data(contentsOf: getAppFilePath(saved.filePath)), png)
        XCTAssertEqual((saved.filePath as NSString).pathExtension, "png")
    }

    @MainActor
    func testPickedImageFileRefusedByTheCoreIsPreparedFromItsPicture() async throws {
        chatImagePrepare = { _, _, _, _, _ in #"{"error":{"prepareError":"image does not fit"}}"# }
        chatResizeImageUri = { _, maxSize in "data:image/jpg;base64,picture-\(maxSize)" }
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: fixtureURL("test.jpg")) else { return XCTFail("image file") }
        let result = await UploadContent.imageFile(image: image, url: copy).prepared()
        let (preview, content) = try XCTUnwrap(result)
        XCTAssertEqual(preview, "data:image/jpg;base64,picture-14000")
        XCTAssertEqual(content, .simpleImage(image: image))
        XCTAssertFalse(FileManager.default.fileExists(atPath: copy.path))
    }

    func testAnimationFilesKeepTheirFormatExtension() throws {
        let encrypt = privacyEncryptLocalFilesGroupDefault.get()
        privacyEncryptLocalFilesGroupDefault.set(false)
        defer { privacyEncryptLocalFilesGroupDefault.set(encrypt) }
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let webp = try XCTUnwrap(saveAnimImage(try Data(contentsOf: fixtureURL("webp/animated.webp"))))
        let gif = try XCTUnwrap(saveAnimImage(Data("GIF89a".utf8)))
        defer { [webp, gif].forEach { try? FileManager.default.removeItem(at: getAppFilePath($0.filePath)) } }
        XCTAssertEqual((webp.filePath as NSString).pathExtension, "webp")
        XCTAssertEqual((gif.filePath as NSString).pathExtension, "gif")
    }

    @MainActor
    func testTextFieldAttachmentsAreDecodedByTheCore() async throws {
        let field = CustomUITextField(parent: nil, height: .constant(0))
        var added: [UploadContent] = []
        field.setOnTextChangedListener { _, contents in added += contents }
        let attachment = NSTextAttachment()
        attachment.fileWrapper = FileWrapper(regularFileWithContents: try Data(contentsOf: fixtureURL("webp/animated.webp")))
        field.attributedText = NSAttributedString(attachment: attachment)
        field.textViewDidChange(field)
        for _ in 0 ..< 100 where added.isEmpty {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        guard case let .animatedImage(image, data)? = added.first else { return XCTFail("animated image") }
        XCTAssertEqual(image.size, CGSize(width: 160, height: 128))
        XCTAssertEqual(data, try Data(contentsOf: fixtureURL("webp/animated.webp")))
        XCTAssertEqual(field.attributedText.length, 0)
    }

    @MainActor
    func testDirectChatReactionMenuDecodesTheContactPicture() async throws {
        var contact = Contact.sampleData
        contact.profile.image = try jpegURI()
        let reactions = CIReactionCount(reaction: .emoji(emoji: .thumbsup), userReacted: false, totalReacted: 1)
        _ = try show(UIHostingController(rootView: ContactReactionMenu(contact: contact, reactionCount: reactions, showChatInfoSheet: .constant(false), profileRadius: 50).environmentObject(ChatModel.shared)))
        try await waitFor { !self.images.requests.isEmpty }
        XCTAssertEqual(images.requests.first, base64ImageRequest(try jpegURI()))
    }

    func testPickedWallpaperIsResizedByTheCoreFromItsFile() async throws {
        let png = try imageData(2, 2, "public.png")
        var resized: [(path: String, maxSize: Int32, png: Int32)] = []
        chatResizeImageFile = { path, maxSize, format in
            resized.append((path, maxSize, format))
            return png.base64EncodedString()
        }
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let url = fixtureURL("test.jpg")
        let saved = await saveWallpaper(.imageFile(image: UIImage(), url: url))
        let filename = try XCTUnwrap(saved)
        defer { removeWallpaperFile(fileName: filename) }
        XCTAssertEqual((filename as NSString).pathExtension, "png")
        XCTAssertEqual(try Data(contentsOf: getWallpaperFilePath(filename)), png)
        XCTAssertEqual(resized.map(\.path), [url.path])
        XCTAssertEqual(resized.map(\.maxSize), [5_000_000])
        XCTAssertEqual(resized.map(\.png), [-1])
        XCTAssertEqual(images.requests, [])
    }

    func testPickedAnimationWallpaperIsResizedByTheCoreFromItsFrame() async throws {
        let png = try imageData(2, 2, "public.png")
        var resized: [Int32] = []
        chatResizeImage = { _, maxSize, _ in
            resized.append(maxSize)
            return png.base64EncodedString()
        }
        try FileManager.default.createDirectory(at: getWallpaperDirectory(), withIntermediateDirectories: true)
        let frame = try XCTUnwrap(UIImage(data: try imageData(4, 4, "public.png")))
        let saved = await saveWallpaper(.animatedImage(image: frame, data: Data()))
        let filename = try XCTUnwrap(saved)
        defer { removeWallpaperFile(fileName: filename) }
        XCTAssertEqual(try Data(contentsOf: getWallpaperFilePath(filename)), png)
        XCTAssertEqual(resized, [5_000_000])
    }

    @MainActor
    private func show(_ host: UIViewController) throws -> UIWindow {
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = host
        window.frame = windowScene.screen.bounds
        window.isHidden = false
        windows.append(window)
        return window
    }

    @MainActor
    private func showRow<Content: View>(_ scrollView: EndlessScrollView<PictureRow>, @ViewBuilder _ content: @escaping () -> Content) throws -> UIWindow {
        let window = try show(UIHostingController(rootView: ScrollRepresentable(scrollView: scrollView) { (_: Int, _: PictureRow) in content() }))
        scrollView.updateItems([PictureRow(id: 1)])
        scrollViews.append(scrollView)
        return window
    }

    private func dataURIs(_ type: String) throws -> [String] {
        try XCTUnwrap(images.recording["chat_image_open_data_uri"]).keys.filter { $0.hasPrefix("data:image/\(type);") }.sorted { $0.count > $1.count }
    }

    private func jpegURI() throws -> String {
        try XCTUnwrap(dataURIs("jpg").first)
    }

    private func truncatedJpegURI() throws -> String {
        try XCTUnwrap(dataURIs("jpg").last)
    }

    private func avifURI() throws -> String {
        try XCTUnwrap(dataURIs("avif").first)
    }

    private func gifRequest() throws -> ImageRequest {
        ImageRequest(.dataURI(try XCTUnwrap(dataURIs("gif").first)), maxWidth: 16, maxHeight: 16)
    }

    private func slowDecodes() async throws -> [Task<DecodedImage?, Never>] {
        let decodes = (0 ..< 8).map { _ -> Task<DecodedImage?, Never> in
            let slow = request()
            images.add(slow.source, FakeImage(status: 0, width: 4, height: 4, frames: [FakeFrame(duration: 0)], decodeMs: 500))
            return Task { await DecodedImages.shared.decode(slow) }
        }
        try await waitFor { !self.images.requests.isEmpty }
        try await Task.sleep(nanoseconds: 100_000_000)
        return decodes
    }

    private func request() -> ImageRequest {
        ImageRequest(.dataURI("data:image/png;base64,\(Data(UUID().uuidString.utf8).base64EncodedString())"), maxWidth: 100, maxHeight: 100)
    }

    private func playingAnimation(frameMs: Int32 = 20) -> ImageRequest {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [frameMs, frameMs]))
        return animation
    }

    private func pngDataURI() -> String {
        "data:image/png;base64,\((Data([0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]) + Data(UUID().uuidString.utf8)).base64EncodedString())"
    }

    private func jpegHeaderURI(_ width: UInt16, _ height: UInt16) -> String {
        let frame: [UInt8] = [0xFF, 0xC0, 0x00, 0x11, 0x08, UInt8(height >> 8), UInt8(height & 0xFF), UInt8(width >> 8), UInt8(width & 0xFF), 0x03, 0x01, 0x22, 0x00, 0x02, 0x11, 0x01, 0x03, 0x11, 0x01]
        return "data:image/jpg;base64,\(Data([0xFF, 0xD8] + frame + [0xFF, 0xD9]).base64EncodedString())"
    }

    private func imageData(_ width: Int, _ height: Int, _ type: String) throws -> Data {
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        let image = try XCTUnwrap(UIGraphicsImageRenderer(size: CGSize(width: width, height: height), format: format).image { _ in }.cgImage)
        let data = NSMutableData()
        let destination = try XCTUnwrap(CGImageDestinationCreateWithData(data as CFMutableData, type as CFString, 1, nil))
        CGImageDestinationAddImage(destination, image, nil)
        XCTAssertTrue(CGImageDestinationFinalize(destination))
        return data as Data
    }

    private func pickedFile(_ data: Data) throws -> URL {
        let url = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        try data.write(to: url)
        addTeardownBlock { try? FileManager.default.removeItem(at: url) }
        return url
    }

    @MainActor
    private func removeTempFile(_ url: URL) {
        try? FileManager.default.removeItem(at: url)
        ChatModel.shared.filesToDelete.remove(url)
    }

    private func imageSources(_ html: String) -> [Substring] {
        html.components(separatedBy: "<img src=\"").dropFirst().map { $0.prefix(while: { $0 != "\"" }) }
    }

    private func pixels(_ image: UIImage) throws -> Data {
        try XCTUnwrap(image.cgImage?.dataProvider?.data) as Data
    }

    private func colour(_ image: UIImage) throws -> [UInt8] {
        let cgImage = try XCTUnwrap(image.cgImage)
        var rgba = [UInt8](repeating: 0, count: 4)
        rgba.withUnsafeMutableBytes { bytes in
            let context = CGContext(data: bytes.baseAddress, width: 1, height: 1, bitsPerComponent: 8, bytesPerRow: 4, space: CGColorSpace(name: CGColorSpace.sRGB)!, bitmapInfo: CGImageAlphaInfo.noneSkipLast.rawValue)
            context?.draw(cgImage, in: CGRect(x: 0, y: 0, width: 1, height: 1))
        }
        return Array(rgba.prefix(3))
    }

    @MainActor
    private func showsRowOfUnrecordedPixels(_ window: UIWindow) -> Bool {
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        format.preferredRange = .standard
        format.opaque = true
        guard let shown = UIGraphicsImageRenderer(bounds: window.bounds, format: format).image(actions: { _ in
            _ = window.drawHierarchy(in: window.bounds, afterScreenUpdates: true)
        }).cgImage else { return false }
        let (width, height) = (shown.width, shown.height)
        var rgba = [UInt8](repeating: 0, count: width * height * 4)
        let drawn = rgba.withUnsafeMutableBytes { bytes in
            CGContext(data: bytes.baseAddress, width: width, height: height, bitsPerComponent: 8, bytesPerRow: width * 4, space: CGColorSpace(name: CGColorSpace.sRGB)!, bitmapInfo: CGImageAlphaInfo.noneSkipLast.rawValue)
                .map { $0.draw(shown, in: CGRect(x: 0, y: 0, width: width, height: height)) } != nil
        }
        let columns = [1, 3, 5, 7, 9].map { width * $0 / 10 }
        return drawn && (0 ..< height).contains { y in
            columns.allSatisfy { x in rgba[(y * width + x) * 4 ..< (y * width + x) * 4 + 3].allSatisfy { abs(Int($0) - Int(unrecordedPixelByte)) <= 32 } }
        }
    }
}

private let unrecordedPixelByte: UInt8 = 0x80

private let fixturesDirectory = URL(fileURLWithPath: #filePath).deletingLastPathComponent().appendingPathComponent("../../../tests/fixtures").standardizedFileURL

private func fixtureURL(_ path: String) -> URL {
    fixturesDirectory.appendingPathComponent(path)
}

private func recordedFrames() throws -> [String: [String: [String: FakeImage]]] {
    let functions = try XCTUnwrap(try fixtureJSON("images/open-frames") as? [String: [String: [String: Any]]])
    return try functions.mapValues { pictures in try pictures.mapValues { boxes in try boxes.mapValues(FakeImage.recorded) } }
}

@MainActor
private final class ShownImages {
    var images: [UIImage?] = []

    @discardableResult
    func record(_ image: UIImage?) -> some View {
        images.append(image)
        return Color.clear.frame(width: 10, height: 10)
    }
}

@MainActor
private final class RowBuilds {
    private(set) var count = 0

    func record() -> Int {
        count += 1
        return count
    }
}

private struct PictureRow: Identifiable, Hashable {
    let id: Int64
}

private struct FakeFrame {
    var duration: Int32
    var rgba: Data? = nil
    var bgra: Data? = nil
}

private struct FakeImage {
    var status: Int32
    var width: Int32 = 0
    var height: Int32 = 0
    var frames: [FakeFrame] = []
    var loopCount: Int32 = 0
    var hasAlpha: Int32 = 0
    var colourProfile: Int32 = 0
    var decodeMs: UInt32 = 0
    var openMs: UInt32 = 0

    static func still(_ width: Int32, _ height: Int32) -> FakeImage {
        FakeImage(status: 0, width: width, height: height, frames: [FakeFrame(duration: 0)], loopCount: 1)
    }

    static func animation(_ width: Int32, _ height: Int32, _ durations: [Int32], loopCount: Int32 = 0) -> FakeImage {
        FakeImage(status: 0, width: width, height: height, frames: durations.map { FakeFrame(duration: $0) }, loopCount: loopCount)
    }

    static let unsupported = FakeImage(status: 1)
    static let refused = FakeImage(status: 2)

    static func recorded(_ json: Any) throws -> FakeImage {
        let recorded = try XCTUnwrap(json as? [String: Any])
        let info = try XCTUnwrap((recorded["info"] as? [Int]).flatMap { $0.count == 7 ? $0.map(Int32.init) : nil })
        let frames = try XCTUnwrap(recorded["frames"] as? [[String: Any]]).map { frame in
            FakeFrame(
                duration: Int32(frame["duration"] as? Int ?? -1),
                rgba: (frame["rgba"] as? String).flatMap { Data(base64Encoded: $0) },
                bgra: (frame["bgra"] as? String).flatMap { Data(base64Encoded: $0) }
            )
        }
        return FakeImage(status: info[5], width: info[0], height: info[1], frames: frames, loopCount: info[3], hasAlpha: info[4], colourProfile: info[6])
    }
}

private final class FakeImages {
    let recording: [String: [String: [String: FakeImage]]]
    private let fixtureFiles: [(path: String, data: Data)]
    private let lock = NSLock()
    private var overrides: [ImageSource: FakeImage] = [:]
    private var sessions: [UnsafeMutableRawPointer: (image: FakeImage, frame: Int)] = [:]
    private var openedRequests: [ImageRequest] = []
    private var unrecordedRequests: [ImageRequest] = []
    private var closedCount = 0
    private var frameCount = 0

    init(recording: [String: [String: [String: FakeImage]]]) {
        self.recording = recording
        fixtureFiles = (recording["chat_image_open_file"] ?? [:]).keys.compactMap { path in
            (try? Data(contentsOf: fixtureURL(path))).map { (path, $0) }
        }
    }

    var requests: [ImageRequest] { locked { openedRequests } }
    var unrecorded: [ImageRequest] { locked { unrecordedRequests } }
    var closed: Int { locked { closedCount } }
    var frames: Int { locked { frameCount } }
    var openSessions: Int { locked { sessions.count } }

    func add(_ source: ImageSource, _ image: FakeImage) {
        locked { overrides[source] = image }
    }

    func slow(_ request: ImageRequest, _ decodeMs: UInt32) throws {
        var image = try XCTUnwrap(recorded(request))
        image.decodeMs = decodeMs
        add(request.source, image)
    }

    func recorded(_ request: ImageRequest) -> FakeImage? {
        let picture: [String: FakeImage]? = switch request.source {
        case let .file(url, nil, _), let .linkPreview(url): fixturePath(url).flatMap { recording["chat_image_open_file"]?[$0] }
        case .file: nil
        case let .pickedFile(url): fixturePath(url).flatMap { recording["chat_image_open_picked_file"]?[$0] }
        case let .dataURI(uri): recording["chat_image_open_data_uri"]?[uri]
        }
        return picture?["\(request.maxWidth)x\(request.maxHeight)"]
    }

    var api: ChatImageAPI {
        ChatImageAPI(
            open: { request, info in self.open(request, info) },
            nextFrame: { handle, pixels, rowBytes, format in self.nextFrame(handle, pixels, Int(rowBytes), format) },
            close: { handle in self.close(handle) }
        )
    }

    private func fixturePath(_ url: URL) -> String? {
        let path = url.standardizedFileURL.path
        let directory = fixturesDirectory.path + "/"
        if path.hasPrefix(directory) { return String(path.dropFirst(directory.count)) }
        let data = try? Data(contentsOf: url)
        return fixtureFiles.first { $0.data == data }?.path
    }

    private func open(_ request: ImageRequest, _ info: UnsafeMutablePointer<chat_image_info>) -> UnsafeMutableRawPointer? {
        let image = locked { overrides[request.source] } ?? recorded(request)
        usleep((image?.openMs ?? 0) * 1000)
        return locked {
            openedRequests.append(request)
            guard let image else {
                unrecordedRequests.append(request)
                info.pointee.status = 2
                return nil
            }
            info.pointee = chat_image_info(width: image.width, height: image.height, frame_count: Int32(image.frames.count), loop_count: image.loopCount, has_alpha: image.hasAlpha, status: image.status, colour_profile: image.colourProfile)
            guard !image.frames.isEmpty else { return nil }
            let handle = UnsafeMutableRawPointer.allocate(byteCount: 1, alignment: 1)
            sessions[handle] = (image, 0)
            return handle
        }
    }

    private func nextFrame(_ handle: UnsafeMutableRawPointer, _ pixels: UnsafeMutablePointer<UInt8>, _ rowBytes: Int, _ format: Int32) -> Int32 {
        guard let (image, index) = locked({ sessions[handle] }) else { return -1 }
        usleep(image.decodeMs * 1000)
        let frame = image.frames[index]
        let rowSize = Int(image.width) * 4
        let recorded = format == 1 ? frame.bgra : frame.rgba
        for row in 0 ..< Int(image.height) {
            if let recorded {
                recorded.copyBytes(to: pixels + row * rowBytes, from: row * rowSize ..< (row + 1) * rowSize)
            } else {
                (pixels + row * rowBytes).update(repeating: unrecordedPixelByte, count: rowSize)
            }
        }
        locked {
            sessions[handle]?.frame = (index + 1) % image.frames.count
            frameCount += 1
        }
        return frame.duration
    }

    private func close(_ handle: UnsafeMutableRawPointer) {
        locked {
            sessions[handle] = nil
            closedCount += 1
        }
        handle.deallocate()
    }

    private func locked<T>(_ f: () -> T) -> T {
        lock.lock()
        defer { lock.unlock() }
        return f()
    }
}
