import XCTest
import SwiftUI
@testable import SimpleX
@testable import SimpleXChat

final class ImageDecodingTests: XCTestCase {
    private let api = chatImageAPI
    private var images = FakeImages()

    override func setUp() {
        images = FakeImages()
        chatImageAPI = images.api
    }

    override func tearDown() {
        chatImageAPI = api
        XCTAssertEqual(images.openSessions, 0, "sessions left open after \(images.requests.count) opens")
    }

    func testDataURIIsDecodedByTheCore() throws {
        let uri = dataURI()
        images.add(.dataURI(uri), .still(40, 30))
        let image = try XCTUnwrap(imageFromBase64(uri))
        XCTAssertEqual(image.size, CGSize(width: 40, height: 30))
        XCTAssertEqual(try firstPixel(image), FakeImages.pixel)
        XCTAssertEqual(images.requests, [ImageRequest(.dataURI(uri), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)])
        XCTAssertEqual(images.closed, 1)
        XCTAssertNotNil(cachedImageFromBase64(uri))
        XCTAssertNotNil(imageFromBase64(uri))
        XCTAssertEqual(images.requests.count, 1)
    }

    func testRefusedDataURIsHaveNoImage() {
        let refused = dataURI()
        let unsupported = dataURI()
        images.add(.dataURI(refused), .refused)
        images.add(.dataURI(unsupported), .unsupported)
        XCTAssertNil(imageFromBase64(refused))
        XCTAssertNil(imageFromBase64(unsupported))
        XCTAssertNil(imageFromBase64(dataURI()))
        XCTAssertNil(cachedImageFromBase64(refused))
        XCTAssertEqual(images.requests.count, 3)
    }

    func testOpenedImageIsChecked() {
        let large = request(maxWidth: 100, maxHeight: 100)
        let contradictory = request()
        images.add(large.source, .still(101, 10))
        images.add(contradictory.source, FakeImage(status: 1, width: 10, height: 10, frames: [0]))
        guard case .refused = decodeImage(large) else { return XCTFail("frame above the box") }
        guard case .unsupported = decodeImage(contradictory) else { return XCTFail("status 1 with a handle") }
        XCTAssertEqual(images.closed, 2)
    }

    func testAnimationIsDecodedAsItsFirstFrame() throws {
        let animation = request()
        images.add(animation.source, .animation(64, 48, [50, 50, 50]))
        guard case let .animated(image) = decodeImage(animation) else { return XCTFail("animation") }
        XCTAssertEqual(image.size, CGSize(width: 64, height: 48))
        XCTAssertEqual(images.closed, 1)
    }

    func testPicturesHaveTheColourSpaceOfTheirProfile() {
        let p3Still = request()
        let p3Animation = request()
        let srgb = request()
        images.add(p3Still.source, FakeImage(status: 0, width: 4, height: 4, frames: [0], colourProfile: 1))
        images.add(p3Animation.source, FakeImage(status: 0, width: 4, height: 4, frames: [50, 50], colourProfile: 1))
        images.add(srgb.source, .still(4, 4))
        XCTAssertEqual(decodeImage(p3Still).image?.cgImage?.colorSpace?.name, CGColorSpace.displayP3)
        XCTAssertEqual(decodeImage(p3Animation).image?.cgImage?.colorSpace?.name, CGColorSpace.displayP3)
        XCTAssertEqual(decodeImage(srgb).image?.cgImage?.colorSpace?.name, CGColorSpace.sRGB)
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
            ImageRequest(.file(getAppFilePath("image.jpg"), cryptoArgs), maxWidth: 900, maxHeight: 2700)
        )
        XCTAssertEqual(fullImageRequest(file), ImageRequest(.file(getAppFilePath("image.jpg"), cryptoArgs), maxWidth: MAX_IMAGE_DIMENSION, maxHeight: MAX_IMAGE_DIMENSION))
        XCTAssertEqual(loadedImageRequest(file, maxSize: CGSize(width: CGFloat.infinity, height: 0), scale: 3)?.maxWidth, MAX_IMAGE_DIMENSION)
        XCTAssertEqual(loadedImageRequest(file, maxSize: CGSize(width: CGFloat.infinity, height: 0), scale: 3)?.maxHeight, 1)
        XCTAssertNil(loadedImageRequest(CIFile.getSample(fileStatus: .rcvInvitation), maxSize: CGSize(width: 1, height: 1), scale: 1))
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
            ImageRequest(.file(getAppFilePath(source.filePath), source.cryptoArgs), maxWidth: 200, maxHeight: 600)
        )
    }

    func testConcurrentDecodesOpenOneSession() async throws {
        let shared = request()
        images.add(shared.source, FakeImage(status: 0, width: 8, height: 8, frames: [0], decodeMs: 100))
        async let first = DecodedImages.shared.decode(shared)
        async let second = DecodedImages.shared.decode(shared)
        let (a, b) = await (first, second)
        XCTAssertNotNil(a.image)
        XCTAssertTrue(a.image === b.image)
        XCTAssertTrue(DecodedImages.shared.cached(shared)?.image === a.image)
        XCTAssertEqual(images.requests, [shared])
    }

    @MainActor
    func testViewUpdatesDecodeOnce() async throws {
        let uri = dataURI()
        images.add(.dataURI(uri), FakeImage(status: 0, width: 20, height: 10, frames: [0], decodeMs: 50))
        let shown = ShownImages()
        let view = { Base64Image(uri) { image in shown.record(image) } }
        let host = UIHostingController(rootView: view())
        let window = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first.map { UIWindow(windowScene: $0) })
        window.rootViewController = host
        window.isHidden = false
        defer { window.isHidden = true }
        try await waitFor { shown.images.last??.size == CGSize(width: 20, height: 10) }
        for _ in 0 ..< 3 {
            host.rootView = view()
            host.view.setNeedsLayout()
            host.view.layoutIfNeeded()
        }
        XCTAssertNil(shown.images.first ?? nil)
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testChatRowIsMeasuredWithItsPicture() async throws {
        let uri = dataURI()
        images.add(.dataURI(uri), FakeImage(status: 0, width: 20, height: 200, frames: [0], decodeMs: 300))
        let scrollView = EndlessScrollView<PictureRow>(frame: .zero)
        let window = try showRow(scrollView) {
            Base64Image(uri) { image in
                if let image { Image(uiImage: image) }
            }
        }
        defer { window.isHidden = true }
        var rowHeight: CGFloat { scrollView.listState.visibleItems.first?.view.frame.height ?? 0 }
        for _ in 0 ..< 100 where rowHeight < 200 {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        XCTAssertGreaterThanOrEqual(rowHeight, 200)
        XCTAssertEqual(images.requests.count, 1)
    }

    @MainActor
    func testChatRowPictureIsRequestedAtTheScreenScale() async throws {
        let file = CIFile.getSample(fileName: "row.jpg", filePath: "row.jpg", fileStatus: .rcvComplete)
        let item = ChatItem.getSample(1, .directRcv, .now, "", file: file)
        let window = try showRow(EndlessScrollView<PictureRow>(frame: .zero)) {
            CIImageView(chatItem: item, maxWidth: 100, showFullScreenImage: .constant(false))
                .environmentObject(ChatModel.shared)
        }
        defer { window.isHidden = true }
        try await waitFor { !self.images.requests.isEmpty }
        let scale = Int(try XCTUnwrap(window.windowScene).screen.scale)
        XCTAssertEqual(images.requests, [ImageRequest(.file(getAppFilePath("row.jpg"), nil), maxWidth: 100 * scale, maxHeight: 300 * scale)])
    }

    @MainActor
    func testAnimationPlaysInAChatRow() async throws {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [20, 20, 20], loopCount: 2))
        var window: UIWindow? = try showRow(EndlessScrollView<PictureRow>(frame: .zero)) {
            DecodedImageView(animation) { decoded in
                if case let .animated(first) = decoded {
                    AnimatedImageView(request: animation, first: first).frame(width: 40, height: 40)
                }
            }
        }
        for _ in 0 ..< 200 where images.frames < 7 || images.openSessions > 0 {
            try await Task.sleep(nanoseconds: 50_000_000)
        }
        XCTAssertEqual(images.requests.count, 2)
        XCTAssertEqual(images.frames, 7)
        XCTAssertEqual(images.openSessions, 0)
        XCTAssertEqual(images.rewound, 1)
        try await Task.sleep(nanoseconds: 1_000_000_000)
        XCTAssertEqual(images.requests.count, 2, "opened again while shown")
        window?.isHidden = true
        window = nil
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
    func testAnimationPlaysItsLoops() async {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [20, 20, 20], loopCount: 2))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 6)
        XCTAssertEqual(images.rewound, 1)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testAnimationStopsOnFrameError() async {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [20, -1, 20]))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 1)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testAnimationStopsOnSlowFrames() async {
        let animation = request()
        images.add(animation.source, FakeImage(status: 0, width: 4, height: 4, frames: [20, 20, 20, 20], decodeMs: 120))
        let shown = ShownImages()
        await playAnimation(animation) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 2)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testWaitForADecoderIsNotDecodeTime() async throws {
        let animation = request()
        images.add(animation.source, .animation(4, 4, [500, 500, 500, 500], loopCount: 1))
        let shown = ShownImages()
        let playing = Task { await playAnimation(animation) { shown.record($0) } }
        for decoded in 1 ... 2 {
            try await waitFor { self.images.frames >= decoded }
            let decoders = DispatchSemaphore(value: 0)
            for _ in 0 ..< 2 {
                Task.detached { await onAnimationDecoder { _ = decoders.wait() } }
            }
            try await Task.sleep(nanoseconds: 800_000_000)
            decoders.signal()
            decoders.signal()
        }
        await playing.value
        XCTAssertEqual(shown.images.count, 4)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testStillImageIsNotPlayed() async {
        let still = request()
        images.add(still.source, .still(4, 4))
        let shown = ShownImages()
        await playAnimation(still) { shown.record($0) }
        XCTAssertEqual(shown.images.count, 0)
        XCTAssertEqual(images.closed, 1)
    }

    @MainActor
    func testPickedImageFile() throws {
        let url = try pickedFile(Data("picked".utf8))
        images.add(.pickedFile(url), .still(30, 20))
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("image file") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size, CGSize(width: 30, height: 20))
        XCTAssertEqual(try Data(contentsOf: copy), Data("picked".utf8))
        XCTAssertEqual(images.requests, [ImageRequest(.pickedFile(url), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)])
    }

    func testPickedAnimationKeepsItsBytes() throws {
        let bytes = Data("GIF89a animation".utf8)
        let url = try pickedFile(bytes)
        images.add(.pickedFile(url), .animation(30, 20, [50, 50]))
        guard case let .animatedImage(image, data)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("animated image") }
        XCTAssertEqual(image.size, CGSize(width: 30, height: 20))
        XCTAssertEqual(data, bytes)
    }

    @MainActor
    func testPickedFileInAnotherFormatIsConverted() throws {
        let url = try pickedFile(pngData(12, 8))
        images.add(.pickedFile(url), .unsupported)
        guard case let .imageFile(image, copy)? = UploadContent.loadImageFileFromURL(url: url) else { return XCTFail("converted image") }
        defer { removeTempFile(copy) }
        XCTAssertEqual(image.size, CGSize(width: 12, height: 8))
    }

    func testSharedPictureFileIsDownsampled() throws {
        let url = try pickedFile(pngData(400, 300))
        XCTAssertEqual(downsampleImage(at: url, to: 100)?.size, CGSize(width: 100, height: 75))
    }

    @MainActor
    func testRefusedPickedFileIsNotAdded() async throws {
        let url = try pickedFile(Data("refused".utf8))
        images.add(.pickedFile(url), .refused)
        XCTAssertNil(UploadContent.loadImageFileFromURL(url: url))
        try await waitFor { (getTopViewController() as? UIAlertController)?.title == "Image cannot be used" }
        AlertManager.shared.presentAlert = false
        try await waitFor { !(getTopViewController() is UIAlertController) }
        AlertManager.shared.alertView = nil
    }

    func testMarkdownPicturesAreReencodedFromTheCore() throws {
        let shown = pngDataURI()
        let refused = pngDataURI()
        let wide = pngDataURI()
        images.add(.dataURI(shown), .still(3, 2))
        images.add(.dataURI(refused), .refused)
        images.add(.dataURI(wide), .still(4321, 1))
        let html = htmlShowingTagsAsText("![a](\(shown))\n\n![b](\(refused))\n\n![c](\(wide))")
        let sources = imageSources(html)
        XCTAssertEqual(sources.count, 1)
        let png = try XCTUnwrap(Data(base64Encoded: String(try XCTUnwrap(sources.first).dropFirst("data:image/png;base64,".count))))
        XCTAssertEqual(UIImage(data: png)?.size, CGSize(width: 3, height: 2))
        XCTAssertFalse(html.contains(shown))
        XCTAssertEqual(images.requests.map(\.maxWidth), [4321, 4321, 4321])
    }

    func testMarkdownPicturesWithinTheFileBudget() {
        let first = pngDataURI()
        let second = pngDataURI()
        images.add(.dataURI(first), .still(2160, 4000))
        images.add(.dataURI(second), .still(2160, 321))
        XCTAssertEqual(imageSources(htmlShowingTagsAsText("![a](\(first))\n\n![b](\(second))")).count, 1)
    }

    @MainActor
    func testWallpaperIsDecodedByTheCore() async throws {
        let filename = "wallpaper-test-\(UUID().uuidString).jpg"
        let wallpaper = WallpaperType.image(filename, nil, nil)
        let request = ImageRequest(.pickedFile(getWallpaperFilePath(filename)), maxWidth: MAX_IMAGE_DIMENSION, maxHeight: MAX_IMAGE_DIMENSION)
        images.add(request.source, .still(60, 40))
        XCTAssertNil(wallpaper.uiImage)
        let loaded = await wallpaper.loadImage()
        let image = try XCTUnwrap(loaded)
        XCTAssertEqual(image.size, CGSize(width: 60, height: 40))
        XCTAssertTrue(wallpaper.uiImage === image)
        XCTAssertEqual(images.requests, [request])
        removeWallpaperFile(fileName: filename)
        XCTAssertNil(wallpaper.uiImage)
        XCTAssertNil(DecodedImages.shared.cached(request))
    }

    @MainActor
    private func showRow<Content: View>(_ scrollView: EndlessScrollView<PictureRow>, @ViewBuilder _ content: @escaping () -> Content) throws -> UIWindow {
        let host = UIHostingController(rootView: ScrollRepresentable(scrollView: scrollView) { (_: Int, _: PictureRow) in content() })
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = host
        window.frame = windowScene.screen.bounds
        window.isHidden = false
        scrollView.updateItems([PictureRow(id: 1)])
        return window
    }

    private func request(maxWidth: Int = 100, maxHeight: Int = 100) -> ImageRequest {
        ImageRequest(.dataURI(dataURI()), maxWidth: maxWidth, maxHeight: maxHeight)
    }

    private func dataURI() -> String {
        "data:image/png;base64,\(Data(UUID().uuidString.utf8).base64EncodedString())"
    }

    private func pngDataURI() -> String {
        "data:image/png;base64,\((Data([0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]) + Data(UUID().uuidString.utf8)).base64EncodedString())"
    }

    private func pngData(_ width: Int, _ height: Int) -> Data {
        let format = UIGraphicsImageRendererFormat.default()
        format.scale = 1
        return UIGraphicsImageRenderer(size: CGSize(width: width, height: height), format: format).pngData { _ in }
    }

    private func pickedFile(_ data: Data) throws -> URL {
        try FileManager.default.createDirectory(at: getTempFilesDirectory(), withIntermediateDirectories: true)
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

    private func firstPixel(_ image: UIImage) throws -> [UInt8] {
        Array((try XCTUnwrap(image.cgImage?.dataProvider?.data) as Data).prefix(4))
    }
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

private struct PictureRow: Identifiable, Hashable {
    let id: Int64
}

private struct FakeImage {
    var status: Int32
    var width: Int32
    var height: Int32
    var frames: [Int32]
    var loopCount: Int32 = 0
    var decodeMs: UInt32 = 0
    var colourProfile: Int32 = 0

    static func still(_ width: Int32, _ height: Int32) -> FakeImage {
        FakeImage(status: 0, width: width, height: height, frames: [0], loopCount: 1)
    }

    static func animation(_ width: Int32, _ height: Int32, _ frames: [Int32], loopCount: Int32 = 0) -> FakeImage {
        FakeImage(status: 0, width: width, height: height, frames: frames, loopCount: loopCount)
    }

    static let unsupported = FakeImage(status: 1, width: 0, height: 0, frames: [])
    static let refused = FakeImage(status: 2, width: 0, height: 0, frames: [])
}

private final class FakeImages {
    static let pixel: [UInt8] = [1, 2, 3, 255]
    static let pixelValue = pixel.withUnsafeBytes { $0.load(as: UInt32.self) }
    private let lock = NSLock()
    private var images: [ImageSource: FakeImage] = [:]
    private var sessions: [UnsafeMutableRawPointer: (image: FakeImage, frame: Int)] = [:]
    private var openedRequests: [ImageRequest] = []
    private var closedCount = 0
    private var rewoundCount = 0
    private var frameCount = 0

    var requests: [ImageRequest] { locked { openedRequests } }
    var closed: Int { locked { closedCount } }
    var rewound: Int { locked { rewoundCount } }
    var frames: Int { locked { frameCount } }
    var openSessions: Int { locked { sessions.count } }

    func add(_ source: ImageSource, _ image: FakeImage) {
        locked { images[source] = image }
    }

    var api: ChatImageAPI {
        ChatImageAPI(
            open: { request, info in self.open(request, info) },
            nextFrame: { handle, pixels, rowBytes, _ in self.nextFrame(handle, pixels, Int(rowBytes)) },
            rewind: { handle in self.locked { self.sessions[handle]?.frame = 0; self.rewoundCount += 1 } },
            close: { handle in self.close(handle) }
        )
    }

    private func open(_ request: ImageRequest, _ info: UnsafeMutablePointer<chat_image_info>) -> UnsafeMutableRawPointer? {
        locked {
            openedRequests.append(request)
            guard let image = images[request.source] else {
                info.pointee.status = 2
                return nil
            }
            info.pointee = chat_image_info(width: image.width, height: image.height, frame_count: Int32(image.frames.count), loop_count: image.loopCount, has_alpha: 0, status: image.status, colour_profile: image.colourProfile)
            guard !image.frames.isEmpty else { return nil }
            let handle = UnsafeMutableRawPointer.allocate(byteCount: 1, alignment: 1)
            sessions[handle] = (image, 0)
            return handle
        }
    }

    private func nextFrame(_ handle: UnsafeMutableRawPointer, _ pixels: UnsafeMutablePointer<UInt8>, _ rowBytes: Int) -> Int32 {
        guard let (image, frame) = locked({ sessions[handle] }) else { return -1 }
        usleep(image.decodeMs * 1000)
        let count = rowBytes / 4 * Int(image.height)
        pixels.withMemoryRebound(to: UInt32.self, capacity: count) { $0.update(repeating: FakeImages.pixelValue, count: count) }
        locked {
            sessions[handle]?.frame = (frame + 1) % image.frames.count
            frameCount += 1
        }
        return image.frames[frame]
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
