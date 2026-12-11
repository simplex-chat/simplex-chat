import XCTest
import Combine
import SwiftUI
@testable import SimpleXChat

final class ShareSheetTests: XCTestCase {
    private let sendCmd = sendSimpleXCmdStr
    private let api = chatImageAPI
    private let pictures = OpenedPictures()
    private var window: UIWindow?

    override func setUpWithError() throws {
        let commands = try XCTUnwrap(try fixtureJSON("share/chats") as? [String: [String: Any]])["commands"] ?? [:]
        sendSimpleXCmdStr = { cmd, _, _ in commands[cmd].flatMap { try? JSONSerialization.data(withJSONObject: singleFieldJSON($0)) } }
        chatImageAPI = pictures.api
    }

    @MainActor
    override func tearDown() async throws {
        window?.isHidden = true
        window?.rootViewController = nil
        sendSimpleXCmdStr = sendCmd
        chatImageAPI = api
        pictures.requests.forEach(DecodedImages.shared.remove)
    }

    @MainActor
    func testChatsAreListedBeforeTheirPicturesAreDecoded() async throws {
        let model = ShareModel()
        var openedWhenListed: [ImageRequest]?
        let listed = model.$isLoaded.sink { if $0 { openedWhenListed = self.pictures.requests } }
        let user = try XCTUnwrap(try apiGetActiveUser())
        await model.loadChats(user)
        listed.cancel()
        let images = model.chats.compactMap(\.chatInfo.image)
        XCTAssertEqual(images.count, 2)
        XCTAssertEqual(openedWhenListed, [], "pictures decoded before the chats were listed")
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = UIHostingController(rootView: ShareView(model: model))
        window.frame = windowScene.screen.bounds
        window.isHidden = false
        self.window = window
        let rowPictures = Set(images.map { ImageRequest(.dataURI($0), maxSize: CGSize(width: 30, height: 30), scale: windowScene.screen.scale) })
        try? await waitFor { Set(self.pictures.requests) == rowPictures }
        XCTAssertEqual(Set(pictures.requests), rowPictures)
    }

    @MainActor
    func testPictureTooLargeIsSentAsFileOrCancelled() throws {
        try FileManager.default.createDirectory(at: getAppFilesDirectory(), withIntermediateDirectories: true)
        let fileName = "too-large.jpg"
        try Data([0xFF, 0xD8, 0xFF]).write(to: getAppFilePath(fileName))
        defer { try? FileManager.default.removeItem(at: getAppFilePath(fileName)) }
        let model = ShareModel()
        model.pictureAsFile = .data(cryptoFile: CryptoFile.plain(fileName))
        model.sendPictureAsFile()
        guard case let .data(file)? = model.sharedContent else { return XCTFail("file") }
        XCTAssertEqual(file.filePath, fileName)
        XCTAssertNil(model.pictureAsFile)
        XCTAssertFalse(model.bottomBar.isLoading)
        var completed = false
        model.completion = { completed = true }
        model.pictureAsFile = .data(cryptoFile: CryptoFile.plain(fileName))
        model.cancelPictureAsFile()
        XCTAssertTrue(completed)
        XCTAssertNil(model.pictureAsFile)
        XCTAssertFalse(FileManager.default.fileExists(atPath: getAppFilePath(fileName).path))
    }
}

private final class OpenedPictures {
    private let lock = NSLock()
    private var opened: [ImageRequest] = []

    var requests: [ImageRequest] {
        lock.lock()
        defer { lock.unlock() }
        return opened
    }

    var api: ChatImageAPI {
        ChatImageAPI(
            open: { request, info in
                self.lock.lock()
                self.opened.append(request)
                self.lock.unlock()
                info.pointee.status = 2
                return nil
            },
            nextFrame: { _, _, _, _ in -1 },
            close: { _ in }
        )
    }
}
