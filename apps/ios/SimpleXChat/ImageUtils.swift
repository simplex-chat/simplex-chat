//
//  ImageUtils.swift
//  SimpleX (iOS)
//
//  Created by Evgeny on 24/12/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//

import Foundation
import SwiftUI
import AVKit
import LinkPresentation
import Metal
import UniformTypeIdentifiers

public func getLoadedFileSource(_ file: CIFile?) -> CryptoFile? {
    if let file = file, file.loaded {
        return file.fileSource
    }
    return nil
}

public struct PictureRequest: Hashable {
    fileprivate let key: String
    fileprivate let source: PictureSource
    fileprivate let box: PictureBox?
    fileprivate let loadedFile: String?

    fileprivate var preview: Bool {
        source.requestOrigin == .othersPreview
    }

    public static func == (a: PictureRequest, b: PictureRequest) -> Bool {
        a.key == b.key
    }

    public func hash(into hasher: inout Hasher) {
        hasher.combine(key)
    }
}

public enum PictureBox {
    case view(CGSize)
    case fullSize
}

public func pictureRequest(_ file: CIFile?, box: CGSize? = nil) -> PictureRequest? {
    guard let file, let fileSource = getLoadedFileSource(file) else { return nil }
    let path = getAppFilePath(fileSource.filePath).path
    let box = box.map(PictureBox.view) ?? .fullSize
    let (width, height) = pictureBox(box)
    let loadedFile = "\(file.fileId) \(path)"
    return PictureRequest(key: "\(loadedFile) \(width)x\(height)", source: .file(path, fileSource.cryptoArgs), box: box, loadedFile: loadedFile)
}

public func previewRequest(_ base64Encoded: String?, box: CGSize? = nil) -> PictureRequest? {
    base64Encoded.map { uri in
        let box = box.map(PictureBox.view)
        let key = box.map { box in
            let (width, height) = pictureBox(box)
            return "\(width)x\(height) \(uri)"
        } ?? uri
        return PictureRequest(key: key, source: previewSource(uri), box: box, loadedFile: nil)
    }
}

public func previewCoverBox(_ side: CGFloat, _ base64Encoded: String?, scale: CGFloat, in scope: PictureScope) -> CGSize {
    let ratio = previewSize(base64Encoded, in: scope).map { $0.width > 0 ? $0.height / $0.width : 1 } ?? 1
    return CGSize(width: side * scale * max(1, 1 / ratio), height: side * scale * max(1, ratio))
}

public func pictureCovers(_ size: CGSize, _ box: CGSize) -> Bool {
    size.height > 0 && size.width >= min(box.width, box.height * size.width / size.height).rounded(.down)
}

public func cachedPicture(_ request: PictureRequest) -> LoadedPicture? {
    pictureCache(request).object(forKey: request.key as NSString)?.picture
}

public func largestCachedPicture(_ file: CIFile?) -> LoadedPicture? {
    guard let loadedFile = pictureRequest(file)?.loadedFile, let keys = filePictureKeys.object(forKey: loadedFile as NSString) as? Set<String> else { return nil }
    return keys.compactMap { loadedPictureCache.object(forKey: $0 as NSString)?.picture }.max { $0.image.size.width < $1.image.size.width }
}

public func loadPicture(_ request: PictureRequest, in scope: PictureScope) async -> LoadedPicture? {
    if let picture = cachedPicture(request) { return picture }
    return await PictureDecoder.shared.decode(request, scope)
}

public struct PictureView<Content: View, Placeholder: View, Failure: View>: View {
    private let request: PictureRequest?
    private let content: (LoadedPicture) -> Content
    private let placeholder: () -> Placeholder
    private let failure: (() -> Failure)?
    @Environment(\.pictureScope) private var scope
    @State private var loaded: (request: PictureRequest, picture: LoadedPicture)?
    @State private var failed: PictureRequest?

    public init(_ request: PictureRequest?, @ViewBuilder content: @escaping (LoadedPicture) -> Content, @ViewBuilder placeholder: @escaping () -> Placeholder, @ViewBuilder failure: @escaping () -> Failure) {
        self.request = request
        self.content = content
        self.placeholder = placeholder
        self.failure = failure
    }

    public init(_ request: PictureRequest?, @ViewBuilder content: @escaping (LoadedPicture) -> Content, @ViewBuilder placeholder: @escaping () -> Placeholder) where Failure == EmptyView {
        self.request = request
        self.content = content
        self.placeholder = placeholder
        failure = nil
    }

    public var body: some View {
        if let request, let shown = shownPicture(request) {
            content(shown.picture)
                .task(id: request) {
                    if !shown.current {
                        await load(request)
                    } else if loaded?.request != request {
                        loaded = (request, shown.picture)
                    }
                }
        } else if let failure, failed == request {
            failure()
        } else {
            placeholder()
                .task(id: request) {
                    if let request {
                        await load(request)
                    }
                }
        }
    }

    private func shownPicture(_ request: PictureRequest) -> (picture: LoadedPicture, current: Bool)? {
        if let picture = loaded.flatMap({ $0.request == request ? $0.picture : nil }) ?? cachedPicture(request) {
            return (picture, true)
        }
        if let loaded, loaded.request.source == request.source, failed != request {
            return (loaded.picture, loaded.picture.whole || pictureCovers(loaded.picture.image.size, pictureBoxSize(request.box)))
        }
        return nil
    }

    private func load(_ request: PictureRequest) async {
        if let picture = await loadPicture(request, in: scope), !Task.isCancelled {
            loaded = (request, picture)
        } else if !Task.isCancelled {
            if let loaded, loaded.request.source == request.source {
                self.loaded = (request, loaded.picture)
            } else {
                failed = request
            }
        }
    }
}

public final class PictureScope: @unchecked Sendable {
    private let lock = NSLock()
    private var refused = Set<String>()
    private var wakes = currentPictureWakes()

    public init() {}

    fileprivate func isRefused(_ key: String) -> Bool {
        lock.lock()
        defer { lock.unlock() }
        forgetIfWoken()
        return refused.contains(key)
    }

    fileprivate func refuse(_ key: String, wakesBefore: Int) {
        lock.lock()
        defer { lock.unlock() }
        forgetIfWoken()
        if wakes == wakesBefore {
            refused.insert(key)
        }
    }

    private func forgetIfWoken() {
        let now = currentPictureWakes()
        if now != wakes {
            refused.removeAll()
            wakes = now
        }
    }
}

public let appPictureScope = PictureScope()

public final class PictureScopes {
    private var owner: AnyHashable?
    private var scope = PictureScope()

    public init() {}

    public func scope<Owner: Hashable>(for owner: Owner) -> PictureScope {
        let owner = AnyHashable(owner)
        if owner != self.owner {
            self.owner = owner
            scope = PictureScope()
        }
        return scope
    }
}

public struct NewPictureScope: ViewModifier {
    @State private var scope = PictureScope()

    public init() {}

    public func body(content: Content) -> some View {
        content.environment(\.pictureScope, scope)
    }
}

extension EnvironmentValues {
    struct PictureScopeKey: EnvironmentKey {
        static let defaultValue: PictureScope = appPictureScope
    }

    public var pictureScope: PictureScope {
        get { self[PictureScopeKey.self] }
        set { self[PictureScopeKey.self] = newValue }
    }
}

public var pictureDecodesPending: Bool {
    pendingDecodesLock.lock()
    defer { pendingDecodesLock.unlock() }
    return pendingDecodes > 0
}

private func decodePicture(_ request: PictureRequest, _ scope: PictureScope) -> LoadedPicture? {
    if let picture = cachedPicture(request) { return picture }
    let picture = decodeFirstFrame(request.source, key: request.key, box: request.box, scope: scope)
    if let picture, let frame = picture.image.cgImage {
        pictureCache(request).setObject(CachedPicture(picture), forKey: request.key as NSString, cost: frame.bytesPerRow * frame.height)
        if let loadedFile = request.loadedFile {
            filePictureKeysLock.lock()
            let keys = filePictureKeys.object(forKey: loadedFile as NSString) as? Set<String> ?? []
            filePictureKeys.setObject(keys.union([request.key]) as NSSet, forKey: loadedFile as NSString)
            filePictureKeysLock.unlock()
        }
    }
    return picture
}

private func pictureCache(_ request: PictureRequest) -> NSCache<NSString, CachedPicture> {
    request.preview ? imageCache : loadedPictureCache
}

private let MAX_PICTURE_DECODES = 2

private let pendingDecodesLock = NSLock()

private var pendingDecodes = 0

private func countPendingDecodes(_ change: Int) {
    pendingDecodesLock.lock()
    pendingDecodes += change
    pendingDecodesLock.unlock()
}

private actor PictureDecoder {
    static let shared = PictureDecoder()
    private var decodes: [DecodeKey: Decode] = [:]
    private var lastId = 0
    private var decoding = 0
    private var waitingPreviews: [CheckedContinuation<Void, Never>] = []
    private var waitingPictures: [CheckedContinuation<Void, Never>] = []

    private struct DecodeKey: Hashable {
        let request: PictureRequest
        let scope: ObjectIdentifier
    }

    private struct Decode {
        let id: Int
        let task: Task<LoadedPicture?, Never>
        var waiters: Int
    }

    func decode(_ request: PictureRequest, _ scope: PictureScope) async -> LoadedPicture? {
        guard !Task.isCancelled else { return nil }
        let key = DecodeKey(request: request, scope: ObjectIdentifier(scope))
        let task = join(key, scope)
        return await withTaskCancellationHandler {
            await task.value
        } onCancel: {
            Task { await self.leave(key, task) }
        }
    }

    private func join(_ key: DecodeKey, _ scope: PictureScope) -> Task<LoadedPicture?, Never> {
        if var decode = decodes[key] {
            decode.waiters += 1
            decodes[key] = decode
            return decode.task
        }
        lastId += 1
        let id = lastId
        countPendingDecodes(1)
        let task = Task { await run(key, scope, id) }
        decodes[key] = Decode(id: id, task: task, waiters: 1)
        return task
    }

    private func leave(_ key: DecodeKey, _ task: Task<LoadedPicture?, Never>) {
        guard var decode = decodes[key], decode.task == task else { return }
        decode.waiters -= 1
        if decode.waiters > 0 {
            decodes[key] = decode
        } else {
            decodes[key] = nil
            task.cancel()
        }
    }

    private func run(_ key: DecodeKey, _ scope: PictureScope, _ id: Int) async -> LoadedPicture? {
        await slot(preview: key.request.preview)
        var picture: LoadedPicture?
        if !Task.isCancelled {
            let decodeTask = Task.detached(priority: .userInitiated) { decodePicture(key.request, scope) }
            picture = await withTaskCancellationHandler {
                await decodeTask.value
            } onCancel: {
                decodeTask.cancel()
            }
        }
        release()
        if decodes[key]?.id == id {
            decodes[key] = nil
        }
        countPendingDecodes(-1)
        return picture
    }

    private func slot(preview: Bool) async {
        if decoding < MAX_PICTURE_DECODES {
            decoding += 1
        } else {
            await withCheckedContinuation { cont in
                if preview {
                    waitingPreviews.append(cont)
                } else {
                    waitingPictures.append(cont)
                }
            }
        }
    }

    private func release() {
        if !waitingPreviews.isEmpty {
            waitingPreviews.removeFirst().resume()
        } else if !waitingPictures.isEmpty {
            waitingPictures.removeFirst().resume()
        } else {
            decoding -= 1
        }
    }
}

public enum PictureSource: Hashable {
    case dataUri(String)
    case file(String, CryptoFileArgs?)

    fileprivate var requestOrigin: PictureOrigin {
        if case .dataUri = self { .othersPreview } else { .others }
    }
}

public enum PictureOrigin: Int32 {
    case others = 0
    case own = 1
    case othersPreview = 2
}

public struct LoadedPicture {
    public let image: UIImage
    public let source: PictureSource
    public let frameCount: Int
    public let animated: Bool
    fileprivate let box: PictureBox?

    fileprivate var whole: Bool {
        !pictureCovers(image.size, pictureBoxSize(box))
    }

    public var decodedWhole: Bool {
        switch box {
        case .fullSize: true
        case let .view(size): size.width.isInfinite && size.height.isInfinite
        case nil: false
        }
    }
}

public enum OpenedPicture {
    case opened(PictureFrames)
    case unsupported
    case refused
    case failed
}

public var chatImageOpen: (UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<CChar>?, Int32, Int32, Int32, UnsafeMutablePointer<chat_image_info>?) -> UnsafeMutableRawPointer? = {
    chat_image_open($0, $1, $2, $3, $4, $5, $6)
}

public var chatImageNextFrame: (UnsafeMutableRawPointer, UnsafeMutablePointer<UInt8>, Int32, Int32, Int32) -> Int32 = {
    chat_image_next_frame($0, $1, $2, $3, $4)
}

public var chatImageClose: (UnsafeMutableRawPointer) -> Void = { chat_image_close($0) }

public var chatPrepareImage: (UnsafeMutablePointer<CChar>?, Int32, UnsafeMutablePointer<CChar>?) -> UnsafeMutablePointer<CChar>? = {
    chat_prepare_image($0, $1, $2)
}

public final class PictureFrames {
    public let width: Int
    public let height: Int
    public let frameCount: Int
    public let loopCount: Int
    public let animated: Bool
    public let hasAlpha: Bool
    public private(set) var failedTransiently = false
    fileprivate var refused: (() -> Void)?
    private let handle: UnsafeMutableRawPointer
    private let colourSpace: CGColorSpace

    fileprivate init(_ handle: UnsafeMutableRawPointer, _ info: chat_image_info) {
        self.handle = handle
        width = Int(info.width)
        height = Int(info.height)
        frameCount = Int(info.frame_count)
        loopCount = Int(info.loop_count)
        animated = info.status == 4
        hasAlpha = info.has_alpha != 0
        colourSpace = CGColorSpace(name: info.colour_profile == 1 ? CGColorSpace.displayP3 : CGColorSpace.sRGB)!
    }

    deinit {
        chatImageClose(handle)
    }

    public func nextFrame() -> (image: CGImage, durationMs: Int)? {
        let rowBytes = (width * 4 + FRAME_ROW_ALIGNMENT - 1) / FRAME_ROW_ALIGNMENT * FRAME_ROW_ALIGNMENT
        let size = rowBytes * height
        let pixels = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
        let duration = chatImageNextFrame(handle, pixels, Int32(rowBytes), Int32(height), 1)
        failedTransiently = duration == -2
        if duration == -1 { refused?() }
        guard duration >= 0,
              let provider = CGDataProvider(dataInfo: nil, data: pixels, size: size, releaseData: { _, data, _ in data.deallocate() })
        else {
            pixels.deallocate()
            return nil
        }
        let alpha: CGImageAlphaInfo = hasAlpha ? .premultipliedFirst : .noneSkipFirst
        return CGImage(
            width: width,
            height: height,
            bitsPerComponent: 8,
            bitsPerPixel: 32,
            bytesPerRow: rowBytes,
            space: colourSpace,
            bitmapInfo: CGBitmapInfo(rawValue: CGBitmapInfo.byteOrder32Little.rawValue | alpha.rawValue),
            provider: provider,
            decode: nil,
            shouldInterpolate: true,
            intent: .defaultIntent
        )
        .map { (image: $0, durationMs: Int(duration)) }
    }
}

public func openPicture(_ source: PictureSource, origin: PictureOrigin, box: PictureBox? = nil) -> OpenedPicture {
    var info = chat_image_info()
    let (width, height) = pictureBox(box)
    if let handle = openSource(source, origin, width, height, &info) {
        return .opened(PictureFrames(handle, info))
    }
    return switch info.status {
    case 1: .unsupported
    case 2: .refused
    default: .failed
    }
}

private func pictureHeader(_ source: PictureSource, _ origin: PictureOrigin) -> (status: Int32, size: CGSize?) {
    var info = chat_image_info()
    _ = openSource(source, origin, 0, 0, &info)
    return switch info.status {
    case 0, 3, 4: (info.status, CGSize(width: Int(info.width), height: Int(info.height)))
    default: (info.status, nil)
    }
}

private func openSource(_ source: PictureSource, _ origin: PictureOrigin, _ width: Int32, _ height: Int32, _ info: inout chat_image_info) -> UnsafeMutableRawPointer? {
    switch source {
    case let .dataUri(uri):
        var cUri = uri.cString(using: .utf8)!
        return chatImageOpen(&cUri, nil, nil, origin.rawValue, width, height, &info)
    case let .file(path, cryptoArgs):
        var cPath = path.cString(using: .utf8)!
        if let cryptoArgs, var cKey = cryptoArgs.fileKey.cString(using: .utf8), var cNonce = cryptoArgs.fileNonce.cString(using: .utf8) {
            return chatImageOpen(&cPath, &cKey, &cNonce, origin.rawValue, width, height, &info)
        }
        return chatImageOpen(&cPath, nil, nil, origin.rawValue, width, height, &info)
    }
}

public enum PreparedPicture: Decodable {
    case prepared(picture: String?, preview: String)
    case animation(preview: String)
    case animationBeyondOthers(preview: String)
    case unsupported
    case unknownFormat
    case tooLarge
    case refused(refusal: String)
    case transient(failure: String)
}

private struct PrepareImageOptions: Encodable {
    struct PictureOptions: Encodable {
        let maxSize: Int64
        let format: String
    }

    let picked: Bool
    let square: Bool
    let picture: PictureOptions?
    let previewMaxSize: Int64
    let shareMemoryMB: Int?
}

public func preparePicture(_ url: URL, picked: Bool = true, square: Bool = false, maxSize: Int64? = MAX_IMAGE_SIZE, previewMaxSize: Int64, shareMemoryMB: Int? = nil) -> PreparedPicture {
    let options = PrepareImageOptions(
        picked: picked,
        square: square,
        picture: maxSize.map { PrepareImageOptions.PictureOptions(maxSize: $0, format: "auto") },
        previewMaxSize: previewMaxSize,
        shareMemoryMB: shareMemoryMB
    )
    guard let json = try? JSONEncoder().encode(options), var cOptions = String(decoding: json, as: UTF8.self).cString(using: .utf8) else {
        return .transient(failure: "invalid options")
    }
    var cPath = url.path.cString(using: .utf8)!
    if let data = dataFromCString(chatPrepareImage(&cPath, -1, &cOptions)!),
       let prepared = try? jsonDecoder.decode(PreparedPicture.self, from: data) {
        return prepared
    }
    return .transient(failure: "invalid result")
}

public func clearRefusedPictures() {
    pictureWakesLock.lock()
    pictureWakes += 1
    pictureWakesLock.unlock()
}

private let MAX_PICTURE_SIDE: Int32 = 4320

private let MAX_TEXTURE_SIDE: Int32 = MTLCreateSystemDefaultDevice()?.supportsFamily(.apple3) == true ? 16384 : 8192

private let FULL_SIZE_SIDE: Int32 = 65535

private let FRAME_ROW_ALIGNMENT = 64

private let MAX_PREVIEW_BYTES = 65536

private let PREVIEW_RETRY_PAUSE_MS = 300

private func pictureBox(_ box: PictureBox?) -> (Int32, Int32) {
    func side(_ points: CGFloat) -> Int32 { points.isInfinite ? MAX_TEXTURE_SIDE : Int32(min(CGFloat(MAX_PICTURE_SIDE), max(1, points.rounded(.up)))) }
    return switch box {
    case let .view(size): (side(size.width), side(size.height))
    case .fullSize: (FULL_SIZE_SIDE, FULL_SIZE_SIDE)
    case nil: (MAX_PICTURE_SIDE, MAX_PICTURE_SIDE)
    }
}

private func pictureBoxSize(_ box: PictureBox?) -> CGSize {
    let (width, height) = pictureBox(box)
    return CGSize(width: CGFloat(width), height: CGFloat(height))
}

private let pictureWakesLock = NSLock()

private var pictureWakes = 0

private func currentPictureWakes() -> Int {
    pictureWakesLock.lock()
    defer { pictureWakesLock.unlock() }
    return pictureWakes
}

final class CachedPicture {
    let picture: LoadedPicture

    init(_ picture: LoadedPicture) {
        self.picture = picture
    }
}

private let loadedPictureCache: NSCache<NSString, CachedPicture> = {
    let cache = NSCache<NSString, CachedPicture>()
    cache.totalCostLimit = 128 << 20
    return cache
}()

private let filePictureKeysLock = NSLock()

private let filePictureKeys: NSCache<NSString, NSSet> = {
    let cache = NSCache<NSString, NSSet>()
    cache.countLimit = 1000
    return cache
}()

private func decodeFirstFrame(_ source: PictureSource, key: String, box: PictureBox?, scope: PictureScope) -> LoadedPicture? {
    withOpenedPicture(source, key: key, box: box, scope: scope, attempts: previewWithinLimit(source) ? 2 : 1) { frames in
        frames.nextFrame().map { LoadedPicture(image: UIImage(cgImage: $0.image), source: source, frameCount: frames.frameCount, animated: frames.animated, box: box) }
    }
}

public func previewWithinLimit(_ source: PictureSource) -> Bool {
    guard case let .dataUri(uri) = source else { return false }
    let base64 = uri.range(of: ";base64,").map { uri[$0.upperBound...] } ?? ""
    return base64.utf8.count / 4 * 3 - base64.utf8.suffix(2).filter { $0 == UInt8(ascii: "=") }.count <= MAX_PREVIEW_BYTES
}

public func pauseBeforePreviewRetry() -> Bool {
    let end = DispatchTime.now() + .milliseconds(PREVIEW_RETRY_PAUSE_MS)
    while DispatchTime.now() < end {
        if Task.isCancelled { return false }
        Thread.sleep(forTimeInterval: 0.01)
    }
    return !Task.isCancelled
}

private func withOpenedPicture<T>(_ source: PictureSource, key: String, box: PictureBox? = nil, scope: PictureScope, attempts: Int = 1, _ use: (PictureFrames) -> T?) -> T? {
    let wakes = currentPictureWakes()
    if scope.isRefused(key) { return nil }
    var left = attempts
    while left > 0 {
        left -= 1
        switch openPicture(source, origin: source.requestOrigin, box: box) {
        case let .opened(frames):
            if let value = use(frames) {
                return value
            }
            if frames.failedTransiently { return nil }
        case .refused: ()
        case .unsupported: left = 0
        case .failed: return nil
        }
        if left > 0 && !pauseBeforePreviewRetry() { return nil }
    }
    scope.refuse(key, wakesBefore: wakes)
    return nil
}

public func openAnimation(_ source: PictureSource, in scope: PictureScope) -> PictureFrames? {
    let key = switch source {
    case let .dataUri(uri): "animation \(uri)"
    case let .file(path, _): "animation \(path)"
    }
    let wakes = currentPictureWakes()
    let frames = withOpenedPicture(source, key: key, scope: scope) { $0.animated ? $0 : nil }
    frames?.refused = { scope.refuse(key, wakesBefore: wakes) }
    return frames
}

public func loadPickedImage(_ path: String) -> UIImage? {
    guard case let .opened(frames) = openPicture(.file(path, nil), origin: .own) else { return nil }
    return frames.nextFrame().map { UIImage(cgImage: $0.image) }
}

public func loadThemeImage(_ base64Encoded: String) -> UIImage? {
    guard case let .opened(frames) = openPicture(previewSource(base64Encoded), origin: .others) else { return nil }
    return frames.nextFrame().map { UIImage(cgImage: $0.image) }
}

public enum ImageFileType: CaseIterable {
    case jpeg
    case png
    case gif
    case webp
    case bmp
    case tiff

    var signatures: [[UInt8?]] {
        switch self {
        case .jpeg: [[0xFF, 0xD8, 0xFF]]
        case .png: [[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]]
        case .gif: [ascii("GIF87a"), ascii("GIF89a")]
        case .webp: [ascii("RIFF") + [nil, nil, nil, nil] + ascii("WEBP")]
        case .bmp: [ascii("BM")]
        case .tiff: [ascii("II*\0"), ascii("MM\0*")]
        }
    }

    public var fileExtension: String {
        switch self {
        case .jpeg: "jpg"
        case .png: "png"
        case .gif: "gif"
        case .webp: "webp"
        case .bmp: "bmp"
        case .tiff: "tiff"
        }
    }

    public func matches(_ data: Data) -> Bool {
        signatures.contains { signature in
            data.count >= signature.count && zip(signature, data).allSatisfy { b, d in b == nil || b == d }
        }
    }

    public static func from(_ data: Data) -> ImageFileType? {
        allCases.first { $0.matches(data) }
    }
}

public func isImageFile(_ data: Data) -> Bool {
    ImageFileType.allCases.contains { $0.matches(data) } || heifOrCameraRaw(data)
}

private func heifOrCameraRaw(_ data: Data) -> Bool {
    let brands = ["heic", "heix", "hevc", "hevx", "heim", "heis", "mif1", "msf1", "crx "]
    return (data.dropFirst(4).starts(with: "ftyp".utf8) && brands.contains { data.dropFirst(8).starts(with: $0.utf8) })
        || ["FUJIFILM", "IIRO", "IIRS", "MMOR", "MMSR", "IIU\0", "MM\0U"].contains { data.starts(with: $0.utf8) }
}

private func ascii(_ s: String) -> [UInt8?] {
    s.utf8.map { $0 }
}

public func getFileData(_ path: URL, _ cfArgs: CryptoFileArgs?) throws -> Data {
    if let cfArgs = cfArgs {
        return try readCryptoFile(path: path.path, cryptoArgs: cfArgs)
    } else {
        return try Data(contentsOf: path)
    }
}

public func getLoadedVideo(_ file: CIFile?) -> URL? {
    if let fileSource = getLoadedFileSource(file) {
        let filePath = getAppFilePath(fileSource.filePath)
        if FileManager.default.fileExists(atPath: filePath.path) {
            return filePath
        }
    }
    return nil
}

public func saveAnimImage(_ url: URL) -> CryptoFile? {
    guard let file = try? FileHandle(forReadingFrom: url) else { return nil }
    let header = try? file.read(upToCount: 12)
    try? file.close()
    guard let header else { return nil }
    let fileName = generateNewFileName("IMG", ImageFileType.from(header)?.fileExtension ?? "gif")
    do {
        if privacyEncryptLocalFilesGroupDefault.get() {
            let cfArgs = try encryptCryptoFile(fromPath: url.path, toPath: getAppFilePath(fileName).path)
            return CryptoFile(filePath: fileName, cryptoArgs: cfArgs)
        }
        try FileManager.default.copyItem(at: url, to: getAppFilePath(fileName))
        return CryptoFile.plain(fileName)
    } catch {
        logger.error("saveAnimImage error: \(error.localizedDescription)")
        return nil
    }
}

public func saveImage(_ uiImage: UIImage) -> CryptoFile? {
    let hasAlpha = imageHasAlpha(uiImage)
    let ext = hasAlpha ? "png" : "jpg"
    if let imageDataResized = resizeImageToDataSize(uiImage, maxDataSize: MAX_IMAGE_SIZE, hasAlpha: hasAlpha) {
        let fileName = generateNewFileName("IMG", ext)
        return saveFile(imageDataResized, fileName, encrypted: privacyEncryptLocalFilesGroupDefault.get())
    }
    return nil
}

public func savePreparedImage(_ data: Data) -> CryptoFile? {
    let ext = ImageFileType.from(data)?.fileExtension ?? "jpg"
    return saveFile(data, generateNewFileName("IMG", ext), encrypted: privacyEncryptLocalFilesGroupDefault.get())
}

public func cropToSquare(_ image: UIImage) -> UIImage {
    let size = image.size
    let side = min(size.width, size.height)
    let newSize = CGSize(width: side, height: side)
    var origin = CGPoint.zero
    if size.width > side {
        origin.x -= (size.width - side) / 2
    } else if size.height > side {
        origin.y -= (size.height - side) / 2
    }
    return resizeImage(image, newBounds: CGRect(origin: .zero, size: newSize), drawIn: CGRect(origin: origin, size: size), hasAlpha: imageHasAlpha(image))
}

public func resizeImageToDataSize(_ image: UIImage, maxDataSize: Int64, hasAlpha: Bool) -> Data? {
    let data = resizeImageWithCore(image, hasAlpha: hasAlpha) {
        chat_resize_image($0, $1, Int32(maxDataSize), hasAlpha ? 1 : 0)
    }.flatMap { Data(base64Encoded: $0) }
    logger.debug("resizeImageToDataSize final \(data?.count ?? 0)")
    return data
}

public func resizeImageToStrSizeSync(_ image: UIImage, maxDataSize: Int64) -> String? {
    let str = resizeImageWithCore(image, hasAlpha: imageHasAlpha(image)) {
        chat_resize_image_uri($0, $1, Int32(maxDataSize))
    }
    logger.debug("resizeImageToStrSize final \(str?.count ?? 0)")
    return str
}

public func resizeImageToStrSize(_ image: UIImage, maxDataSize: Int64) async -> String? {
    resizeImageToStrSizeSync(image, maxDataSize: maxDataSize)
}

private func resizeImageWithCore(_ image: UIImage, hasAlpha: Bool, _ resize: (UnsafeMutablePointer<CChar>, Int32) -> UnsafeMutablePointer<CChar>?) -> String? {
    let bounds = CGRect(origin: .zero, size: image.size)
    let img = image.imageOrientation == .up ? image : resizeImage(image, newBounds: bounds, drawIn: bounds, hasAlpha: hasAlpha)
    guard var data = hasAlpha ? img.pngData() : img.jpegData(compressionQuality: 0.85) else { return nil }
    let str = data.withUnsafeMutableBytes { fromCString(resize($0.baseAddress!.assumingMemoryBound(to: CChar.self), Int32($0.count))!) }
    return str.isEmpty ? nil : str
}

public func resizeImage(_ image: UIImage, newBounds: CGRect, drawIn: CGRect, hasAlpha: Bool) -> UIImage {
    let format = UIGraphicsImageRendererFormat()
    format.scale = 1.0
    format.opaque = !hasAlpha
    return UIGraphicsImageRenderer(bounds: newBounds, format: format).image { _ in
        image.draw(in: drawIn)
    }
}

public func imageHasAlpha(_ img: UIImage) -> Bool {
    if let cgImage = img.cgImage {
        let colorSpace = CGColorSpaceCreateDeviceRGB()
        let bitmapInfo = CGBitmapInfo(rawValue: CGImageAlphaInfo.premultipliedFirst.rawValue)
        if let context = CGContext(data: nil, width: cgImage.width, height: cgImage.height, bitsPerComponent: 8, bytesPerRow: cgImage.width * 4, space: colorSpace, bitmapInfo: bitmapInfo.rawValue) {
            context.draw(cgImage, in: CGRect(x: 0, y: 0, width: cgImage.width, height: cgImage.height))
            if let data = context.data {
                let data = data.assumingMemoryBound(to: UInt8.self)
                let size = cgImage.width * cgImage.height * 4
                var i = 0
                while i < size {
                    if data[i] < 255 { return true }
                    i += 4
                }
            }
        }
    }
    return false
}

/// Reduces image size, while consuming less RAM
///
/// Used by ShareExtension to downsize large images
/// before passing them to regular image processing pipeline
/// to avoid exceeding 120MB memory
///
/// - Parameters:
///   - url: Location of the image data
///   - size: Maximum dimension (width or height)
/// - Returns: Downsampled image or `nil`, if the image can't be located
public func downsampleImage(at url: URL, to size: Int64) -> UIImage? {
    autoreleasepool {
        if let source = CGImageSourceCreateWithURL(url as CFURL, nil) {
            CGImageSourceCreateThumbnailAtIndex(
                    source,
                    0,
                    [
                        kCGImageSourceCreateThumbnailFromImageAlways: true,
                        kCGImageSourceShouldCacheImmediately: true,
                        kCGImageSourceCreateThumbnailWithTransform: true,
                        kCGImageSourceThumbnailMaxPixelSize: String(size) as CFString
                    ] as CFDictionary
                )
            .map { UIImage(cgImage: $0) }
        } else { nil }
    }
}

public func saveFileFromURL(_ url: URL, _ name: String? = nil) -> CryptoFile? {
    let encrypted = privacyEncryptLocalFilesGroupDefault.get()
    let savedFile: CryptoFile?
    let scoped = url.startAccessingSecurityScopedResource()
    do {
        let fileName = name ?? uniqueCombine(url.lastPathComponent)
        let toPath = getAppFilePath(fileName).path
        if encrypted {
            let cfArgs = try encryptCryptoFile(fromPath: url.path, toPath: toPath)
            savedFile = CryptoFile(filePath: fileName, cryptoArgs: cfArgs)
        } else {
            try FileManager.default.copyItem(atPath: url.path, toPath: toPath)
            savedFile = CryptoFile.plain(fileName)
        }
    } catch {
        logger.error("FileUtils.saveFileFromURL error: \(error.localizedDescription)")
        savedFile = nil
    }
    if scoped { url.stopAccessingSecurityScopedResource() }
    return savedFile
}

public func moveTempFileFromURL(_ url: URL) -> CryptoFile? {
    do {
        let encrypted = privacyEncryptLocalFilesGroupDefault.get()
        let fileName = uniqueCombine(url.lastPathComponent)
        let savedFile: CryptoFile?
        if encrypted {
            let cfArgs = try encryptCryptoFile(fromPath: url.path, toPath: getAppFilePath(fileName).path)
            try FileManager.default.removeItem(atPath: url.path)
            savedFile = CryptoFile(filePath: fileName, cryptoArgs: cfArgs)
        } else {
            try FileManager.default.moveItem(at: url, to: getAppFilePath(fileName))
            savedFile = CryptoFile.plain(fileName)
        }
        return savedFile
    } catch {
        logger.error("ImageUtils.moveTempFileFromURL error: \(error.localizedDescription)")
        return nil
    }
}

public func saveWallpaperFile(url: URL) -> String? {
    let destFile = URL(fileURLWithPath: generateNewFileName(getWallpaperDirectory().path + "/" + "wallpaper", "jpg", fullPath: true))
    do {
        try FileManager.default.copyItem(atPath: url.path, toPath: destFile.path)
        return destFile.lastPathComponent
    } catch {
        logger.error("FileUtils.saveWallpaperFile error: \(error.localizedDescription)")
        return nil
    }
}

public func saveWallpaperFile(image: UIImage) -> String? {
    resizeImageToDataSize(image, maxDataSize: MAX_WALLPAPER_SIZE, hasAlpha: imageHasAlpha(image)).flatMap(saveWallpaperFile(data:))
}

public func saveWallpaperFile(data: Data) -> String? {
    let destFile = URL(fileURLWithPath: generateNewFileName(getWallpaperDirectory().path + "/" + "wallpaper", ImageFileType.from(data)?.fileExtension ?? "jpg", fullPath: true))
    do {
        try data.write(to: destFile)
        return destFile.lastPathComponent
    } catch {
        logger.error("FileUtils.saveWallpaperFile error: \(error.localizedDescription)")
        return nil
    }
}

public func removeWallpaperFile(fileName: String? = nil) {
    do {
        try FileManager.default.contentsOfDirectory(at: URL(fileURLWithPath: getWallpaperDirectory().path), includingPropertiesForKeys: nil, options: []).forEach { url in
            if url.lastPathComponent == fileName {
                try FileManager.default.removeItem(at: url)
            }
        }
    } catch {
        logger.error("FileUtils.removeWallpaperFile error: \(error)")
    }
    if let fileName {
        WallpaperType.cachedImages.removeValue(forKey: fileName)
    }
}

public func removeWallpaperFilesFromTheme(_ theme: ThemeModeOverrides?) {
    if let theme {
        removeWallpaperFile(fileName: theme.light?.wallpaper?.imageFile)
        removeWallpaperFile(fileName: theme.dark?.wallpaper?.imageFile)
    }
}

public func generateNewFileName(_ prefix: String, _ ext: String, fullPath: Bool = false) -> String {
    uniqueCombine("\(prefix)_\(getTimestamp()).\(ext)", fullPath: fullPath)
}

private func uniqueCombine(_ fileName: String, fullPath: Bool = false) -> String {
    func tryCombine(_ fileName: String, _ n: Int) -> String {
        let ns = fileName as NSString
        let name = ns.deletingPathExtension
        let ext = ns.pathExtension
        let suffix = (n == 0) ? "" : "_\(n)"
        let f = ext.isEmpty ? "\(name)\(suffix)" : "\(name)\(suffix).\(ext)"
        return (FileManager.default.fileExists(atPath: fullPath ? f : getAppFilePath(f).path)) ? tryCombine(fileName, n + 1) : f
    }
    return tryCombine(fileName, 0)
}

private var tsFormatter: DateFormatter?

private func getTimestamp() -> String {
    var df: DateFormatter
    if let tsFormatter = tsFormatter {
        df = tsFormatter
    } else {
        df = DateFormatter()
        df.dateFormat = "yyyyMMdd_HHmmss"
        df.locale = Locale(identifier: "US")
        df.timeZone = TimeZone(secondsFromGMT: 0)
        tsFormatter = df
    }
    return df.string(from: Date())
}

public func makeVideoQualityLower(_ input: URL, outputUrl: URL) async -> Bool {
    let asset: AVURLAsset = AVURLAsset(url: input, options: nil)
    if let s = AVAssetExportSession(asset: asset, presetName: AVAssetExportPreset640x480) {
        s.outputURL = outputUrl
        s.outputFileType = .mp4
        s.metadataItemFilter = AVMetadataItemFilter.forSharing()
        await s.export()
        if let err = s.error {
            logger.error("Failed to export video with error: \(err)")
        }
        return s.status == .completed
    }
    return false
}

extension AVAsset {
    public func generatePreview() -> (UIImage, Int)? {
        let generator = AVAssetImageGenerator(asset: self)
        generator.appliesPreferredTrackTransform = true
        var actualTime = CMTimeMake(value: 0, timescale: 0)
        if let image = try? generator.copyCGImage(at: CMTimeMakeWithSeconds(0.0, preferredTimescale: 1), actualTime: &actualTime) {
            return (UIImage(cgImage: image), Int(duration.seconds))
        }
        return nil
    }
}

extension UIImage {
    public func replaceColor(_ from: UIColor, _ to: UIColor) -> UIImage {
        if let cgImage = cgImage {
            let colorSpace = CGColorSpaceCreateDeviceRGB()
            let bitmapInfo = CGBitmapInfo(rawValue: CGImageAlphaInfo.premultipliedFirst.rawValue)
            if let context = CGContext(data: nil, width: cgImage.width, height: cgImage.height, bitsPerComponent: 8, bytesPerRow: cgImage.width * 4, space: colorSpace, bitmapInfo: bitmapInfo.rawValue) {
                context.draw(cgImage, in: CGRect(x: 0, y: 0, width: cgImage.width, height: cgImage.height))
                if let data = context.data {
                    var fromAlpha: CGFloat = 0
                    var fromRed: CGFloat = 0
                    var fromGreen: CGFloat = 0
                    var fromBlue: CGFloat = 0
                    var toAlpha: CGFloat = 0
                    var toRed: CGFloat = 0
                    var toGreen: CGFloat = 0
                    var toBlue: CGFloat = 0
                    from.getRed(&fromRed, green: &fromGreen, blue: &fromBlue, alpha: &fromAlpha)
                    to.getRed(&toRed, green: &toGreen, blue: &toBlue, alpha: &toAlpha)
                    let fAlpha = UInt8(UInt8(fromAlpha * 255))
                    let fRed = UInt8(fromRed * 255)
                    let fGreen = UInt8(fromGreen * 255)
                    let fBlue = UInt8(fromBlue * 255)
                    let tAlpha = UInt8(toAlpha * 255)
                    let tRed = UInt8(toRed * 255)
                    let tGreen = UInt8(toGreen * 255)
                    let tBlue = UInt8(toBlue * 255)
                    let data = data.assumingMemoryBound(to: UInt8.self)
                    let size = cgImage.width * cgImage.height * 4
                    var i = 0
                    while i < size {
                        if data[i] == fAlpha && data[i + 1] == fRed && data[i + 2] == fGreen && data[i + 3] == fBlue {
                            data[i + 0] = tAlpha
                            data[i + 1] = tRed
                            data[i + 2] = tGreen
                            data[i + 3] = tBlue
                        }
                        i += 4
                    }
                }
                if let img = context.makeImage() {
                    return UIImage(cgImage: img)
                }
            }
        }
        return self
    }
}

// Max image height/width ratio for chat item display, taller images are cropped
public func heightRatio(_ size: CGSize) -> CGFloat {
    size.width > 0 ? min(size.height / size.width, 2.33) : 1
}

public func mediaSize(_ media: CIMedia?, loaded: CIMedia?, preview base64Encoded: String?, in scope: PictureScope) -> CIMedia? {
    media?.sizeFrom == .file ? media : loaded ?? media ?? previewSize(base64Encoded, in: scope).map { CIMedia(width: Int($0.width), height: Int($0.height), sizeFrom: .preview) }
}

public func fileMedia(_ media: CIMedia?, _ file: CIFile?, in scope: PictureScope) async -> CIMedia? {
    guard media?.sizeFrom != .file, let fileSource = getLoadedFileSource(file) else { return nil }
    let path = getAppFilePath(fileSource.filePath).path
    guard FileManager.default.fileExists(atPath: path) else { return nil }
    return await FilePictureSizes.shared.size(path, fileSource.cryptoArgs, in: scope).map { CIMedia(width: Int($0.width), height: Int($0.height), sizeFrom: .file) }
}

private actor FilePictureSizes {
    static let shared = FilePictureSizes()
    private let sizes: NSCache<NSString, NSValue> = {
        let cache = NSCache<NSString, NSValue>()
        cache.countLimit = 1000
        return cache
    }()

    func size(_ path: String, _ cryptoArgs: CryptoFileArgs?, in scope: PictureScope) -> CGSize? {
        if let size = sizes.object(forKey: path as NSString) {
            return size.cgSizeValue
        }
        let key = "size \(path)"
        let wakes = currentPictureWakes()
        if scope.isRefused(key) { return nil }
        let header = pictureHeader(.file(path, cryptoArgs), .others)
        if let size = header.size {
            sizes.setObject(NSValue(cgSize: size), forKey: path as NSString)
        } else if header.status != 5 {
            scope.refuse(key, wakesBefore: wakes)
        }
        return header.size
    }
}

public func filePictureSize(_ media: CIMedia?, _ file: CIFile?) async -> CGSize? {
    if let media { return media.sizeFrom == .file ? media.size : nil }
    guard let fileSource = getLoadedFileSource(file) else { return nil }
    let path = getAppFilePath(fileSource.filePath).path
    let cryptoArgs = fileSource.cryptoArgs
    return await Task.detached { pictureHeader(.file(path, cryptoArgs), .others).size }.value
}

public func previewSize(_ base64Encoded: String?, in scope: PictureScope) -> CGSize? {
    guard let base64Encoded else { return nil }
    if let img = imageCache.object(forKey: base64Encoded as NSString) {
        return img.picture.image.size
    }
    if let size = previewSizes.object(forKey: base64Encoded as NSString) {
        return size.cgSizeValue
    }
    let key = "size \(base64Encoded)"
    let wakes = currentPictureWakes()
    if scope.isRefused(key) { return unknownPreviewSize }
    let header = pictureHeader(previewSource(base64Encoded), .othersPreview)
    if let size = header.size {
        previewSizes.setObject(NSValue(cgSize: size), forKey: base64Encoded as NSString)
        return size
    }
    switch header.status {
    case 1:
        previewSizes.setObject(NSValue(cgSize: unknownPreviewSize), forKey: base64Encoded as NSString)
    case 2:
        scope.refuse(key, wakesBefore: wakes)
    default: ()
    }
    return unknownPreviewSize
}

private let unknownPreviewSize = CGSize(width: 16, height: 9)

private func previewSource(_ base64Encoded: String) -> PictureSource {
    .dataUri(base64Encoded.hasPrefix("data:image/") ? base64Encoded : "data:image/jpg;base64,\(base64Encoded)")
}

let imageCache: NSCache<NSString, CachedPicture> = {
    let cache = NSCache<NSString, CachedPicture>()
    cache.countLimit = 1000
    cache.totalCostLimit = 64 << 20
    return cache
}()

private let previewSizes: NSCache<NSString, NSValue> = {
    let cache = NSCache<NSString, NSValue>()
    cache.countLimit = 1000
    return cache
}()

public func getLinkPreview(url: URL, cb: @escaping (LinkPreview?) -> Void) {
    logger.debug("getLinkMetadata: fetching URL preview")
    LPMetadataProvider().startFetchingMetadata(for: url){ metadata, error in
        if let e = error {
            logger.error("Error retrieving link metadata: \(e.localizedDescription)")
        }
        if let metadata = metadata,
           let imageProvider = metadata.imageProvider,
           imageProvider.hasItemConformingToTypeIdentifier(UTType.image.identifier) {
            imageProvider.loadDataRepresentation(forTypeIdentifier: UTType.image.identifier) { data, error in
                var linkPreview: LinkPreview? = nil
                if let error = error {
                    logger.error("Couldn't load image preview from link metadata with error: \(error.localizedDescription)")
                } else {
                    if let data,
                       let resized = linkPicturePreview(data),
                       let title = metadata.title,
                       let uri = metadata.originalURL {
                        linkPreview = LinkPreview(uri: uri.absoluteString, title: title, image: resized)
                    }
                }
                cb(linkPreview)
            }
        } else {
            logger.error("Could not load link preview image")
            cb(nil)
        }
    }
}

func linkPicturePreview(_ data: Data) -> String? {
    let url = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "link", "data", fullPath: true))
    do {
        try data.write(to: url)
    } catch let err {
        logger.error("linkPicturePreview write error: \(err.localizedDescription)")
        return nil
    }
    defer { try? FileManager.default.removeItem(at: url) }
    return switch preparePicture(url, picked: false, maxSize: nil, previewMaxSize: 14000) {
    case let .prepared(_, preview), let .animation(preview), let .animationBeyondOthers(preview): preview
    case .unsupported, .unknownFormat, .tooLarge, .refused, .transient: nil
    }
}

public func getLinkPreview(for url: URL) async -> LinkPreview? {
    await withCheckedContinuation { cont in
        getLinkPreview(url: url) { cont.resume(returning: $0) }
    }
}

private let squareToCircleRatio = 0.935

private let radiusFactor = (1 - squareToCircleRatio) / 50

@ViewBuilder public func clipProfileImage(_ img: Image, size: CGFloat, radius: Double, blurred: Bool = false) -> some View {
    if radius >= 50 {
        blurredFrame(img, size, blurred).clipShape(Circle())
    } else if radius <= 0 {
        let sz = size * squareToCircleRatio
        blurredFrame(img, sz, blurred).padding((size - sz) / 2)
    } else {
        let sz = size * (squareToCircleRatio + radius * radiusFactor)
        blurredFrame(img, sz, blurred)
        .clipShape(RoundedRectangle(cornerRadius: sz * radius / 100, style: .continuous))
        .padding((size - sz) / 2)
    }
}

@ViewBuilder private func blurredFrame(_ img: Image, _ size: CGFloat, _ blurred: Bool) -> some View {
    let v = img.resizable().frame(width: size, height: size)
    if blurred {
        v.blur(radius: size / 4)
    } else {
        v
    }
}
