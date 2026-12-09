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
import UniformTypeIdentifiers

public func getLoadedFileSource(_ file: CIFile?) -> CryptoFile? {
    if let file = file, file.loaded {
        return file.fileSource
    }
    return nil
}

public let MAX_IMAGE_DIMENSION = 4320
public let MAX_PREVIEW_DIMENSION = 1024

public enum ImageSource: Hashable, Sendable {
    case file(URL, CryptoFileArgs?, fileId: Int64)
    case linkPreview(URL)
    case pickedFile(URL)
    case dataURI(String)
}

public struct ImageRequest: Hashable, Sendable {
    public let source: ImageSource
    public let maxWidth: Int
    public let maxHeight: Int

    public init(_ source: ImageSource, maxWidth: Int, maxHeight: Int) {
        self.source = source
        self.maxWidth = max(1, maxWidth)
        self.maxHeight = max(1, maxHeight)
    }

    public init(_ source: ImageSource, maxSize: CGSize, scale: CGFloat) {
        self.init(source, maxWidth: imagePixels(maxSize.width * scale), maxHeight: imagePixels(maxSize.height * scale))
    }
}

private func imagePixels(_ side: CGFloat) -> Int {
    side.isFinite ? Int(min(CGFloat(MAX_IMAGE_DIMENSION), side.rounded(.up))) : MAX_IMAGE_DIMENSION
}

public func loadedImageRequest(_ file: CIFile?, maxSize: CGSize, scale: CGFloat) -> ImageRequest? {
    guard let file, let source = getLoadedFileSource(file) else { return nil }
    return ImageRequest(.file(getAppFilePath(source.filePath), source.cryptoArgs, fileId: file.fileId), maxSize: maxSize, scale: scale)
}

public struct ChatImageAPI {
    public var open: (ImageRequest, UnsafeMutablePointer<chat_image_info>) -> UnsafeMutableRawPointer?
    public var nextFrame: (UnsafeMutableRawPointer, UnsafeMutablePointer<UInt8>, Int32, Int32) -> Int32
    public var close: (UnsafeMutableRawPointer) -> Void

    public init(
        open: @escaping (ImageRequest, UnsafeMutablePointer<chat_image_info>) -> UnsafeMutableRawPointer?,
        nextFrame: @escaping (UnsafeMutableRawPointer, UnsafeMutablePointer<UInt8>, Int32, Int32) -> Int32,
        close: @escaping (UnsafeMutableRawPointer) -> Void
    ) {
        self.open = open
        self.nextFrame = nextFrame
        self.close = close
    }
}

public var chatImageAPI = ChatImageAPI(
    open: { request, info in
        let (w, h) = (Int32(request.maxWidth), Int32(request.maxHeight))
        return switch request.source {
        case let .file(url, cryptoArgs?, _): chat_image_open_file(url.path, cryptoArgs.fileKey, cryptoArgs.fileNonce, w, h, info)
        case let .file(url, nil, _), let .linkPreview(url): chat_image_open_file(url.path, nil, nil, w, h, info)
        case let .pickedFile(url): chat_image_open_picked_file(url.path, w, h, info)
        case let .dataURI(uri): chat_image_open_data_uri(uri, w, h, info)
        }
    },
    nextFrame: { chat_image_next_frame($0, $1, $2, $3) },
    close: { chat_image_close($0) }
)

private let CHAT_IMAGE_BGRA: Int32 = 1

public struct ImageFrame {
    public let image: CGImage
    public let durationMs: Int
}

enum ShownFrames {
    case allFrames
    case firstFrame
    case firstFrameBeyondReceivedLimits
}

public final class ImageFrames {
    public let width: Int
    public let height: Int
    public let frameCount: Int
    public let loopCount: Int
    public let hasAlpha: Bool
    let shownFrames: ShownFrames
    private let colourSpace: CGColorSpace
    private let api: ChatImageAPI
    private let handle: UnsafeMutableRawPointer

    fileprivate init(_ api: ChatImageAPI, _ handle: UnsafeMutableRawPointer, _ info: chat_image_info) {
        self.api = api
        self.handle = handle
        width = Int(info.width)
        height = Int(info.height)
        frameCount = Int(info.frame_count)
        loopCount = Int(info.loop_count)
        hasAlpha = info.has_alpha != 0
        shownFrames = switch info.status {
        case 3: .firstFrame
        case 4: .firstFrameBeyondReceivedLimits
        default: .allFrames
        }
        colourSpace = CGColorSpace(name: info.colour_profile == 1 ? CGColorSpace.displayP3 : CGColorSpace.sRGB)!
    }

    deinit {
        api.close(handle)
    }

    public func nextFrame() -> ImageFrame? {
        let rowBytes = width * 4
        let size = rowBytes * height
        let pixels = UnsafeMutablePointer<UInt8>.allocate(capacity: size)
        let duration = api.nextFrame(handle, pixels, Int32(rowBytes), CHAT_IMAGE_BGRA)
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
        .map { ImageFrame(image: $0, durationMs: Int(duration)) }
    }
}

public enum OpenedImage {
    case opened(ImageFrames)
    case unsupported
    case refused
}

public func openImage(_ request: ImageRequest) -> OpenedImage {
    let api = chatImageAPI
    var info = chat_image_info()
    if let handle = api.open(request, &info) {
        return .opened(ImageFrames(api, handle, info))
    }
    return info.status == 1 ? .unsupported : .refused
}

public enum DecodedImage {
    case still(UIImage)
    case animated(UIImage)
    case firstFrameOfAnimation(UIImage)
    case firstFrameBeyondReceivedLimits(UIImage)
    case unsupported
    case refused

    public var image: UIImage? {
        switch self {
        case let .still(image): image
        case let .animated(image): image
        case let .firstFrameOfAnimation(image): image
        case let .firstFrameBeyondReceivedLimits(image): image
        case .unsupported, .refused: nil
        }
    }
}

public func decodeImage(_ request: ImageRequest) -> DecodedImage {
    switch openImage(request) {
    case let .opened(frames):
        guard let frame = frames.nextFrame() else { return .refused }
        let image = UIImage(cgImage: frame.image)
        return switch frames.shownFrames {
        case .allFrames: frames.frameCount > 1 ? .animated(image) : .still(image)
        case .firstFrame: .firstFrameOfAnimation(image)
        case .firstFrameBeyondReceivedLimits: .firstFrameBeyondReceivedLimits(image)
        }
    case .unsupported: return .unsupported
    case .refused: return .refused
    }
}

public final class DecodedImages: @unchecked Sendable {
    public static let shared = DecodedImages()
    public static let decodedForView = Notification.Name("chat.simplex.app.DecodedImages.decodedForView")
    private let images: NSCache<RequestKey, CachedImage> = {
        let cache = NSCache<RequestKey, CachedImage>()
        cache.totalCostLimit = 128 * 1024 * 1024
        return cache
    }()
    private let decoding: OperationQueue = {
        let queue = OperationQueue()
        queue.maxConcurrentOperationCount = min(4, ProcessInfo.processInfo.activeProcessorCount)
        queue.qualityOfService = .userInitiated
        return queue
    }()
    private let lock = NSLock()
    private var waiting: [ImageRequest: [UUID: CheckedContinuation<DecodedImage?, Never>]] = [:]
    private var backgroundTransitionCount = 0
    private var refused: Set<ImageRequest> = []

    private init() {
        _ = NotificationCenter.default.addObserver(forName: UIApplication.didEnterBackgroundNotification, object: nil, queue: nil) { [weak self] _ in
            self?.transitionedBackground()
        }
        _ = NotificationCenter.default.addObserver(forName: UIApplication.willEnterForegroundNotification, object: nil, queue: nil) { [weak self] _ in
            self?.transitionedBackground()
            self?.removeRefused()
        }
    }

    public var backgroundTransitions: Int {
        lock.lock()
        defer { lock.unlock() }
        return backgroundTransitionCount
    }

    private func transitionedBackground() {
        lock.lock()
        backgroundTransitionCount += 1
        lock.unlock()
    }

    private func removeRefused() {
        lock.lock()
        let requests = refused
        refused = []
        lock.unlock()
        requests.forEach(remove)
    }

    private final class RequestKey: NSObject {
        let request: ImageRequest

        init(_ request: ImageRequest) {
            self.request = request
        }

        override var hash: Int { request.hashValue }

        override func isEqual(_ object: Any?) -> Bool {
            (object as? RequestKey)?.request == request
        }
    }

    private final class CachedImage {
        let image: DecodedImage

        init(_ image: DecodedImage) {
            self.image = image
        }
    }

    public func cached(_ request: ImageRequest) -> DecodedImage? {
        images.object(forKey: RequestKey(request))?.image
    }

    public func decode(_ request: ImageRequest) async -> DecodedImage? {
        if let image = cached(request) { return image }
        let waiter = UUID()
        return await withTaskCancellationHandler {
            await withCheckedContinuation { cont in
                lock.lock()
                if Task.isCancelled {
                    lock.unlock()
                    return cont.resume(returning: nil)
                }
                let first = waiting[request] == nil
                waiting[request, default: [:]][waiter] = cont
                lock.unlock()
                if first {
                    decoding.addOperation { self.decodeForWaiters(request) }
                }
            }
        } onCancel: {
            lock.lock()
            let cont = waiting[request]?.removeValue(forKey: waiter)
            if waiting[request]?.isEmpty == true { waiting[request] = nil }
            lock.unlock()
            cont?.resume(returning: nil)
        }
    }

    private func decodeForWaiters(_ request: ImageRequest) {
        lock.lock()
        let waited = waiting[request] != nil
        lock.unlock()
        guard waited else { return }
        var transitions = backgroundTransitions
        var image = decodeImage(request)
        while case .refused = image, backgroundTransitions != transitions {
            transitions = backgroundTransitions
            image = decodeImage(request)
        }
        store(request, image)
        lock.lock()
        let waiters = waiting.removeValue(forKey: request) ?? [:]
        lock.unlock()
        waiters.values.forEach { $0.resume(returning: image) }
    }

    func remove(_ request: ImageRequest) {
        images.removeObject(forKey: RequestKey(request))
    }

    private func store(_ request: ImageRequest, _ image: DecodedImage) {
        let cost = image.image?.cgImage.map { $0.bytesPerRow * $0.height } ?? 0
        images.setObject(CachedImage(image), forKey: RequestKey(request), cost: cost)
        if case .refused = image {
            lock.lock()
            refused.insert(request)
            lock.unlock()
        }
    }
}

public struct DecodedImageView<Content: View>: View {
    private let request: ImageRequest?
    private let content: (DecodedImage?) -> Content
    @StateObject private var loader = ImageLoader()

    public init(_ request: ImageRequest?, @ViewBuilder content: @escaping (DecodedImage?) -> Content) {
        self.request = request
        self.content = content
    }

    public var body: some View {
        content(request.flatMap(loader.image))
    }
}

private final class ImageLoader: ObservableObject {
    private var shown: (request: ImageRequest, image: DecodedImage)?
    private var loading: (request: ImageRequest, task: Task<Void, Never>)?

    deinit {
        loading?.task.cancel()
    }

    func image(_ request: ImageRequest) -> DecodedImage? {
        if let shown, shown.request == request { return shown.image }
        if let image = DecodedImages.shared.cached(request) {
            shown = (request, image)
            return image
        }
        if loading?.request != request {
            loading?.task.cancel()
            loading = (request, Task { @MainActor [weak self] in
                if let image = await DecodedImages.shared.decode(request), let self, self.loading?.request == request {
                    self.objectWillChange.send()
                    self.shown = (request, image)
                    NotificationCenter.default.post(name: DecodedImages.decodedForView, object: nil)
                }
            })
        }
        return nil
    }
}

public enum ImageFileType: CaseIterable {
    case jpeg
    case png
    case gif
    case webp

    var signatures: [[UInt8?]] {
        switch self {
        case .jpeg: [[0xFF, 0xD8]]
        case .png: [[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]]
        case .gif: [ascii("GIF87a"), ascii("GIF89a")]
        case .webp: [ascii("RIFF") + [nil, nil, nil, nil] + ascii("WEBP")]
        }
    }

    public func matches(_ data: Data) -> Bool {
        signatures.contains { signature in
            data.count >= signature.count && zip(signature, data).allSatisfy { b, d in b == nil || b == d }
        }
    }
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

public func saveAnimImage(_ data: Data) -> CryptoFile? {
    let fileName = generateNewFileName("IMG", ImageFileType.webp.matches(data) ? "webp" : "gif")
    return saveFile(data, fileName, encrypted: privacyEncryptLocalFilesGroupDefault.get())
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

public var chatResizeImage: (Data, Int32, Int32) -> String = { data, maxSize, png in
    var data = data
    return data.withUnsafeMutableBytes { fromCString(chat_resize_image($0.baseAddress!.assumingMemoryBound(to: CChar.self), Int32($0.count), maxSize, png)!) }
}

public var chatResizeImageUri: (Data, Int32) -> String = { data, maxSize in
    var data = data
    return data.withUnsafeMutableBytes { fromCString(chat_resize_image_uri($0.baseAddress!.assumingMemoryBound(to: CChar.self), Int32($0.count), maxSize)!) }
}

public var chatResizeImageFile: (String, Int32, Int32) -> String = { path, maxSize, png in
    var cPath = path.cString(using: .utf8)!
    return fromCString(chat_resize_image_file(&cPath, maxSize, png)!)
}

public var chatResizeImageFileUri: (String, Int32) -> String = { path, maxSize in
    var cPath = path.cString(using: .utf8)!
    return fromCString(chat_resize_image_file_uri(&cPath, maxSize)!)
}

public var chatImagePrepare: (String, Int32, Int32, Int32, Int32) -> String = { path, share, maxSize, previewMaxSize, memoryMB in
    var cPath = path.cString(using: .utf8)!
    return fromCString(chat_image_prepare(&cPath, share, maxSize, previewMaxSize, memoryMB)!)
}

enum PreparedImageResult: Decodable {
    case result(preparedImage: String, preparedPreview: String)
    case error(prepareError: String)
}

public struct PreparedImage: Equatable {
    public let data: Data
    public let preview: String
}

public enum ImagePreparation: Equatable {
    case prepared(PreparedImage)
    case unsupported
    case tooLarge
    case refused
}

public func prepareImageFile(_ url: URL, share: Bool, previewMaxSize: Int64, memoryMB: Int32) -> ImagePreparation {
    let json = chatImagePrepare(url.path, share ? 1 : 0, Int32(MAX_IMAGE_SIZE), Int32(previewMaxSize), memoryMB)
    switch try? jsonDecoder.decode(PreparedImageResult.self, from: Data(json.utf8)) {
    case let .result(image, preview)?:
        guard let data = Data(base64Encoded: image), !data.isEmpty else { return .refused }
        return .prepared(PreparedImage(data: data, preview: preview))
    case let .error(error)?:
        logger.error("prepareImageFile error: \(error)")
        return switch error {
        case "unsupported image format": .unsupported
        case "image is too large", "image file is too large", "out of memory", "Memory limit exceeded": .tooLarge
        default: .refused
        }
    case nil:
        return .refused
    }
}

public func saveImageFile(_ url: URL) -> CryptoFile? {
    guard let data = Data(base64Encoded: chatResizeImageFile(url.path, Int32(MAX_IMAGE_SIZE), -1)), !data.isEmpty else { return nil }
    return savePreparedImage(data)
}

public func savePreparedImage(_ data: Data) -> CryptoFile? {
    let ext = data.starts(with: [0x89, 0x50, 0x4E, 0x47]) ? "png" : "jpg"
    return saveFile(data, generateNewFileName("IMG", ext), encrypted: privacyEncryptLocalFilesGroupDefault.get())
}

public enum SharedImage {
    case picture(String, CryptoFile)
    case file(CryptoFile)
    case tooLarge
}

public func saveSharedImage(_ url: URL, maxSize: Int64, previewMaxSize: Int64, memoryMB: Int32) -> SharedImage? {
    let start = (try? FileHandle(forReadingFrom: url)).flatMap { handle in
        defer { try? handle.close() }
        return try? handle.read(upToCount: 12)
    } ?? Data()
    if !(ImageFileType.gif.matches(start) || ImageFileType.webp.matches(start)) {
        switch prepareImageFile(url, share: true, previewMaxSize: previewMaxSize, memoryMB: memoryMB) {
        case let .prepared(prepared): return sharedPicture(prepared)
        case .tooLarge: return .tooLarge
        case .refused: return nil
        case .unsupported: break
        }
    }
    var still = false
    let saved: SharedImage? = autoreleasepool {
        func picture(_ image: UIImage, _ file: CryptoFile?) -> SharedImage? {
            file.flatMap { file in resizeImageToStrSizeSync(image, maxDataSize: previewMaxSize).map { .picture($0, file) } }
        }
        switch decodeImage(ImageRequest(.pickedFile(url), maxWidth: Int(maxSize), maxHeight: Int(maxSize))) {
        case .still: still = true; return nil
        case let .animated(image), let .firstFrameOfAnimation(image): return picture(image, (try? Data(contentsOf: url)).flatMap(saveAnimImage))
        case .firstFrameBeyondReceivedLimits: return (try? Data(contentsOf: url)).flatMap(saveAnimImage).map(SharedImage.file)
        case .unsupported: return downsampleImage(at: url, to: maxSize).flatMap { picture($0, saveImage($0)) }
        case .refused: return nil
        }
    }
    guard still else { return saved }
    return switch prepareImageFile(url, share: true, previewMaxSize: previewMaxSize, memoryMB: memoryMB) {
    case let .prepared(prepared): sharedPicture(prepared)
    case .tooLarge: .tooLarge
    case .unsupported, .refused: nil
    }
}

private func sharedPicture(_ prepared: PreparedImage) -> SharedImage? {
    savePreparedImage(prepared.data).map { .picture(prepared.preview, $0) }
}

public func resizeImageFileToStrSize(_ url: URL, maxDataSize: Int64) -> String? {
    let str = chatResizeImageFileUri(url.path, Int32(maxDataSize))
    return str.isEmpty ? nil : str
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
        chatResizeImage($0, Int32(maxDataSize), hasAlpha ? 1 : 0)
    }.flatMap { Data(base64Encoded: $0) }
    logger.debug("resizeImageToDataSize final \(data?.count ?? 0)")
    return data
}

public func resizeImageToStrSizeSync(_ image: UIImage, maxDataSize: Int64) -> String? {
    let str = resizeImageWithCore(image, hasAlpha: imageHasAlpha(image)) {
        chatResizeImageUri($0, Int32(maxDataSize))
    }
    logger.debug("resizeImageToStrSize final \(str?.count ?? 0)")
    return str
}

public func resizeImageToStrSize(_ image: UIImage, maxDataSize: Int64) async -> String? {
    resizeImageToStrSizeSync(image, maxDataSize: maxDataSize)
}

private func resizeImageWithCore(_ image: UIImage, hasAlpha: Bool, _ resize: (Data) -> String) -> String? {
    let bounds = CGRect(origin: .zero, size: image.size)
    let img = image.imageOrientation == .up ? image : resizeImage(image, newBounds: bounds, drawIn: bounds, hasAlpha: hasAlpha)
    guard let data = hasAlpha ? img.pngData() : img.jpegData(compressionQuality: 0.85) else { return nil }
    let str = resize(data)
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
        CGImageSourceCreateWithURL(url as CFURL, nil).flatMap { downsampleImage($0, maxPixelSize: String(size) as CFString) }
    }
}

private func downsampleImage(_ source: CGImageSource, maxPixelSize: CFTypeRef) -> UIImage? {
    CGImageSourceCreateThumbnailAtIndex(
        source,
        0,
        [
            kCGImageSourceCreateThumbnailFromImageAlways: true,
            kCGImageSourceShouldCacheImmediately: true,
            kCGImageSourceCreateThumbnailWithTransform: true,
            kCGImageSourceThumbnailMaxPixelSize: maxPixelSize
        ] as CFDictionary
    )
    .map { UIImage(cgImage: $0) }
}

public func saveFileFromURL(_ url: URL) -> CryptoFile? {
    let encrypted = privacyEncryptLocalFilesGroupDefault.get()
    let savedFile: CryptoFile?
    if url.startAccessingSecurityScopedResource() {
        do {
            let fileName = uniqueCombine(url.lastPathComponent)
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
    } else {
        logger.error("FileUtils.saveFileFromURL startAccessingSecurityScopedResource returned false")
        savedFile = nil
    }
    url.stopAccessingSecurityScopedResource()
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
    let hasAlpha = imageHasAlpha(image)
    guard let dataResized = resizeImageToDataSize(image, maxDataSize: 5_000_000, hasAlpha: hasAlpha) else { return nil }
    return writeWallpaperFile(dataResized, hasAlpha ? "png" : "jpg")
}

public func saveWallpaperFile(pickedFile url: URL) -> String? {
    saveResizedWallpaperFile(chatResizeImageFile(url.path, 5_000_000, -1))
}

private func saveResizedWallpaperFile(_ base64: String) -> String? {
    guard let dataResized = Data(base64Encoded: base64), !dataResized.isEmpty else { return nil }
    return writeWallpaperFile(dataResized, ImageFileType.png.matches(dataResized) ? "png" : "jpg")
}

private func writeWallpaperFile(_ dataResized: Data, _ ext: String) -> String? {
    let destFile = URL(fileURLWithPath: generateNewFileName(getWallpaperDirectory().path + "/" + "wallpaper", ext, fullPath: true))
    do {
        try dataResized.write(to: destFile)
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
        DecodedImages.shared.remove(WallpaperType.imageRequest(fileName))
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

public func base64ImageRequest(_ base64Encoded: String) -> ImageRequest {
    ImageRequest(.dataURI(base64Encoded), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)
}

public func base64ImageSize(_ base64Encoded: String) -> CGSize? {
    guard base64Encoded.hasPrefix("data:image/"),
          let start = base64Encoded.range(of: ";base64,"),
          let data = Data(base64Encoded: String(base64Encoded[start.upperBound...]))
    else { return nil }
    let bytes = [UInt8](data)
    let size: CGSize? = if ImageFileType.png.matches(data) {
        pngHeaderSize(bytes)
    } else if ImageFileType.jpeg.matches(data) {
        jpegFrameSize(bytes)
    } else {
        nil
    }
    return size.flatMap { $0.width > 0 && $0.height > 0 ? $0 : nil }
}

private func pngHeaderSize(_ bytes: [UInt8]) -> CGSize? {
    bytes.count >= 24 && bytes[12 ..< 16].elementsEqual("IHDR".utf8)
    ? CGSize(width: uint16(bytes, 16) << 16 | uint16(bytes, 18), height: uint16(bytes, 20) << 16 | uint16(bytes, 22))
    : nil
}

private func jpegFrameSize(_ bytes: [UInt8]) -> CGSize? {
    var pos = 2
    while pos + 8 < bytes.count {
        if bytes[pos] != 0xFF { return nil }
        let marker = bytes[pos + 1]
        switch marker {
        case 0xFF: pos += 1
        case 0xC0 ... 0xCF where marker != 0xC4 && marker != 0xC8 && marker != 0xCC:
            return CGSize(width: uint16(bytes, pos + 7), height: uint16(bytes, pos + 5))
        case 0xD0 ... 0xD7, 0x01: pos += 2
        default: pos += 2 + uint16(bytes, pos + 2)
        }
    }
    return nil
}

private func uint16(_ bytes: [UInt8], _ pos: Int) -> Int {
    Int(bytes[pos]) << 8 | Int(bytes[pos + 1])
}

public func cachedImageFromBase64(_ base64Encoded: String?) -> UIImage? {
    base64Encoded.flatMap { DecodedImages.shared.cached(base64ImageRequest($0))?.image }
}

public struct Base64Image<Content: View>: View {
    private let base64Encoded: String?
    private let content: (UIImage?) -> Content

    public init(_ base64Encoded: String?, @ViewBuilder content: @escaping (UIImage?) -> Content) {
        self.base64Encoded = base64Encoded
        self.content = content
    }

    public var body: some View {
        DecodedImageView(base64Encoded.map(base64ImageRequest)) { content($0?.image) }
    }
}

public func getLinkPreview(url: URL, cb: @escaping (LinkPreview?) -> Void) {
    logger.debug("getLinkMetadata: fetching URL preview")
    LPMetadataProvider().startFetchingMetadata(for: url){ metadata, error in
        if let e = error {
            logger.error("Error retrieving link metadata: \(e.localizedDescription)")
        }
        if let metadata = metadata,
           let imageProvider = metadata.imageProvider,
           imageProvider.hasItemConformingToTypeIdentifier(UTType.image.identifier) {
            imageProvider.loadFileRepresentation(forTypeIdentifier: UTType.image.identifier) { url, error in
                var linkPreview: LinkPreview? = nil
                if let error = error {
                    logger.error("Couldn't load image preview from link metadata with error: \(error.localizedDescription)")
                } else {
                    if let url,
                       let resized = linkPreviewImage(url),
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

func linkPreviewImage(_ url: URL) -> String? {
    decodeImage(ImageRequest(.linkPreview(url), maxWidth: MAX_PREVIEW_DIMENSION, maxHeight: MAX_PREVIEW_DIMENSION)).image
        .flatMap { resizeImageToStrSizeSync($0, maxDataSize: 14000) }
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
