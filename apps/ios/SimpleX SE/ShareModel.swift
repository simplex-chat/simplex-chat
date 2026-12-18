//
//  ShareModel.swift
//  SimpleX SE
//
//  Created by Levitating Pineapple on 09/07/2024.
//  Copyright © 2024 SimpleX Chat. All rights reserved.
//

import UniformTypeIdentifiers
import AVFoundation
import SwiftUI
import SimpleXChat
import os

/// Maximum size of hex encoded media previews
private let MAX_DATA_SIZE: Int64 = 14000

/// Maximum dimension (width or height) of an image, before passed for processing
private let MAX_DOWNSAMPLE_SIZE: Int64 = 2000

class ShareModel: ObservableObject {
    @Published var sharedContent: SharedContent?
    @Published var chats: [SEChatData] = []
    @Published var search = ""
    @Published var comment = ""
    @Published var selected: SEChatData?
    @Published var isLoaded = false
    @Published var bottomBar: BottomBar = .loadingSpinner
    @Published var errorAlert: ErrorAlert?
    @Published var hasSimplexLink = false
    @Published var alertRequiresPassword = false
    @Published var tooLargePicture: CryptoFile?
    var networkTimeout = CFAbsoluteTimeGetCurrent()

    enum BottomBar {
        case sendButton
        case loadingSpinner
        case loadingBar(progress: Double)

        var isLoading: Bool {
            switch self {
            case .sendButton: false
            case .loadingSpinner: true
            case .loadingBar: true
            }
        }
    }

    var completion: () -> Void = {
        fatalError("completion has not been set")
    }
    
    private var itemProvider: NSItemProvider?

    var isSendDisbled: Bool { sharedContent == nil || selected == nil || isProhibited(selected) }
    
    var isLinkPreview: Bool {
        switch sharedContent {
        case .url: true
        default: false
        }
    }

    func isProhibited(_ chat: SEChatData?) -> Bool {
        if let chat, let sharedContent {
            sharedContent.prohibited(in: chat, hasSimplexLink: hasSimplexLink)
        } else { false }
    }

    var filteredChats: [SEChatData] {
        search.isEmpty
        ? filterChatsToForwardTo(chats: chats)
        : filterChatsToForwardTo(chats: chats)
            .filter { foundChat($0, search.localizedLowercase) }
    }

    func setup(context: NSExtensionContext) {
        completion = { context.completeRequest(returningItems: nil) }
        if appLocalAuthEnabledGroupDefault.get() && !allowShareExtensionGroupDefault.get() {
            errorAlert = ErrorAlert(title: "App is locked!", message: "You can allow sharing in Your privacy / SimpleX Lock settings.")
            return
        }
        if let item = context.inputItems.first as? NSExtensionItem,
           let itemProvider = item.attachments?.first {
            self.itemProvider = itemProvider
            self.completion = {
                ShareModel.CompletionHandler.isEventLoopEnabled = false
                context.completeRequest(returningItems: [item]) {
                    apiSuspendChat(expired: $0)
                }
            }
            setup()
        }
    }

    func setup(with dbKey: String? = nil) {
        // Init Chat
        Task {
            if let e = initChat(with: dbKey) {
                await MainActor.run { errorAlert = e }
            } else {
                switch activeUser() {
                case let .failure(error):
                    await MainActor.run { errorAlert = error }
                case let .success(user):
                    // Load Chats
                    Task {
                        switch fetchChats(user) {
                        case let .success(chats):
                            await MainActor.run {
                                self.chats = chats
                                withAnimation { isLoaded = true }
                            }
                        case let .failure(error):
                            await MainActor.run { errorAlert = error }
                        }
                    }
                    // Process Attachment
                    Task {
                        switch await getSharedContent(self.itemProvider!, user.profile, shareMemoryMB: shareMemoryLeftMB(), tooLarge: { file in await MainActor.run { self.tooLargePicture = file } }) {
                        case let .success(chatItemContent):
                            await MainActor.run {
                                self.sharedContent = chatItemContent
                                self.bottomBar = .sendButton
                                if case let .text(string) = chatItemContent { comment = string }
                            }
                        case let .failure(errorAlert):
                            await MainActor.run { self.errorAlert = errorAlert }
                        }
                    }
                }
            }
        }
    }

    func sendAsFile(_ file: CryptoFile) {
        tooLargePicture = nil
        sharedContent = .data(cryptoFile: file)
        bottomBar = .sendButton
    }

    func send() {
        if let sharedContent, let selected {
            Task {
                await MainActor.run { self.bottomBar = .loadingSpinner }
                do {
                    SEChatState.shared.set(.sendingMessage)
                    await waitForOtherProcessesToSuspend()
                    let chatItems = try apiSendMessages(
                        chatInfo: selected.chatInfo,
                        composedMessages: [ComposedMessage(fileSource: sharedContent.cryptoFile, msgContent: sharedContent.msgContent(comment: self.comment))]
                    )
                    if selected.chatInfo.chatType == .local {
                        completion()
                    } else {
                        // TODO batch send: share multiple items
                        if let ci = chatItems.first {
                            await MainActor.run { self.bottomBar = .loadingBar(progress: 0) }
                            if let e = await handleEvents(
                                isGroupChat: ci.chatInfo.chatType == .group,
                                isWithoutFile: sharedContent.cryptoFile == nil,
                                chatItemId: ci.chatItem.id
                            ) {
                                await MainActor.run { errorAlert = e }
                            } else {
                                completion()
                            }
                        }
                    }
                } catch {
                    if let e = error as? ErrorAlert {
                        await MainActor.run { errorAlert = e }
                    }
                }
            }
        }
    }

    private func initChat(with dbKey: String? = nil) -> ErrorAlert? {
        do {
            if hasChatCtrl() && dbKey == nil {
                try apiActivateChat()
            } else {
                resetChatCtrl() // Clears retained migration result
                registerGroupDefaults()
                haskell_init_se()
                let (_, result) = chatMigrateInit(dbKey, confirmMigrations: .error, backgroundMode: false)
                if let e = migrationError(result) { return e }
                try apiSetAppFilePaths(
                    filesFolder: getAppFilesDirectory().path,
                    tempFolder: getTempFilesDirectory().path,
                    assetsFolder: getWallpaperDirectory().deletingLastPathComponent().path
                )
                let isRunning = try apiStartChat()
                logger.log(level: .debug, "chat started, running: \(isRunning)")
            }
            try apiSetNetworkConfig(getNetCfg())
            try apiSetEncryptLocalFiles(privacyEncryptLocalFilesGroupDefault.get())
        } catch { return ErrorAlert(error) }
        return nil
    }

    private func migrationError(_ r: DBMigrationResult) -> ErrorAlert? {
        let useKeychain = storeDBPassphraseGroupDefault.get()
        let storedDBKey = kcDatabasePassword.get()
        if case .errorNotADatabase = r {
            Task { await MainActor.run { self.alertRequiresPassword = true } }
        }
        return switch r {
        case .errorNotADatabase:
            if useKeychain && storedDBKey != nil && storedDBKey != "" {
                ErrorAlert(
                    title: "Wrong database passphrase",
                    message: "Database passphrase is different from saved in the keychain."
                )
            } else {
                ErrorAlert(
                    title: "Database encrypted!",
                    message: "Database passphrase is required to open chat."
                )
            }
        case let .errorMigration(_, migrationError):
            switch migrationError {
            case .upgrade:
                ErrorAlert(
                    title: "Database upgrade required",
                    message: "Open the app to upgrade the database."
                )
            case .downgrade:
                ErrorAlert(
                    title: "Database downgrade required",
                    message: "Open the app to downgrade the database."
                )
            case let .migrationError(mtrError):
                ErrorAlert(
                    title: "Incompatible database version",
                    message: mtrErrorDescription(mtrError)
                )
            }
        case let .errorSQL(_, migrationSQLError):
            ErrorAlert(
                title: "Database error",
                message: "Error: \(migrationSQLError)"
            )
        case .errorKeychain:
            ErrorAlert(
                title: "Keychain error",
                message: "Cannot access keychain to save database password"
            )
        case .errorKeyGeneration:
            ErrorAlert(
                title: "Database error",
                message: "Cannot generate random database passphrase"
            )
        case .invalidConfirmation:
            ErrorAlert("Invalid migration confirmation")
        case let .unknown(json):
            ErrorAlert(
                title: "Database error",
                message: "Unknown database error: \(json)"
            )
        case .ok: nil
        }
    }
    
    private func activeUser() -> Result<User, ErrorAlert> {
        do {
            guard let user = try apiGetActiveUser() else {
                return .failure(
                    ErrorAlert(
                        title: "No active profile",
                        message: "Please create a profile in the SimpleX app"
                    )
                )
            }
            return .success(user)
        } catch {
            return .failure(ErrorAlert(error))
        }
    }

    private func fetchChats(_ user: User) -> Result<Array<SEChatData>, ErrorAlert> {
        do {
            return .success(try apiGetChats(userId: user.id))
        } catch {
            return .failure(ErrorAlert(error))
        }
    }

    actor CompletionHandler {
        static var isEventLoopEnabled = false
        private var fileCompleted = false
        private var messageCompleted = false

        func completeFile() { fileCompleted = true }

        func completeMessage() { messageCompleted = true }

        var isRunning: Bool {
            Self.isEventLoopEnabled && !(fileCompleted && messageCompleted)
        }
    }

    /// Polls and processes chat events
    /// Returns when message sending has completed optionally returning and error.
    private func handleEvents(isGroupChat: Bool, isWithoutFile: Bool, chatItemId: ChatItem.ID) async -> ErrorAlert? {
        func isMessage(for item: AChatItem?) -> Bool {
            item.map { $0.chatItem.id == chatItemId } ?? false
        }

        CompletionHandler.isEventLoopEnabled = true
        let ch = CompletionHandler()
        if isWithoutFile { await ch.completeFile() }
        networkTimeout = CFAbsoluteTimeGetCurrent()
        while await ch.isRunning {
            if CFAbsoluteTimeGetCurrent() - networkTimeout > 30 {
                await MainActor.run {
                    self.errorAlert = ErrorAlert(title: "Slow network?", message: "Sending a message takes longer than expected.") {
                        Button("Wait", role: .cancel) { self.networkTimeout = CFAbsoluteTimeGetCurrent() }
                        Button("Cancel", role: .destructive) { self.completion() }
                    }
                }
            }
            let r: APIResult<SEChatEvent>? = recvSimpleXMsg(messageTimeout: 1_000_000)
            switch r {
            case let .result(.sndFileProgressXFTP(_, ci, _, sentSize, totalSize)):
                guard isMessage(for: ci) else { continue }
                networkTimeout = CFAbsoluteTimeGetCurrent()
                await MainActor.run {
                    withAnimation {
                        let progress = Double(sentSize) / Double(totalSize)
                        bottomBar = .loadingBar(progress: progress)
                    }
                }
            case let .result(.sndFileCompleteXFTP(_, ci, _)):
                guard isMessage(for: ci) else { continue }
                if isGroupChat {
                    await MainActor.run { bottomBar = .loadingSpinner }
                }
                await ch.completeFile()
                if await !ch.isRunning { break }
            case let .result(.chatItemsStatusesUpdated(_, chatItems)):
                guard let ci = chatItems.last else { continue }
                guard isMessage(for: ci) else { continue }
                if let (title, message) = ci.chatItem.meta.itemStatus.statusInfo {
                    // `title` and `message` already localized and interpolated
                    return ErrorAlert(
                        title: "\(title)",
                        message: "\(message)"
                    )
                } else if case let .sndSent(sndProgress) = ci.chatItem.meta.itemStatus {
                    switch sndProgress {
                    case .complete:
                        await ch.completeMessage()
                    case .partial:
                        if isGroupChat {
                            Task {
                                try? await Task.sleep(nanoseconds: 5 * NSEC_PER_SEC)
                                await ch.completeMessage()
                            }
                        }
                    }
                }
            case let .result(.sndFileError(_, ci, _, errorMessage)):
                guard isMessage(for: ci) else { continue }
                if let ci { cleanupFile(ci) }
                return ErrorAlert(title: "File error", message: "\(fileErrorInfo(ci) ?? errorMessage)")
            case let .result(.sndFileWarning(_, ci, _, errorMessage)):
                guard isMessage(for: ci) else { continue }
                if let ci { cleanupFile(ci) }
                return ErrorAlert(title: "File error", message: "\(fileErrorInfo(ci) ?? errorMessage)")
            case let .error(chatError):
                return ErrorAlert(chatError)
            default: continue
            }
        }
        return nil
    }
    
    private func fileErrorInfo(_ ci: AChatItem?) -> String? {
        switch ci?.chatItem.file?.fileStatus {
        case let .sndError(e): e.errorInfo
        case let .sndWarning(e): e.errorInfo
        default: nil
        }
    }
}

/// Chat Item Content extracted from `NSItemProvider` without the comment
enum SharedContent {
    case image(preview: String, cryptoFile: CryptoFile)
    case movie(preview: String, duration: Int, cryptoFile: CryptoFile)
    case url(preview: LinkPreview)
    case text(string: String)
    case data(cryptoFile: CryptoFile)

    var cryptoFile: CryptoFile? {
        switch self {
        case let .image(_, cryptoFile): cryptoFile
        case let .movie(_, _, cryptoFile): cryptoFile
        case .url: nil
        case .text: nil
        case let .data(cryptoFile): cryptoFile
        }
    }

    func msgContent(comment: String) -> MsgContent {
        switch self {
        case let .image(preview, _): .image(text: comment, image: preview)
        case let .movie(preview, duration, _): .video(text: comment, image: preview, duration: duration)
        case let .url(preview): .link(text: preview.uri + (comment == "" ? "" : "\n" + comment), preview: preview)
        case .text: .text(comment)
        case .data: .file(comment)
        }
    }

    func prohibited(in chatData: SEChatData, hasSimplexLink: Bool) -> Bool {
        chatData.prohibitedByPref(
            hasSimplexLink: hasSimplexLink,
            isMediaOrFileAttachment: cryptoFile != nil,
            isVoice: false
        )
    }
}

func getSharedContent(_ ip: NSItemProvider, _ senderProfile: LocalProfile, shareMemoryMB: Int?, tooLarge: (CryptoFile) async -> Void) async -> Result<SharedContent, ErrorAlert> {
    var copyDirectories: [URL] = []
    defer {
        for directory in copyDirectories { try? FileManager.default.removeItem(at: directory) }
    }
    if let type = firstMatching(of: [.image, .movie, .fileURL, .url, .text]) {
        switch type {
            // Prepare Image message
        case .image:
            var url = try? await inPlaceUrl(type: type)
            var temporary: URL?
            if url == nil {
                temporary = await dataFile(type: type)
                url = temporary
            }
            if let archived = url.flatMap({ archivedPicture($0, shareMemoryMB: shareMemoryMB) }) {
                if let temporary { try? FileManager.default.removeItem(at: temporary) }
                temporary = archived
                url = archived
            }
            defer {
                if let temporary { try? FileManager.default.removeItem(at: temporary) }
            }
            if let url {
                switch preparePicture(url, previewMaxSize: MAX_DATA_SIZE, shareMemoryMB: shareMemoryMB) {
                case let .prepared(picture?, preview):
                    return if let data = Data(base64Encoded: picture), let cryptoFile = savePreparedImage(data) {
                        .success(.image(preview: preview, cryptoFile: cryptoFile))
                    } else { .failure(ErrorAlert("Error preparing message")) }
                case let .animation(preview):
                    return if let cryptoFile = saveAnimImage(url) {
                        .success(.image(preview: preview, cryptoFile: cryptoFile))
                    } else { .failure(ErrorAlert("Error preparing message")) }
                case .animationBeyondOthers:
                    if let alert = largeFileAlert(url) { return .failure(alert) }
                    return if let cryptoFile = saveFileFromURL(url) {
                        .success(.data(cryptoFile: cryptoFile))
                    } else { .failure(ErrorAlert("Error preparing file")) }
                case .tooLarge:
                    if let alert = largeFileAlert(url) { return .failure(alert) }
                    guard let cryptoFile = saveFileFromURL(url) else { return .failure(ErrorAlert("Error preparing file")) }
                    await tooLarge(cryptoFile)
                    return .failure(ErrorAlert(title: "Picture is too large", message: "It is too large to prepare here. You can send it as a picture from SimpleX."))
                case .unsupported: ()
                case .prepared(nil, _), .refused, .transient:
                    return .failure(ErrorAlert("Error preparing message"))
                }
            }
            return if let url,
                      let image = downsampleImage(at: url, to: MAX_DOWNSAMPLE_SIZE),
                      let cryptoFile = saveImage(image),
                      let preview = await resizeImageToStrSize(image, maxDataSize: MAX_DATA_SIZE) {
                .success(.image(preview: preview, cryptoFile: cryptoFile))
            } else { .failure(ErrorAlert("Error preparing message")) }

        // Prepare Movie message
        case .movie:
            if let url = try? await inPlaceUrl(type: type),
               let trancodedUrl = await transcodeVideo(from: url),
               let (image, duration) = AVAsset(url: trancodedUrl).generatePreview(),
               let preview = await resizeImageToStrSize(image, maxDataSize: MAX_DATA_SIZE),
               let cryptoFile = moveTempFileFromURL(trancodedUrl) {
                try? FileManager.default.removeItem(at: trancodedUrl)
                return .success(.movie(preview: preview, duration: duration, cryptoFile: cryptoFile))
            } else { return .failure(ErrorAlert("Error preparing message")) }

        // Prepare Data message
        case .fileURL:
            if let url = try? await inPlaceUrl(type: .data) {
                if let alert = largeFileAlert(url) { return .failure(alert) }
                if let file = saveFileFromURL(url) {
                    return .success(.data(cryptoFile: file))
                }
            }
            return .failure(ErrorAlert("Error preparing file"))

        // Prepare Link message
        case .url:
            if let url = try? await ip.loadItem(forTypeIdentifier: type.identifier) as? URL {
                let content: SharedContent
                if privacyLinkPreviewsGroupDefault.get() && !privacyLinkPreviewsShowAlertGroupDefault.get(), let linkPreview = await getLinkPreview(for: url) {
                    content = .url(preview: linkPreview)
                } else {
                    content = .text(string: url.absoluteString)
                }
                return .success(content)
            } else { return .failure(ErrorAlert("Error preparing message")) }

        // Prepare Text message
        case .text:
            return if let text = try? await ip.loadItem(forTypeIdentifier: type.identifier) as? String {
                .success(.text(string: text))
            } else { .failure(ErrorAlert("Error preparing message")) }
        default: return .failure(ErrorAlert("Unsupported format"))
        }
    } else {
        return .failure(ErrorAlert("Unsupported format"))
    }


    func inPlaceUrl(type: UTType) async throws -> URL {
        let (url, kept) = try await withCheckedThrowingContinuation { (cont: CheckedContinuation<(URL, Bool), Error>) in
            let _ = ip.loadInPlaceFileRepresentation(forTypeIdentifier: type.identifier) { url, bool, error in
                if let url = url {
                    if !bool, let copy = keptCopy(url) {
                        cont.resume(returning: (copy, true))
                    } else {
                        cont.resume(returning: (url, false))
                    }
                } else if let error = error {
                    cont.resume(throwing: error)
                } else {
                    fatalError("Either `url` or `error` must be present")
                }
            }
        }
        if kept { copyDirectories.append(url.deletingLastPathComponent()) }
        return url
    }

    func keptCopy(_ url: URL) -> URL? {
        let directory = getTempFilesDirectory().appendingPathComponent(UUID().uuidString, isDirectory: true)
        guard (try? FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)) != nil else { return nil }
        let copy = directory.appendingPathComponent(url.lastPathComponent)
        var kept = false
        NSFileCoordinator().coordinate(readingItemAt: url, options: [], error: nil) { url in
            kept = (try? FileManager.default.linkItem(at: url, to: copy)) != nil
                || (try? FileManager.default.copyItem(at: url, to: copy)) != nil
        }
        if !kept { try? FileManager.default.removeItem(at: directory) }
        return kept ? copy : nil
    }

    func largeFileAlert(_ url: URL) -> ErrorAlert? {
        let size = Int64(fileSize(url) ?? 0)
        return size > getMaxFileSize(.xftp, senderProfile)
            ? ErrorAlert(title: "Large file!", message: LocalizedStringKey(largeFileMessage(size, badgeIssue: expiredBadgeReason(size, senderProfile))))
            : nil
    }

    func firstMatching(of types: Array<UTType>) -> UTType? {
        for type in types {
            if ip.hasItemConformingToTypeIdentifier(type.identifier) { return type }
        }
        return nil
    }

    func dataFile(type: UTType) async -> URL? {
        let registered = ip.registeredTypeIdentifiers.compactMap { UTType($0) }
        let picture = registered.first { t in [UTType.jpeg, .png, .webP, .gif, .bmp, .tiff].contains { t.conforms(to: $0) } }
            ?? registered.first { $0.conforms(to: .heic) || $0.conforms(to: .heif) }
            ?? type
        return await withCheckedContinuation { cont in
            let _ = ip.loadDataRepresentation(forTypeIdentifier: picture.identifier) { data, _ in
                let url = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "shared", "data", fullPath: true))
                if let data, (try? data.write(to: url)) != nil {
                    cont.resume(returning: url)
                } else {
                    cont.resume(returning: nil)
                }
            }
        }
    }
}

fileprivate func shareMemoryLeftMB() -> Int? {
    let available = os_proc_available_memory()
    return available > 0 ? available >> 20 : nil
}

fileprivate func archivedPicture(_ url: URL, shareMemoryMB: Int?) -> URL? {
    if let shareMemoryMB, (fileSize(url) ?? 0) > shareMemoryMB << 20 { return nil }
    guard let archive = try? Data(contentsOf: url, options: .alwaysMapped),
          archive.starts(with: "bplist00".utf8),
          let picture = archivedPictureData(archive)
    else { return nil }
    let pictureUrl = URL(fileURLWithPath: generateNewFileName(getTempFilesDirectory().path + "/" + "shared", "data", fullPath: true))
    return (try? picture.write(to: pictureUrl)) != nil ? pictureUrl : nil
}

func archivedPictureData(_ archive: Data) -> Data? {
    guard let plist = try? PropertyListSerialization.propertyList(from: archive, format: nil) as? [String: Any],
          plist["$archiver"] as? String == "NSKeyedArchiver",
          let objects = plist["$objects"] as? [Any],
          let top = plist["$top"] as? [String: Any]
    else { return nil }
    func object(_ reference: Any?) -> Any? {
        guard let i = archiveUID(reference), objects.indices.contains(i) else { return nil }
        return objects[i]
    }
    guard let image = object(top["root"]) as? [String: Any],
          (object(image["$class"]) as? [String: Any])?["$classname"] as? String == "UIImage"
    else { return nil }
    return object(image["UIImageData"]) as? Data
}

private func archiveUID(_ reference: Any?) -> Int? {
    guard let reference, !(reference is String) else { return nil }
    let description = String(describing: reference)
    guard description.hasPrefix("<CFKeyedArchiverUID "),
          description.hasSuffix("}"),
          let value = description.range(of: "{value = ", options: .backwards)
    else { return nil }
    return Int(description[value.upperBound..<description.index(before: description.endIndex)])
}


fileprivate func transcodeVideo(from input: URL) async -> URL? {
    let outputUrl = URL(
        fileURLWithPath: generateNewFileName(
            getTempFilesDirectory().path + "/" + "video", "mp4",
            fullPath: true
        )
    )
    if await makeVideoQualityLower(input, outputUrl: outputUrl) {
        return outputUrl
    } else {
        try? FileManager.default.removeItem(at: outputUrl)
        return nil
    }
}

